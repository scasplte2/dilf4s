/**
 * Backpressure over the SDK's stdio transport, by counts: a client that stops reading holds the server at one reply in
 * the output and its input paused, however many requests it sends; once it reads again, every request is answered, in
 * order, a cancellation included.
 */
import { PassThrough, Writable } from "node:stream";

import { StdioServerTransport } from "@modelcontextprotocol/sdk/server/stdio.js";
import { JSONRPCMessageSchema, type JSONRPCMessage } from "@modelcontextprotocol/sdk/types.js";
import { describe, expect, it } from "vitest";

import { admitted, createServer, TransportError, UnreadableMessage } from "../src/index.js";
import { MAX_MESSAGE_VALUES, withinBound } from "../src/admission.js";
import type { StdioTransport } from "../src/stdio.js";
import { settle } from "./support.js";

/** An output whose reader can stall: it holds each write until released. */
function stallable(): { readonly out: Writable; readonly lines: () => readonly string[]; readonly release: () => void } {
  let stalled = true;
  const held: (() => void)[] = [];
  const written: string[] = [];
  const out = new Writable({
    highWaterMark: 1024,
    write(chunk: Buffer, _encoding, done) {
      written.push(chunk.toString("utf8"));
      if (stalled)
        held.push(() => {
          done();
        });
      else done();
    },
  });
  const release = (): void => {
    stalled = false;
    for (let f = held.shift(); f !== undefined; f = held.shift()) f();
  };
  return { out, lines: () => written.join("").split("\n").filter((l) => l.length > 0), release };
}

const ticks = async (n: number): Promise<void> => {
  for (let i = 0; i < n; i++) await new Promise((r) => setImmediate(r));
};

/** An inner transport that keeps what it is asked to send, for a test to drive by its `onmessage`. */
function recording(): { readonly inner: StdioTransport; readonly replies: unknown[] } {
  const replies: unknown[] = [];
  const inner: StdioTransport = {
    start: () => Promise.resolve(),
    send: (message) => {
      replies.push(message);
      return Promise.resolve();
    },
    close: () => Promise.resolve(),
  };
  return { inner, replies };
}

const request = (id: number): string => `${JSON.stringify({ jsonrpc: "2.0", id, method: "tools/call", params: { name: "jlvm_ops", arguments: {} } })}\n`;

describe("admission", { timeout: 60_000 }, () => {
  it("holds a stalled client at one reply, its input paused, and answers every request once it reads", async () => {
    const input = new PassThrough();
    const { out, lines, release } = stallable();
    const made = createServer();
    if (!made.ok) throw new Error(`no server: ${JSON.stringify(made.error)}`, { cause: made.error });
    await made.value.connect(admitted(new StdioServerTransport(input, out), input));
    const n = 300;
    input.write(Array.from({ length: n }, (_, i) => request(i + 1)).join(""));
    await ticks(50);
    expect(lines().length, "one reply written while the client is not reading").toBe(1);
    // the output holds that one reply, not a queue of them (the SDK alone buffers every reply it makes)
    expect(out.writableLength, "the bytes waiting in the output").toBeLessThanOrEqual(Buffer.byteLength(lines()[0] ?? "") + 1);
    expect(input.isPaused(), "the input is paused").toBe(true);
    release();
    for (let i = 0; i < 2000 && lines().length < n; i++) await ticks(1);
    expect(lines().map((l) => (JSON.parse(l) as { readonly id: number }).id)).toEqual(Array.from({ length: n }, (_, i) => i + 1));
    expect(input.isPaused(), "the input flows again").toBe(false);
    await made.value.close();
  });

  it("drops a cancellation, before or after the request it names, so every request is answered", async () => {
    const input = new PassThrough();
    const { out, lines, release } = stallable();
    release();
    const made = createServer();
    if (!made.ok) throw new Error(`no server: ${JSON.stringify(made.error)}`, { cause: made.error });
    await made.value.connect(admitted(new StdioServerTransport(input, out), input));
    const cancel = `${JSON.stringify({ jsonrpc: "2.0", method: "notifications/cancelled", params: { requestId: 1 } })}\n`;
    // before: the SDK would handle it after admitting request 1, abort that and never reply (Codex's sequence)
    input.write(cancel + request(1) + request(2));
    for (let i = 0; i < 200 && lines().length < 2; i++) await ticks(1);
    input.write(request(3) + cancel.replace('"requestId":1', '"requestId":3') + request(4));
    for (let i = 0; i < 200 && lines().length < 4; i++) await ticks(1);
    expect(lines().map((l) => (JSON.parse(l) as { readonly id: number }).id)).toEqual([1, 2, 3, 4]);
    await made.value.close();
  });

  it("answers a cancellation-shaped request (it has an id) as any request, and goes on", async () => {
    const input = new PassThrough();
    const { out, lines, release } = stallable();
    release();
    const made = createServer();
    if (!made.ok) throw new Error(`no server: ${JSON.stringify(made.error)}`, { cause: made.error });
    await made.value.connect(admitted(new StdioServerTransport(input, out), input));
    // Codex's request: a JSON-RPC request named like the notification must get MethodNotFound, not silence
    input.write(`${JSON.stringify({ jsonrpc: "2.0", id: 1, method: "notifications/cancelled", params: { requestId: 99 } })}\n` + request(2));
    for (let i = 0; i < 200 && lines().length < 2; i++) await ticks(1);
    const replies = lines().map((l) => JSON.parse(l) as { readonly id: number; readonly error?: { readonly code: number } });
    expect(replies.map((r) => r.id)).toEqual([1, 2]);
    expect(replies[0]?.error?.code, "MethodNotFound").toBe(-32601);
    await made.value.close();
  });

  it("answers a message of too many values with a short error, never the SDK's validation of each, and goes on", async () => {
    const input = new PassThrough();
    const { out, lines, release } = stallable();
    release();
    const made = createServer();
    if (!made.ok) throw new Error(`no server: ${JSON.stringify(made.error)}`, { cause: made.error });
    await made.value.connect(admitted(new StdioServerTransport(input, out), input));
    // Codex's request: 25,000 nulls in clientInfo.icons made a 6 MB error reply from 125 KB
    const icons = Array.from({ length: 25_000 }, () => null);
    const initialize = { jsonrpc: "2.0", id: 1, method: "initialize", params: { protocolVersion: "2025-06-18", capabilities: {}, clientInfo: { name: "x", version: "1", icons } } };
    const noisy = { jsonrpc: "2.0", method: "notifications/initialized", params: { icons } };
    input.write(`${JSON.stringify(initialize)}\n${JSON.stringify(noisy)}\n` + request(2));
    for (let i = 0; i < 200 && lines().length < 2; i++) await ticks(1);
    expect(lines().length, "the notification is dropped, the two requests answered").toBe(2);
    const first = lines()[0] ?? "";
    expect(first.length, "a short reply").toBeLessThan(256);
    expect((JSON.parse(first) as { readonly error?: { readonly code: number } }).error?.code, "InvalidRequest").toBe(-32600);
    expect((JSON.parse(lines()[1] ?? "{}") as { readonly id: number }).id).toBe(2);
    await made.value.close();
  });

  it("counts values without recursion, stopping at the bound", () => {
    // the message's values: itself, then each member and element, however deep
    expect(withinBound(Array.from({ length: MAX_MESSAGE_VALUES - 1 }, () => 0)), "the array and its elements: the bound").toBe(true);
    expect(withinBound(Array.from({ length: MAX_MESSAGE_VALUES }, () => 0)), "one more").toBe(false);
    let deep: unknown = 0;
    for (let i = 0; i < MAX_MESSAGE_VALUES - 1; i++) deep = [deep];
    expect(withinBound(deep), "nested to the bound").toBe(true);
    expect(withinBound([deep]), "one level more").toBe(false);
    expect(withinBound({ a: { b: null }, c: [1, "x"] }), "a small message").toBe(true);
    const revoked = Proxy.revocable({}, {});
    revoked.revoke();
    expect(withinBound(revoked.proxy), "a revoked Proxy: one value, never thrown on").toBe(true);
    expect(withinBound([revoked.proxy, 1]), "one inside an array").toBe(true);
    // revoked by its own trap while it is read: what it held past that is not read, and nothing throws
    const atLength = Proxy.revocable([1, 2, 3], {
      get: (t, k, r) => {
        if (k === "length") atLength.revoke();
        return Reflect.get(t, k, r) as unknown;
      },
    });
    expect(withinBound(atLength.proxy), "an array revoked as it gives its length").toBe(true);
    const atKeys = Proxy.revocable({ a: 1, b: 2 }, {
      ownKeys: (t) => {
        atKeys.revoke();
        return Reflect.ownKeys(t);
      },
    });
    expect(withinBound({ params: atKeys.proxy }), "an object revoked as it lists its keys").toBe(true);
    // a getter is never run: the field's descriptor is read, and an accessor holds one value
    const getter = Object.defineProperty({}, "x", {
      enumerable: true,
      get: () => {
        throw new RangeError("a getter run");
      },
    });
    expect(withinBound({ params: getter }), "an accessor, read through its descriptor").toBe(true);
    const wide: Record<string, null> = {};
    for (let i = 0; i < MAX_MESSAGE_VALUES; i++) wide[`k${i.toString()}`] = null;
    expect(withinBound(wide), "an object of too many members").toBe(false);
    // nested arrays: 4000 arrays of 4000, each short of the bound alone, refused before more than the bound waits
    const row = Array.from({ length: 4000 }, () => 0);
    expect(withinBound(Array.from({ length: 4000 }, () => row)), "arrays that only together pass the bound").toBe(false);
  });

  it("passes on each message's JSON snapshot, taken as it arrives; one with no JSON form is answered or reported, never thrown on", async () => {
    const replies: unknown[] = [];
    const inner: StdioTransport = {
      start: () => Promise.resolve(),
      send: (message) => {
        replies.push(message);
        return Promise.resolve();
      },
      close: () => Promise.resolve(),
    };
    const outer = admitted(inner, { pause: () => undefined, resume: () => undefined });
    const delivered: unknown[] = [];
    const reported: Error[] = [];
    outer.onmessage = (m) => delivered.push(m);
    outer.onerror = (e) => reported.push(e);
    await outer.start();
    // a notification already revoked: no JSON form and no request to answer, so reported, the engine's throw kept
    const early = Proxy.revocable({ jsonrpc: "2.0", method: "notifications/initialized" }, {});
    early.revoke();
    inner.onmessage?.(early.proxy as JSONRPCMessage);
    expect(delivered, "nothing passed on").toEqual([]);
    const unread = reported[0];
    const reason = unread instanceof UnreadableMessage ? unread.reason : undefined;
    expect(reason?.kind, "JSON.stringify threw").toBe("Threw");
    expect(reason?.kind === "Threw" ? [reason.cause.call, reason.cause.thrown instanceof TypeError] : undefined, "its tag and the engine's TypeError").toEqual(["jsonStringify", true]);
    expect(unread?.cause, "the Error's cause: what was thrown, kept").toBe(reason?.kind === "Threw" ? reason.cause : undefined);
    // a request revoked while it waits behind another: what is passed on is the snapshot taken as it arrived
    inner.onmessage?.({ jsonrpc: "2.0", id: 1, method: "tools/list" });
    const waiting = Proxy.revocable({ jsonrpc: "2.0", id: 2, method: "tools/list" }, {});
    inner.onmessage?.(waiting.proxy as JSONRPCMessage);
    waiting.revoke();
    // a request with no JSON form (a bigint) that names its id: answered in its turn, by that id
    inner.onmessage?.({ jsonrpc: "2.0", id: 3, method: "tools/list", params: { n: 1n } } as unknown as JSONRPCMessage);
    expect(delivered, "the first, as its snapshot").toStrictEqual([{ jsonrpc: "2.0", id: 1, method: "tools/list" }]);
    await outer.send({ jsonrpc: "2.0", id: 1, result: {} });
    expect(delivered, "the second, as it was when it arrived").toStrictEqual([
      { jsonrpc: "2.0", id: 1, method: "tools/list" },
      { jsonrpc: "2.0", id: 2, method: "tools/list" },
    ]);
    await outer.send({ jsonrpc: "2.0", id: 2, result: {} });
    await settle(() => replies.length >= 3);
    expect(replies[2], "the third, answered by its id").toStrictEqual({ jsonrpc: "2.0", id: 3, error: { code: -32600, message: "the request has no JSON form" } });
    expect(reported, "only the notification reported").toHaveLength(1);
  });

  it("keeps the real server answering after a message with no JSON form", async () => {
    const replies: unknown[] = [];
    const inner: StdioTransport = {
      start: () => Promise.resolve(),
      send: (message) => {
        replies.push(message);
        return Promise.resolve();
      },
      close: () => Promise.resolve(),
    };
    const made = createServer();
    if (!made.ok) throw new Error("a server", { cause: made.error });
    const reported: Error[] = [];
    const outer = admitted(inner, { pause: () => undefined, resume: () => undefined });
    await made.value.connect(outer);
    outer.onerror = (e) => reported.push(e);
    const revoked = Proxy.revocable({ jsonrpc: "2.0", method: "notifications/initialized" }, {});
    revoked.revoke();
    inner.onmessage?.(revoked.proxy as JSONRPCMessage);
    inner.onmessage?.({ jsonrpc: "2.0", id: 7, method: "ping" });
    await settle(() => replies.length >= 1);
    expect(replies, "the next request answered").toStrictEqual([{ jsonrpc: "2.0", id: 7, result: {} }]);
    expect(reported.map((e) => e instanceof UnreadableMessage), "the unreadable one reported").toEqual([true]);
    await made.value.close();
  });

  it("asks the bound of a message as it arrives, before its snapshot: 4000 shared rows are refused, nothing expanded", async () => {
    const { inner, replies } = recording();
    const outer = admitted(inner, { pause: () => undefined, resume: () => undefined });
    const delivered: unknown[] = [];
    outer.onmessage = (m) => delivered.push(m);
    await outer.start();
    const row = Array.from({ length: 4000 }, () => 0);
    let snapshotted = false;
    // a toJSON the snapshot would run, not a field the bound counts: past the bound, it never runs
    const params = Object.defineProperty({ rows: Array.from({ length: 4000 }, () => row) }, "toJSON", {
      enumerable: false,
      value: () => {
        snapshotted = true;
        return {};
      },
    });
    inner.onmessage?.({ jsonrpc: "2.0", id: 5, method: "tools/call", params } as unknown as JSONRPCMessage);
    inner.onmessage?.({ jsonrpc: "2.0", method: "notifications/progress", params } as unknown as JSONRPCMessage);
    await settle(() => replies.length >= 1);
    expect(replies, "the request answered TooManyValues, by its id").toStrictEqual([{ jsonrpc: "2.0", id: 5, error: { code: -32600, message: `the request holds more than ${MAX_MESSAGE_VALUES.toString()} JSON values` } }]);
    expect(delivered, "nothing passed on: the notification dropped").toEqual([]);
    expect(snapshotted, "no snapshot taken of either").toBe(false);
  });

  it("runs no getter before the snapshot: an indexed getter runs once, its value passed on, and one that throws is Unreadable, its throw kept", async () => {
    const { inner } = recording();
    const outer = admitted(inner, { pause: () => undefined, resume: () => undefined });
    const delivered: unknown[] = [];
    const reported: Error[] = [];
    outer.onmessage = (m) => delivered.push(m);
    outer.onerror = (e) => reported.push(e);
    await outer.start();
    let runs = 0;
    const counted: unknown[] = [0];
    Object.defineProperty(counted, 0, {
      enumerable: true,
      get: () => {
        runs += 1;
        return runs;
      },
    });
    inner.onmessage?.({ jsonrpc: "2.0", id: 4, method: "tools/list", params: { list: counted } } as unknown as JSONRPCMessage);
    expect(runs, "run once, by the snapshot").toBe(1);
    expect(delivered, "the value that one run gave").toStrictEqual([{ jsonrpc: "2.0", id: 4, method: "tools/list", params: { list: [1] } }]);
    const thrown = new RangeError("a getter's own");
    const throwing: unknown[] = [0];
    Object.defineProperty(throwing, 0, {
      enumerable: true,
      get: () => {
        throw thrown;
      },
    });
    inner.onmessage?.({ jsonrpc: "2.0", method: "notifications/progress", params: { list: throwing } } as unknown as JSONRPCMessage);
    const unread = reported[0];
    const reason = unread instanceof UnreadableMessage ? unread.reason : undefined;
    expect(reported, "reported once, never thrown").toHaveLength(1);
    expect(reason?.kind === "Threw" ? reason.cause : undefined, "JSON.stringify's throw, the getter's own").toStrictEqual({ call: "jsonStringify", thrown });
    expect(reason?.kind === "Threw" ? reason.cause.thrown : undefined, "that very value").toBe(thrown);
  });

  it("reads a message's id once, before its snapshot, and never through a getter: one that throws runs once, its throw the cause reported", async () => {
    const { inner, replies } = recording();
    const outer = admitted(inner, { pause: () => undefined, resume: () => undefined });
    const reported: Error[] = [];
    outer.onerror = (e) => reported.push(e);
    await outer.start();
    const thrown = new RangeError("an id getter's own");
    let runs = 0;
    const message = Object.defineProperty({ jsonrpc: "2.0", method: "tools/list" }, "id", {
      enumerable: true,
      get: () => {
        runs += 1;
        throw thrown;
      },
    });
    inner.onmessage?.(message as unknown as JSONRPCMessage);
    expect(runs, "run once, by the snapshot").toBe(1);
    expect(replies, "no reply names an id an accessor holds").toEqual([]);
    const unread = reported[0];
    const reason = unread instanceof UnreadableMessage ? unread.reason : undefined;
    expect(reported, "reported once, never thrown").toHaveLength(1);
    expect(reason?.kind === "Threw" ? reason.cause : undefined, "JSON.stringify's throw, the getter's own").toStrictEqual({ call: "jsonStringify", thrown });
    expect(reason?.kind === "Threw" ? reason.cause.thrown : undefined, "that very value").toBe(thrown);
  });

  it("counts a sparse array's holes as JSON.stringify reads them, through its prototypes: inherited shared rows are refused, nothing expanded", async () => {
    const { inner, replies } = recording();
    const outer = admitted(inner, { pause: () => undefined, resume: () => undefined });
    const delivered: unknown[] = [];
    outer.onmessage = (m) => delivered.push(m);
    await outer.start();
    const row = Array.from({ length: 4000 }, () => 0);
    // 4000 holes, each read through the prototype, an array of 4000 references to one row
    const sparse: unknown[] = new Array<unknown>(4000);
    Object.setPrototypeOf(sparse, Array.from({ length: 4000 }, () => row));
    let snapshotted = false;
    const params = Object.defineProperty({ rows: sparse }, "toJSON", {
      enumerable: false,
      value: () => {
        snapshotted = true;
        return {};
      },
    });
    inner.onmessage?.({ jsonrpc: "2.0", id: 6, method: "tools/call", params } as unknown as JSONRPCMessage);
    await settle(() => replies.length >= 1);
    expect(replies, "answered TooManyValues, by its id").toStrictEqual([{ jsonrpc: "2.0", id: 6, error: { code: -32600, message: `the request holds more than ${MAX_MESSAGE_VALUES.toString()} JSON values` } }]);
    expect(delivered, "nothing passed on").toEqual([]);
    expect(snapshotted, "no snapshot taken").toBe(false);
    const hole: unknown[] = [];
    hole.length = 2;
    hole[1] = "b";
    expect(withinBound({ list: hole }), "an ordinary hole, one value").toBe(true);
  });

  it("walks prototypes as core's guard does, Object.prototype not counted: a hole at the bound is counted, a chain past it refused before the snapshot", async () => {
    const { inner, replies } = recording();
    const outer = admitted(inner, { pause: () => undefined, resume: () => undefined });
    const delivered: unknown[] = [];
    outer.onmessage = (m) => delivered.push(m);
    await outer.start();
    let snapshots = 0;
    // `links` prototypes below Object.prototype, the last holding `held` at index 0 and a recording toJSON
    const chain = (links: number, held: unknown): object => {
      let p: object = Object.defineProperty({ 0: held }, "toJSON", {
        enumerable: false,
        value: () => {
          snapshots += 1;
          return [];
        },
      });
      for (let k = 1; k < links; k++) p = Object.create(p) as object;
      return p;
    };
    const holed = (links: number, held: unknown): unknown[] => {
      const a: unknown[] = [];
      a.length = 1;
      return Object.setPrototypeOf(a, chain(links, held)) as unknown[];
    };
    const tooMany = (id: number): unknown => ({ jsonrpc: "2.0", id, error: { code: -32600, message: `the request holds more than ${MAX_MESSAGE_VALUES.toString()} JSON values` } });
    const send = (id: number, params: unknown): void => inner.onmessage?.({ jsonrpc: "2.0", id, method: "tools/call", params } as unknown as JSONRPCMessage);
    // 4096 prototypes, as many as core's guard walks: the hole reads a row of 5000 values from the last
    send(7, { rows: holed(4096, Array.from({ length: 5000 }, () => 0)) });
    // one more: unwalked past the bound, an array's or an object's, refused, its toJSON never run
    send(8, { rows: holed(4097, "x") });
    send(9, Object.assign(Object.create(chain(4097, "x")) as object, { name: "jlvm_ops" }));
    await settle(() => replies.length >= 3);
    expect(replies, "each answered TooManyValues, by its id").toStrictEqual([tooMany(7), tooMany(8), tooMany(9)]);
    expect(delivered, "nothing passed on").toEqual([]);
    expect(snapshots, "no snapshot taken").toBe(0);
    expect(withinBound({ list: holed(4096, "x") }), "a hole at the bound, one value").toBe(true);
  });

  it("refuses a part the guard found past its bound though a second look finds it short: a trap that changes its answer, before the snapshot", async () => {
    const { inner, replies } = recording();
    const outer = admitted(inner, { pause: () => undefined, resume: () => undefined });
    const delivered: unknown[] = [];
    outer.onmessage = (m) => delivered.push(m);
    await outer.start();
    let snapshots = 0;
    let long: object = {};
    for (let k = 1; k < 4097; k++) long = Object.create(long) as object;
    const asked: string[] = [];
    const target = Object.defineProperty({ name: "jlvm_ops" }, "toJSON", {
      enumerable: false,
      value: () => {
        snapshots += 1;
        return {};
      },
    });
    // the guard's walk is told 4097 prototypes; every later question, none but Object.prototype
    const params = new Proxy(target, {
      getPrototypeOf: () => {
        asked.push(asked.length === 0 ? "long" : "short");
        return asked.length === 1 ? long : Object.prototype;
      },
    });
    inner.onmessage?.({ jsonrpc: "2.0", id: 10, method: "tools/call", params } as unknown as JSONRPCMessage);
    await settle(() => replies.length >= 1);
    expect(replies, "answered TooManyValues, by its id").toStrictEqual([{ jsonrpc: "2.0", id: 10, error: { code: -32600, message: `the request holds more than ${MAX_MESSAGE_VALUES.toString()} JSON values` } }]);
    expect(asked, "the guard told a long chain, the second walk a short one").toStrictEqual(["long", "short"]);
    expect(delivered, "nothing passed on").toEqual([]);
    expect(snapshots, "no snapshot taken").toBe(0);
  });

  it("names a reply by the stdio transport's rule: an envelope with an id and no method is answered, a fractional id is not", async () => {
    const { inner, replies } = recording();
    const made = createServer();
    if (!made.ok) throw new Error("a server", { cause: made.error });
    const reported: Error[] = [];
    const outer = admitted(inner, { pause: () => undefined, resume: () => undefined });
    await made.value.connect(outer);
    outer.onerror = (e) => reported.push(e);
    inner.onmessage?.({ jsonrpc: "2.0", id: 11 } as unknown as JSONRPCMessage);
    inner.onmessage?.({ jsonrpc: "2.0", id: 1.5, method: "ping", params: null } as unknown as JSONRPCMessage);
    inner.onmessage?.({ jsonrpc: "2.0", id: 12, method: "ping" });
    await settle(() => replies.length >= 2);
    expect(replies, "id 11 answered Invalid Request, then the next").toStrictEqual([
      { jsonrpc: "2.0", id: 11, error: { code: -32600, message: "the request is not a valid JSON-RPC message" } },
      { jsonrpc: "2.0", id: 12, result: {} },
    ]);
    expect(reported.map((e) => (e instanceof TransportError ? e.fault.kind : undefined)), "the fractional id reported, as no reply can name it").toEqual(["NotJsonRpc"]);
    await made.value.close();
  });

  it("validates each snapshot before admitting it: one the SDK could not dispatch is answered or reported, and the server goes on", async () => {
    const { inner, replies } = recording();
    const made = createServer();
    if (!made.ok) throw new Error("a server", { cause: made.error });
    const reported: Error[] = [];
    const outer = admitted(inner, { pause: () => undefined, resume: () => undefined });
    await made.value.connect(outer);
    outer.onerror = (e) => reported.push(e);
    // params whose inherited toJSON gives null: a message as it arrives, none as its snapshot is
    const nulled = (): object => Object.create({ toJSON: () => null }) as object;
    inner.onmessage?.({ jsonrpc: "2.0", id: 8, method: "ping", params: nulled() } as unknown as JSONRPCMessage);
    inner.onmessage?.({ jsonrpc: "2.0", method: "notifications/initialized", params: nulled() } as unknown as JSONRPCMessage);
    inner.onmessage?.({ jsonrpc: "2.0", id: 9, method: "ping" });
    await settle(() => replies.length >= 2);
    expect(replies, "the invalid one answered Invalid Request by its id, then the next").toStrictEqual([
      { jsonrpc: "2.0", id: 8, error: { code: -32600, message: "the request is not a valid JSON-RPC message" } },
      { jsonrpc: "2.0", id: 9, result: {} },
    ]);
    const notification = reported[0];
    expect(reported, "the notification alone reported").toHaveLength(1);
    expect(notification instanceof TransportError ? notification.fault.kind : undefined, "as the transport's NotJsonRpc").toBe("NotJsonRpc");
    const refusal = JSONRPCMessageSchema.safeParse({ jsonrpc: "2.0", method: "notifications/initialized", params: null }).error;
    expect(notification instanceof TransportError && notification.fault.kind === "NotJsonRpc" ? notification.fault.cause.issues : undefined, "the schema's refusal of its snapshot, kept").toEqual(refusal?.issues);
    expect(notification?.cause, "the Error's cause: that refusal").toBe(notification instanceof TransportError && notification.fault.kind === "NotJsonRpc" ? notification.fault.cause : "none");
    await made.value.close();
  });
});