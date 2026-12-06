/**
 * The stdio transport owns the framing so that no request goes unanswered: an envelope the SDK's schema refuses is
 * answered `Invalid Request` in its turn, input that cannot be answered is skipped without stopping the reading, and an
 * over-long line is skipped to its end.
 */
import { EventEmitter } from "node:events";
import { PassThrough, Readable, Writable } from "node:stream";

import { thrownCause } from "@kd5ujc/dilf4s-core";
import { JSONRPCMessageSchema } from "@modelcontextprotocol/sdk/types.js";
import { describe, expect, it } from "vitest";

import { admitted, ReplyNotSent, TransportError, type NotAMessage, type StdioTransport } from "../src/index.js";
import { stdioTransport, type Input, type Later } from "../src/stdio.js";
import { serve, settle } from "./support.js";

const ping = (id: number): string => `${JSON.stringify({ jsonrpc: "2.0", id, method: "ping" })}\n`;

describe("stdio transport", { timeout: 60_000 }, () => {
  it("answers a request whose envelope the SDK's schema refuses, in its turn, and goes on", async () => {
    const { input, replies, close } = await serve();
    // Codex's request: valid arguments, but params._meta null; the SDK's transport would drop it unanswered
    const call = { jsonrpc: "2.0", id: 1, method: "tools/call", params: { name: "jlvm_ops", arguments: {}, _meta: null } };
    input.write(`${JSON.stringify(call)}\n${ping(2)}`);
    await settle(() => replies().length >= 2);
    expect(replies().map((r) => r.id)).toEqual([1, 2]);
    expect(replies()[0]?.error, "Invalid Request").toStrictEqual({ code: -32600, message: "the request is not a valid JSON-RPC message" });
    expect(replies()[1]?.result, "the next request is answered").toEqual({});
    await close();
  });

  it("dispatches a valid request by its method alone: no method name stands for an invalid one", async () => {
    const { input, replies, close } = await serve();
    // the name the transport once gave an invalid request: a valid request of that method is an unknown method's
    input.write(`${JSON.stringify({ jsonrpc: "2.0", id: 5, method: "dilf4s/invalid-request" })}\n`);
    await settle(() => replies().length >= 1);
    expect(replies().map((r) => [r.id, r.error?.code]), "Method not found, never Invalid Request").toEqual([[5, -32601]]);
    await close();
  });

  it("skips what has no id to answer, or is not JSON, and keeps reading", async () => {
    const { input, replies, close } = await serve();
    input.write(`${JSON.stringify({ jsonrpc: "2.0", method: 7 })}\nnot json at all\n{"jsonrpc":\n${ping(1)}`);
    await settle(() => replies().length >= 1);
    expect(replies().map((r) => r.id)).toEqual([1]);
    await close();
  });

  it("closes the transport on a line longer than its cap, whole or in pieces, so the client stops waiting", async () => {
    for (const pieces of [1, 64]) {
      const { input, replies, close } = await serve(256);
      const line = `${JSON.stringify({ jsonrpc: "2.0", id: 1, method: "ping", params: { pad: "x".repeat(4096) } })}\n${ping(2)}`;
      const size = Math.ceil(line.length / pieces);
      for (let i = 0; i < line.length; i += size) input.write(line.slice(i, i + size));
      await settle(() => input.destroyed);
      expect(input.destroyed, `the input is released (${pieces.toString()} pieces)`).toBe(true);
      expect(replies(), "nothing is answered after the oversized line").toEqual([]);
      await close();
    }
  });

  it("joins a line that arrives in pieces", async () => {
    const { input, replies, close } = await serve();
    const line = ping(1);
    input.write(line.slice(0, 7));
    input.write(line.slice(7, 20));
    input.write(line.slice(20) + ping(2));
    await settle(() => replies().length >= 2);
    expect(replies().map((r) => r.id)).toEqual([1, 2]);
    await close();
  });

  it("answers an envelope with an id and no method as Invalid Request, never a response, and goes on", async () => {
    const { input, replies, close } = await serve();
    // Codex's requests: an id but no method; a method with a result or an error field (still a request). A malformed
    // response (no method, an error that is not an error object) is not a request, so it is not answered
    const lines = [
      { jsonrpc: "2.0", id: 1, params: {} },
      { jsonrpc: "2.0", id: 3, method: "ping", result: {} },
      { jsonrpc: "2.0", id: 4, method: "tools/call", params: { name: "jlvm_ops", arguments: {} }, error: null },
      { jsonrpc: "2.0", id: 7, error: "x" },
    ];
    input.write(lines.map((l) => `${JSON.stringify(l)}\n`).join("") + ping(2));
    await settle(() => replies().length >= 4);
    expect(replies().map((r) => r.id)).toEqual([1, 3, 4, 2]);
    expect(replies().slice(0, 3).map((r) => r.error?.code), "Invalid Request").toEqual([-32600, -32600, -32600]);
    await close();
  });

  it("reads a line sent one byte at a time", async () => {
    const { input, replies, close } = await serve();
    const line = `${JSON.stringify({ jsonrpc: "2.0", id: 1, method: "ping", params: { _meta: { pad: "x".repeat(20_000) } } })}\n`;
    for (const byte of Buffer.from(line)) input.write(Buffer.of(byte));
    input.write(ping(2));
    await settle(() => replies().length >= 2);
    expect(replies().map((r) => r.id)).toEqual([1, 2]);
    await close();
  });
});

/** An output that takes every write, or fails each with `failure`. */
function sink(failure?: Error): Writable {
  return new Writable({
    write: (_chunk, _encoding, done) => {
      done(failure);
    },
  });
}

describe("what the transport reports, typed", { timeout: 60_000 }, () => {
  it("reports text that is not JSON with what JSON.parse threw kept, JSON that names no request, and a line past the cap", async () => {
    const input = new PassThrough();
    const transport = stdioTransport(input, sink(), 64);
    const reported: Error[] = [];
    transport.onerror = (e) => reported.push(e);
    await transport.start();
    input.write(`not json\n${JSON.stringify({ jsonrpc: "2.0", method: 7 })}\n${"x".repeat(65)}\n`);
    await settle(() => reported.length >= 3);
    const faults = reported.map((e) => (e instanceof TransportError ? e.fault : undefined));
    expect(faults.map((f) => f?.kind), "each report's typed fault, in order").toEqual(["NotJson", "NotJsonRpc", "LineTooLong"]);
    const notJson = faults[0]?.kind === "NotJson" ? faults[0].cause : undefined;
    expect(notJson?.call, "the foreign call that threw").toBe("jsonParse");
    expect(notJson?.thrown, "what it threw, kept whole").toBeInstanceOf(SyntaxError);
    expect(reported[0]?.cause, "the report's own cause is the kept one").toBe(notJson);
    const notJsonRpc = faults[1]?.kind === "NotJsonRpc" ? faults[1].cause : undefined;
    expect(notJsonRpc, "the SDK schema's own refusal, kept").toStrictEqual(JSONRPCMessageSchema.safeParse({ jsonrpc: "2.0", method: 7 }).error);
    expect(notJsonRpc?.issues.length, "its issues").toBeGreaterThan(0);
    expect(reported[1]?.cause, "the report's own cause").toBe(notJsonRpc);
    expect(faults[2]).toStrictEqual({ kind: "LineTooLong", maxBytes: 64 });
    expect(input.destroyed, "the over-long line closes the transport").toBe(true);
  });

  it("reports a request it cannot validate as NotJsonRpc while no one answers it, the schema's refusal kept", async () => {
    const input = new PassThrough();
    const transport = stdioTransport(input, sink(), 1024);
    const reported: Error[] = [];
    transport.onerror = (e) => reported.push(e);
    await transport.start();
    input.write(`${JSON.stringify({ jsonrpc: "2.0", id: 3, method: 7 })}\n`);
    await settle(() => reported.length >= 1);
    const fault = reported[0] instanceof TransportError ? reported[0].fault : undefined;
    expect(fault?.kind).toBe("NotJsonRpc");
    expect(fault?.kind === "NotJsonRpc" ? fault.cause : undefined).toStrictEqual(JSONRPCMessageSchema.safeParse({ jsonrpc: "2.0", id: 3, method: 7 }).error);
    await transport.close();
  });

  it("refuses to send a message that has no JSON text, typed, writing nothing", async () => {
    const written: string[] = [];
    const output = new Writable({
      write: (chunk: Buffer, _encoding, done) => {
        written.push(chunk.toString("utf8"));
        done();
      },
    });
    const transport = stdioTransport(new PassThrough(), output, 64);
    await transport.start();
    const sent = transport.send({ jsonrpc: "2.0", id: 1, result: { n: 1n } } as never);
    await expect(sent, "a TransportError").rejects.toBeInstanceOf(TransportError);
    const e: unknown = await sent.then(
      () => undefined,
      (x: unknown) => x,
    );
    const fault = e instanceof TransportError ? e.fault : undefined;
    const reason = fault?.kind === "NotSerializable" ? fault.reason : undefined;
    const cause = reason?.kind === "Threw" ? reason.cause : undefined;
    expect(cause?.call, "JSON.stringify's tag").toBe("jsonStringify");
    expect(cause?.thrown, "what it threw, kept whole").toBeInstanceOf(TypeError);
    expect(e instanceof Error ? e.cause : undefined, "the report's own cause").toBe(cause);
    const none: unknown = await transport.send({ toJSON: () => undefined } as never).then(
      () => undefined,
      (x: unknown) => x,
    );
    expect(none instanceof TransportError ? none.fault : undefined, "no text, nothing thrown").toStrictEqual({ kind: "NotSerializable", reason: { kind: "NoText" } });
    expect(written, "nothing written").toEqual([]);
    await transport.close();
  });

  it("keeps listening to the output after close while a write is pending, so a failure it reports is handled", async () => {
    const failure = new Error("the output failed after close");
    const finishes: ((error?: Error) => void)[] = [];
    const output = new Writable({
      write: (_chunk, _encoding, done) => {
        finishes.push(done);
      },
    });
    const transport = stdioTransport(new PassThrough(), output, 64);
    const reported: Error[] = [];
    transport.onerror = (e) => reported.push(e);
    await transport.start();
    const sent = transport.send({ jsonrpc: "2.0", id: 1, result: {} });
    await transport.close();
    expect(output.listenerCount("error"), "still listening: a write is pending").toBe(1);
    finishes[0]?.(failure);
    await expect(sent, "the sender's rejection").rejects.toBe(failure);
    await settle(() => reported.length >= 1 && output.listenerCount("error") === 0);
    expect(reported, "the stream's error, reported after close").toEqual([failure]);
    expect(reported[0]).toBe(failure);
    expect(output.listenerCount("error"), "released once the stream has reported").toBe(0);
  });

  it("listens again for a reply admission starts after close, so its failure is handled, then stops", async () => {
    const finishes: ((error?: Error) => void)[] = [];
    const output = new Writable({
      write: (_chunk, _encoding, done) => {
        finishes.push(done);
      },
    });
    const input = new PassThrough();
    const outer = admitted(stdioTransport(input, output, 1024), input);
    const reported: Error[] = [];
    outer.onerror = (e) => reported.push(e);
    await outer.start();
    // two requests the schema refuses: admission answers the second once the first's reply is written
    input.write(`${JSON.stringify({ jsonrpc: "2.0", id: 1, method: 7 })}\n${JSON.stringify({ jsonrpc: "2.0", id: 2, method: 7 })}\n`);
    await settle(() => finishes.length >= 1);
    await outer.close();
    finishes[0]?.();
    await settle(() => finishes.length >= 2);
    expect(finishes, "the second reply, started after close").toHaveLength(2);
    expect(output.listenerCount("error"), "listened to for it").toBe(1);
    const failure = new Error("the output failed after close");
    finishes[1]?.(failure);
    await settle(() => reported.length >= 2 && output.listenerCount("error") === 0);
    expect(reported, "the stream's error, reported as it is").toContain(failure);
    const unsent = reported.find((e) => e instanceof ReplyNotSent);
    expect(unsent instanceof ReplyNotSent ? [unsent.id, unsent.refusal.kind, unsent.cause] : undefined, "the reply not sent, its cause the failure").toEqual([2, "NotAMessage", failure]);
    expect(reported).toHaveLength(2);
    expect(output.listenerCount("error"), "released once the stream has reported").toBe(0);
  });

  it("stops listening to an output that closed before a write it failed, which reports nothing more", async () => {
    const output = new Writable({
      write: (_chunk, _encoding, done) => {
        done();
      },
    });
    output.destroy();
    await settle(() => output.closed);
    const transport = stdioTransport(new PassThrough(), output, 64);
    await transport.start();
    const e: unknown = await transport.send({ jsonrpc: "2.0", id: 1, result: {} }).then(
      () => undefined,
      (x: unknown) => x,
    );
    expect(e instanceof Error ? Reflect.get(e, "code") : undefined, "the stream's own refusal").toBe("ERR_STREAM_DESTROYED");
    await transport.close();
    expect(output.listenerCount("error"), "released: a closed stream reports nothing more").toBe(0);
    expect(output.listenerCount("close")).toBe(0);
  });

  it("keeps listening for the error Node queues after closing the stream, for a write after its end", async () => {
    const output = new Writable({
      write: (_chunk, _encoding, done) => {
        done();
      },
    });
    output.end();
    const transport = stdioTransport(new PassThrough(), output, 64);
    const reported: Error[] = [];
    transport.onerror = (e) => reported.push(e);
    await transport.start();
    const sent = transport.send({ jsonrpc: "2.0", id: 1, result: {} }).then(
      () => undefined,
      (x: unknown) => x,
    );
    await transport.close();
    const e = await sent;
    expect(e instanceof Error ? Reflect.get(e, "code") : undefined, "the stream's own refusal").toBe("ERR_STREAM_WRITE_AFTER_END");
    await settle(() => reported.length >= 1 && output.listenerCount("error") === 0);
    expect(reported, "the stream's error event, reported as the transport's, never unhandled").toEqual([e]);
    expect(reported[0], "that very error").toBe(e);
    expect(output.listenerCount("close"), "released once reported").toBe(0);
  });

  it("reports the error destroying the input gives at close, then stops listening to it", async () => {
    const failure = new Error("the input's own destroying");
    const input = new Readable({
      read: () => undefined,
      destroy: (_error, done) => {
        done(failure);
      },
    });
    const transport = stdioTransport(input, sink(), 64);
    const reported: Error[] = [];
    transport.onerror = (e) => reported.push(e);
    await transport.start();
    await transport.close();
    await settle(() => reported.length >= 1 && input.listenerCount("error") === 0);
    expect(reported, "the input's error, reported as the transport's, never unhandled").toEqual([failure]);
    expect(reported[0], "that very error").toBe(failure);
    expect(input.listenerCount("close"), "released once reported").toBe(0);
  });

  it("keeps listening at close for an input error Node has set but not yet emitted, and reports it, never unhandled", async () => {
    const input = new PassThrough();
    const transport = stdioTransport(input, sink(), 64);
    const reported: Error[] = [];
    transport.onerror = (e) => reported.push(e);
    await transport.start();
    const failure = new Error("the input's own, queued");
    input.destroy(failure);
    expect(input.errored, "set at once, its event still queued").toBe(failure);
    expect(reported, "not yet emitted").toEqual([]);
    await transport.close();
    await settle(() => reported.length >= 1 && input.listenerCount("error") === 0);
    expect(reported, "the input's error, reported as the transport's").toEqual([failure]);
    expect(reported[0], "that very error").toBe(failure);
    expect(input.listenerCount("close"), "released once heard").toBe(0);
  });

  it("keeps listening at close for an idle output's error Node has set but not yet emitted, and reports it, never unhandled", async () => {
    const output = sink();
    const transport = stdioTransport(new PassThrough(), output, 64);
    const reported: Error[] = [];
    transport.onerror = (e) => reported.push(e);
    await transport.start();
    const failure = new Error("the output's own, queued");
    output.destroy(failure);
    expect(output.errored, "set at once, its event still queued").toBe(failure);
    await transport.close();
    await settle(() => reported.length >= 1 && output.listenerCount("error") === 0);
    expect(reported, "the output's error, reported as the transport's").toEqual([failure]);
    expect(reported[0], "that very error").toBe(failure);
    expect(output.listenerCount("close"), "released once heard").toBe(0);
  });

  it("keeps listening at close while an idle output's asynchronous destroying is under way, and reports the error it gives once", async () => {
    const failure = new Error("the output's own destroying, later");
    const output = new Writable({
      write: (_chunk, _encoding, done) => {
        done();
      },
      destroy: (_error, done) => {
        setImmediate(() => {
          done(failure);
        });
      },
    });
    const transport = stdioTransport(new PassThrough(), output, 64);
    const reported: Error[] = [];
    transport.onerror = (e) => reported.push(e);
    await transport.start();
    output.destroy();
    expect([output.destroyed, output.errored, output.closed], "destroyed, no error yet, not closed").toEqual([true, null, false]);
    await transport.close();
    await settle(() => reported.length >= 1 && output.listenerCount("error") === 0);
    expect(reported, "the error its destroying gave, reported once as the transport's").toEqual([failure]);
    expect(reported[0], "that very error").toBe(failure);
    expect(output.listenerCount("close"), "released once heard").toBe(0);
  });

  it("stops listening to an output destroyed without an error that never closes, once the write it held fails", async () => {
    const output = new Writable({
      emitClose: false,
      write: (_chunk, _encoding, done) => {
        done();
      },
    });
    output.cork();
    const transport = stdioTransport(new PassThrough(), output, 64);
    await transport.start();
    const sent = transport.send({ jsonrpc: "2.0", id: 1, result: {} }).then(
      () => undefined,
      (x: unknown) => x,
    );
    await transport.close();
    output.destroy();
    const e = await sent;
    expect(e instanceof Error ? Reflect.get(e, "code") : undefined, "the stream's own refusal of the write it held").toBe("ERR_STREAM_DESTROYED");
    expect(output.listenerCount("error"), "released: nothing more is reported").toBe(0);
    expect(output.listenerCount("close")).toBe(0);
  });

  /** A scheduler the test runs by hand: each look asked for, kept until the test runs the ones pending. */
  const byHand = (): { readonly later: Later; readonly pending: () => number; readonly run: () => void } => {
    const looks: (() => void)[] = [];
    return {
      later: (look) => {
        looks.push(look);
      },
      pending: () => looks.length,
      run: () => {
        for (const look of looks.splice(0)) look();
      },
    };
  };

  it("stops listening to an input with no close event once its asynchronous destroying at close succeeds, looking again", () => {
    const finishes: ((error: Error | null) => void)[] = [];
    const input = new Readable({
      emitClose: false,
      read: () => undefined,
      destroy: (_error, done) => {
        finishes.push(done);
      },
    });
    const clock = byHand();
    const transport = stdioTransport(input, sink(), 64, clock.later);
    const reported: Error[] = [];
    transport.onerror = (e) => reported.push(e);
    void transport.start();
    void transport.close();
    expect([input.destroyed, input.closed], "destroyed, its destroying under way").toEqual([true, false]);
    expect(input.listenerCount("error"), "listening while its destroying may still fail").toBe(1);
    expect(clock.pending(), "a look asked for").toBe(1);
    clock.run();
    expect(input.listenerCount("error"), "still destroying: still listening").toBe(1);
    expect(clock.pending(), "and another look asked for").toBe(1);
    finishes[0]?.(null);
    expect(input.closed, "closed, with no event").toBe(true);
    expect(input.listenerCount("error"), "no event released it").toBe(1);
    clock.run();
    expect([input.listenerCount("error"), input.listenerCount("close")], "released at the next look").toEqual([0, 0]);
    expect(clock.pending(), "no look asked for once released").toBe(0);
    expect(reported, "nothing reported").toEqual([]);
  });

  it("stops listening to an idle output with no close event once its asynchronous destroying succeeds after close, looking again", () => {
    const finishes: ((error: Error | null) => void)[] = [];
    const output = new Writable({
      emitClose: false,
      write: (_chunk, _encoding, done) => {
        done();
      },
      destroy: (_error, done) => {
        finishes.push(done);
      },
    });
    const clock = byHand();
    const transport = stdioTransport(new PassThrough(), output, 64, clock.later);
    const reported: Error[] = [];
    transport.onerror = (e) => reported.push(e);
    void transport.start();
    output.destroy();
    void transport.close();
    expect(output.listenerCount("error"), "listening while its destroying may still fail").toBe(1);
    clock.run();
    expect(output.listenerCount("error"), "still destroying: still listening").toBe(1);
    finishes[0]?.(null);
    expect([output.closed, output.errored], "closed without an error, and no event").toEqual([true, null]);
    clock.run();
    expect([output.listenerCount("error"), output.listenerCount("close")], "released at the next look").toEqual([0, 0]);
    expect(clock.pending(), "no look asked for once released").toBe(0);
    expect(reported, "nothing reported").toEqual([]);
  });

  it("looks again after a send made after close whose write settles while the output is still being destroyed", async () => {
    const writes: ((error?: Error | null) => void)[] = [];
    const finishes: ((error: Error | null) => void)[] = [];
    const output = new Writable({
      emitClose: false,
      write: (_chunk, _encoding, done) => {
        writes.push(done);
      },
      destroy: (_error, done) => {
        finishes.push(done);
      },
    });
    const clock = byHand();
    const transport = stdioTransport(new PassThrough(), output, 64, clock.later);
    void transport.start();
    void transport.close();
    expect([output.listenerCount("error"), clock.pending()], "released at close, no look asked for").toEqual([0, 0]);
    const sent = transport.send({ jsonrpc: "2.0", id: 1, result: {} }).then(
      () => "sent",
      (x: unknown) => x,
    );
    expect(output.listenerCount("error"), "listening again for the write").toBe(1);
    output.destroy();
    expect([output.destroyed, output.closed], "being destroyed").toEqual([true, false]);
    writes[0]?.(null);
    await sent;
    expect(output.listenerCount("error"), "kept: its destroying may still fail").toBe(1);
    expect(clock.pending(), "a look asked for").toBe(1);
    finishes[0]?.(null);
    clock.run();
    expect([output.listenerCount("error"), output.listenerCount("close")], "released at the next look").toEqual([0, 0]);
    expect(clock.pending(), "no look asked for once released").toBe(0);
  });

  it("frames a chunk from one copy: a handler that rewrites the chunk while a message runs changes no later line", () => {
    const emitter = new EventEmitter();
    const input = Object.assign(emitter, { errored: null, closed: false, destroy: () => undefined }) as unknown as Input;
    const transport = stdioTransport(input, sink(), 1024);
    const chunk = new TextEncoder().encode('{"jsonrpc":"2.0","id":1,"method":"a"}\n{"jsonrpc":"2.0","id":2,"method":"b"}\n');
    const methods: unknown[] = [];
    transport.onmessage = (m) => {
      methods.push(Reflect.get(m, "method"));
      // the second line's method, and its newline, rewritten in the caller's chunk
      chunk.set(new TextEncoder().encode("c"), chunk.length - 4);
      chunk[chunk.length - 1] = 0x20;
    };
    void transport.start();
    emitter.emit("data", chunk);
    expect(methods, "both lines as they were when the chunk came").toEqual(["a", "b"]);
    void transport.close();
  });

  it("frames a detached chunk, or an empty one, as no bytes: the line around it is whole and nothing throws", () => {
    const emitter = new EventEmitter();
    const input = Object.assign(emitter, { errored: null, closed: false, destroy: () => undefined }) as unknown as Input;
    const transport = stdioTransport(input, sink(), 1024);
    const methods: unknown[] = [];
    const errors: unknown[] = [];
    transport.onmessage = (m) => methods.push(Reflect.get(m, "method"));
    transport.onerror = (e) => errors.push(e);
    void transport.start();
    const detached = new TextEncoder().encode("ignored");
    structuredClone(detached.buffer, { transfer: [detached.buffer] });
    expect(detached.length, "detached").toBe(0);
    emitter.emit("data", new TextEncoder().encode('{"jsonrpc":"2.0",'));
    emitter.emit("data", detached);
    emitter.emit("data", new Uint8Array(0));
    emitter.emit("data", new TextEncoder().encode('"id":1,"method":"a"}\n'));
    expect(methods, "the line, whole").toEqual(["a"]);
    expect(errors, "no error").toEqual([]);
    void transport.close();
  });

  it("asks for no look when it listens to nothing at close, and none without the capability", () => {
    const clock = byHand();
    const idle = stdioTransport(new PassThrough(), sink(), 64, clock.later);
    void idle.start();
    void idle.close();
    expect(clock.pending(), "every stream released at close").toBe(0);
    const input = new Readable({
      emitClose: false,
      read: () => undefined,
      destroy: () => undefined,
    });
    const without = stdioTransport(input, sink(), 64);
    void without.start();
    void without.close();
    expect(input.listenerCount("error"), "kept, with no way to look again").toBe(1);
  });

  it("settles a write whose output throws before taking its callback: the sender gets that throw, and close releases", async () => {
    const known = new Error("the output's own write");
    const output = Object.assign(new Writable(), {
      write: (): boolean => {
        throw known;
      },
    });
    const transport = stdioTransport(new PassThrough(), output, 64);
    await transport.start();
    const e: unknown = await transport.send({ jsonrpc: "2.0", id: 1, result: {} }).then(
      () => undefined,
      (x: unknown) => x,
    );
    expect(e, "the output's throw, itself").toBe(known);
    await transport.close();
    expect(output.listenerCount("error"), "released: the write is settled").toBe(0);
    expect(output.listenerCount("close")).toBe(0);
  });

  it("refuses a revoked message through admission as the transport's typed NotSerializable, never a throw", async () => {
    const written: string[] = [];
    const output = new Writable({
      write: (chunk: Buffer, _encoding, done) => {
        written.push(chunk.toString("utf8"));
        done();
      },
    });
    const input = new PassThrough();
    const outer = admitted(stdioTransport(input, output, 64), input);
    await outer.start();
    const revoked = Proxy.revocable({ jsonrpc: "2.0", id: 1, result: {} }, {});
    revoked.revoke();
    const e: unknown = await outer.send(revoked.proxy as never).then(
      () => undefined,
      (x: unknown) => x,
    );
    const fault = e instanceof TransportError ? e.fault : undefined;
    const reason = fault?.kind === "NotSerializable" ? fault.reason : undefined;
    expect(reason?.kind, "JSON.stringify threw").toBe("Threw");
    expect(reason?.kind === "Threw" ? reason.cause.thrown : undefined, "the engine's TypeError, kept").toBeInstanceOf(TypeError);
    expect(written, "nothing written").toEqual([]);
    await outer.close();
  });

  it("stops listening to the output at close, or once a pending write succeeds", async () => {
    const idle = new Writable({
      write: (_chunk, _encoding, done) => {
        done();
      },
    });
    const first = stdioTransport(new PassThrough(), idle, 64);
    await first.start();
    expect(idle.listenerCount("error"), "listening while open").toBe(1);
    await first.close();
    expect(idle.listenerCount("error"), "no write pending: released at close").toBe(0);
    const finishes: ((error?: Error) => void)[] = [];
    const slow = new Writable({
      write: (_chunk, _encoding, done) => {
        finishes.push(done);
      },
    });
    const second = stdioTransport(new PassThrough(), slow, 64);
    await second.start();
    const sent = second.send({ jsonrpc: "2.0", id: 1, result: {} });
    await second.close();
    expect(slow.listenerCount("error"), "a write pending").toBe(1);
    finishes[0]?.();
    await sent;
    expect(slow.listenerCount("error"), "released once it succeeded").toBe(0);
  });

  it("rejects a send the output fails with the stream's own error, and reports it", async () => {
    const failure = new Error("the output failed");
    const transport = stdioTransport(new PassThrough(), sink(failure), 64);
    const reported: Error[] = [];
    transport.onerror = (e) => reported.push(e);
    await transport.start();
    await expect(transport.send({ jsonrpc: "2.0", id: 1, result: {} }), "the sender's rejection").rejects.toBe(failure);
    await settle(() => reported.length >= 1);
    expect(reported, "the stream's error event, reported as it is").toHaveLength(1);
    expect(reported[0]).toBe(failure);
    await transport.close();
  });

  it("reports an Invalid Request reply the transport did not send, with why it was answered and what the send rejected with kept whole", async () => {
    // not an Error: kept as it is, never replaced by one
    const failure = { not: "an Error" };
    // eslint-disable-next-line @typescript-eslint/prefer-promise-reject-errors -- the point is a rejection that is no Error
    const rejecting = (): Promise<void> => Promise.reject(failure);
    const inner: StdioTransport = { start: () => Promise.resolve(), send: rejecting, close: () => Promise.resolve() };
    const outer = admitted(inner, { pause: () => undefined, resume: () => undefined });
    const reported: Error[] = [];
    outer.onerror = (e) => reported.push(e);
    await outer.start();
    const refused = JSONRPCMessageSchema.safeParse({ jsonrpc: "2.0", id: 9, method: 7 });
    const cause: NotAMessage | undefined = refused.success ? undefined : refused.error;
    if (cause === undefined) throw new Error("the schema refuses a method that is no string");
    inner.oninvalid?.({ id: 9, cause });
    await settle(() => reported.length >= 1);
    expect(reported).toHaveLength(1);
    const [e] = reported;
    expect(e).toBeInstanceOf(ReplyNotSent);
    expect(e instanceof ReplyNotSent ? e.id : undefined, "the request it answered").toBe(9);
    expect(e instanceof ReplyNotSent ? e.refusal : undefined, "why: the schema's refusal, kept").toStrictEqual({ kind: "NotAMessage", cause });
    expect(e instanceof ReplyNotSent && e.refusal.kind === "NotAMessage" ? e.refusal.cause : undefined, "itself").toBe(cause);
    expect(e?.cause, "what the send rejected with").toBe(failure);
    // a reply's own send rejection reaches its sender as the inner transport gave it
    await expect(outer.send({ jsonrpc: "2.0", id: 1, result: {} })).rejects.toBe(failure);
    expect(thrownCause(e), "no foreign call's throw: nothing is kept by identity").toBeUndefined();
  });
});
