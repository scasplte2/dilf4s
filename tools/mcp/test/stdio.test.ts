/**
 * The stdio transport owns the framing so that no request goes unanswered: an envelope the SDK's schema refuses is
 * answered `Invalid Request` in its turn, input that cannot be answered is skipped without stopping the reading, and an
 * over-long line is skipped to its end.
 */
import { PassThrough, Writable } from "node:stream";

import { thrownCause } from "@kd5ujc/dilf4s-core";
import type { Transport } from "@modelcontextprotocol/sdk/shared/transport.js";
import { JSONRPCMessageSchema } from "@modelcontextprotocol/sdk/types.js";
import { describe, expect, it } from "vitest";

import { admitted, ReplyNotSent, TransportError } from "../src/index.js";
import { stdioTransport } from "../src/stdio.js";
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
    expect(replies()[0]?.error?.code, "Invalid Request").toBe(-32600);
    expect(replies()[1]?.result, "the next request is answered").toEqual({});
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

  it("reports an Invalid Request reply the transport did not send, with what the send rejected with kept whole", async () => {
    // not an Error: kept as it is, never replaced by one
    const failure = { not: "an Error" };
    // eslint-disable-next-line @typescript-eslint/prefer-promise-reject-errors -- the point is a rejection that is no Error
    const rejecting = (): Promise<void> => Promise.reject(failure);
    const inner: Transport = { start: () => Promise.resolve(), send: rejecting, close: () => Promise.resolve() };
    const outer = admitted(inner, { pause: () => undefined, resume: () => undefined });
    const reported: Error[] = [];
    outer.onerror = (e) => reported.push(e);
    await outer.start();
    inner.onmessage?.({ jsonrpc: "2.0", id: 9, method: "dilf4s/invalid-request" });
    await settle(() => reported.length >= 1);
    expect(reported).toHaveLength(1);
    const [e] = reported;
    expect(e).toBeInstanceOf(ReplyNotSent);
    expect(e instanceof ReplyNotSent ? e.id : undefined, "the request it answered").toBe(9);
    expect(e?.cause, "what the send rejected with").toBe(failure);
    // a reply's own send rejection reaches its sender as the inner transport gave it
    await expect(outer.send({ jsonrpc: "2.0", id: 1, result: {} })).rejects.toBe(failure);
    expect(thrownCause(e), "no foreign call's throw: nothing is kept by identity").toBeUndefined();
  });
});
