/**
 * The stdio transport: one JSON-RPC message per line, as the SDK's, but owning the framing, so that no request goes
 * unanswered. The SDK's transport validates each message's envelope before anything else sees it and, when that fails,
 * only reports the error: a request with, say, `params._meta: null` would never be answered. Here a line that parses as
 * JSON but is not a valid message is passed on, when it carries a request id, as an {@link INVALID_REQUEST} request,
 * which admission answers with a short error in its turn (keeping the output's backpressure); without an id there is no
 * one to answer, and it is reported as the SDK's are. A line longer than its cap cannot be answered (its id is past
 * the cap), so it closes the transport, releasing the input: the client then rejects every call it waits on, never
 * left waiting for a reply that will not come.
 */
import type { Thrown } from "@kd5ujc/dilf4s-core";
import { attempt } from "@kd5ujc/dilf4s-core/internal";
import type { Transport } from "@modelcontextprotocol/sdk/shared/transport.js";
import { JSONRPCMessageSchema, type JSONRPCMessage } from "@modelcontextprotocol/sdk/types.js";

import { INVALID_REQUEST } from "./admission.js";

/** Why the SDK's schema refuses a message: its validator's own error, kept whole. */
export type NotAMessage = Extract<ReturnType<typeof JSONRPCMessageSchema.safeParse>, { readonly success: false }>["error"];

/**
 * Why the transport reported a line it read instead of passing it on (the SDK's `onerror` takes an `Error`, so each is a
 * {@link TransportError} holding its typed fault): a line past the cap, which closes the transport; text that is not
 * JSON, what `JSON.parse` threw kept; or JSON that is not a JSON-RPC message and names no request to answer, the
 * schema's refusal kept.
 */
export type TransportFault =
  | { readonly kind: "LineTooLong"; readonly maxBytes: number }
  | { readonly kind: "NotJson"; readonly cause: Thrown<"jsonParse"> }
  | { readonly kind: "NotJsonRpc"; readonly cause: NotAMessage };

/** `JSON.parse` of `text`, which may throw: called through core's `attempt` alone. */
const parseJson = (text: string): unknown => JSON.parse(text);

/** A {@link TransportFault} as the SDK's `onerror` takes it: its message is presentation only, `fault` the typed reason. */
export class TransportError extends Error {
  readonly fault: TransportFault;
  constructor(fault: TransportFault) {
    super(describeFault(fault), fault.kind === "LineTooLong" ? undefined : { cause: fault.cause });
    this.name = "TransportError";
    this.fault = fault;
  }
}

/** A fault's presentation. */
function describeFault(fault: TransportFault): string {
  switch (fault.kind) {
    case "LineTooLong":
      return `a line longer than ${fault.maxBytes.toString()} bytes: the transport closes`;
    case "NotJson":
      return "a line that is not JSON";
    case "NotJsonRpc":
      return "a message that is not valid JSON-RPC";
  }
}

/** What the transport reads: a readable stream's events (Node's `Readable` is one). */
export interface Input {
  on(event: "data", listener: (chunk: Uint8Array) => void): unknown;
  on(event: "error", listener: (e: Error) => void): unknown;
  on(event: "end", listener: () => void): unknown;
  off(event: "data", listener: (chunk: Uint8Array) => void): unknown;
  off(event: "error", listener: (e: Error) => void): unknown;
  off(event: "end", listener: () => void): unknown;
  destroy(): unknown;
}

/**
 * What the transport writes: a writable stream (Node's `Writable` is one). `written` is called once the stream has taken
 * the text, with the error it failed with, if it did; the stream's `error` event is reported as its own.
 */
export interface Output {
  write(text: string, written: (error: Error | null | undefined) => void): boolean;
  on(event: "error", listener: (e: Error) => void): unknown;
  off(event: "error", listener: (e: Error) => void): unknown;
}

/**
 * The request id of a value that is not a valid message, if it has one a reply can name: any object with a string or
 * safe-integer id that names a method (a request, whatever else it holds) or, naming none, is not a response (it has
 * neither `result` nor `error`).
 */
function requestId(value: unknown): string | number | undefined {
  if (typeof value !== "object" || value === null || Array.isArray(value)) return undefined;
  const response = Object.hasOwn(value, "result") || Object.hasOwn(value, "error");
  if (response && !Object.hasOwn(value, "method")) return undefined;
  const id: unknown = (value as Record<string, unknown>)["id"];
  return typeof id === "string" || (typeof id === "number" && Number.isSafeInteger(id)) ? id : undefined;
}

/** A transport over `input` and `output`, reading lines of at most `maxLineBytes`. */
export function stdioTransport(input: Input, output: Output, maxLineBytes: number): Transport {
  // the line read so far, in one buffer grown by doubling: what it holds depends on the bytes, never on how many
  // pieces they came in (a client sending one byte at a time holds no more than one sending the line at once)
  let line = new Uint8Array(0);
  let held = 0;
  let closed = false;
  const transport: Transport = {
    start: () => {
      input.on("data", onData);
      input.on("error", onError);
      input.on("end", onEnd);
      output.on("error", onError);
      return Promise.resolve();
    },
    // settled once the stream has taken the line, which is the output's backpressure: a write it fails rejects with the
    // stream's own error, kept whole, so a reply that was not sent is never taken for one that was
    send: (message: JSONRPCMessage) =>
      new Promise<void>((resolve, reject) => {
        output.write(`${JSON.stringify(message)}\n`, (error) => {
          if (error === null || error === undefined) resolve();
          else reject(error);
        });
      }),
    close: () => {
      if (closed) return Promise.resolve();
      closed = true;
      input.off("data", onData);
      input.off("error", onError);
      input.off("end", onEnd);
      output.off("error", onError);
      input.destroy();
      line = new Uint8Array(0);
      held = 0;
      transport.onclose?.();
      return Promise.resolve();
    },
  };
  function onError(e: Error): void {
    transport.onerror?.(e);
  }
  function onEnd(): void {
    void transport.close();
  }
  /** Appends `part` to the line, growing its buffer by doubling, up to just past the cap. */
  function append(part: Uint8Array): void {
    if (held + part.length > line.length) {
      const grown = new Uint8Array(Math.min(Math.max(2 * line.length, held + part.length, 1024), maxLineBytes + 1));
      grown.set(line.subarray(0, held));
      line = grown;
    }
    line.set(part, held);
    held += part.length;
  }
  function onData(chunk: Uint8Array): void {
    for (let rest = chunk; rest.length > 0 && !closed; ) {
      const end = rest.indexOf(0x0a);
      const part = end < 0 ? rest : rest.subarray(0, end);
      rest = end < 0 ? rest.subarray(rest.length) : rest.subarray(end + 1);
      if (held + part.length > maxLineBytes) {
        transport.onerror?.(new TransportError({ kind: "LineTooLong", maxBytes: maxLineBytes }));
        void transport.close();
        return;
      }
      append(part);
      if (end >= 0) {
        message(decoder.decode(line.subarray(0, held)).replace(/\r$/, ""));
        line = new Uint8Array(0);
        held = 0;
      }
    }
  }
  function message(text: string): void {
    if (text.length === 0) return;
    // JSON.parse has no form that does not throw: what it throws for text that is not JSON is the report's cause
    const json = attempt("jsonParse", parseJson, text);
    if (!json.ok) {
      transport.onerror?.(new TransportError({ kind: "NotJson", cause: json.error }));
      return;
    }
    const message = JSONRPCMessageSchema.safeParse(json.value);
    if (message.success) {
      transport.onmessage?.(message.data);
      return;
    }
    const id = requestId(json.value);
    if (id === undefined) transport.onerror?.(new TransportError({ kind: "NotJsonRpc", cause: message.error }));
    else transport.onmessage?.({ jsonrpc: "2.0", id, method: INVALID_REQUEST });
  }
  return transport;
}

const decoder = new TextDecoder();
