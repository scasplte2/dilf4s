/**
 * The stdio transport: one JSON-RPC message per line, as the SDK's, but owning the framing, so that no request goes
 * unanswered. The SDK's transport validates each message's envelope before anything else sees it and, when that fails,
 * only reports the error: a request with, say, `params._meta: null` would never be answered. Here a line that parses as
 * JSON but is not a valid message is passed on, when it carries a request id, as an {@link InvalidRequest} (its id and
 * the schema's refusal) to `oninvalid`, which admission answers with a short error in its turn (keeping the output's
 * backpressure); without an id there is no one to answer, and it is reported as the SDK's are. A line longer than its
 * cap cannot be answered (its id is past the cap), so it closes the transport, releasing the input: the client then
 * rejects every call it waits on, never left waiting for a reply that will not come.
 */
import type { Thrown } from "@kd5ujc/dilf4s-core";
import { attempt, ownCopy, UNBOUNDED } from "@kd5ujc/dilf4s-core/internal";
import type { Transport } from "@modelcontextprotocol/sdk/shared/transport.js";
import { JSONRPCMessageSchema, type JSONRPCMessage } from "@modelcontextprotocol/sdk/types.js";

import { jsonText, replyId, type NoJsonText } from "./boundary.js";

/** Why the SDK's schema refuses a message: its validator's own error, kept whole. */
export type NotAMessage = Extract<ReturnType<typeof JSONRPCMessageSchema.safeParse>, { readonly success: false }>["error"];

/** A line that names a request to answer but is not a valid JSON-RPC message: the request's id, and the schema's refusal. */
export interface InvalidRequest {
  readonly id: string | number;
  readonly cause: NotAMessage;
}

/** The stdio transport: the SDK's `Transport`, which also passes on, typed, each {@link InvalidRequest} it reads. */
export interface StdioTransport extends Transport {
  /** Given each request that is not a valid message, to answer; while it is unset, one is reported as `NotJsonRpc`. */
  oninvalid?: (request: InvalidRequest) => void;
}

/**
 * Why the transport reported a line it read instead of passing it on, or refused a message to send (the SDK's `onerror`
 * takes an `Error`, and a send rejects with one, so each is a {@link TransportError} holding its typed fault): a line
 * past the cap, which closes the transport; text that is not JSON, what `JSON.parse` threw kept; JSON that is not a
 * JSON-RPC message and names no request to answer (or has no one to answer it), the schema's refusal kept; or a message
 * to send that has no JSON text.
 */
export type TransportFault =
  | { readonly kind: "LineTooLong"; readonly maxBytes: number }
  | { readonly kind: "NotJson"; readonly cause: Thrown<"jsonParse"> }
  | { readonly kind: "NotJsonRpc"; readonly cause: NotAMessage }
  | { readonly kind: "NotSerializable"; readonly reason: NoJsonText };

/** `JSON.parse` of `text`, which may throw: called through core's `attempt` alone. */
const parseJson = (text: string): unknown => JSON.parse(text);

/** A {@link TransportFault} as the SDK's `onerror` takes it: its message is presentation only, `fault` the typed reason. */
export class TransportError extends Error {
  readonly fault: TransportFault;
  constructor(fault: TransportFault) {
    const cause = causeOf(fault);
    super(describeFault(fault), cause === undefined ? undefined : { cause });
    this.name = "TransportError";
    this.fault = fault;
  }
}

/** A fault's cause, as its report's `Error.cause`: what was thrown, or the schema's refusal; none for a bound. */
function causeOf(fault: TransportFault): Thrown<"jsonParse" | "jsonStringify"> | NotAMessage | undefined {
  switch (fault.kind) {
    case "LineTooLong":
      return undefined;
    case "NotJson":
    case "NotJsonRpc":
      return fault.cause;
    case "NotSerializable":
      return fault.reason.kind === "Threw" ? fault.reason.cause : undefined;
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
    case "NotSerializable":
      return "a message to send that has no JSON text";
  }
}

/**
 * What the transport reads: a readable stream's events (Node's `Readable` is one). Its `error` event is reported as its
 * own while the transport is open and, once `close` has destroyed it, until the error it has (`errored`, given before
 * the close or by destroying it) has reached the transport's listener, or it closes; a destroying still under way (not
 * yet `closed`) is waited for the same way, and one that gives no event when it succeeds (`emitClose: false`) is looked
 * at again until it is `closed` ({@link Later}). A Node stream emits `error` at most once, and sets `errored` and `closed`
 * before the events it has queued: so an error not yet heard at the close, though `errored` is already set, is still
 * to come.
 */
export interface Input {
  readonly errored: Error | null;
  readonly closed: boolean;
  on(event: "data", listener: (chunk: Uint8Array) => void): unknown;
  on(event: "error", listener: (e: Error) => void): unknown;
  on(event: "end" | "close", listener: () => void): unknown;
  off(event: "data", listener: (chunk: Uint8Array) => void): unknown;
  off(event: "error", listener: (e: Error) => void): unknown;
  off(event: "end" | "close", listener: () => void): unknown;
  destroy(): unknown;
}

/**
 * What the transport writes: a writable stream (Node's `Writable` is one). `written` is called once the stream has taken
 * the text, with the error it failed with, if it did. The stream's `error` event is reported as its own, and listened
 * for whenever it may still report one of the transport's writes: while the transport is open, and while a write is
 * pending, before or after `close` (a reply admitted before the close may be written after it); and, once a write the
 * stream could still report has failed, or while it has an error (`errored`, perhaps still queued at the close) or is
 * being destroyed (`destroyed` but not yet `closed`: an asynchronous `_destroy` may still fail), until its `error` or
 * `close` event, or, after close, until it is `closed` with no error (a stream made with `emitClose: false` gives no
 * `close` event, so it is looked at again, {@link Later}). A Node stream emits `error` at most once,
 * and nothing after `close`; one already `destroyed` or `errored` when a write begins reports none of that write's
 * failure, nor does one destroyed without an error by the time it fails it (it fails the writes it held). Its `closed`
 * flag is no such sign: Node sets it before the `error` event it has queued.
 */
export interface Output {
  write(text: string, written: (error: Error | null | undefined) => void): boolean;
  readonly destroyed: boolean;
  readonly closed: boolean;
  readonly errored: Error | null;
  on(event: "error", listener: (e: Error) => void): unknown;
  on(event: "close", listener: () => void): unknown;
  off(event: "error", listener: (e: Error) => void): unknown;
  off(event: "close", listener: () => void): unknown;
}

/** Whether a stream has errored, read anew each time: a stream sets it as it goes. */
const hasErrored = (s: { readonly errored: Error | null }): boolean => s.errored !== null;

/** Whether an output is destroyed, read anew each time. */
const isDestroyed = (s: Output): boolean => s.destroyed;

/** Whether a stream has finished destroying itself, read anew each time. */
const isClosed = (s: { readonly closed: boolean }): boolean => s.closed;

/** Whether an output is being destroyed: `destroyed`, and its `_destroy` not yet done (it may still fail). */
const isTearingDown = (s: Output): boolean => s.destroyed && !isClosed(s);

/**
 * The capability to look again later, which only the edge has (no module here names a clock): it calls `look` once,
 * some time after it is asked. A stream made with `emitClose: false` gives no event when its asynchronous `_destroy`
 * succeeds, so its `closed` flag, read anew, is then the only sign that it can report nothing more: a closed transport
 * still listening to one asks to look at it again, until it can stop. The bin gives none: its process streams always
 * emit `close`.
 */
export type Later = (look: () => void) => void;

/**
 * A transport over `input` and `output`, reading lines of at most `maxLineBytes`. Given `later`, once closed it looks
 * again at a stream it still listens to that may never give the event it waits for ({@link Later}); without it, it
 * keeps listening to such a stream until the stream is collected (no event can reach the listeners).
 */
export function stdioTransport(input: Input, output: Output, maxLineBytes: number, later?: Later): StdioTransport {
  // the line read so far, in one buffer grown by doubling: what it holds depends on the bytes, never on how many
  // pieces they came in (a client sending one byte at a time holds no more than one sending the line at once)
  let line = new Uint8Array(0);
  let held = 0;
  let closed = false;
  // the output's listeners, kept while the stream may still report (Output): writes it has not settled, whether one it
  // could still report has failed, and whether it has given its `error` or `close` event, after which it reports nothing
  let listening = false;
  let pending = 0;
  let awaiting = false;
  let silent = false;
  // whether a look asked of `later` is still to come: at most one at a time
  let looking = false;
  // the input's listeners, kept after close while the input may still report (Input), and whether it has given its
  // `error` or `close` event, after which it reports nothing
  let inputListening = false;
  let inputHeard = false;
  const transport: StdioTransport = {
    start: () => {
      input.on("data", onData);
      input.on("error", onInputError);
      input.on("close", onInputClose);
      input.on("end", onEnd);
      inputListening = true;
      listen();
      return Promise.resolve();
    },
    // settled once the stream has taken the line, which is the output's backpressure: a write it fails rejects with the
    // stream's own error, kept whole, so a reply that was not sent is never taken for one that was; a message with no
    // JSON text is refused before anything is written
    send: (message: JSONRPCMessage) => {
      const text = jsonText(message);
      if (!text.ok) return Promise.reject(new TransportError({ kind: "NotSerializable", reason: text.error }));
      // listened to for this write, even one made after close
      listen();
      const reportable = !isDestroyed(output) && !hasErrored(output);
      pending += 1;
      let called = false;
      return new Promise<void>((resolve, reject) => {
        output.write(`${text.value}\n`, (error) => {
          called = true;
          pending -= 1;
          if (error === null || error === undefined) resolve();
          else {
            // a stream destroyed without an error fails the writes it held, and reports nothing
            awaiting ||= reportable && !(isDestroyed(output) && !hasErrored(output));
            reject(error);
          }
          release();
          arm();
        });
      }).finally(() => {
        // a write that threw before it took its callback (an output's own exception, the sender's rejection as it is)
        // is settled too: no stream event follows it
        if (called) return;
        pending -= 1;
        release();
        arm();
      });
    },
    close: () => {
      if (closed) return Promise.resolve();
      closed = true;
      input.off("data", onData);
      input.off("end", onEnd);
      // listened to while it may still report: an error it has, given before now (perhaps still queued) or by
      // destroying it, until the listener has heard it, and a destroying under way until it closes
      input.destroy();
      releaseInput();
      line = new Uint8Array(0);
      held = 0;
      release();
      // a stream that gives no event once destroyed (`emitClose: false`) is looked at again until it can report nothing
      arm();
      transport.onclose?.();
      return Promise.resolve();
    },
  };
  /**
   * Once closed, asks `later` for a look while the transport still listens to a stream and no look is to come: at close,
   * and after each write a send made (one made after close listens again, and may leave a stream being destroyed).
   */
  function arm(): void {
    if (!closed || later === undefined || looking || (!inputListening && !listening)) return;
    looking = true;
    later(lookAgain);
  }
  /** Stops listening to either stream that can report nothing more, and asks to look again while it still listens. */
  function lookAgain(): void {
    looking = false;
    releaseInput();
    release();
    arm();
  }
  function onInputError(e: Error): void {
    inputHeard = true;
    transport.onerror?.(e);
    releaseInput();
  }
  function onInputClose(): void {
    inputHeard = true;
    releaseInput();
  }
  /**
   * Stops listening to the input once closed and destroying it can report nothing more: it has given its `error` or
   * `close` event, or it has neither an error still to come (set, perhaps queued) nor a destroying under way.
   */
  function releaseInput(): void {
    if (!closed || !inputListening || (!inputHeard && (hasErrored(input) || !isClosed(input)))) return;
    input.off("error", onInputError);
    input.off("close", onInputClose);
    inputListening = false;
  }
  function onOutputError(e: Error): void {
    silent = true;
    transport.onerror?.(e);
    release();
  }
  function onOutputClose(): void {
    silent = true;
    release();
  }
  /** Listens to the output, if it does not already. */
  function listen(): void {
    if (listening) return;
    output.on("error", onOutputError);
    output.on("close", onOutputClose);
    listening = true;
  }
  /**
   * Stops listening to the output once closed and the stream can report nothing more: no write pending, and neither a
   * failed write it could report, nor an error of its own (one Node has set and queued, or one a destroying still under
   * way may give), still to come.
   */
  function release(): void {
    if (!closed || !listening || pending > 0 || ((awaiting || hasErrored(output) || isTearingDown(output)) && !silent)) return;
    output.off("error", onOutputError);
    output.off("close", onOutputClose);
    listening = false;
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
    // one copy, the chunk read once (core's boundary, `ownCopy`, where a Buffer's `slice` would only view it): where a
    // line ends and what it holds come from that one read, and no view of the chunk is kept while a message runs caller
    // code. A chunk an earlier listener detached has no bytes (its length read from its slots, never throwing as
    // `new Uint8Array` would), and so has one that is not bytes at all, which an `Input` never gives
    const copied = ownCopy(chunk, UNBOUNDED);
    const own = copied instanceof Uint8Array ? copied : NO_BYTES;
    for (let rest = own; rest.length > 0 && !closed; ) {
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
    const id = replyId(json.value);
    const answer = transport.oninvalid;
    if (id === undefined || answer === undefined) transport.onerror?.(new TransportError({ kind: "NotJsonRpc", cause: message.error }));
    else answer({ id, cause: message.error });
  }
  return transport;
}

const decoder = new TextDecoder();
/** The bytes of a chunk that has none. */
const NO_BYTES: Uint8Array = Object.freeze(new Uint8Array(0));
