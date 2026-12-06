/**
 * Backpressure for a stream transport: requests are admitted one at a time, in the order they arrive, the next only
 * once the last one's reply has been written out (the SDK's stdio transport resolves a send when the output has
 * drained). While requests wait, the input is paused, so no more are read. A client that stops reading the output
 * therefore holds the server at one reply in the output's buffer, and the requests of the one input chunk already
 * read; without this, the SDK reads and answers every request it is sent, queueing the replies in memory.
 *
 * Notifications keep their place in that order, and are passed on without waiting for a reply; but a cancellation is
 * dropped. Every tool answers at once, so there is nothing to cancel, and the SDK, which handles notifications
 * asynchronously, would otherwise abort a request admitted after the cancellation arrived and suppress its reply,
 * leaving the next request waiting forever. A reply to a cancelled request is allowed (its sender ignores it). Only a
 * notification is a cancellation: a request (it has an id) of that method is answered as any other.
 *
 * A message holding more than {@link MAX_MESSAGE_VALUES} JSON values never reaches the SDK: its validation reports every
 * issue it finds, so a short message of many wrong values (an `initialize` with 25,000 nulls) would make a reply of
 * megabytes, or a string past the engine's limit. The bound is asked first, of the message as it arrives, before
 * anything expands it: a value reached twice (one row shared by 4,000 others) counts each time, as its text would repeat
 * it, and no getter runs. Such a request is answered with a short error, in its turn; such a notification, or a message
 * no reply can name, is dropped. A reply names a message by the id the stdio transport's rule finds (`replyId`), here
 * as there. No tool's arguments come near the bound (each text argument is one value). A request the stdio transport
 * could not validate (its `InvalidRequest`, given to `oninvalid`) is answered the same way, in its turn.
 *
 * What is passed on is each message's JSON snapshot, taken as it arrives (`boundary.ts`): nothing the SDK reads of it can
 * run caller code or meet a Proxy revoked meanwhile. The snapshot is bounded and validated again (a getter or `toJSON`
 * gave it), since the SDK answers no message it cannot dispatch, and a request it left unanswered would hold admission
 * forever: one that is no valid message is answered the same way when a reply can name it, and otherwise reported as
 * the transport's `NotJsonRpc`. A message with no JSON form is answered the same way when a reply can name it, by the
 * id read of it as it arrived, and otherwise reported ({@link UnreadableMessage}), what was thrown kept. Work that caller
 * code does as it is read (a getter or `toJSON` that builds a large value) is its own.
 */
import type { Thrown } from "@kd5ujc/dilf4s-core";
import { isArrayGuarded, isRevokedProxy, readGuarded } from "@kd5ujc/dilf4s-core/internal";
import type { TransportSendOptions } from "@modelcontextprotocol/sdk/shared/transport.js";
import { JSONRPCMessageSchema, type JSONRPCMessage, type MessageExtraInfo, type RequestId } from "@modelcontextprotocol/sdk/types.js";

import { elementsOf, fieldValuesOf, jsonSnapshot, replyId, type NoElements, type NoJsonSnapshot } from "./boundary.js";
import { TransportError, type NotAMessage, type StdioTransport } from "./stdio.js";

/** The input's flow control: a readable stream's. */
export interface Flow {
  pause(): unknown;
  resume(): unknown;
}

/**
 * Whether message `m` has `key`, asked once, guarded: a message a caller passes past the types may be no object, or a
 * Proxy caller code (a `has` trap) revoked while it was asked, which has no keys; an exception a trap raises is the
 * caller's own, and propagates.
 */
const has = (m: unknown, key: string): boolean => typeof m === "object" && m !== null && !isRevokedProxy(m) && Reflect.has(m, key);

/** Message `m`'s `key`, read once, guarded as {@link has} asks. */
const fieldOf = (m: unknown, key: string): unknown => (typeof m === "object" && m !== null ? readGuarded(m, key) : undefined);

const isRequest = (m: unknown): boolean => has(m, "method") && has(m, "id");

/** What becomes of a message past the bound that names no request: nothing, as for a notification. */
const dropped = (): void => undefined;

const isReply = (m: JSONRPCMessage): boolean => has(m, "id") && (has(m, "result") || has(m, "error"));
const isCancellation = (m: unknown): boolean => !has(m, "id") && fieldOf(m, "method") === "notifications/cancelled";

/** The most JSON values (each object, array, member and element) a message may hold for the SDK to validate it. */
export const MAX_MESSAGE_VALUES = 4096;

/**
 * Whether counting goes on past parts that were not read: a part revoked (before or while it is read) holds nothing more
 * to count; a part past the bound, or one whose prototypes go past core's guard's bound (`Unfinished`: what
 * `JSON.stringify` reads through them cannot be counted), stops admission before the snapshot.
 */
function countedPast(fault: NoElements): boolean {
  switch (fault.kind) {
    case "Revoked":
      return true;
    case "TooMany":
    case "Unfinished":
      return false;
  }
}

/**
 * Whether `m` holds at most {@link MAX_MESSAGE_VALUES} values: counted without recursion, stopping at the bound. Each
 * array's slots are read once, by index, and each object's own enumerable fields once, all through their descriptors
 * (`boundary.ts`), so no getter runs (an accessor holds one value); an object caller code revoked, before or while it
 * is read, holds nothing more to count, and one whose prototypes go past core's guard's bound is refused.
 */
export function withinBound(m: unknown): boolean {
  const pending: unknown[] = [m];
  let seen = 0;
  for (let v = pending.pop(); seen <= MAX_MESSAGE_VALUES; v = pending.pop()) {
    seen += 1;
    if (typeof v === "object" && v !== null) {
      // what waits is counted with what was seen: everything pushed is counted in the end, so the verdict is the same,
      // and what waits never exceeds the bound (nested parts cannot fill it past the bound before the refusal)
      const room = MAX_MESSAGE_VALUES - seen - pending.length;
      const parts = isArrayGuarded(v) ? elementsOf(v, room) : fieldValuesOf(v, room);
      if (!parts.ok && !countedPast(parts.error)) return false;
      if (parts.ok) pending.push(...parts.value);
    }
    if (pending.length === 0) return true;
  }
  return false;
}

/**
 * Why admission answers a request itself, with `Invalid Request`: it is not a valid JSON-RPC message, as the transport
 * read it or as its snapshot is (the schema's refusal kept), it holds more than `max` JSON values, or it has no JSON
 * form (what was thrown, if anything, kept).
 */
export type AdmissionRefusal =
  | { readonly kind: "NotAMessage"; readonly cause: NotAMessage }
  | { readonly kind: "TooManyValues"; readonly max: number }
  | { readonly kind: "Unreadable"; readonly reason: NoJsonSnapshot };

/** What a reason without a JSON form threw, as an `Error.cause`; none where nothing was thrown. */
function thrownOf(reason: NoJsonSnapshot): Thrown<"jsonStringify" | "jsonParse"> | undefined {
  switch (reason.kind) {
    case "Threw":
    case "NotReparsed":
      return reason.cause;
    case "NoText":
      return undefined;
  }
}

/**
 * A message the inner transport passed on that has no JSON form and names no request to answer, as the SDK's `onerror`
 * takes it: `reason` typed, what was thrown kept as the cause, the message presentation.
 */
export class UnreadableMessage extends Error {
  readonly reason: NoJsonSnapshot;
  constructor(reason: NoJsonSnapshot) {
    const cause = thrownOf(reason);
    super("a message passed on has no JSON form", cause === undefined ? undefined : { cause });
    this.name = "UnreadableMessage";
    this.reason = reason;
  }
}

/**
 * Admission's own `Invalid Request` reply to request `id` that the transport did not send, as the SDK's `onerror` takes
 * it: `id` names the request, `refusal` why it was answered so, and what the send rejected with is kept whole as the
 * cause. The message is presentation.
 */
export class ReplyNotSent extends Error {
  readonly id: RequestId;
  readonly refusal: AdmissionRefusal;
  constructor(id: RequestId, refusal: AdmissionRefusal, cause: unknown) {
    super(`the Invalid Request reply to request ${JSON.stringify(id)} was not sent`, { cause });
    this.name = "ReplyNotSent";
    this.id = id;
    this.refusal = refusal;
  }
}

/** A refusal's presentation, as the reply's message. */
function describeRefusal(refusal: AdmissionRefusal): string {
  switch (refusal.kind) {
    case "NotAMessage":
      return "the request is not a valid JSON-RPC message";
    case "TooManyValues":
      return `the request holds more than ${refusal.max.toString()} JSON values`;
    case "Unreadable":
      return "the request has no JSON form";
  }
}

/** The short `Invalid Request` reply to request `id`. */
const invalid = (id: RequestId, refusal: AdmissionRefusal): JSONRPCMessage => ({ jsonrpc: "2.0", id, error: { code: -32600, message: describeRefusal(refusal) } });

/**
 * What waits to be admitted: a message the transport passed on, as its JSON snapshot taken as it arrived (`boundary.ts`),
 * within the bound and valid, classified once (whether it is a request), so what is passed on is that snapshot, which
 * nothing can change or revoke while it waits; or a request admission answers itself, by its id, and why.
 */
type Arrival =
  | { readonly kind: "Message"; readonly message: JSONRPCMessage; readonly extra: MessageExtraInfo | undefined; readonly request: boolean }
  | { readonly kind: "Refused"; readonly id: RequestId; readonly refusal: AdmissionRefusal };

const TOO_MANY: AdmissionRefusal = Object.freeze({ kind: "TooManyValues", max: MAX_MESSAGE_VALUES });

/** `inner`, admitting one request at a time and pausing `input` while any waits. */
export function admitted(inner: StdioTransport, input: Flow): StdioTransport {
  const waiting: Arrival[] = [];
  let answering = false;
  const outer: StdioTransport = {
    start: () => {
      inner.onmessage = (given, extra) => {
        // the bound first, guarded, before anything expands what arrived, then the id a reply can name, read of it
        // once, with no getter run: nothing of what arrived is read again once its snapshot is taken, so a snapshot that
        // fails keeps what it threw, and its refusal names the id read before
        const within = withinBound(given);
        const id = replyId(given);
        if (!within) {
          answerOr(id, TOO_MANY, dropped);
          return;
        }
        const snapshot = jsonSnapshot(given);
        if (!snapshot.ok) {
          answerOr(id, { kind: "Unreadable", reason: snapshot.error }, () => outer.onerror?.(new UnreadableMessage(snapshot.error)));
          return;
        }
        // JSON data, bounded and validated as the SDK will need it, each id read of the data itself
        const data = snapshot.value;
        if (isCancellation(data)) return;
        if (!withinBound(data)) {
          answerOr(replyId(data), TOO_MANY, dropped);
          return;
        }
        const valid = JSONRPCMessageSchema.safeParse(data);
        if (!valid.success) {
          answerOr(replyId(data), { kind: "NotAMessage", cause: valid.error }, () => outer.onerror?.(new TransportError({ kind: "NotJsonRpc", cause: valid.error })));
          return;
        }
        waiting.push({ kind: "Message", message: valid.data, extra, request: isRequest(valid.data) });
        pump();
      };
      inner.oninvalid = (request) => {
        waiting.push({ kind: "Refused", id: request.id, refusal: { kind: "NotAMessage", cause: request.cause } });
        pump();
      };
      inner.onerror = (e) => outer.onerror?.(e);
      inner.onclose = () => outer.onclose?.();
      return inner.start();
    },
    send: (message: JSONRPCMessage, options?: TransportSendOptions) => {
      const reply = isReply(message);
      const settled = (): void => {
        if (!reply) return;
        answering = false;
        pump();
      };
      // settled either way; a rejection reaches the sender as the inner transport gave it, whole
      return inner.send(message, options).finally(settled);
    },
    close: () => inner.close(),
  };
  /** Passes on what may go: notifications at once, a request only when no other is being answered. */
  function pump(): void {
    for (let next = waiting[0]; next !== undefined && !answering; next = waiting[0]) {
      waiting.shift();
      switch (next.kind) {
        case "Refused":
          answering = true;
          answer(next.id, next.refusal);
          break;
        case "Message":
          answering = next.request;
          outer.onmessage?.(next.message, next.extra);
          break;
      }
    }
    if (waiting.length > 0) input.pause();
    else input.resume();
  }
  /**
   * Queues `refusal` as the answer to request `id`, the id a reply can name (`replyId`, the stdio transport's own rule);
   * with none, `unanswerable` is what becomes of the message.
   */
  function answerOr(id: RequestId | undefined, refusal: AdmissionRefusal, unanswerable: () => void): void {
    if (id === undefined) {
      unanswerable();
      return;
    }
    waiting.push({ kind: "Refused", id, refusal });
    pump();
  }
  /** Answers request `id` with `Invalid Request`; a reply that could not be sent is reported, the rejection its cause. */
  function answer(id: RequestId, refusal: AdmissionRefusal): void {
    void outer.send(invalid(id, refusal)).then(undefined, (e: unknown) => outer.onerror?.(new ReplyNotSent(id, refusal, e)));
  }
  return outer;
}
