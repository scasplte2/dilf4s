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
 * megabytes, or a string past the engine's limit. Such a request is answered with a short error, in its turn; such a
 * notification is dropped. No tool's arguments come near the bound (each text argument is one value). A request the
 * stdio transport could not validate ({@link InvalidRequest}, given to `oninvalid`) is answered the same way, in its turn.
 */
import { map } from "@kd5ujc/dilf4s-core";
import { isArrayGuarded, isRevokedProxy, readGuarded } from "@kd5ujc/dilf4s-core/internal";
import type { TransportSendOptions } from "@modelcontextprotocol/sdk/shared/transport.js";
import type { JSONRPCMessage, MessageExtraInfo, RequestId } from "@modelcontextprotocol/sdk/types.js";

import { elementsOf, ownFields } from "./boundary.js";
import type { InvalidRequest, NotAMessage, StdioTransport } from "./stdio.js";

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

const isRequest = (m: JSONRPCMessage): boolean => has(m, "method") && has(m, "id");

/** The id of request `m`, read once, guarded; none where it is one no reply can name. */
function idOf(m: JSONRPCMessage): RequestId | undefined {
  const id = fieldOf(m, "id");
  return typeof id === "string" || typeof id === "number" ? id : undefined;
}

const isReply = (m: JSONRPCMessage): boolean => has(m, "id") && (has(m, "result") || has(m, "error"));
const isCancellation = (m: JSONRPCMessage): boolean => !has(m, "id") && fieldOf(m, "method") === "notifications/cancelled";

/** The most JSON values (each object, array, member and element) a message may hold for the SDK to validate it. */
export const MAX_MESSAGE_VALUES = 4096;

/**
 * Whether `m` holds at most {@link MAX_MESSAGE_VALUES} values: counted without recursion, stopping at the bound. Each
 * array's elements are read once, by index, and each object's own enumerable fields once, through their descriptors
 * (`boundary.ts`); an object caller code revoked, before or while it is read, holds nothing more to count.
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
      const parts = isArrayGuarded(v) ? elementsOf(v, room) : map(ownFields(v, room), (fields) => fields.map(([, x]) => x));
      if (!parts.ok && parts.error.kind === "TooMany") return false;
      if (parts.ok) pending.push(...parts.value);
    }
    if (pending.length === 0) return true;
  }
  return false;
}

/**
 * Why admission answers a request itself, with `Invalid Request`: it is not a valid JSON-RPC message (the schema's
 * refusal kept), or it holds more than `max` JSON values.
 */
export type AdmissionRefusal = { readonly kind: "NotAMessage"; readonly cause: NotAMessage } | { readonly kind: "TooManyValues"; readonly max: number };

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
  }
}

/** The short `Invalid Request` reply to request `id`. */
const invalid = (id: RequestId, refusal: AdmissionRefusal): JSONRPCMessage => ({ jsonrpc: "2.0", id, error: { code: -32600, message: describeRefusal(refusal) } });

/**
 * What waits to be admitted: a message the transport passed on, classified once as it arrived (whether it is a request,
 * its id, and whether it is within the bound), so nothing it holds is read again while it waits; or a request the
 * transport could not validate.
 */
type Arrival =
  | {
      readonly kind: "Message";
      readonly message: JSONRPCMessage;
      readonly extra: MessageExtraInfo | undefined;
      readonly request: boolean;
      readonly id: RequestId | undefined;
      readonly within: boolean;
    }
  | { readonly kind: "Invalid"; readonly request: InvalidRequest };

/** `inner`, admitting one request at a time and pausing `input` while any waits. */
export function admitted(inner: StdioTransport, input: Flow): StdioTransport {
  const waiting: Arrival[] = [];
  let answering = false;
  const outer: StdioTransport = {
    start: () => {
      inner.onmessage = (message, extra) => {
        if (isCancellation(message)) return;
        const request = isRequest(message);
        const within = withinBound(message);
        // a notification past the bound is dropped as it arrives
        if (!within && !request) return;
        waiting.push({ kind: "Message", message, extra, request, id: request ? idOf(message) : undefined, within });
        pump();
      };
      inner.oninvalid = (request) => {
        waiting.push({ kind: "Invalid", request });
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
        case "Invalid":
          answering = true;
          answer(next.request.id, { kind: "NotAMessage", cause: next.request.cause });
          break;
        case "Message": {
          answering = next.request;
          // a notification past the bound was dropped as it arrived: one here is a request
          if (next.id !== undefined && !next.within) answer(next.id, { kind: "TooManyValues", max: MAX_MESSAGE_VALUES });
          else outer.onmessage?.(next.message, next.extra);
          break;
        }
      }
    }
    if (waiting.length > 0) input.pause();
    else input.resume();
  }
  /** Answers request `id` with `Invalid Request`; a reply that could not be sent is reported, the rejection its cause. */
  function answer(id: RequestId, refusal: AdmissionRefusal): void {
    void outer.send(invalid(id, refusal)).then(undefined, (e: unknown) => outer.onerror?.(new ReplyNotSent(id, refusal, e)));
  }
  return outer;
}
