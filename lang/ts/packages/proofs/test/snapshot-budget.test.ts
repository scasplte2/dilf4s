import { describe, expect, it, vi } from "vitest";

import { cbor, models, Preview, Value } from "@kd5ujc/dilf4s-core";

import { trie, versioned } from "../src/index.js";
import { bytesValue, expectErr, expectOk, hexOf, int } from "./vectors.js";

const versionKey = expectOk(versioned.VersionKey.unsignedLong(2), "a two-byte version key");
const profile = expectOk(versioned.VersionedTrie.of("SHA-256", versionKey), "a profile");
const key = (text: string): versioned.StateKey => expectOk(versioned.StateKey.parse(text), "a state key");
const vkey = (version: bigint): Uint8Array => expectOk(versionKey.encode(version), "a version key");
const entries = [[key("a"), int(24n)], [key("bbb"), bytesValue(Uint8Array.of(1, 2))]] as const;
const stateRoot = (xs: versioned.Snapshot<bigint>["entries"]): Uint8Array =>
  expectOk(trie.trieRoot(profile.hashing, profile.stateMode, xs.map(([k, v]) => [k.bytes(), expectOk(profile.valueHash(v), "value hash")] as const)), "state root");
const historyRoot = (xs: versioned.Snapshot<bigint>["history"]): Uint8Array =>
  expectOk(trie.trieRoot(profile.hashing, profile.historyMode, xs.map(([u, s]) => [vkey(u), expectOk(profile.bytesHash(s), "root hash")] as const)), "history root");
const history = [[1n, profile.hashing.empty], [2n, stateRoot(entries)]] as const;
const head = { version: 2n, stateRoot: history[1][1], historyRoot: historyRoot(history) };
const snapshot = { head, entries, history };
const stateChunk = { kind: "state", entries } as const;
const historyChunk = { kind: "history", versions: history } as const;

// State: (1 + 2) + (3 + 3) = 9 bytes. History: two (2 + 32)-byte entries.
const exact = { items: 4, bytes: 77 };
const headed = (budget: versioned.SnapshotBudget): versioned.SnapshotReader<bigint> =>
  expectOk(expectOk(versioned.SnapshotReader.start(profile, head, budget), "reader").feed({ kind: "head", head }), "head");
const feedAll = (budget: versioned.SnapshotBudget): versioned.SnapshotReader<bigint> =>
  expectOk(expectOk(headed(budget).feed(stateChunk), "state").feed(historyChunk), "history");
const exceeded = (resource: versioned.SnapshotResource, limit: number, reached: bigint): versioned.SnapshotBudgetExceeded => ({
  kind: "TooLarge",
  subject: { kind: "SnapshotTotal", resource },
  limit,
  reached,
});
const snapshotRefusal = (refusal: models.proofsErrors.VtSnapshotRefusal): versioned.VersionedTrieError => ({ kind: "Malformed", reason: { kind: "Snapshot", refusal } });

const wire = (chunk: models.versionedTrie.VersionedTrieSnapshotChunk): Uint8Array =>
  expectOk(cbor.encode(expectOk(models.versionedTrie.VersionedTrieSnapshotChunk.encode(chunk), "encode chunk")), "encode CBOR");
const wireHead = wire({ head: { v: vkey(head.version), s: head.stateRoot, h: head.historyRoot } });
const wireState = wire({ state: entries.map(([k, v]) => ({ k: k.value, v })) });
const wireHistory = (xs: versioned.Snapshot<bigint>["history"]): Uint8Array =>
  wire({ history: xs.map(([u, s]) => ({ v: vkey(u), s })) });

describe("snapshot reader budget", () => {
  it("accepts the exact combined item and canonical byte totals through each restore path", () => {
    const verify = (replica: versioned.Replica<bigint>): void => {
      expect(replica.head).toEqual(head);
      expect(replica.entries()).toEqual(entries);
      expect(replica.history()).toEqual(history);
    };
    verify(expectOk(feedAll(exact).finish(), "finish"));
    verify(expectOk(versioned.Replica.fromSnapshot(profile, head, snapshot, exact), "restore from an object"));
    verify(expectOk(versioned.Replica.restore(profile, head, [wireHead, wireState, wireHistory(history)], exact), "restore from bytes"));
  });

  it("refuses a state chunk reaching one item or byte beyond its limit", () => {
    expect(expectErr(headed({ ...exact, items: 1 }).feed(stateChunk), "state item budget")).toEqual(exceeded("items", 1, 2n));
    expect(expectErr(headed({ ...exact, bytes: 8 }).feed(stateChunk), "state byte budget")).toEqual(exceeded("bytes", 8, 9n));
  });

  it.each([
    { resource: "items", limit: 3, reached: 4n },
    { resource: "bytes", limit: 76, reached: 77n },
  ] as const)("includes previous state and history when the last history chunk exceeds $resource", ({ resource, limit, reached }) => {
    const budget = { ...exact, [resource]: limit };
    const reader = expectOk(expectOk(headed(budget).feed(stateChunk), "state").feed({ kind: "history", versions: [history[0]] }), "first version");
    const error = exceeded(resource, limit, reached);
    expect(expectErr(reader.feed({ kind: "history", versions: [history[1]] }), "last version")).toEqual(error);
    expect(expectErr(versioned.Replica.fromSnapshot(profile, head, snapshot, budget), "whole snapshot")).toEqual(error);
    expect(expectErr(versioned.Replica.restore(profile, head, [wireHead, wireState, wireHistory([history[0]]), wireHistory([history[1]])], budget), "wire restore")).toEqual(error);
    expect(expectErr(reader.finish(), "refused history must not advance the reader")).toEqual(snapshotRefusal({ kind: "IncompleteHistory" }));
  });

  it("retains neither items nor bytes from a refused chunk and can accept a replacement", () => {
    const reader = expectOk(headed(exact).feed({ kind: "state", entries: [entries[0]] }), "first entry");
    const big = bytesValue(new Uint8Array(100)); // 102 bytes of CBOR.
    const refused = reader.feed({ kind: "state", entries: [[entries[1][0], big]] });
    expect(expectErr(refused, "oversized total")).toEqual(exceeded("bytes", 77, 108n));
    const state = expectOk(reader.feed({ kind: "state", entries: [entries[1]] }), "retry with the original entry");
    const done = expectOk(state.feed(historyChunk), "history still fits");
    expect(expectOk(done.finish(), "finish").entries()).toEqual(entries);
  });

  it("checks the count, item budget, and chunk rules before the byte budget", () => {
    const zero = headed({ items: 0, bytes: 0 });
    expect(expectErr(zero.feed({ kind: "state", entries: [] }), "empty chunk")).toEqual(snapshotRefusal({ kind: "ChunkSize", part: "state", actual: 0, maximum: versioned.MAX_CHUNK_ENTRIES }));
    expect(expectErr(zero.feed({ kind: "history", versions: [] }), "empty history chunk")).toEqual(snapshotRefusal({ kind: "ChunkSize", part: "history", actual: 0, maximum: versioned.MAX_CHUNK_ENTRIES }));
    const withNull = { kind: "state", entries: [[entries[0][0], Value.null]] } as const;
    expect(expectErr(zero.feed(withNull), "item budget before null")).toEqual(exceeded("items", 0, 1n));
    const noBytes = headed({ items: exact.items, bytes: 0 });
    expect(expectErr(noBytes.feed(withNull), "null before byte budget")).toEqual(snapshotRefusal({ kind: "NullValue", key: Preview.of("a") }));
    // keys named by previews of their hex
    expect(expectErr(noBytes.feed({ kind: "state", entries: [entries[1], entries[0]] }), "key order before byte budget")).toEqual(snapshotRefusal({ kind: "KeysOutOfOrder", previous: Preview.of("626262"), next: Preview.of("61") }));
    expect(expectErr(noBytes.feed({ kind: "history", versions: [[3n, head.stateRoot]] }), "version after head before byte budget")).toEqual(snapshotRefusal({ kind: "VersionAfterHead", version: "0003" }));
    expect(expectErr(noBytes.feed({ kind: "history", versions: [[head.version, profile.hashing.empty]] }), "head state root before byte budget")).toEqual(snapshotRefusal({ kind: "WrongHeadStateRoot" }));
    expect(expectErr(noBytes.feed({ kind: "history", versions: [[2n, head.stateRoot], [1n, profile.hashing.empty]] }), "versions out of order")).toEqual(snapshotRefusal({ kind: "VersionsOutOfOrder", previous: "0002", next: "0001" }));
    const width = (actual: number): models.hashErrors.HashError => ({ kind: "InvalidLength", algorithm: "SHA-256", expected: 32, actual: BigInt(actual) });
    // a caller's history entry with a state root of another width, before the byte total
    expect(expectErr(noBytes.feed({ kind: "history", versions: [[1n, Uint8Array.of(0)]] }), "a history entry's state root")).toEqual({ kind: "Malformed", reason: { kind: "InvalidDigest", subject: "stateRoot", error: width(1) } });
    // a root of the wrong size is refused as the wire decodes it, before the item total, as Rust and Scala refuse it
    expect(expectErr(zero.feedBytes(wireHistory([[1n, Uint8Array.of(0)]])), "digest width before wire item budget")).toEqual({ kind: "Malformed", reason: { kind: "InvalidDigest", subject: "encoded", error: width(1) } });
    expect(expectErr(zero.feedBytes(wireHistory([[1n, head.stateRoot]])), "wire item budget")).toEqual(exceeded("items", 0, 1n));
  });

  it("checks the budget before reading the head, iterator, or snapshot object", () => {
    const readHead = vi.fn(() => head.stateRoot);
    const unreadHead = { ...head, get stateRoot() { return readHead(); } };
    const readIterator = vi.fn(() => [wireHead][Symbol.iterator]());
    const readSnapshot = vi.fn(() => head);
    const unreadSnapshot = { ...snapshot, get head() { return readSnapshot(); } };
    for (const invalid of [undefined, null, 0]) {
      expect(expectErr(versioned.SnapshotReader.start(profile, unreadHead, invalid as unknown as versioned.SnapshotBudget), "budget shape")).toEqual({ kind: "InvalidSnapshotBudget", field: "budget" });
    }
    for (const value of [-1, 0.5, NaN, Infinity, Number.MAX_SAFE_INTEGER + 1]) {
      expect(expectErr(versioned.Replica.restore(profile, unreadHead, { [Symbol.iterator]: readIterator }, { items: value, bytes: 0 }), "invalid items")).toEqual({ kind: "InvalidSnapshotBudget", field: "items" });
      expect(expectErr(versioned.Replica.fromSnapshot(profile, unreadHead, unreadSnapshot, { items: 0, bytes: value }), "invalid bytes")).toEqual({ kind: "InvalidSnapshotBudget", field: "bytes" });
    }
    expect(readHead).not.toHaveBeenCalled();
    expect(readIterator).not.toHaveBeenCalled();
    expect(readSnapshot).not.toHaveBeenCalled();
  });

  it("checks the item limit before reading any entry of the refusing in-memory chunk", () => {
    const readEntry = vi.fn(() => entries[0]);
    const readHistory = vi.fn(() => history);
    const array = new Array<readonly [versioned.StateKey, Value]>(versioned.MAX_CHUNK_ENTRIES + 1);
    Object.defineProperty(array, 0, { get: readEntry });
    const result = versioned.Replica.fromSnapshot(profile, head, { head, entries: array, get history() { return readHistory(); } }, { ...exact, items: 0 });
    expect(expectErr(result, "first object chunk")).toEqual(exceeded("items", 0, 1024n));
    expect(readEntry).not.toHaveBeenCalled();
    expect(readHistory).not.toHaveBeenCalled();
    const byteResult = versioned.Replica.fromSnapshot(profile, head, { head, entries, get history() { return readHistory(); } }, { ...exact, bytes: 8 });
    expect(expectErr(byteResult, "state byte budget")).toEqual(exceeded("bytes", 8, 9n));
    expect(readHistory).not.toHaveBeenCalled();
  });

  it("keeps the budget as first read", () => {
    const original = { ...exact };
    const items = vi.fn(() => original.items);
    const bytes = vi.fn(() => original.bytes);
    const reader = headed({ get items() { return items(); }, get bytes() { return bytes(); } });
    original.items = 0;
    original.bytes = 0;
    const state = expectOk(reader.feed(stateChunk), "state still fits");
    const done = expectOk(state.feed(historyChunk), "history still fits");
    expect(expectOk(done.finish(), "finish").head).toEqual(head);
    expect(items).toHaveBeenCalledTimes(1);
    expect(bytes).toHaveBeenCalledTimes(1);
  });

  it("exposes entries only from a replica whose state and history roots both match", () => {
    const wrongState = [[entries[0][0], int(25n)], entries[1]] as const;
    const state = expectOk(headed(exact).feed({ kind: "state", entries: wrongState }), "well-formed state");
    const done = expectOk(state.feed(historyChunk), "well-formed history");
    for (const reader of [state, done]) {
      expect(Reflect.ownKeys(reader)).toEqual(["profile"]);
      expect(Reflect.ownKeys(Object.getPrototypeOf(reader) as object).filter((k) => k !== "constructor")).toEqual(["trusted", "feedBytes", "feed", "finish"]);
    }
    expect(expectErr(done.finish(), "wrong state at finish")).toEqual({ kind: "RootMismatch", component: "state", expected: { kind: "Digest", hex: hexOf(head.stateRoot) }, computed: hexOf(stateRoot(wrongState)) });
    const wrongHistory = [[history[0][0], head.stateRoot], history[1]] as const;
    const first = expectOk(headed(exact).feed(stateChunk), "correct state");
    const last = expectOk(first.feed({ kind: "history", versions: wrongHistory }), "history with the correct head entry");
    expect(expectErr(last.finish(), "wrong history at finish")).toEqual({ kind: "RootMismatch", component: "history", expected: { kind: "Digest", hex: hexOf(head.historyRoot) }, computed: hexOf(historyRoot(wrongHistory)) });
  });
});
