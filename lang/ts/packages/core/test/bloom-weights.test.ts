import { afterEach, describe, expect, it, vi } from "vitest";

import type { encodeIntoWithin as EncodeIntoWithin } from "../src/cbor.js";
import { BloomFilter, cbor, Value } from "../src/index.js";
import { expectOk } from "./vectors.js";

// a value is hashed by one encodeIntoWithin of it, which this file's cbor module notes
const encodeIntoWithin = vi.hoisted(() => vi.fn<typeof EncodeIntoWithin>());
vi.mock(import("../src/cbor.js"), async (original) => {
  const m = await original();
  encodeIntoWithin.mockImplementation(m.encodeIntoWithin);
  return { ...m, encodeIntoWithin };
});

// Every value's cached weight is checked before any value is hashed (conformance.md section 4). Work is counted, never
// timed.
describe("a filter's values", () => {
  afterEach(() => {
    encodeIntoWithin.mockClear();
  });

  const chunk = expectOk(Value.bytes(new Uint8Array(1 << 20)), "a MiB");
  // 2048 references to one MiB: a value of 2 GiB, past the limit, built in a few KiB
  const heavy = expectOk(Value.array(Array.from({ length: 2048 }, () => chunk)), "2 GiB, shared");
  const ledger = BloomFilter.ledger();

  it("refuses a later value past the limit before it hashes an earlier one", () => {
    expect(ledger.addValues([chunk, heavy])).toStrictEqual({ ok: false, error: { kind: "TooLarge", limit: BigInt(cbor.MAX_ENCODED_BYTES) } });
    expect(encodeIntoWithin).not.toHaveBeenCalled();
  });

  it("hashes each value once all are within it", () => {
    expectOk(ledger.addValues([chunk, Value.null]), "two values");
    expect(encodeIntoWithin).toHaveBeenCalledTimes(2);
  });
});
