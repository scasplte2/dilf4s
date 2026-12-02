import { describe, expect, it } from "vitest";

import { codec, describeFailure, MAX_INTEGER_BITS, Preview } from "../src/index.js";
import { int } from "./vectors.js";

// a refused integer is named by its size: its digits would be work no caller pays for
describe("integer range refusals", () => {
  const huge = 1n << 1_000_000n;
  // the widest integer a value holds
  const widest = int((1n << BigInt(MAX_INTEGER_BITS)) - 1n);
  const uint = codec.intRange(0n, (1n << 64n) - 1n);

  it("decoding names the bit length", () => {
    const refused = uint.decode(widest);
    expect(refused).toEqual({
      ok: false,
      error: { path: [], reason: { kind: "IntegerRange", bits: 33219, lower: { kind: "Exact", value: 0n }, upper: { kind: "Exact", value: (1n << 64n) - 1n } } },
    });
    expect(refused.ok ? "" : describeFailure(refused.error), "its presentation").toBe("<root>: integer of 33219 bits outside 0..18446744073709551615");
    // an end past 128 bits is held by its sign and bit length (Java's for a negative: -2^200 has 200)
    const wide = codec.intRange(-(1n << 200n), 1n << 200n);
    expect(wide.decode(widest)).toEqual({
      ok: false,
      error: { path: [], reason: { kind: "IntegerRange", bits: 33219, lower: { kind: "Wide", negative: true, bits: 200 }, upper: { kind: "Wide", negative: false, bits: 201 } } },
    });
    expect(codec.intRange(null, 5n).decode(widest)).toEqual({ ok: false, error: { path: [], reason: { kind: "IntegerRange", bits: 33219, upper: { kind: "Exact", value: 5n } } } });
  });

  it("encoding names the bit length, Java's for negatives", () => {
    expect(uint.encode(-(1n << 63n))).toMatchObject({ ok: false, error: { kind: "TypeMismatch", reason: "integer of 63 bits outside 0..18446744073709551615" } });
    expect(uint.encode(huge)).toMatchObject({ ok: false, error: { reason: "integer of 1000001 bits outside 0..18446744073709551615" } });
  });

  it("literals and enums name the bit length", () => {
    expect(codec.literalInt(7n).decode(widest)).toEqual({ ok: false, error: { path: [], reason: { kind: "IntegerLiteral", expected: { kind: "Exact", value: 7n }, actualBits: 33219 } } });
    const children = codec.intEnum("TrieChildren", [["Left", 1n]] as const);
    const refused = children.decode(widest);
    expect(refused).toEqual({ ok: false, error: { path: [], reason: { kind: "UnknownEnumInteger", enumName: Preview.of("TrieChildren"), actualBits: 33219 } } });
    expect(refused.ok ? "" : describeFailure(refused.error), "its presentation").toBe("<root>: an integer of 33219 bits is not a TrieChildren");
  });
});
