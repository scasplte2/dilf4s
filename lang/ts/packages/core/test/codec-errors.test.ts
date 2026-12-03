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

  it("encoding names the bit length, Java's for negatives, and the range's ends as decoding holds them", () => {
    const ends = { lower: { kind: "Exact", value: 0n }, upper: { kind: "Exact", value: (1n << 64n) - 1n } } as const;
    expect(uint.encode(-(1n << 63n))).toStrictEqual({ ok: false, error: { kind: "TypeMismatch", reason: { kind: "IntegerRange", bits: 63, ...ends } } });
    expect(uint.encode(huge)).toStrictEqual({ ok: false, error: { kind: "TypeMismatch", reason: { kind: "IntegerRange", bits: 1000001, ...ends } } });
    // an end past 128 bits by its sign and bit length, an unbounded end absent
    const wide = codec.intRange(-(1n << 200n), null);
    expect(wide.encode(-(1n << 201n))).toStrictEqual({ ok: false, error: { kind: "TypeMismatch", reason: { kind: "IntegerRange", bits: 201, lower: { kind: "Wide", negative: true, bits: 200 } } } });
    const below = codec.intRange(null, -(1n << 129n));
    expect(below.encode(0n)).toStrictEqual({ ok: false, error: { kind: "TypeMismatch", reason: { kind: "IntegerRange", bits: 0, upper: { kind: "Wide", negative: true, bits: 129 } } } });
    // what is not a bigint is a part of the value not of the codec's host type
    expect(uint.encode(1 as never)).toStrictEqual({ ok: false, error: { kind: "TypeMismatch", reason: { kind: "ValueType", expected: "integer" } } });
  });

  it("an integer literal names the literal and the integer's bit length; a non-bigint, the host type", () => {
    const seven = codec.literalInt(7n);
    expect(seven.encode(8n as never)).toStrictEqual({ ok: false, error: { kind: "TypeMismatch", reason: { kind: "IntegerLiteral", expected: { kind: "Exact", value: 7n }, actualBits: 4 } } });
    const wideLiteral = codec.literalInt(1n << 300n);
    expect(wideLiteral.encode(-1n as never)).toStrictEqual({ ok: false, error: { kind: "TypeMismatch", reason: { kind: "IntegerLiteral", expected: { kind: "Wide", negative: false, bits: 301 }, actualBits: 0 } } });
    expect(seven.encode(7 as never)).toStrictEqual({ ok: false, error: { kind: "TypeMismatch", reason: { kind: "ValueType", expected: "integer" } } });
  });

  it("literals and enums name the bit length", () => {
    expect(codec.literalInt(7n).decode(widest)).toEqual({ ok: false, error: { path: [], reason: { kind: "IntegerLiteral", expected: { kind: "Exact", value: 7n }, actualBits: 33219 } } });
    const children = codec.intEnum("TrieChildren", [["Left", 1n]] as const);
    const refused = children.decode(widest);
    expect(refused).toEqual({ ok: false, error: { path: [], reason: { kind: "UnknownEnumInteger", enumName: Preview.of("TrieChildren"), actualBits: 33219 } } });
    expect(refused.ok ? "" : describeFailure(refused.error), "its presentation").toBe("<root>: an integer of 33219 bits is not a TrieChildren");
  });
});
