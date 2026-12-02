import { describe, expect, it } from "vitest";

import { codec, describeFailure, json, MapValue, models, Preview, Value, type DecodeFailure, type Result } from "../src/index.js";
import type { Codec } from "../src/codec.js";
import { boolValue, expectOk, int } from "./vectors.js";

const { CanonicalError, DecodeReason, DecodeRefusal, IntegerBound } = models.codecErrors;

/** `x` through canonical CBOR and back, and through canonical JSON and back: each the same value. */
function roundTrips<T>(c: Codec<T>, x: T): void {
  const v = expectOk(c.encode(x), "encodes");
  expect(expectOk(codec.fromCbor(c, expectOk(codec.toCbor(c, x), "CBOR")), "from CBOR"), "CBOR").toEqual(x);
  expect(expectOk(codec.fromJson(c, expectOk(json.renderWithin(v, 1 << 20), "JSON")), "from JSON"), "JSON").toEqual(x);
}

const text = (s: string): Value => expectOk(Value.text(s), "text");
const map = (entries: readonly (readonly [string, Value])[]): Value => expectOk(MapValue.of(entries), "a map");
const refusal = (path: readonly string[], reason: unknown): unknown => ({ ok: false, error: { path: path.map((p) => Preview.of(p)), reason } });
const shown = <T>(r: Result<T, DecodeFailure>): string => (r.ok ? "accepted" : describeFailure(r.error));

describe("an error family's codec is a map of its kind and that kind's fields", () => {
  it("round trips a family's kinds: a preview, a nested family, optional fields absent and present", () => {
    roundTrips(CanonicalError, { kind: "DuplicateKey", key: Preview.of("k".repeat(40)) });
    roundTrips(CanonicalError, { kind: "UnpairedSurrogate" });
    roundTrips(CanonicalError, { kind: "InvalidNumber", length: 5, offset: 2, bound: { kind: "Digits", digits: 50, limit: 40 } });
    roundTrips(CanonicalError, { kind: "InvalidNumber" });
    roundTrips(IntegerBound, { kind: "Exact", value: -(1n << 128n) });
    roundTrips(IntegerBound, { kind: "Wide", negative: true, bits: 200 });
    roundTrips(DecodeReason, { kind: "ExpectedType", expected: ["map", "text"], actual: "bool" });
    roundTrips(DecodeRefusal, {
      kind: "Decode",
      reason: { kind: "IntegerRange", bits: 70, upper: { kind: "Exact", value: (1n << 64n) - 1n } },
      path: [
        { kind: "Key", key: Preview.of("list") },
        { kind: "Index", index: 3 },
      ],
      depth: 2,
    });
  });

  it("writes the kind under \"kind\" and leaves an absent optional field out", () => {
    const v = expectOk(CanonicalError.encode({ kind: "InvalidNumber", length: 5 }), "encodes");
    expect(v).toEqual(map([["kind", text("InvalidNumber")], ["length", int(5n)]]));
    expect(expectOk(IntegerBound.encode({ kind: "Wide", negative: false, bits: 129 }), "encodes")).toEqual(
      map([["kind", text("Wide")], ["negative", boolValue(false)], ["bits", int(129n)]]),
    );
  });

  it("decodes cheapest first: a map, a kind, a text, one of the kinds, then the kind's keys and fields", () => {
    expect(IntegerBound.decode(int(1n)), "not a map").toEqual(refusal([], { kind: "ExpectedType", expected: ["map"], actual: "int" }));
    expect(IntegerBound.decode(map([["value", int(1n)]])), "no kind").toEqual(refusal([], { kind: "MissingKey", key: Preview.of("kind") }));
    expect(IntegerBound.decode(map([["kind", int(1n)]])), "a kind that is not text").toEqual(refusal(["kind"], { kind: "ExpectedType", expected: ["text"], actual: "int" }));
    expect(IntegerBound.decode(map([["kind", text("Huge")]])), "no such kind").toEqual(refusal(["kind"], { kind: "UnknownTextAlternative", actual: Preview.of("Huge") }));
    expect(IntegerBound.decode(map([["kind", text("Huge")], ["zzz", int(1n)]])), "no such kind, and a key no kind allows").toEqual(
      refusal(["kind"], { kind: "UnknownTextAlternative", actual: Preview.of("Huge") }),
    );
    expect(IntegerBound.decode(map([["kind", text("Exact")], ["bits", int(1n)], ["zzz", int(1n)]])), "keys outside the kind").toEqual(
      refusal([], { kind: "UnknownKeys", count: 2, first: Preview.of("zzz") }),
    );
    expect(IntegerBound.decode(map([["kind", text("Wide")], ["bits", int(1n)]])), "a missing field").toEqual(refusal([], { kind: "MissingKey", key: Preview.of("negative") }));
    expect(IntegerBound.decode(map([["kind", text("Wide")], ["negative", int(1n)], ["bits", int(1n)]])), "a field of the wrong type").toEqual(
      refusal(["negative"], { kind: "ExpectedType", expected: ["bool"], actual: "int" }),
    );
    expect(shown(IntegerBound.decode(map([["kind", text("Huge")]]))), "its presentation").toBe('kind: "Huge" (UTF-8 length 4) is not an alternative');
  });

  it("a nested family's refusal is placed under its key", () => {
    const nested = map([["kind", text("InvalidNumber")], ["bound", map([["kind", text("Digits")], ["digits", int(1n)]])]]);
    expect(CanonicalError.decode(nested)).toEqual(refusal(["bound"], { kind: "MissingKey", key: Preview.of("limit") }));
  });

  it("encoding takes the case of a value's kind, and refuses a value of no kind", () => {
    const bad = (x: unknown): models.codecErrors.IntegerBound => x as models.codecErrors.IntegerBound;
    const none = { ok: false, error: { kind: "TypeMismatch", reason: "no alternative of IntegerBound fits" } };
    expect(IntegerBound.encode(bad({ kind: "Huge" }))).toEqual(none);
    expect(IntegerBound.encode(bad(null))).toEqual(none);
    expect(IntegerBound.encode(bad("Exact"))).toEqual(none);
    expect(IntegerBound.encode(bad({ kind: "Exact", value: 1 })), "a field of the wrong type").toEqual({ ok: false, error: { kind: "TypeMismatch", reason: "expected a bigint" } });
    let reads = 0;
    const counted = { get kind(): string {
      reads++;
      return "Exact";
    }, value: 1n };
    expect(expectOk(IntegerBound.encode(bad(counted)), "encodes")).toEqual(map([["kind", text("Exact")], ["value", int(1n)]]));
    expect(reads, "the kind read to choose the case, then written by its record").toBe(2);
  });

  it("a family's cases that are not an object of codecs make a codec refusing everything", () => {
    const broken = codec.family<{ readonly kind: "A" }>("F", null as unknown as codec.FamilyCases<{ readonly kind: "A" }>);
    expect(broken.encode({ kind: "A" })).toEqual({ ok: false, error: { kind: "TypeMismatch", reason: "the schema's family cases are not an object of codecs" } });
    expect(broken.decode(map([["kind", text("A")]]))).toEqual(refusal([], { kind: "CodecMisuse", misuse: "schemaCases" }));
    const unnamed = codec.family<{ readonly kind: "A" }>(5 as unknown as string, { A: codec.record({ kind: codec.required("kind", codec.literalText("A")) }) });
    expect(unnamed.decode(map([["kind", text("A")]]))).toEqual(refusal([], { kind: "CodecMisuse", misuse: "schemaName" }));
  });
});

describe("an error's integer is a number, decoded only as far as 2^53 - 1", () => {
  const n = codec.safeInteger(0n, 9223372036854775807n);
  const top = BigInt(Number.MAX_SAFE_INTEGER);

  it("decodes up to 2^53 - 1 and refuses past it with the clamped range", () => {
    expect(n.decode(int(top))).toEqual({ ok: true, value: Number.MAX_SAFE_INTEGER });
    expect(n.decode(int(top + 1n))).toEqual(
      refusal([], { kind: "IntegerRange", bits: 54, lower: { kind: "Exact", value: 0n }, upper: { kind: "Exact", value: top } }),
    );
    expect(n.decode(int(-1n))).toEqual(refusal([], { kind: "IntegerRange", bits: 0, lower: { kind: "Exact", value: 0n }, upper: { kind: "Exact", value: top } }));
    expect(codec.safeInteger(-5n, 5n).decode(int(-5n))).toEqual({ ok: true, value: -5 });
    expect(n.decode(text("1"))).toEqual(refusal([], { kind: "ExpectedType", expected: ["int"], actual: "text" }));
  });

  it("encodes a safe integer within the range, and nothing else", () => {
    expect(n.encode(Number.MAX_SAFE_INTEGER)).toEqual({ ok: true, value: int(top) });
    expect(n.encode(1.5)).toEqual({ ok: false, error: { kind: "TypeMismatch", reason: "expected a safe integer" } });
    expect(n.encode(2 ** 53)).toEqual({ ok: false, error: { kind: "TypeMismatch", reason: "expected a safe integer" } });
    expect(n.encode(-1)).toEqual({ ok: false, error: { kind: "TypeMismatch", reason: `integer of 0 bits outside 0..${top.toString()}` } });
  });
});

describe("a preview is decoded only as Preview.of could have built it", () => {
  const fields = (head: string, length: bigint): Value => map([["head", text(head)], ["length", int(length)]]);
  const invalid = (refusal: string): unknown => ({ ok: false, error: { path: [], reason: { kind: "InvalidPreview", refusal } } });
  const a32 = "a".repeat(32);

  it("accepts a whole short text, a cut head of 32 code points, and round trips Preview.of", () => {
    expect(codec.preview.decode(fields("abc", 3n))).toEqual({ ok: true, value: Preview.of("abc") });
    expect(codec.preview.decode(fields(a32, 33n))).toEqual({ ok: true, value: Preview.of("a".repeat(33)) });
    expect(codec.preview.decode(fields(a32, 32n))).toEqual({ ok: true, value: Preview.of(a32) });
    expect(codec.preview.decode(fields("", 0n))).toEqual({ ok: true, value: Preview.of("") });
    const emoji = "\u{1f600}".repeat(32);
    expect(codec.preview.decode(fields(emoji, 1000n))).toEqual({ ok: true, value: Preview.of("\u{1f600}".repeat(250)) });
    for (const s of ["", "abc", "\ud800x", "é".repeat(40), "x".repeat(1 << 20)]) {
      const p = Preview.of(s);
      expect(expectOk(codec.preview.decode(expectOk(codec.preview.encode(p), "encodes")), "decodes"), JSON.stringify(s.slice(0, 8))).toEqual(p);
    }
  });

  it("refuses a head of more than 32 code points first, then a length below the head, then a head not full", () => {
    expect(codec.preview.decode(fields("a".repeat(33), 1n)), "too long, and a short length").toEqual(invalid("headTooLong"));
    expect(codec.preview.decode(fields("\u{1f600}".repeat(33), 200n))).toEqual(invalid("headTooLong"));
    expect(codec.preview.decode(fields("abc", 2n))).toEqual(invalid("lengthBelowHead"));
    expect(codec.preview.decode(fields(a32, 31n))).toEqual(invalid("lengthBelowHead"));
    expect(codec.preview.decode(fields("abc", 4n))).toEqual(invalid("headNotFull"));
    expect(shown(codec.preview.decode(fields("abc", 4n))), "its presentation").toBe("<root>: not a preview: headNotFull");
  });

  it("reads its fields as a record does, its length at most 2^53 - 1", () => {
    expect(codec.preview.decode(map([["head", text("a")]]))).toEqual(refusal([], { kind: "MissingKey", key: Preview.of("length") }));
    expect(codec.preview.decode(map([["length", int(1n)]]))).toEqual(refusal([], { kind: "MissingKey", key: Preview.of("head") }));
    expect(codec.preview.decode(map([["head", int(1n)], ["length", int(1n)]]))).toEqual(refusal(["head"], { kind: "ExpectedType", expected: ["text"], actual: "int" }));
    expect(codec.preview.decode(map([["head", text("a")], ["length", int(1n)], ["x", int(1n)]]))).toEqual(refusal([], { kind: "UnknownKeys", count: 1, first: Preview.of("x") }));
    const top = BigInt(Number.MAX_SAFE_INTEGER);
    expect(codec.preview.decode(fields(a32, top + 1n))).toEqual(
      refusal(["length"], { kind: "IntegerRange", bits: 54, lower: { kind: "Exact", value: 0n }, upper: { kind: "Exact", value: top } }),
    );
    expect(codec.preview.decode(int(1n))).toEqual(refusal([], { kind: "ExpectedType", expected: ["map"], actual: "int" }));
    expect(codec.preview.encode("abc" as unknown as Preview)).toEqual({ ok: false, error: { kind: "TypeMismatch", reason: "expected a Preview" } });
  });
});

describe("decode failures carry typed reasons", () => {
  it("a generated enumeration names itself and the integer's bit length", () => {
    expect(models.trie.TrieChildren.decode(int(99n))).toEqual(refusal([], { kind: "UnknownEnumInteger", enumName: Preview.of("TrieChildren"), actualBits: 7 }));
  });

  it("a hand-made codec's refusal with a string reason is a misused codec", () => {
    const strung = codec.leaf<string>(
      (s) => codec.text.encode(s),
      () => ({ ok: false, error: { path: [], reason: "a string reason" } }) as unknown as Result<string, DecodeFailure>,
    );
    expect(strung.decode(text("a"))).toEqual(refusal([], { kind: "CodecMisuse", misuse: "notAResult" }));
    expect(codec.vector(strung, 0, null).decode(expectOk(Value.array([text("a")]), "an array"))).toEqual(refusal(["[0]"], { kind: "CodecMisuse", misuse: "notAResult" }));
  });

  it("a weight past the budget is OverWeight with the budget", () => {
    expect(codec.decodeWithin(codec.any, expectOk(Value.array([int(1n)]), "an array"), 1n)).toEqual(refusal([], { kind: "OverWeight", limit: 1n }));
  });

  it("each schema check names its typed reason", () => {
    const r = codec.record<{ readonly a: bigint }>({ a: codec.required("a", codec.uint) });
    expect(r.decode(map([]))).toEqual(refusal([], { kind: "MissingKey", key: Preview.of("a") }));
    expect(codec.sizedBytes(2, 3).decode(expectOk(Value.bytes(Uint8Array.of(1)), "bytes"))).toEqual(refusal([], { kind: "ByteLength", actual: 1, lower: 2, upper: 3 }));
    expect(codec.sizedText(2, null).decode(text("é")), "two UTF-8 bytes").toEqual({ ok: true, value: "é" });
    expect(codec.sizedText(3, null).decode(text("é"))).toEqual(refusal([], { kind: "TextLength", actual: 2, lower: 3 }));
    expect(codec.vector(codec.uint, 2, 2).decode(expectOk(Value.array([]), "an array"))).toEqual(refusal([], { kind: "ArrayLength", actual: 0, lower: 2, upper: 2 }));
    expect(codec.matching("0|[1-9][0-9]*").decode(text("01"))).toEqual(refusal([], { kind: "PatternMismatch", pattern: "0|[1-9][0-9]*", actual: Preview.of("01") }));
    expect(codec.literalText("x").decode(text("y"))).toEqual(refusal([], { kind: "TextLiteral", expected: Preview.of("x"), actual: Preview.of("y") }));
    expect(codec.selectAlternative(map([["a", int(1n)]]), [[["b"], ["b"]]], [])).toEqual(refusal([], { kind: "NoMapAlternative", keys: 1 }));
    expect(codec.selectAlternative(text("c"), [], ["a"])).toEqual(refusal([], { kind: "UnknownTextAlternative", actual: Preview.of("c") }));
  });
});
