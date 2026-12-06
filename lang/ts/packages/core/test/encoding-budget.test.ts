// The typed encoders' weight budget (docs/specs/canonical-encoding.md section 2): every node a model's value keeps is
// charged as it is built, so a value heavier than the budget is refused as `TooLarge`, its limit the budget as applied,
// before more than the budget is built. The default is the proof weight, 2^24; a caller gives its own. Every refusal is
// compared whole.
import { describe, expect, it } from "vitest";
import { cbor, codec, MapValue, models, NullValue } from "../src/index.js";
import { expectOk } from "./vectors.js";

const tooLarge = (limit: number) => ({ ok: false, error: { kind: "TooLarge", limit } });
const DEFAULT = Number(codec.DEFAULT_ENCODING_WEIGHT);

describe("the encoding budget", () => {
  it("defaults to the proof weight, and a value at it encodes", () => {
    expect(codec.DEFAULT_ENCODING_WEIGHT).toBe(BigInt(models.limits.MAX_PROOF_WEIGHT));
    expect(codec.DEFAULT_ENCODING_WEIGHT).toBe(2n ** 24n);
    // a byte string weighs its length and one
    const at = expectOk(codec.bytes.encode(new Uint8Array(DEFAULT - 1)), "at the budget");
    expect(at.weight).toBe(codec.DEFAULT_ENCODING_WEIGHT);
    expect(codec.bytes.encode(new Uint8Array(DEFAULT)), "one past it").toStrictEqual(tooLarge(DEFAULT));
    expect(expectOk(codec.encodeWithin(codec.bytes, new Uint8Array(DEFAULT), codec.DEFAULT_ENCODING_WEIGHT + 1n), "a larger budget").weight).toBe(codec.DEFAULT_ENCODING_WEIGHT + 1n);
  });

  it("charges a caller's budget the value's weight exactly", () => {
    const M = models.merkle.MerkleInclusion;
    const model = { index: 3n, size: 9n, path: [1, 2, 3, 4].map(() => new Uint8Array(32).fill(7)) };
    const value = expectOk(M.encode(model), "the model");
    const w = value.weight;
    expect(cbor.encode(expectOk(codec.encodeWithin(M, model, w), "within its weight")), "within its weight").toStrictEqual(cbor.encode(value));
    expect(codec.encodeWithin(M, model, w - 1n), "within one less").toStrictEqual(tooLarge(Number(w - 1n)));
    expect(codec.encodeWithin(M, model, 0n), "within 0").toStrictEqual(tooLarge(0));
    expect(codec.encodeWithin(M, model, -5n), "a negative budget is 0").toStrictEqual(tooLarge(0));
    // no encoding is shorter than its weight, so its length is a budget it fits
    const bytes = expectOk(codec.toCbor(M, model), "its encoding");
    const n = bytes.length;
    expect(n).toBeGreaterThanOrEqual(Number(w));
    expect(expectOk(codec.toCborWithin(M, model, n), "within its length")).toStrictEqual(bytes);
    expect(codec.toCborWithin(M, model, n - 1), "one short").toStrictEqual(tooLarge(n - 1));
    expect(codec.toCborWithin(M, model, 0), "a limit of 0").toStrictEqual(tooLarge(0));
  });

  it("refuses a budget or a limit not of its type as the codec's misuse or the argument's type, before the value", () => {
    expect(codec.encodeWithin(codec.bytes, new Uint8Array(1), 5 as unknown as bigint)).toStrictEqual({
      ok: false,
      error: { kind: "TypeMismatch", reason: { kind: "Misuse", misuse: "weightBudget" } },
    });
    expect(codec.toCborWithin(codec.bytes, new Uint8Array(1), 5n as unknown as number)).toStrictEqual({
      ok: false,
      error: { kind: "TypeMismatch", reason: { kind: "ArgumentType", expected: "number", position: 2 } },
    });
  });

  it("applies a budget past the ceiling as the ceiling, refusing an array longer than it before any element", () => {
    const unbounded = codec.vector(codec.literalText("x"), 0, null);
    // a sparse array holds no elements: refused from its length, none read
    const past = new Array<"x">(cbor.MAX_ENCODED_BYTES + 10);
    expect(codec.encodeWithin(unbounded, past, BigInt(cbor.MAX_ENCODED_BYTES) + 10n), "the ceiling").toStrictEqual(tooLarge(cbor.MAX_ENCODED_BYTES));
    expect(unbounded.encode(past), "the default").toStrictEqual(tooLarge(DEFAULT));
  });

  it("charges a map's dropped nulls to an allowance of the budget or the default, whichever is larger", () => {
    const map = codec.textMap(codec.any);
    const empty = expectOk(MapValue.of([]), "the empty map");
    const one = new Map([["k", NullValue.instance]]);
    expect(cbor.encode(expectOk(codec.encodeWithin(map, one, 1n), "a budget of 1")), "a budget of 1").toStrictEqual(cbor.encode(empty));
    const long = new Map([["k".repeat(DEFAULT), NullValue.instance]]);
    // the key's length, its node and the null's: 2^24 + 2, past an allowance of 2^24
    expect(codec.encodeWithin(map, long, 1n), "the default allowance").toStrictEqual(tooLarge(DEFAULT));
    expect(cbor.encode(expectOk(codec.encodeWithin(map, long, 2n ** 25n), "a larger budget's")), "a larger budget's").toStrictEqual(cbor.encode(empty));
  });

  it("charges a text once before its content, and a byte string after its size", () => {
    const hex = codec.sizedMatching("([0-9a-f]{2})*", 0, null);
    expect(expectOk(codec.encodeWithin(hex, "ab", 3n), "a sized pattern's text, charged once").weight).toBe(3n);
    expect(codec.encodeWithin(hex, "ab", 2n), "past it").toStrictEqual(tooLarge(2));
    expect(codec.encodeWithin(codec.matching("([0-9a-f]{2})*"), "zz", 2n), "before the pattern").toStrictEqual(tooLarge(2));
    expect(codec.encodeWithin(codec.sizedText(0, 1), "zz", 2n), "before the length").toStrictEqual(tooLarge(2));
    expect(codec.encodeWithin(codec.sizedBytes(0, 1), new Uint8Array(5), 2n), "the size before the budget").toStrictEqual({
      ok: false,
      error: { kind: "TypeMismatch", reason: { kind: "ByteLength", actual: 5n, lower: 0, upper: 1 } },
    });
    expect(codec.encodeWithin(codec.sizedBytes(0, null), new Uint8Array(5), 5n), "then the budget").toStrictEqual(tooLarge(5));
  });

  it("passes on a budget refusal a hand-made codec gives, as a TooLarge of its limit", () => {
    const passing = codec.leaf<string>(
      () => ({ ok: false, error: { kind: "TooLarge", limit: 7 } }),
      (v) => codec.text.decode(v),
    );
    expect(codec.vector(passing, 0, null).encode(["a"])).toStrictEqual(tooLarge(7));
    const odd = codec.leaf<string>(
      () => ({ ok: false, error: { kind: "TooLarge", limit: -1 } }),
      (v) => codec.text.decode(v),
    );
    expect(odd.encode("a")).toStrictEqual({ ok: false, error: { kind: "TypeMismatch", reason: { kind: "Misuse", misuse: "notAResult" } } });
  });
});
