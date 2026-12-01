import { describe, expect, it } from "vitest";

import { cbor, fromHex } from "../src/index.js";
import { expectOk } from "./vectors.js";

// the key's start, or, for a key that closes a container, where that container ends: canonical_encoding_v1.json's
// cborRejections pin the kind of the two container-key rows, and this the offset
describe("a map key that is not text", () => {
  it.each([
    ["a10101", 1],
    ["a18000", 1],
    ["a1810000", 3],
    ["a1a161610000", 5],
    ["a181810000", 4],
  ] as const)("CBOR %s is refused at offset %d, as in every language", (input, offset) => {
    const r = cbor.decode(expectOk(fromHex(input), "hex"));
    expect(r.ok ? "accepted" : r.error).toEqual({ kind: "Unsupported", offset, item: { kind: "NonTextKey" } });
  });
});
