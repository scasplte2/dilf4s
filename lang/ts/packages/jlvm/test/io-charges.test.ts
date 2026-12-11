/**
 * Schedule v2's input and result charges as `docs/specs/jlvm.md` section 7 states them: the reference generates the
 * line from its own constants (`IoChargesSuite.scala`), so these agree with it and with the spec (Rust's
 * `io_charges.rs`).
 */
import { cbor, Value } from "@kd5ujc/dilf4s-core";
import { describe, expect, it } from "vitest";

import { DEFAULT_GAS_LIMIT, GAS_CAP, SCHEDULE_V2, type GasSchedule } from "../src/gas.js";
import { dataCharge, exponentCharge, IO_CHARGES_V2, parse, programCharge, rationalCharge, resultCharge, type IoCharges } from "../src/index.js";
import { run, type Ran } from "../src/machine.js";
import { compile } from "../src/node.js";
import { expectOk, readRepoFile } from "./vectors.js";

const BEGIN = "<!-- io-charges: generated from IoCharges.V2 by IoChargesGen; do not edit -->";
const END = "<!-- io-charges: end -->";

function render(io: IoCharges): string {
  const rates = (
    [
      ["programByte", io.programByte],
      ["dataByte", io.dataByte],
      ["inputRationalLimbs2", io.inputRationalLimbs2],
      ["literalExponent", io.literalExponent],
      ["resultByte", io.resultByte],
    ] as const
  )
    .map(([k, g]) => `\`${k}\` ${g.toString()}`)
    .join(", ");
  return [BEGIN, "", `Schedule v2, inputs and results: ${rates}.`, "", END].join("\n");
}

describe("schedule v2's input and result charges", () => {
  it("are the spec's", () => {
    const spec = readRepoFile("docs/specs/jlvm.md");
    const [b, e] = [spec.indexOf(BEGIN), spec.indexOf(END)];
    expect(b >= 0 && e > b, "jlvm.md has the io-charges markers").toBe(true);
    expect(spec.slice(b, e + END.length)).toBe(render(IO_CHARGES_V2));
  });

  it("are frozen", () => {
    expect(Object.isFrozen(IO_CHARGES_V2)).toBe(true);
  });

  it("charge a program and the data per byte, each at its own rate", () => {
    expect(programCharge(IO_CHARGES_V2, 0)).toBe(0);
    expect(programCharge(IO_CHARGES_V2, -1)).toBe(0);
    expect(programCharge(IO_CHARGES_V2, 4096)).toBe(208 * 4096);
    expect(programCharge(IO_CHARGES_V2, Number.MAX_SAFE_INTEGER)).toBe(GAS_CAP);
    expect(dataCharge(IO_CHARGES_V2, 0)).toBe(0);
    expect(dataCharge(IO_CHARGES_V2, -1)).toBe(0);
    expect(dataCharge(IO_CHARGES_V2, 4096)).toBe(49 * 4096);
    expect(dataCharge(IO_CHARGES_V2, Number.MAX_SAFE_INTEGER)).toBe(GAS_CAP);
  });

  it("charge a rational per squared limb: none for a head's part, a bignum's rounded up to whole limbs", () => {
    // [numerator bytes, denominator bytes, limbs]: a part of at most 8 bytes, in its head, counts 0 limbs; a bignum's
    // payload of 8k + 1 to 8k + 8 bytes k + 1 (at least 9 bytes, 2 limbs); a maximal rational's two 33,219-bit parts,
    // 4,153 bytes each, 520 each. Scala's and Rust's tests pin the same edges
    const edges: readonly (readonly [number, number, number])[] = [
      [0, 0, 8],
      [1, 0, 8],
      [2, 0, 8],
      [4, 0, 8],
      [8, 0, 8],
      [8, 8, 8],
      [9, 0, 10],
      [16, 0, 10],
      [17, 0, 11],
      [0, 9, 10],
      [8, 9, 10],
      [9, 16, 12],
      [16, 17, 13],
      [4152, 4152, 1046],
      [4153, 4153, 1048],
      [4160, 4160, 1048],
      [-1, -8, 8],
    ];
    for (const [n, d, limbs] of edges) {
      expect([n, d, rationalCharge(IO_CHARGES_V2, n, d)]).toEqual([n, d, 5 * limbs * limbs]);
    }
    expect(rationalCharge(IO_CHARGES_V2, Number.MAX_SAFE_INTEGER, Number.MAX_SAFE_INTEGER)).toBe(GAS_CAP);
  });

  it("charge literals per unit of exponent magnitude", () => {
    expect(exponentCharge(IO_CHARGES_V2, 503 * 9999)).toBe(6 * 503 * 9999);
    expect(exponentCharge(IO_CHARGES_V2, Number.MAX_SAFE_INTEGER)).toBe(GAS_CAP);
    expect(exponentCharge(IO_CHARGES_V2, -1)).toBe(0);
  });

  it("charge a result per byte of its encoding", () => {
    expect(resultCharge(IO_CHARGES_V2, 1)).toBe(27);
    expect(resultCharge(IO_CHARGES_V2, 165_000_000)).toBe(27 * 165_000_000);
    expect(resultCharge(IO_CHARGES_V2, Number.MAX_SAFE_INTEGER)).toBe(GAS_CAP);
    expect(resultCharge(IO_CHARGES_V2, -1)).toBe(0);
  });
});

describe("a schedule with input and result charges", () => {
  // the machine takes the result's charge; an evaluation takes the inputs' before it runs (reading.ts), so the machine
  // run here on schedule v2 differs from one on its operations alone by the result's charge only
  const withIo: GasSchedule = SCHEDULE_V2;
  const opsOnly: GasSchedule = { ...SCHEDULE_V2, io: undefined };
  const limit = DEFAULT_GAS_LIMIT;

  /** 60 texts, then `[acc, acc]` `doublings` times: shared, so cheap to build, and its encoding doubles each time. */
  function doubled(doublings: number): Value {
    const text = expectOk(Value.text("abcdefgh"), "a text");
    let acc: Value = expectOk(Value.array(Array.from({ length: 60 }, () => text)), "60 texts");
    for (let i = 0; i < doublings; i++) acc = expectOk(Value.array([acc, acc]), "a doubling");
    return acc;
  }

  function ran(program: string, data: Value, schedule: GasSchedule, gasLimit: number = limit): Ran {
    return run(schedule, expectOk(compile(expectOk(parse(program), program)), program), data, undefined, gasLimit, 0);
  }

  it("charges a result within the gas left per byte of its encoding", () => {
    const data = doubled(2);
    const [v1, v2] = [ran('{"var":""}', data, opsOnly), ran('{"var":""}', data, withIo)];
    const bytes = expectOk(cbor.encode(data), "the encoding").length;
    expect(v1.result).toEqual({ ok: true, value: data });
    expect(v2.result).toEqual({ ok: true, value: data });
    expect(v2.used).toBe(v1.used + 27 * bytes);
  });

  it("refuses a shared result the gas left cannot pay for as OutOfGas, one byte past it", () => {
    const data = doubled(12);
    const [v1, v2] = [ran('{"var":""}', data, opsOnly), ran('{"var":""}', data, withIo)];
    const payable = Math.floor((limit - v1.used) / 27);
    expect(v1.result).toEqual({ ok: true, value: data });
    expect(cbor.encodedLengthWithin(data, payable).ok).toBe(false);
    expect(v2.result).toEqual({ ok: false, error: { kind: "OutOfGas", required: v1.used + 27 * (payable + 1), available: limit } });
    expect(v2.used).toBe(limit);
  });

  it("passes a result the gas left pays for exactly, and refuses it with one gas less, measured from its length", () => {
    const data = doubled(2);
    const used = ran('{"var":""}', data, opsOnly).used;
    const bytes = expectOk(cbor.encode(data), "the encoding").length;
    expect(data.weight < BigInt(bytes)).toBe(true);
    const exact = ran('{"var":""}', data, withIo, used + 27 * bytes);
    const short = ran('{"var":""}', data, withIo, used + 27 * bytes - 1);
    expect(exact.result).toEqual({ ok: true, value: data });
    expect(exact.used).toBe(used + 27 * bytes);
    expect(short.result).toEqual({ ok: false, error: { kind: "OutOfGas", required: used + 27 * bytes, available: used + 27 * bytes - 1 } });
    expect(short.used).toBe(used + 27 * bytes - 1);
  });

  it("charges a failure nothing for its result", () => {
    const [v1, v2] = [ran('{"/":[1,0]}', Value.null, opsOnly), ran('{"/":[1,0]}', Value.null, withIo)];
    expect(v1.result.ok).toBe(false);
    expect(v2.result).toEqual(v1.result);
    expect(v2.used).toBe(v1.used);
  });
});
