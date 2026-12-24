/** The repository's own programs, exactly counted, and the walk held to the parser's own tree. */
import { readdirSync, readFileSync } from "node:fs";

import { json } from "@kd5ujc/dilf4s-core";
import { compile, parse } from "@kd5ujc/dilf4s-jlvm";
import { describe, expect, it } from "vitest";

import { bothReads, repository, reviewed } from "./support.ts";

const programs = `${repository}lang/scala/jlvm/src/test/resources/programs/`;

/** The reads of the data each file's callbacks keep, by file: all meant for the data. */
const KEPT: Readonly<Record<string, number>> = {
  "ottochain/ottochain/e2e-test/examples/staked-oracle-pool/definition.json": 4,
  "ottochain/sdk/src/apps/compute/state-machines/computeRule110Def.json": 15,
  "ottochain/sdk/src/apps/corporate/state-machines/corpBoardDef.json": 14,
  "ottochain/sdk/src/apps/corporate/state-machines/corpEntityDef.json": 11,
  "ottochain/sdk/src/apps/corporate/state-machines/corpSecuritiesDef.json": 2,
  "ottochain/sdk/src/apps/corporate/state-machines/corpShareholdersDef.json": 5,
  "ottochain/sdk/src/apps/governance/state-machines/daoMultisigDef.json": 2,
  "ottochain/sdk/src/apps/governance/state-machines/daoReputationDef.json": 5,
  "ottochain/sdk/src/apps/governance/state-machines/daoTokenDef.json": 2,
  "ottochain/sdk/src/apps/governance/state-machines/govSimpleDef.json": 3,
  "ottochain/sdk/src/apps/markets/state-machines/marketCrowdfundDef.json": 3,
  "ottochain/sdk/src/apps/markets/state-machines/marketGroupBuyDef.json": 4,
  "ottochain/sdk/src/apps/markets/state-machines/marketPredictionDef.json": 6,
  "ottochain/sdk/src/apps/privacy/state-machines/mixerDdhRingDef.json": 2,
  "ottochain/sdk/src/apps/privacy/state-machines/notePoolDef.json": 3,
  "ottochain/sdk/src/apps/staked-pool/state-machines/makeOraclePoolDef.json": 14,
  "ottochain/sdk/src/apps/staked-pool/state-machines/stakedPoolOracleDef.json": 21,
  "ottochain/sdk/src/privacy/shieldedSealedBidDef.json": 1,
};

describe("this repository's programs", () => {
  const files = readdirSync(programs, { recursive: true, encoding: "utf8" }).filter((f) => f.endsWith(".json"));
  const reviews = files.map((f) => [f, reviewed(readFileSync(programs + f, "utf8"))] as const);

  it("132 files, none refused, keep 117 reads in callbacks, 15 of them computed", () => {
    expect(files.length).toBe(132);
    expect(reviews.flatMap(([, r]) => r.refusals)).toEqual([]);
    expect(Object.fromEntries(reviews.filter(([, r]) => r.sites.length > 0).map(([f, r]) => [f, r.sites.length]))).toEqual(KEPT);
    const kinds = reviews.flatMap(([, r]) => r.sites.map((s) => s.read.kind));
    expect([kinds.length, kinds.filter((k) => k === "Path").length, kinds.filter((k) => k === "ComputedPath").length]).toEqual([117, 102, 15]);
  });
});

describe("the shared vectors' programs", () => {
  const texts = [...new Set((JSON.parse(readFileSync(`${repository}shared/vectors/jlvm_v7.json`, "utf8")) as { readonly cases: readonly { readonly program: string }[] }).cases.map((c) => c.program))];
  const read = texts.filter((t) => json.parse(t).ok);

  it("a program is refused here exactly when the JLVM refuses it", { timeout: 60_000 }, () => {
    const refused = (t: string): boolean => {
      const p = parse(t);
      return !p.ok || !compile(p.value).ok;
    };
    expect(read.filter((t) => reviewed(t).refusals.length > 0 !== refused(t))).toEqual([]);
    expect([texts.length, read.length, read.filter(refused).length]).toEqual([1298, 1277, 100]);
    // text that is not JSON the JLVM reads is refused whole, by both
    expect(texts.filter((t) => !json.parse(t).ok && parse(t).ok)).toEqual([]);
  });

  it("the reads listed are those of the parser's tree", { timeout: 60_000 }, () => {
    const compared = read.flatMap((t) => (parse(t).ok ? [bothReads(t)] : []));
    for (const { walk, tree } of compared) expect(walk).toEqual(tree);
    expect([compared.length, compared.flatMap((c) => c.walk).length]).toEqual([1222, 69]);
  });
});
