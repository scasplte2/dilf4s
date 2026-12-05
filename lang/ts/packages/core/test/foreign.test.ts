/**
 * The one sanctioned catch: `attempt` gives a foreign call's value, or what it threw under the call's closed tag, kept
 * whole; `keepThrown` keeps that beside a refusal by the refusal's identity, and `thrownCause` gives it back, reading
 * nothing of the refusal.
 */
import { describe, expect, it } from "vitest";

import { thrownCause, type Thrown } from "../src/index.js";
import { attempt, keepThrown } from "../src/internal.js";

describe("attempt", () => {
  it("gives the call's value, with or without an argument", () => {
    expect(attempt("arrayIsArray", Array.isArray, [])).toStrictEqual({ ok: true, value: true });
    expect(attempt("jsonParse", () => JSON.parse("[1]") as unknown)).toStrictEqual({ ok: true, value: [1] });
  });

  it("gives what the call threw under its tag, kept whole and frozen, never its text", () => {
    const r = attempt("jsonParse", (t: string): unknown => JSON.parse(t), "{");
    expect(r.ok).toBe(false);
    const thrown = r.ok ? undefined : r.error;
    expect(thrown === undefined ? undefined : Object.keys(thrown), "a tag and what was thrown").toEqual(["call", "thrown"]);
    expect(thrown?.call).toBe("jsonParse");
    expect(thrown?.thrown).toBeInstanceOf(SyntaxError);
    expect(Object.isFrozen(thrown)).toBe(true);
    const revoked = Proxy.revocable([], {});
    revoked.revoke();
    const intrinsic = attempt("arrayIsArray", Array.isArray, revoked.proxy);
    expect(intrinsic.ok ? undefined : intrinsic.error.thrown, "an engine intrinsic's throw").toBeInstanceOf(TypeError);
  });

  it("keeps a thrown value that is no Error as it is", () => {
    const value = { not: "an error" };
    const r = attempt("jsonParse", (): never => {
      // eslint-disable-next-line @typescript-eslint/only-throw-error -- the point is a foreign call that throws no Error
      throw value;
    });
    expect(r).toStrictEqual({ ok: false, error: { call: "jsonParse", thrown: value } });
    expect(r.ok ? undefined : r.error.thrown, "its identity").toBe(value);
  });
});

describe("keepThrown and thrownCause", () => {
  const cause: Thrown<"jsonParse"> = Object.freeze({ call: "jsonParse", thrown: new SyntaxError("x") });

  it("keep a cause beside the refusal it led to, by identity, leaving the refusal's shape as it was", () => {
    const refusal = Object.freeze({ kind: "NotAPoint" });
    expect(keepThrown(refusal, cause), "the refusal itself").toBe(refusal);
    expect(thrownCause(refusal)).toBe(cause);
    expect(refusal).toStrictEqual({ kind: "NotAPoint" });
    expect(thrownCause({ kind: "NotAPoint" }), "an equal copy keeps nothing").toBeUndefined();
  });

  it("give nothing for what no throw led to, or what is no object, and read nothing of a refusal", () => {
    for (const x of [undefined, null, 5, "NotAPoint", Symbol("s"), {}]) expect(thrownCause(x)).toBeUndefined();
    const revoked = Proxy.revocable({}, {});
    revoked.revoke();
    expect(thrownCause(revoked.proxy), "a revoked Proxy is not read").toBeUndefined();
    const reads: PropertyKey[] = [];
    const watched = new Proxy({}, { get: (t, k, r) => (reads.push(k), Reflect.get(t, k, r) as unknown), getPrototypeOf: (t) => (reads.push("prototype"), Reflect.getPrototypeOf(t)) });
    expect(thrownCause(watched)).toBeUndefined();
    expect(reads).toEqual([]);
  });
});
