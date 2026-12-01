/**
 * The snapshot reader's structure, for this package's tests: `versioned.ts` fills this table as it loads, from private
 * fields its public API does not expose, then freezes it. The package never calls it. Internal: not exported from the
 * package.
 */
import type { SnapshotReader } from "./versioned.js";

export interface VersionedInternals {
  /**
   * Whether `next`, fed from `previous`, holds every chunk list of `previous` either as it was or with one node appended
   * that shares it: a feed's work does not grow with the chunks already fed.
   */
  readerShares(next: SnapshotReader<unknown>, previous: SnapshotReader<unknown>): boolean;
}

/** Filled by `versioned.ts` when it loads, and frozen then. */
export const VERSIONED = {} as VersionedInternals;
