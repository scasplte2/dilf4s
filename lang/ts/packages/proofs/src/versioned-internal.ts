/**
 * The snapshot reader's structure, for this package's tests. The table is frozen from its creation; `versioned.ts`
 * provides its implementation as it loads, kept in this module's private state. Only the first provider counts, and
 * the package never calls the table, so nothing a caller does here changes what the package does or stops it loading.
 * Internal: not exported from the package.
 */
import type { SnapshotReader } from "./versioned.js";

type ReaderShares = (next: SnapshotReader<unknown>, previous: SnapshotReader<unknown>) => boolean;

export interface VersionedInternals {
  /**
   * Whether `next`, fed from `previous`, holds every chunk list of `previous` either as it was or with one node appended
   * that shares it: a feed's work does not grow with the chunks already fed. `false` before `versioned.ts` has loaded.
   */
  readerShares: ReaderShares;
}

let provided: ReaderShares | undefined;

export const VERSIONED: VersionedInternals = Object.freeze({
  readerShares: (next: SnapshotReader<unknown>, previous: SnapshotReader<unknown>): boolean => provided?.(next, previous) ?? false,
});

/** Called by `versioned.ts` as it loads; a later call changes nothing. */
export function provideReaderShares(f: ReaderShares): void {
  provided ??= f;
}
