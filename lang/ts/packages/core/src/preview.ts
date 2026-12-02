/** Caller text as a diagnostic may show it (docs/specs/conformance.md section 8). */

import type { PreviewRefusal } from "./generated/codec_errors.js";
import { utf8LengthOf } from "./utf8.js";

/** The most code points a {@link Preview} keeps. */
export const MAX_PREVIEW_CODE_POINTS = 32;

const isSurrogate = (c: number): boolean => c >= 0xd800 && c <= 0xdfff;
const width = (c: number): number => (c < 0x80 ? 1 : c < 0x800 ? 2 : c < 0x10000 ? 3 : 4);

// JSON's escapes for a head of at most MAX_PREVIEW_CODE_POINTS code points
const escaped = (s: string): string =>
  Array.from(s, (c) => {
    const u = c.charCodeAt(0);
    return c === '"' || c === "\\" ? `\\${c}` : u < 0x20 || u === 0x7f ? `\\u${u.toString(16).padStart(4, "0")}` : c;
  }).join("");

/**
 * The key the constructor takes, private to this module: a constructor is private to TypeScript alone, so JavaScript can
 * call it (`Reflect.construct(Preview, [head, 0, 0])`), but what it builds without this key is not minted.
 */
const KEY: unique symbol = Symbol("preview");

/** `#minted in x && x.#minted`: whether `x` is a {@link Preview} this module built, set once by its static block. */
let previewBrand!: (x: object) => boolean;

/** A minted {@link Preview} of a head and length already checked ({@link decodedPreview}), set once by its static block. */
let mintChecked!: (head: string, length: number, keptBytes: number) => Preview;

/** The longest text a decoded preview may describe: 2^53 - 1 UTF-8 bytes, which every SDK holds exactly. */
export const MAX_DECODED_PREVIEW_LENGTH = Number.MAX_SAFE_INTEGER;

/**
 * The preview a codec decodes from its normative fields, exactly when {@link Preview.of} could have produced it from some
 * text (docs/specs/conformance.md section 8), or why not, in this order: a head of more than
 * {@link MAX_PREVIEW_CODE_POINTS} code points (counted only one past); a length below the head's UTF-8 length; a head of
 * fewer code points whose length says the text was longer. A decoded head is well-formed text. Internal to this
 * package: the codec's `preview` is its one caller.
 */
export function decodedPreview(head: string, length: number): Preview | PreviewRefusal {
  const refused = previewRefusal(head, length);
  // a fresh string of the head's code points, as `of` builds one, never the decoded text itself
  return refused ?? mintChecked(String.fromCodePoint(...Array.from(head, (ch) => ch.codePointAt(0) ?? 0xfffd)), length, utf8LengthOf(head));
}

/**
 * Why {@link Preview.of} could not have produced a preview of `head` and `length`, or `undefined` when it could: the
 * checks of {@link decodedPreview}, in its order, the code points counted only one past
 * {@link MAX_PREVIEW_CODE_POINTS}. The codec's encoder refuses such a preview ({@link Preview.notText}'s), as its
 * decoder would. Internal to this package.
 */
export function previewRefusal(head: string, length: number): PreviewRefusal | undefined {
  let points = 0;
  let bytes = 0;
  for (let i = 0; i < head.length && points <= MAX_PREVIEW_CODE_POINTS; ) {
    const c = head.codePointAt(i) ?? 0xfffd;
    points++;
    bytes += width(c);
    i += c > 0xffff ? 2 : 1;
  }
  if (points > MAX_PREVIEW_CODE_POINTS) return "headTooLong";
  if (length < bytes) return "lengthBelowHead";
  if (points < MAX_PREVIEW_CODE_POINTS && length > bytes) return "headNotFull";
  return undefined;
}

/**
 * Whether `x` is a {@link Preview} built by {@link Preview.of}, in O(1): no Proxy trap runs, and one built by calling the
 * constructor from outside (whose head could be anything, of any length) is not one. Internal to this package.
 */
export const isPreview = (x: unknown): x is Preview => typeof x === "object" && x !== null && previewBrand(x);

/**
 * Caller text as an error may hold it: its first {@link MAX_PREVIEW_CODE_POINTS} code points, each unpaired surrogate
 * replaced by U+FFFD, and its whole `length` in UTF-8 bytes, an unpaired surrogate counting 3. The constructor is
 * private and {@link Preview.of} truncates, so an error holding a preview holds at most that much of what the caller
 * sent, however long the text was. The head is built from its code points, a fresh string: never a slice, which an
 * engine may keep as a view of the whole text.
 */
export class Preview {
  // #private state makes the class nominal: an object of the same shape is not a Preview, so only `of` builds one
  readonly #truncated: boolean;
  readonly #minted: boolean;

  private constructor(
    key: symbol,
    readonly head: string,
    readonly length: number,
    keptBytes: number,
  ) {
    this.#minted = key === KEY;
    this.#truncated = keptBytes < length;
    Object.freeze(this);
  }

  /**
   * The preview of `text`: O(MAX_PREVIEW_CODE_POINTS) to copy, and one scan, without allocation, to measure. A value
   * that is not a string (from a JavaScript caller, or a cast) is never read: its preview is {@link Preview.notText},
   * whose head `<not text>` with a length of 0 no text's preview has.
   */
  static of(text: string): Preview {
    if (typeof (text as unknown) !== "string") return Preview.notText;
    const kept: number[] = [];
    let keptBytes = 0;
    for (let i = 0; i < text.length && kept.length < MAX_PREVIEW_CODE_POINTS; ) {
      const c = text.codePointAt(i) ?? 0xfffd;
      kept.push(isSurrogate(c) ? 0xfffd : c);
      keptBytes += width(c);
      i += c > 0xffff ? 2 : 1;
    }
    return new Preview(KEY, String.fromCodePoint(...kept), utf8LengthOf(text), keptBytes);
  }

  /** The preview of something that is not text: the head `<not text>`, a length of 0, not truncated. */
  static readonly notText: Preview = new Preview(KEY, "<not text>", 0, 0);

  static {
    previewBrand = (x) => #minted in x && x.#minted;
    mintChecked = (head, length, keptBytes) => new Preview(KEY, head, length, keptBytes);
  }

  /** Whether the text was longer than {@link head}. */
  get truncated(): boolean {
    return this.#truncated;
  }

  /** The head with JSON's escapes, then `…` when truncated: a path segment's form. */
  short(): string {
    return `${escaped(this.head)}${this.truncated ? "…" : ""}`;
  }

  /** The head quoted, `…` when truncated, and the length: `"abc" (UTF-8 length 3)`. */
  toString(): string {
    return `"${escaped(this.head)}"${this.truncated ? "…" : ""} (UTF-8 length ${this.length.toString()})`;
  }
}
Object.freeze(Preview);
Object.freeze(Preview.prototype);
