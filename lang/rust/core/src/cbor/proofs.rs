//! Kani harnesses for the codec's small private parts (`cargo kani -p dilf4s-core`): heads, and the readers and writers
//! built on them. `lang/rust/verify/src/proofs.rs` lists them all with their bounds, and says what does not fit.
//!
//! They sit here, not in `dilf4s-verify`, because the functions are private. The module exists only under `cfg(kani)`,
//! so it is in no build of the crate, the SP1 guest's included.

use alloc::vec::Vec;
use core::cell::Cell;
use core::convert::Infallible;

use num_bigint::BigInt;

use super::{
    Decoder, Head, MAJOR_BYTES, MAJOR_NEGATIVE, MAJOR_TEXT, MAJOR_UNSIGNED, Magnitude, Sink, TAG_POSITIVE_BIGNUM, head,
    magnitude, magnitude_bits, write_small, write_text,
};
use crate::error::{CanonicalError, NonCanonicalReason, UnsupportedItem};
use crate::metering::Unlimited;
use crate::value::{MAX_DEPTH, Rational};

/// The longest head: an initial byte and an eight-byte argument.
const HEAD: usize = 9;

/// Runs `check` on a decoder of `input`. Nothing it holds is dropped: releasing a value does not fit Kani.
fn decoding<T>(input: &[u8], magnitude: Magnitude<'_>, check: impl FnOnce(&Decoder<'_, Infallible>) -> T) -> T {
    let mut allowance = Unlimited;
    let decoder = Decoder {
        input,
        max_depth: MAX_DEPTH,
        stack: Vec::new(),
        reduce: &Rational::new,
        magnitude,
        allowance: &mut allowance,
    };
    let result = check(&decoder);
    core::mem::forget(decoder);
    result
}

/// The head `input` starts with. A refusal fails the proof.
fn accepted(input: &[u8]) -> Head {
    decoding(input, &magnitude, |d| match d.read_head(0) {
        Ok(h) => h,
        Err(e) => {
            core::mem::forget(e);
            panic!("refused")
        }
    })
}

/// A sink of at most `N` bytes. One more is a failed proof.
struct Written<const N: usize> {
    buf: [u8; N],
    len: usize,
}

impl<const N: usize> Written<N> {
    const fn new() -> Self {
        Self { buf: [0; N], len: 0 }
    }
    fn bytes(&self) -> &[u8] {
        &self.buf[..self.len]
    }
}

impl<const N: usize> Sink for Written<N> {
    type Error = Infallible;
    fn put(&mut self, bytes: &[u8]) -> Result<(), Infallible> {
        for &b in bytes {
            self.buf[self.len] = b;
            self.len += 1;
        }
        Ok(())
    }
    fn room(&mut self, _: u64) -> Result<(), Infallible> {
        Ok(())
    }
}

/// Every head written reads back as itself, alone or followed by any bytes up to 10 in all: every major type, and every
/// argument (below 24 for major type 7, whose others are not in the profile).
#[kani::proof]
#[kani::unwind(11)]
fn head_reads_back() {
    let major: u8 = kani::any_where(|m| *m < 8);
    let argument: u64 = kani::any();
    kani::assume(major != 7 || argument < 24);
    let mut out = Written::<HEAD>::new();
    let Ok(()) = head(&mut out, major, argument);
    let mut input: [u8; HEAD + 1] = kani::any();
    let mut i = 0;
    while i < out.len {
        input[i] = out.buf[i];
        i += 1;
    }
    let len: usize = kani::any_where(|l| out.len <= *l && *l <= input.len());
    let h = accepted(&input[..len]);
    assert!(h.major == major && h.argument == argument && h.end == out.len);
}

/// A head is read only if the profile has it and in the form it is written in, and otherwise refused for what is wrong
/// with it, at its offset: every input of at most 10 bytes, at every offset.
#[kani::proof]
#[kani::unwind(11)]
fn head_is_canonical() {
    let buf: [u8; HEAD + 1] = kani::any();
    let len: usize = kani::any_where(|l| *l <= buf.len());
    let pos: usize = kani::any();
    let at = pos as u64;
    decoding(&buf[..len], &magnitude, |d| match d.read_head(pos) {
        Ok(h) => {
            assert!(h.major != 7 || h.argument < 24);
            let mut out = Written::<HEAD>::new();
            let Ok(()) = head(&mut out, h.major, h.argument);
            assert!(h.end <= len && out.bytes() == &buf[pos..h.end]);
        }
        Err(e) => {
            if pos >= len {
                assert!(matches!(e, CanonicalError::UnexpectedEnd { offset } if offset == at));
            } else {
                let (major, info) = (buf[pos] >> 5, buf[pos] & 0x1f);
                assert!(info >= 24);
                if let CanonicalError::Unsupported { offset, item } = &e {
                    assert!(*offset == at);
                    match item {
                        UnsupportedItem::FloatOrSimple { info: i } => assert!(major == 7 && *i == u32::from(info)),
                        UnsupportedItem::IndefiniteLength => assert!(major != 7 && info == 31),
                        UnsupportedItem::ReservedInfo { info: i } => {
                            assert!(major != 7 && 28 <= info && info <= 30 && *i == u32::from(info));
                        }
                        _ => panic!("not a head's refusal"),
                    }
                } else {
                    assert!(major != 7 && info <= 27);
                    let end = pos + 1 + (1 << (info - 24));
                    if end > len {
                        assert!(matches!(e, CanonicalError::UnexpectedEnd { offset } if offset == at + 1));
                    } else {
                        let CanonicalError::NonCanonical { offset, reason } = &e else {
                            panic!("not a head's refusal")
                        };
                        assert!(*offset == at && *reason == NonCanonicalReason::NonShortestArgument);
                        // the argument it spells has a shorter head
                        let mut argument = 0;
                        for &b in &buf[pos + 1..end] {
                            argument = argument << 8 | u64::from(b);
                        }
                        let mut out = Written::<HEAD>::new();
                        let Ok(()) = head(&mut out, major, argument);
                        assert!(out.len < end - pos);
                    }
                }
            }
            core::mem::forget(e);
        }
    });
}

/// `span` gives the `len` bytes at `pos` exactly when the input holds them, and otherwise `UnexpectedEnd` at `pos`: every
/// input of at most 16 bytes, every offset and every length.
#[kani::proof]
#[kani::unwind(18)]
fn span_is_the_bytes_asked_for() {
    let buf: [u8; 16] = kani::any();
    let n: usize = kani::any_where(|n| *n <= buf.len());
    let (pos, len): (usize, u64) = (kani::any(), kani::any());
    let input = &buf[..n];
    decoding(input, &magnitude, |d| match d.span(pos, len) {
        Ok((b, end)) => {
            assert!(end <= n && end as u128 == pos as u128 + u128::from(len));
            assert!(b == &input[pos..end]);
        }
        Err(e) => {
            assert!(pos as u128 + u128::from(len) > n as u128);
            assert!(matches!(e, CanonicalError::UnexpectedEnd { offset } if offset == pos as u64));
            core::mem::forget(e);
        }
    });
}

/// `count` lets a container's count through, unchanged, exactly when what follows can hold that many entries of one byte
/// (an array's) or two (a map's), and otherwise gives `UnexpectedEnd` at the offset: every input length up to 4096, every
/// offset and every count.
#[kani::proof]
fn count_fits_the_input() {
    let buf = [0u8; 4096];
    let len: usize = kani::any_where(|l| *l <= buf.len());
    let (pos, n): (usize, u64) = (kani::any(), kani::any());
    let per_entry: u64 = kani::any_where(|p| *p == 1 || *p == 2);
    let left = if pos < len { len - pos } else { 0 };
    let fits = u128::from(n) * u128::from(per_entry) <= left as u128;
    decoding(&buf[..len], &magnitude, |d| match d.count(pos, n, per_entry) {
        Ok(counted) => assert!(fits && counted == n),
        Err(e) => {
            assert!(!fits);
            assert!(matches!(e, CanonicalError::UnexpectedEnd { offset } if offset == pos as u64));
            core::mem::forget(e);
        }
    });
}

/// A small integer reads back as itself (`n`, or `-1 - n` under major type 1), and is nothing but its head: every `i64`.
#[kani::proof]
#[kani::unwind(11)]
fn small_integer_reads_back() {
    let n: i64 = kani::any();
    let mut out = Written::<HEAD>::new();
    let Ok(()) = write_small(&mut out, n);
    let h = accepted(out.bytes());
    let read = match h.major {
        MAJOR_UNSIGNED => i128::from(h.argument),
        MAJOR_NEGATIVE => -1 - i128::from(h.argument),
        _ => panic!("not an integer"),
    };
    assert!(read == i128::from(n) && h.end == out.len);
}

/// A text is written as a head of major type 3 that reads back as its length in bytes, then its bytes: every text of at
/// most 4 bytes.
#[kani::proof]
#[kani::unwind(11)]
fn text_reads_back() {
    let buf: [u8; 4] = kani::any();
    let len: usize = kani::any_where(|l| *l <= buf.len());
    if let Ok(text) = core::str::from_utf8(&buf[..len]) {
        let mut out = Written::<{ HEAD + 4 }>::new();
        let Ok(()) = write_text(&mut out, text);
        let h = accepted(out.bytes());
        assert!(h.major == MAJOR_TEXT && h.argument == len as u64);
        assert!(&out.bytes()[h.end..] == text.as_bytes());
    }
}

/// The first bytes written, up to a head's, and how many were written in all.
struct Measured {
    first: Written<HEAD>,
    len: usize,
}

impl Sink for Measured {
    type Error = Infallible;
    fn put(&mut self, bytes: &[u8]) -> Result<(), Infallible> {
        if self.len == 0 {
            let Ok(()) = self.first.put(bytes);
        }
        self.len += bytes.len();
        Ok(())
    }
    fn room(&mut self, _: u64) -> Result<(), Infallible> {
        Ok(())
    }
}

/// The longest text [`text_length_reads_back`] writes: past the last length a two-byte head holds.
const LONG_TEXT: usize = 0x101;

/// A text's head reads back as its length, and the text takes that many bytes after it: every length up to 257, which
/// takes heads of one, two and three bytes.
#[kani::proof]
#[kani::unwind(11)]
fn text_length_reads_back() {
    // a prefix of one text checked at compile time: checking this many bytes does not fit
    const ALL: &str = match core::str::from_utf8(&[0; LONG_TEXT]) {
        Ok(t) => t,
        Err(_) => "",
    };
    let len: usize = kani::any_where(|l| *l <= LONG_TEXT);
    let Some(text) = ALL.get(..len) else { panic!("not a boundary") };
    let mut out = Measured { first: Written::new(), len: 0 };
    let Ok(()) = write_text(&mut out, text);
    let h = accepted(out.first.bytes());
    assert!(h.major == MAJOR_TEXT && h.argument == len as u64);
    assert!(h.end == out.first.len && out.len == h.end + len);
}

/// `magnitude_bits` is the bit length of the integer the bytes spell: every byte string of at most 16 bytes whose first is
/// not zero, and the empty one.
#[kani::proof]
#[kani::unwind(18)]
fn magnitude_bits_is_the_bit_length() {
    let buf: [u8; 16] = kani::any();
    let len: usize = kani::any_where(|l| *l <= buf.len());
    let b = &buf[..len];
    kani::assume(len == 0 || b[0] != 0);
    let mut n = 0u128;
    for &x in b {
        n = n << 8 | u128::from(x);
    }
    assert!(magnitude_bits(b) == u64::from(u128::BITS - n.leading_zeros()));
}

/// A positive bignum (tag 2, then a body) is read only when canonical, and refused in the specification's order
/// (canonical-encoding.md section 2): its body missing, not a byte string, not all there, a leading zero or empty, small
/// enough for a head, too wide. A refusal of its form is at the tag, a truncation where the missing bytes would start.
/// Every body of at most 11 bytes whose head is one byte, and every width limit.
#[kani::proof]
#[kani::unwind(13)]
fn bignum_is_canonical() {
    const TAG: usize = 0;
    const BODY: usize = 1;
    const BYTES: usize = 2;
    let mut buf: [u8; BODY + 11] = kani::any();
    buf[TAG] = 0xc2;
    let len: usize = kani::any_where(|l| BODY <= *l && *l <= buf.len());
    let (major, info) = (buf[BODY] >> 5, usize::from(buf[BODY] & 0x1f));
    kani::assume(info < 24);
    let limit: u64 = kani::any();
    // the integer is not built, only the bytes it would be built from recorded
    let built = Cell::new(None);
    let record = |b: &[u8]| {
        built.set(Some((b.len(), b.first().copied())));
        BigInt::ZERO
    };
    let read = decoding(&buf[..len], &record, |d| {
        d.read_bignum(TAG, TAG_POSITIVE_BIGNUM, BODY, limit, CanonicalError::IntegerTooWide { limit })
    });
    let first = buf[BYTES];
    let present = BYTES + info <= len;
    match read {
        Ok((n, end)) => {
            core::mem::forget(n);
            assert!(major == MAJOR_BYTES && present && first != 0 && info > 8);
            assert!(8 * (info as u64 - 1) + u64::from(8 - first.leading_zeros()) <= limit);
            assert!(end == BYTES + info && built.get() == Some((info, Some(first))));
        }
        Err(e) => {
            let form = match &e {
                CanonicalError::NonCanonical { offset, reason } if *offset == TAG as u64 => Some(*reason),
                _ => None,
            };
            let truncated = match &e {
                CanonicalError::UnexpectedEnd { offset } => Some(*offset),
                _ => None,
            };
            if len == BODY {
                assert!(truncated == Some(BODY as u64));
            } else if major != MAJOR_BYTES {
                assert!(form == Some(NonCanonicalReason::BignumNotBytes));
            } else if !present {
                assert!(truncated == Some(BYTES as u64));
            } else if info == 0 || first == 0 {
                assert!(form == Some(NonCanonicalReason::BignumLeadingZero));
            } else if info <= 8 {
                assert!(form == Some(NonCanonicalReason::BignumInRange));
            } else {
                assert!(matches!(e, CanonicalError::IntegerTooWide { limit: l } if l == limit));
                assert!(8 * (info as u64 - 1) + u64::from(8 - first.leading_zeros()) > limit);
            }
            assert!(built.get().is_none());
            core::mem::forget(e);
        }
    }
}
