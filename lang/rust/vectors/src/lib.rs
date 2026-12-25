//! The models of the files in `shared/vectors`, generated from the `-vectors` schemas of `shared/schemas`. Tests and
//! tooling read the vectors through them. They are apart from `dilf4s-core` so that the SP1 guest, which compiles core,
//! does not compile them: a new vector file must not change the proved program and its key.

#![no_std]

extern crate alloc;

/// The codec runtime, where generated code expects it (`crate::codec`).
use dilf4s_core::codec;

#[rustfmt::skip]
pub mod generated;
