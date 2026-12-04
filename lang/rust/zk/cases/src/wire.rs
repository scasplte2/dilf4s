//! Typed values across the guest's boundary. The guest reads its request and commits its response with serde (SP1's
//! bincode), and the SDK's generated types have no serde: [`Wire`] carries one as its canonical CBOR, which only its
//! own generated codec reads back, so what crosses is the typed value and nothing else. [`scheme`] and [`suite`] carry
//! a signature scheme and a VRF suite by the name the vectors spell, parsed into the closed type on each side.

use alloc::vec::Vec;
use core::fmt;

use dilf4s_core::codec::Model;
use serde::de::{Error as _, Visitor};
use serde::ser::Error as _;
use serde::{Deserialize, Deserializer, Serialize, Serializer};

/// A generated model's value: the same type on both sides, carried as its canonical CBOR.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Wire<T>(pub T);

impl<T: Model> Serialize for Wire<T> {
    fn serialize<S: Serializer>(&self, s: S) -> Result<S::Ok, S::Error> {
        // serde's error takes only a message: an error family always encodes, so this is never reached
        let bytes = self.0.to_cbor().map_err(S::Error::custom)?;
        s.serialize_bytes(&bytes)
    }
}

impl<'de, T: Model> Deserialize<'de> for Wire<T> {
    fn deserialize<D: Deserializer<'de>>(d: D) -> Result<Self, D::Error> {
        let bytes = d.deserialize_byte_buf(Bytes)?;
        T::from_cbor(&bytes).map(Wire).map_err(D::Error::custom)
    }
}

/// Bytes, read in one copy.
struct Bytes;

impl Visitor<'_> for Bytes {
    type Value = Vec<u8>;

    fn expecting(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.write_str("a model's canonical CBOR")
    }

    fn visit_bytes<E: serde::de::Error>(self, b: &[u8]) -> Result<Vec<u8>, E> {
        Ok(b.to_vec())
    }

    fn visit_byte_buf<E: serde::de::Error>(self, b: Vec<u8>) -> Result<Vec<u8>, E> {
        Ok(b)
    }
}

/// A closed type spelled by a name: written as its name, read back through `parse`, which refuses any other.
struct Named<T> {
    what: &'static str,
    parse: fn(&str) -> Option<T>,
}

impl<T> Visitor<'_> for Named<T> {
    type Value = T;

    fn expecting(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.write_str(self.what)
    }

    fn visit_str<E: serde::de::Error>(self, v: &str) -> Result<T, E> {
        (self.parse)(v).ok_or_else(|| E::invalid_value(serde::de::Unexpected::Str(v), &self))
    }
}

/// A signature scheme by its name (`SchemeId::name`).
pub(crate) mod scheme {
    use dilf4s_signing::SchemeId;
    use serde::{Deserializer, Serializer};

    use super::Named;

    #[expect(clippy::trivially_copy_pass_by_ref, reason = "serde's `with` passes a reference")]
    pub(crate) fn serialize<S: Serializer>(id: &SchemeId, s: S) -> Result<S::Ok, S::Error> {
        s.serialize_str(id.name())
    }

    pub(crate) fn deserialize<'de, D: Deserializer<'de>>(d: D) -> Result<SchemeId, D::Error> {
        d.deserialize_str(Named { what: "a signature scheme's name", parse: SchemeId::from_name })
    }
}

/// A VRF suite by its name (`SuiteId::name`).
pub(crate) mod suite {
    use dilf4s_signing::vrf::SuiteId;
    use serde::{Deserializer, Serializer};

    use super::Named;

    #[expect(clippy::trivially_copy_pass_by_ref, reason = "serde's `with` passes a reference")]
    pub(crate) fn serialize<S: Serializer>(id: &SuiteId, s: S) -> Result<S::Ok, S::Error> {
        s.serialize_str(id.name())
    }

    pub(crate) fn deserialize<'de, D: Deserializer<'de>>(d: D) -> Result<SuiteId, D::Error> {
        d.deserialize_str(Named { what: "a VRF suite's name", parse: SuiteId::from_name })
    }
}
