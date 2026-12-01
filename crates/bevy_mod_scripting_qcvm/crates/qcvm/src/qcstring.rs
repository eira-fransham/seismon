//! The `QcString` implementation, in its own module to ensure that we always
//! use its public interface.

use std::{ffi::CStr, fmt};

#[cfg(feature = "reflect")]
use bevy_reflect::{Reflect, std_traits::*};
use internment::ArcIntern;

/// The type used for strings in the VM.
///
/// Quake strings are null-terminated sequences of bytes. They cannot contain
/// internal NUL, but do not need to be valid UTF-8 (Quake uses the high bit for
/// "gold" text). Additionally, we intern strings for fast comparison and to
/// easily pass them around.
#[derive(PartialOrd, PartialEq, Ord, Eq, Hash, Default, Clone)]
#[cfg_attr(feature = "reflect", derive(Reflect))]
#[cfg_attr(
    feature = "reflect",
    reflect(opaque, PartialOrd, PartialEq, Hash, Default, Clone)
)]
pub struct QcString(Option<ArcIntern<[u8]>>);

impl PartialEq<CStr> for QcString {
    fn eq(&self, other: &CStr) -> bool {
        // We convert `other` to `Self` instead of vice versa in order to prevent
        // c"{null}" from comparing equal to `Self::NULL`.
        self == &Self::from_cstr(other)
    }
}

impl QcString {
    /// Not the same as simply the empty string
    ///
    /// QuakeC string "truthiness" is based on whether the string is the _null_
    /// string, not just the empty string. We use a separate marker for null,
    /// so that `NULL == ArcCString::from_ref(c"")` is false. This has the
    /// confusing result that `NULL != ArcCString::from_ref(NULL.as_ref())`,
    /// but in practice this is unlikely to be observed.
    pub const NULL: Self = Self(None);

    /// Check if the string is null
    ///
    /// This is distinct from simply the empty string, see [`Self::NULL`].
    pub fn is_null(&self) -> bool {
        self == &Self::NULL
    }

    /// Check if the string is null, or equal to the empty string.
    pub fn is_null_or_empty(&self) -> bool {
        self.as_bytes().map(|b| b.is_empty()).unwrap_or(true)
    }

    /// Get the inner bytes of this [`ArcCString`].
    ///
    /// Returns `None` for [`Self::NULL`].
    pub fn as_bytes(&self) -> Option<&[u8]> {
        self.0.as_ref().map(AsRef::as_ref)
    }

    /// Construct a [`QcString`] from a sequence of bytes that does not contain NUL
    ///
    /// Usually you want to use [`Self::from_bytes`], but this can be used to avoid
    /// the check if you know that the bytes has no NUL. You can't cause memory
    /// unsafety with this function, so it isn't marked `unsafe`, but most code
    /// using this type will assume no internal NULs.
    pub fn from_bytes_without_nul(bytes: &[u8]) -> Self {
        Self(Some(ArcIntern::from(bytes)))
    }

    /// Construct a [`QcString`] from an arbitrary sequence of bytes
    ///
    /// This will only read up until the first NUL byte.
    pub fn from_bytes(bytes: &[u8]) -> Self {
        let length_until_nul = bytes.iter().position(|&b| b == 0).unwrap_or(bytes.len());
        Self::from_bytes_without_nul(&bytes[0..length_until_nul])
    }

    /// Create a new [`ArcCString`] from a reference to a [`CStr`].
    pub fn from_cstr(val: &CStr) -> Self {
        Self::from_bytes_without_nul(val.to_bytes())
    }

    /// Create a new [`ArcCString`] from a reference to a [`str`].
    pub fn from_str(val: &str) -> Self {
        Self::from_bytes(val.as_bytes())
    }

    /// Get this [`ArcCString`] as a [`Cow<str>`].
    ///
    /// See [`String::from_utf8_lossy`].
    ///
    /// Returns `None` for [`Self::NULL`].
    pub fn to_string_lossy(&self) -> Option<std::borrow::Cow<'_, str>> {
        Some(String::from_utf8_lossy(self.as_bytes()?))
    }
}

const NULL_STRING_DISPLAY: &str = "{null}";

impl fmt::Debug for QcString {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        // `Display` and `Debug` use the same `Formatter`.
        <Self as fmt::Display>::fmt(&self, f)
    }
}

impl fmt::Display for QcString {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self.to_string_lossy() {
            Some(string) => string.fmt(f),
            None => NULL_STRING_DISPLAY.fmt(f),
        }
    }
}

impl From<&str> for QcString {
    fn from(value: &str) -> Self {
        Self::from_str(value)
    }
}

impl From<&CStr> for QcString {
    fn from(value: &CStr) -> Self {
        Self::from_cstr(value)
    }
}

impl From<&[u8]> for QcString {
    fn from(value: &[u8]) -> Self {
        Self::from_bytes(value)
    }
}
