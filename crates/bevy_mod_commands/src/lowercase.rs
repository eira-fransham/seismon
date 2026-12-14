use std::{
    borrow::Borrow,
    cmp::Ordering,
    fmt,
    hash::{Hash, Hasher},
};

/// A string that compares, hashes, orders and displays as if it were ASCII-lowercased, like
/// Quake's command, cvar and key names.
///
/// `LowercaseStr<T>` borrows as [`LowercaseStr<str>`], so maps and sets keyed by, e.g.,
/// `LowercaseStr<CName>` can be looked up with a plain string using [`LowercaseStr::new`].
#[derive(Copy, Clone, Default)]
#[repr(transparent)]
pub struct LowercaseStr<T: ?Sized>(pub T);

impl LowercaseStr<str> {
    /// Views `s` as a case-insensitive string, e.g. to look up a key.
    pub fn new(s: &str) -> &Self {
        // SAFETY: `LowercaseStr` is `repr(transparent)`, so it has the same layout as `str`.
        unsafe { &*(s as *const str as *const Self) }
    }
}

impl<T: ?Sized + AsRef<str>> LowercaseStr<T> {
    /// The string, in its original case.
    pub fn original(&self) -> &str {
        self.0.as_ref()
    }

    fn folded(&self) -> impl Iterator<Item = u8> + '_ {
        self.original().bytes().map(|b| b.to_ascii_lowercase())
    }
}

impl<T: AsRef<str>> Borrow<LowercaseStr<str>> for LowercaseStr<T> {
    fn borrow(&self) -> &LowercaseStr<str> {
        LowercaseStr::new(self.0.as_ref())
    }
}

impl<T: ?Sized + AsRef<str>> fmt::Display for LowercaseStr<T> {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        let s = self.original();
        if s.bytes().any(|b| b.is_ascii_uppercase()) {
            f.write_str(&s.to_ascii_lowercase())
        } else {
            f.write_str(s)
        }
    }
}

impl<T: ?Sized + AsRef<str>> fmt::Debug for LowercaseStr<T> {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        fmt::Debug::fmt(&self.to_string(), f)
    }
}

impl<T: ?Sized + AsRef<str>> Hash for LowercaseStr<T> {
    fn hash<H: Hasher>(&self, state: &mut H) {
        for b in self.folded() {
            state.write_u8(b);
        }
        // Like `str`'s `Hash`, so that `("ab", "c")` and `("a", "bc")` hash differently.
        state.write_u8(0xff);
    }
}

impl<T: ?Sized + AsRef<str>, U: ?Sized + AsRef<str>> PartialEq<LowercaseStr<U>>
    for LowercaseStr<T>
{
    fn eq(&self, other: &LowercaseStr<U>) -> bool {
        self.original().eq_ignore_ascii_case(other.original())
    }
}

impl<T: ?Sized + AsRef<str>> Eq for LowercaseStr<T> {}

impl<T: ?Sized + AsRef<str>> PartialOrd for LowercaseStr<T> {
    fn partial_cmp(&self, other: &Self) -> Option<Ordering> {
        Some(self.cmp(other))
    }
}

impl<T: ?Sized + AsRef<str>> Ord for LowercaseStr<T> {
    fn cmp(&self, other: &Self) -> Ordering {
        self.folded().cmp(other.folded())
    }
}

#[cfg(test)]
mod tests {
    use std::collections::BTreeSet;

    use hashbrown::HashMap;

    use super::*;
    use crate::CName;

    #[test]
    fn looks_up_ignoring_case() {
        let mut map = HashMap::new();
        map.insert(LowercaseStr(CName::new("Echo")), 1);
        assert_eq!(map.get(LowercaseStr::new("ECHO")), Some(&1));
        assert_eq!(map.get(LowercaseStr::new("echo")), Some(&1));
        assert_eq!(map.get(LowercaseStr::new("ech")), None);

        let set = BTreeSet::from([LowercaseStr(CName::new("B")), LowercaseStr(CName::new("a"))]);
        assert!(set.contains(LowercaseStr::new("A")));
        let names = set.iter().map(|n| n.original()).collect::<Vec<_>>();
        assert_eq!(names, ["a", "B"]);
    }

    #[test]
    fn displays_lowercased() {
        assert_eq!(LowercaseStr("UPARROW").to_string(), "uparrow");
    }
}
