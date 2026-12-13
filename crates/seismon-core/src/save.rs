//! Where saves are stored. Shared by the server's `sv_save` and `sv_load` and the client's save
//! screens.

use std::path::{Path, PathBuf};

use snafu::Snafu;

/// The directory (in the uppermost game directory) that saves are written to.
pub const SAVE_DIR: &str = "saves";

pub const SAVE_EXTENSION: &str = "sav";

/// A save name that isn't a single file name in [`SAVE_DIR`].
#[derive(Snafu, Debug)]
#[snafu(display("Invalid save name {name:?}"))]
pub struct InvalidSaveName {
    pub name: String,
}

/// The asset path of the save called `name`.
pub fn save_path(name: &str) -> Result<PathBuf, InvalidSaveName> {
    let invalid = name.is_empty()
        || name.contains(['/', '\\', ':'])
        || name.starts_with('.')
        || Path::new(name).components().count() != 1;
    if invalid {
        return InvalidSaveNameSnafu { name }.fail();
    }

    let mut path = Path::new(SAVE_DIR).join(name);
    if path.extension().is_none() {
        path.set_extension(SAVE_EXTENSION);
    }
    Ok(path)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn save_names_are_checked() {
        assert_eq!(save_path("quick").unwrap(), Path::new("saves/quick.sav"));
        assert_eq!(save_path("s1.sav").unwrap(), Path::new("saves/s1.sav"));
        for name in ["", "..", "../x", "a/b", "a\\b", ".hidden", "c:x"] {
            assert!(save_path(name).is_err(), "{name:?}");
        }
    }
}
