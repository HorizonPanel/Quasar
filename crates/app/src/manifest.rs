//! Explicit manifest management. Never starts the executable or opens the widget pipe.
use std::{env, fs, io, path::PathBuf};

fn destination() -> io::Result<PathBuf> {
    let home = env::var_os("HORIZON_HOME")
        .map(PathBuf::from)
        .or_else(|| env::var_os("LOCALAPPDATA").filter(|p| !p.is_empty()).map(|p| PathBuf::from(p).join("Horizon")))
        .filter(|p| p.is_absolute())
        .ok_or_else(|| io::Error::new(io::ErrorKind::InvalidInput, "Expected an absolute Horizon home directory"))?;
    Ok(home.join("extensions").join("quasar.json"))
}
pub fn unregister() -> io::Result<PathBuf> {
    let dest = destination()?;
    match fs::remove_file(&dest) {
        Ok(()) => {}
        Err(e) if e.kind() == io::ErrorKind::NotFound => {}
        Err(e) => return Err(e),
    }
    Ok(dest)
}

#[cfg(feature = "horizon")]
mod install {
    use super::*;
    use std::{
        io::Write,
        path::{Component, Path, Prefix},
    };
    use windows::{
        core::{w, HSTRING},
        Win32::Storage::FileSystem::*,
    };

    fn validate(path: &Path) -> io::Result<()> {
        let bad = || io::Error::new(io::ErrorKind::InvalidInput, "Expected an absolute local path to a Quasar .exe");
        let Some(Component::Prefix(prefix)) = path.components().next() else { return Err(bad()) };
        let Prefix::Disk(letter) = prefix.kind() else { return Err(bad()) };
        if !path.is_absolute() || !path.extension().is_some_and(|s| s.eq_ignore_ascii_case("exe")) || path.to_str().is_none_or(|s| s[2..].contains(':') || s.chars().any(char::is_control)) {
            return Err(bad());
        }
        // Windows drive types: removable, fixed, optical, RAM disk. Exclude mapped network drives.
        let drive = HSTRING::from(format!("{}:\\", letter as char));
        if !matches!(unsafe { GetDriveTypeW(&drive) }, 2 | 3 | 5 | 6) {
            return Err(bad());
        }
        Ok(())
    }

    fn version(path: &Path) -> io::Result<String> {
        let path = HSTRING::from(path.as_os_str());
        let invalid = || io::Error::new(io::ErrorKind::InvalidData, "No valid executable version resource");
        unsafe {
            let n = GetFileVersionInfoSizeW(&path, None);
            if n == 0 || n > 16 * 1024 * 1024 {
                return Err(invalid());
            }
            let mut bytes = vec![0u32; (n as usize).div_ceil(4)];
            GetFileVersionInfoW(&path, None, n, bytes.as_mut_ptr().cast()).map_err(io::Error::other)?;
            let mut ptr = std::ptr::null_mut();
            let mut len = 0;
            if !VerQueryValueW(bytes.as_ptr().cast(), w!("\\"), &mut ptr, &mut len).as_bool() || ptr.is_null() || (len as usize) < size_of::<VS_FIXEDFILEINFO>() {
                return Err(invalid());
            }
            let info = ptr.cast::<VS_FIXEDFILEINFO>().read_unaligned();
            let (hi, lo) = (info.dwProductVersionMS, info.dwProductVersionLS);
            Ok(format!("{}.{}.{}", hi >> 16, hi & 0xffff, lo >> 16))
        }
    }
    pub fn register(exe: Option<String>) -> io::Result<PathBuf> {
        let input = match exe {
            Some(s) => PathBuf::from(s),
            None => env::current_exe()?,
        };
        validate(&input)?;
        if !input.is_file() {
            return Err(io::Error::new(io::ErrorKind::NotFound, "Quasar executable not found"));
        }
        let canonical = input.canonicalize()?;
        let raw = canonical.to_str().ok_or_else(|| io::Error::new(io::ErrorKind::InvalidInput, "Invalid Unicode in executable path"))?;
        let path = Path::new(raw.strip_prefix(r"\\?\").unwrap_or(raw));
        validate(path)?;
        let data = serde_json::to_vec_pretty(&serde_json::json!({
            "schema":1,"id":"quasar","name":"Quasar","version":version(path)?,"icon":"∑",
            "api":1,"executable":path,"args":["--widget-only"],
            "updates":{"provider":"github","repository":"HorizonPanel/Quasar","asset":"quasar.exe","channel":"stable"},
            "widgets":[{"id":"horizon.solver","title":"Quasar","actions":["open","solve"]}]
        }))?;
        let dest = destination()?;
        fs::create_dir_all(dest.parent().unwrap())?;
        // A rescan must see either the previous complete JSON or the new one.
        let tmp = dest.with_extension(format!("{}.tmp", std::process::id()));
        let mut file = fs::File::create_new(&tmp)?;
        let result = file.write_all(&data).and_then(|_| file.sync_all());
        drop(file);
        if let Err(e) = result.and_then(|_| fs::rename(&tmp, &dest)) {
            let _ = fs::remove_file(tmp);
            return Err(e);
        }
        Ok(dest)
    }
}
#[cfg(feature = "horizon")]
pub use install::register;
