use std::collections::HashMap;
use std::io::Read;
use std::path::{Path, PathBuf};
use std::sync::{Mutex, OnceLock};

use typst::diag::{FileError, FileResult, PackageError};
use typst::foundations::Bytes;
use typst::syntax::package::PackageSpec;
use typst::syntax::{FileId, Source, VirtualPath};

const REGISTRY: &str = "https://packages.typst.org";
const MOST: u64 = 64 << 20;

pub fn file(spec: &PackageSpec, path: &VirtualPath) -> FileResult<Bytes> {
    let dir = dir(spec).map_err(FileError::Package)?;
    let file = path.realize(&dir).map_err(FileError::Realize)?;
    std::fs::read(&file)
        .map(Bytes::new)
        .map_err(|e| FileError::from_io(e, &file))
}

fn dir(spec: &PackageSpec) -> Result<PathBuf, PackageError> {
    static FOUND: OnceLock<Mutex<HashMap<String, Result<PathBuf, PackageError>>>> = OnceLock::new();
    let key = spec.to_string();
    if let Some(found) = FOUND
        .get_or_init(Mutex::default)
        .lock()
        .unwrap_or_else(|e| e.into_inner())
        .get(&key)
    {
        return found.clone();
    }
    let found = find(spec);
    FOUND
        .get_or_init(Mutex::default)
        .lock()
        .unwrap_or_else(|e| e.into_inner())
        .insert(key, found.clone());
    found
}

fn find(spec: &PackageSpec) -> Result<PathBuf, PackageError> {
    let home = std::env::home_dir().ok_or(PackageError::Other(Some("no home folder".into())))?;
    let at = |base: &str| {
        home.join(base)
            .join("typst/packages")
            .join(spec.namespace.as_str())
            .join(spec.name.as_str())
            .join(spec.version.to_string())
    };
    let (local, cached) = (at("Library/Application Support"), at("Library/Caches"));
    if local.is_dir() {
        return Ok(local);
    }
    if cached.is_dir() {
        return Ok(cached);
    }
    if spec.namespace != "preview" {
        return Err(PackageError::NotFound(spec.clone()));
    }
    fetch(spec, &cached)?;
    Ok(cached)
}

fn fetch(spec: &PackageSpec, into: &Path) -> Result<(), PackageError> {
    let url = format!("{REGISTRY}/preview/{}-{}.tar.gz", spec.name, spec.version);
    let network =
        |e: &dyn std::fmt::Display| PackageError::NetworkFailed(Some(e.to_string().into()));
    let response = match ureq::get(&url).call() {
        Ok(response) => response,
        Err(ureq::Error::StatusCode(404)) => return Err(PackageError::NotFound(spec.clone())),
        Err(e) => return Err(network(&e)),
    };
    let mut gzipped = vec![];
    response
        .into_body()
        .into_reader()
        .take(MOST)
        .read_to_end(&mut gzipped)
        .map_err(|e| network(&e))?;
    let mut archive = vec![];
    flate2::read::GzDecoder::new(&gzipped[..])
        .read_to_end(&mut archive)
        .map_err(|e| PackageError::MalformedArchive(Some(e.to_string().into())))?;
    let parent = into.parent().ok_or(PackageError::Other(None))?;
    let unpacking = parent.join(format!(".{}-{}", spec.version, std::process::id()));
    let done = std::fs::create_dir_all(&unpacking)
        .map_err(|e| PackageError::Other(Some(e.to_string().into())))
        .and_then(|()| untar(&archive, &unpacking))
        .and_then(|()| {
            std::fs::rename(&unpacking, into)
                .map_err(|e| PackageError::Other(Some(e.to_string().into())))
        });
    if done.is_err() {
        std::fs::remove_dir_all(&unpacking).ok();
    }
    done.or_else(|e| if into.is_dir() { Ok(()) } else { Err(e) })
}

fn untar(archive: &[u8], into: &Path) -> Result<(), PackageError> {
    let malformed = |why: &str| PackageError::MalformedArchive(Some(why.to_string().into()));
    let text = |bytes: &[u8]| {
        String::from_utf8_lossy(bytes.split(|b| *b == 0).next().unwrap_or_default()).into_owned()
    };
    let (mut at, mut long_name) = (0, None::<String>);
    while at + 512 <= archive.len() {
        let header = &archive[at..at + 512];
        if header.iter().all(|b| *b == 0) {
            break;
        }
        let size = usize::from_str_radix(text(&header[124..136]).trim(), 8)
            .map_err(|_| malformed("a size that isn't a number"))?;
        let data = archive
            .get(at + 512..at + 512 + size)
            .ok_or_else(|| malformed("cut short"))?;
        at += 512 + size.div_ceil(512) * 512;
        let kind = header[156];
        if kind == b'L' {
            long_name = Some(text(data));
            continue;
        }
        let name = long_name.take().unwrap_or_else(|| {
            let (prefix, name) = (text(&header[345..500]), text(&header[..100]));
            if &header[257..262] == b"ustar" && !prefix.is_empty() {
                format!("{prefix}/{name}")
            } else {
                name
            }
        });
        let relative = Path::new(&name);
        if relative.is_absolute()
            || relative.components().any(|part| {
                !matches!(
                    part,
                    std::path::Component::Normal(_) | std::path::Component::CurDir
                )
            })
        {
            return Err(malformed("a path outside the package"));
        }
        let path = into.join(relative);
        let written = match kind {
            b'0' | 0 => path
                .parent()
                .map_or(Ok(()), std::fs::create_dir_all)
                .and_then(|()| std::fs::write(&path, data)),
            b'5' => std::fs::create_dir_all(&path),
            _ => Ok(()),
        };
        written.map_err(|e| PackageError::Other(Some(e.to_string().into())))?;
    }
    Ok(())
}

pub fn source(id: FileId, spec: &PackageSpec) -> FileResult<Source> {
    static PARSED: OnceLock<Mutex<HashMap<FileId, Source>>> = OnceLock::new();
    let parsed = PARSED.get_or_init(Mutex::default);
    if let Some(source) = parsed.lock().unwrap_or_else(|e| e.into_inner()).get(&id) {
        return Ok(source.clone());
    }
    let text =
        String::from_utf8(file(spec, id.vpath())?.to_vec()).map_err(|_| FileError::InvalidUtf8)?;
    let source = Source::new(id, text);
    parsed
        .lock()
        .unwrap_or_else(|e| e.into_inner())
        .insert(id, source.clone());
    Ok(source)
}
