//! One short-lived worker per compressed history read. Killing the worker
//! releases the directory lock. No reader opens the staging name.
use std::fs::{self, DirBuilder, File, Metadata, OpenOptions};
use std::io::{self, BufRead, Read, Write};
use std::os::unix::fs::{DirBuilderExt, MetadataExt, OpenOptionsExt};
use std::path::{Path, PathBuf};

const LIMIT: u64 = 2 << 30;
const STAGING: &str = ".romacs-rollout-opening";

pub(super) fn unpack(paths: &[String]) -> Result<i32, String> {
    let [source, cache] = paths else { return Err("expected a rollout and cache directory".into()) };
    let name = prepare(Path::new(source), Path::new(cache), LIMIT)
        .map_err(|error| format!("Cannot open compressed history: {error}"))?;
    println!("{name}");
    Ok(0)
}

// A replacement or an in-place rewrite with a restored mtime changes this key.
fn generation(meta: &Metadata) -> String {
    format!("v1-{}-{}-{}-{}-{}", meta.dev(), meta.ino(), meta.len(), meta.ctime(), meta.ctime_nsec())
}

fn lock(dir: &Path) -> io::Result<File> {
    DirBuilder::new().mode(0o700).recursive(true).create(dir)?;
    // A trailing separator makes lstat follow the final symlink.
    let meta = dir.components().as_path().symlink_metadata()?;
    if !meta.is_dir() || meta.uid() != rustix::process::geteuid().as_raw() || meta.mode() & 0o777 != 0o700 {
        return Err(io::Error::other("expected a private 0700 cache directory"));
    }
    let guard = File::open(dir)?;
    guard.lock()?;
    // Only the lock holder can have a writer. Recover after a killed worker.
    match fs::remove_file(dir.join(STAGING)) {
        Err(err) if err.kind() != io::ErrorKind::NotFound => Err(err),
        _ => Ok(guard),
    }
}

fn unchanged(source: &Path, meta: &Metadata) -> io::Result<()> {
    if generation(&source.metadata()?) != generation(meta) {
        return Err(io::Error::other("rollout changed while opening; retry"));
    }
    Ok(())
}

fn prepare(source: &Path, dir: &Path, limit: u64) -> io::Result<String> {
    let _guard = lock(dir)?;
    let meta = source.metadata()?;
    if !meta.is_file() || meta.len() > limit {
        return Err(io::Error::other("expected a regular archive within the cache limit"));
    }
    // Keep the original stem: the title reader checks its UUID against session_meta.
    let stem = source
        .file_stem()
        .and_then(|s| s.to_str())
        .filter(|s| s.bytes().all(|b| b.is_ascii_alphanumeric() || b"-_.".contains(&b)))
        .ok_or_else(|| io::Error::other("invalid rollout filename"))?;
    let key = format!("{}-{stem}", generation(&meta));
    let target = dir.join(&key);
    if let Ok(saved) = target.symlink_metadata() {
        if saved.is_file() && saved.mode() & 0o777 == 0o600 && saved.len() > 0 && saved.len() <= limit {
            unchanged(source, &meta)?;
            File::open(&target)?.set_modified(std::time::SystemTime::now())?;
            return Ok(key);
        }
        fs::remove_file(&target)?;
    }
    let input = File::open(source)?;
    unchanged(source, &input.metadata()?)?;
    let staging = dir.join(STAGING);
    let result = expand(input.take(meta.len()), &staging, dir, limit)
        .and_then(|()| publish(source, &meta, &staging, &target));
    if result.is_err() {
        let _ = fs::remove_file(staging);
    }
    result.map(|()| key)
}

fn publish(source: &Path, original: &Metadata, staging: &Path, target: &Path) -> io::Result<()> {
    unchanged(source, original)?;
    fs::rename(staging, target)
}

struct Space {
    used: u64,
    limit: u64,
    oldest: Vec<(std::time::SystemTime, PathBuf, u64)>,
}

impl Space {
    fn scan(dir: &Path, limit: u64) -> io::Result<Self> {
        let mut oldest = Vec::new();
        let mut used = 0;
        for entry in fs::read_dir(dir)? {
            let entry = entry?;
            if !entry.file_name().as_encoded_bytes().starts_with(b"v1-") {
                continue;
            }
            let meta = entry.metadata()?;
            used += meta.len();
            oldest.push((meta.modified()?, entry.path(), meta.len()));
        }
        oldest.sort_unstable_by(|a, b| b.cmp(a));
        Ok(Self { used, limit, oldest })
    }

    fn reserve(&mut self, bytes: u64) -> io::Result<()> {
        while self.used + bytes > self.limit {
            let (_, path, size) = self.oldest.pop().ok_or_else(|| io::Error::other("rollout exceeds cache limit"))?;
            fs::remove_file(path)?;
            self.used -= size;
        }
        self.used += bytes;
        Ok(())
    }
}

// Reserve each chunk before writing. Even the temporary copy counts against the limit.
fn expand(input: impl Read, staging: &Path, dir: &Path, limit: u64) -> io::Result<()> {
    let mut space = Space::scan(dir, limit)?;
    let mut input = io::BufReader::new(input);
    // Reject a known oversize frame before making room for the first chunk.
    // Unknown sizes and concatenated frames still need the streaming limit.
    if let Ok(Some(size)) = zstd::zstd_safe::get_frame_content_size(input.fill_buf()?)
        && size > limit
    {
        return Err(io::Error::other("rollout exceeds cache limit"));
    }
    let mut decoder = zstd::Decoder::with_buffer(input)?;
    decoder.window_log_max(27)?; // Reject frames requiring more than 128 MiB of history.
    let mut output = OpenOptions::new().create_new(true).write(true).mode(0o600).open(staging)?;
    let mut chunk = vec![0; 128 << 10];
    let mut written = 0;
    loop {
        let n = decoder.read(&mut chunk)?;
        if n == 0 {
            break;
        }
        written += n as u64;
        if written > limit {
            return Err(io::Error::other("rollout exceeds cache limit"));
        }
        space.reserve(n as u64)?;
        output.write_all(&chunk[..n])?;
    }
    if written == 0 {
        return Err(io::Error::other("empty rollout"));
    }
    output.sync_all()
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::os::unix::fs::PermissionsExt;

    #[test]
    fn concurrent_reads_share_one_private_copy() -> io::Result<()> {
        let home = tempfile::tempdir()?;
        let source = home.path().join("rollout-one.jsonl.zst");
        let dir = home.path().join("cache");
        let bytes = zstd::encode_all("one".as_bytes(), 1)?;
        fs::write(&source, &bytes)?;
        let open = || prepare(&source, &dir, 100);
        let names = std::thread::scope(|s| {
            let other = s.spawn(open);
            (open(), other.join().expect("second open"))
        });
        let name = names.0?;
        assert_eq!(names.1?, name);
        assert_eq!(dir.metadata()?.mode() & 0o777, 0o700);
        let copy = dir.join(name);
        let original = copy.metadata()?;
        assert_eq!(original.mode() & 0o777, 0o600);
        assert_eq!(dir.join(open()?).metadata()?.ino(), original.ino());
        assert_eq!(fs::read(&source)?, bytes);
        fs::write(&source, zstd::encode_all("two".as_bytes(), 1)?)?;
        assert_eq!(fs::read(dir.join(open()?))?, b"two");
        assert_eq!(fs::read(copy)?, b"one");
        fs::set_permissions(&dir, fs::Permissions::from_mode(0o755))?;
        assert!(open().is_err());
        Ok(())
    }

    #[test]
    fn failed_frames_and_killed_writers_leave_no_readable_prefix() -> io::Result<()> {
        let home = tempfile::tempdir()?;
        let source = home.path().join("rollout-two.jsonl.zst");
        let dir = home.path().join("cache");
        let mut frame = zstd::encode_all(&vec![0_u8; 500_000][..], 1)?;
        fs::create_dir(&dir)?;
        fs::set_permissions(&dir, fs::Permissions::from_mode(0o700))?;
        fs::write(dir.join(STAGING), "interrupted")?;
        for (limit, len) in [(1024, frame.len()), (600_000, frame.len() - 1)] {
            fs::write(&source, &frame[..len])?;
            assert!(prepare(&source, &dir, limit).is_err());
            assert_eq!(fs::read_dir(&dir)?.count(), 0);
        }
        frame.extend_from_slice(b"garbage");
        fs::write(&source, frame)?;
        assert!(prepare(&source, &dir, 600_000).is_err());
        assert_eq!(fs::read_dir(&dir)?.count(), 0);
        Ok(())
    }

    #[test]
    fn evict_oldest_without_interrupting_a_reader() -> io::Result<()> {
        let home = tempfile::tempdir()?;
        let dir = home.path().join("cache");
        let add = |name, byte| -> io::Result<PathBuf> {
            let source = home.path().join(name);
            fs::write(&source, zstd::encode_all(&[byte; 90][..], 1)?)?;
            Ok(dir.join(prepare(&source, &dir, 200)?))
        };
        let first = add("first.zst", 1)?;
        let mut reader = File::open(&first)?;
        reader.set_modified(std::time::UNIX_EPOCH)?;
        let second = add("second.zst", 2)?;
        let third = add("third.zst", 3)?;
        assert!(!first.exists());
        assert!(second.exists() && third.exists());
        let mut kept = Vec::new();
        reader.read_to_end(&mut kept)?;
        assert_eq!(kept, [1; 90]);
        Ok(())
    }

    #[test]
    fn rejects_symlink_even_with_directory_separator() -> io::Result<()> {
        let home = tempfile::tempdir()?;
        let cache = home.path().join("cache");
        let alias = home.path().join("alias");
        lock(&cache)?;
        std::os::unix::fs::symlink(&cache, &alias)?;
        assert!(lock(&alias.join("")).is_err());
        Ok(())
    }

    #[test]
    fn reject_oversize_before_evicting() -> io::Result<()> {
        let home = tempfile::tempdir()?;
        let dir = home.path().join("cache");
        let source = home.path().join("one.zst");
        fs::write(&source, zstd::encode_all(&vec![2; 150_000][..], 1)?)?;
        let saved = dir.join(prepare(&source, &dir, 200_000)?);
        let mut compressor = zstd::bulk::Compressor::new(1)?;
        fs::write(&source, compressor.compress(&vec![1; 300_000])?)?;
        assert!(prepare(&source, &dir, 200_000).is_err());
        assert!(saved.exists());
        Ok(())
    }

    #[test]
    fn cache_hits_refresh_eviction_order() -> io::Result<()> {
        let home = tempfile::tempdir()?;
        let dir = home.path().join("cache");
        let source = home.path().join("one.zst");
        fs::write(&source, zstd::encode_all("small".as_bytes(), 1)?)?;
        let saved = dir.join(prepare(&source, &dir, 100)?);
        File::open(&saved)?.set_modified(std::time::UNIX_EPOCH)?;
        prepare(&source, &dir, 100)?;
        assert!(saved.metadata()?.modified()? > std::time::UNIX_EPOCH);
        Ok(())
    }

    #[test]
    fn replacement_after_expansion_never_publishes_stale_bytes() -> io::Result<()> {
        let home = tempfile::tempdir()?;
        let source = home.path().join("one.zst");
        let staging = home.path().join(STAGING);
        let target = home.path().join("ready");
        fs::write(&source, zstd::encode_all("first".as_bytes(), 1)?)?;
        let meta = source.metadata()?;
        expand(File::open(&source)?, &staging, home.path(), 100)?;
        fs::write(&source, zstd::encode_all("second".as_bytes(), 1)?)?;
        assert!(publish(&source, &meta, &staging, &target).is_err());
        assert!(!target.exists());
        Ok(())
    }

    #[test]
    fn reject_frame_with_excess_window() -> io::Result<()> {
        let home = tempfile::tempdir()?;
        let source = home.path().join("wide.zst");
        // Valid one-byte frame declaring a 256 MiB window.
        let frame = [0x28, 0xb5, 0x2f, 0xfd, 0, 0x90, 9, 0, 0, b'x'];
        fs::write(&source, frame)?;
        assert!(prepare(&source, &home.path().join("cache"), 100).is_err());
        Ok(())
    }
}
