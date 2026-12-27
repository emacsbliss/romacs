//! Reading message files: a file's head, and many files at once, as a
//! cold page cache waits on the disk once per file.

use crate::folder::{FolderRole, folder_role};
use crate::maildir::{MaildirSubdir, is_archive_export_folder, split_maildir_info};
use crate::model::MailError;
use rusqlite::{Connection, OptionalExtension, params};
use rustc_hash::{FxHashMap, FxHashSet};
use std::io::Read;
use std::path::{Path, PathBuf};

/// Threads reading files at once.
const READERS: usize = 16;

/// The paths of message `m`, as [`paths`] takes them: in one order, for every
/// reader to come upon the same copy first.
pub const PATHS: &str = "(SELECT json_group_array(f.path ORDER BY f.path) FROM files f WHERE f.message_id = m.id)";

/// The paths that [`PATHS`] gave.
#[must_use]
pub fn paths(listed: &str) -> Vec<String> {
    serde_json::from_str(listed).unwrap_or_default()
}

/// The paths of message `id`.
///
/// # Errors
/// Returns `MailError::Db` on `SQLite` failure.
pub fn paths_of(conn: &Connection, id: i64) -> Result<Vec<String>, MailError> {
    let mut stmt = conn.prepare_cached(&format!("SELECT {PATHS} FROM messages m WHERE id = ?1"))?;
    let listed: Option<String> = stmt.query_row([id], |r| r.get(0)).optional()?;
    Ok(listed.map_or_else(Vec::new, |listed| paths(&listed)))
}

/// The first of `paths` that can be read, and its first `max` bytes.
#[must_use]
pub fn read_first(paths: &[String], max: u64) -> Option<(&str, Vec<u8>)> {
    paths.iter().find_map(|path| Some((path.as_str(), read_head(path, max)?)))
}

/// The first `max` bytes of the file at `path`, when it can be read.
#[must_use]
pub fn read_head(path: &str, max: u64) -> Option<Vec<u8>> {
    let mut head = Vec::with_capacity(4096);
    std::fs::File::open(path).ok()?.take(max).read_to_end(&mut head).ok()?;
    Some(head)
}

/// The headers of the file at `path`, and some of what follows.
#[must_use]
pub fn read_headers(path: &str) -> Option<Vec<u8>> {
    let ends = |head: &[u8]| [&b"\n\r\n"[..], b"\n\n"].iter().any(|end| memchr::memmem::find(head, end).is_some());
    // Few have more than 8 KB of them, which need no whole attachments either.
    for max in [8 * 1024, 256 * 1024] {
        let head = read_head(path, max)?;
        if ends(&head) {
            return Some(head);
        }
    }
    read_head(path, u64::MAX)
}

/// When the file at `path` was written, which dates a message without `Date`.
#[must_use]
pub fn modified(path: &str) -> i64 {
    let time = std::fs::metadata(path).and_then(|meta| meta.modified()).unwrap_or(std::time::UNIX_EPOCH);
    time.duration_since(std::time::UNIX_EPOCH).map_or(0, |age| i64::try_from(age.as_secs()).unwrap_or(0))
}

/// Return true if every indexed file of `msg_id` lives in a standalone
/// top-level `*-archive` export folder.
///
/// # Errors
/// Returns `MailError::Db` on `SQLite` failure.
pub fn only_in_archive_export_folders(conn: &Connection, msg_id: i64) -> Result<bool, MailError> {
    Ok(existing_copies(conn, msg_id, None)? == Copies::Exports)
}

#[derive(Clone, Copy, PartialEq, Eq)]
pub(super) enum Copies {
    Exports,
    Intact,
    Other,
}

pub(super) fn maildir_file(path: &str) -> Option<(&Path, &str)> {
    let path = Path::new(path);
    Some((path.parent()?.parent()?, split_maildir_info(path.file_name()?.to_str()?).0))
}

/// Only a local scan needs to distinguish extra deliveries from flag renames.
/// A missing old path may be a move even when the scan deferred its removal.
pub(super) fn existing_copies(conn: &Connection, id: i64, incoming: Option<&str>) -> Result<Copies, MailError> {
    let mut stmt = conn.prepare_cached("SELECT folder, path FROM files WHERE message_id = ?1")?;
    let mut rows = stmt.query([id])?;
    let incoming = incoming.and_then(maildir_file);
    let mut copies = Copies::Other;
    while let Some(row) = rows.next()? {
        if is_archive_export_folder(&row.get::<_, String>(0)?) {
            if copies != Copies::Intact {
                copies = Copies::Exports;
            }
        } else if let Some(new) = incoming {
            let path: String = row.get(1)?;
            // A link followed by an unlink can expose both names of one file.
            if maildir_file(&path) == Some(new) || !Path::new(&path).is_file() {
                return Ok(Copies::Other);
            }
            copies = Copies::Intact;
        } else {
            return Ok(Copies::Other);
        }
    }
    Ok(copies)
}

#[derive(Clone, Copy, PartialEq, Eq)]
pub(super) enum FileSource {
    Rescan,
    Sync,
    Migration,
}

/// Return true when `msg_id` has managed copies, all in spam folders.
/// Standalone archive exports do not participate in server-side moves.
///
/// # Errors
/// Returns `MailError::Db` on `SQLite` failure.
pub fn only_in_spam_folders(conn: &Connection, msg_id: i64) -> Result<bool, MailError> {
    let mut stmt = conn.prepare_cached("SELECT folder FROM files WHERE message_id = ?1")?;
    let mut found = false;
    let mut rows = stmt.query([msg_id])?;
    while let Some(row) = rows.next()? {
        let folder: String = row.get(0)?;
        if is_archive_export_folder(&folder) {
            continue;
        }
        if folder_role(&folder) != FolderRole::Spam {
            return Ok(false);
        }
        found = true;
    }
    Ok(found)
}

/// Load saved Maildir subdirectory mtimes from `dirs`.
///
/// # Errors
/// Returns `MailError::Db` on `SQLite` failure.
pub fn load_dir_mtimes(conn: &Connection) -> Result<FxHashMap<String, (i64, i64)>, MailError> {
    let mut map = FxHashMap::default();
    let mut stmt = conn.prepare("SELECT path, mtime_sec, mtime_nsec FROM dirs")?;
    let mut rows = stmt.query([])?;
    while let Some(row) = rows.next()? {
        map.insert(row.get(0)?, (row.get(1)?, row.get(2)?));
    }
    Ok(map)
}

/// A rename changes both directories. An unreadable destination older than
/// the last successful source listing cannot have received that rename.
/// Keep the source checkpoint for any move we cannot rule out yet.
pub(super) fn defer_possible_moves(
    removed: &mut Vec<String>,
    failed: &mut FxHashSet<PathBuf>,
    saved: &FxHashMap<String, (i64, i64)>,
    started: i64,
    unstable: bool,
) {
    let latest = if unstable {
        started
    } else {
        let times = failed.iter().map(|dir| match crate::maildir::dir_mtime(dir).0 {
            0 => started, // no reliable timestamp
            sec => sec,
        });
        let Some(last) = times.max() else { return };
        last
    };
    removed.retain(|path| {
        let Some(source) = Path::new(path).parent() else { return false };
        if let Some((observed, _)) = saved.get(source.to_string_lossy().as_ref())
            && *observed <= started && !crate::maildir::recent_mtime(latest, *observed)
        {
            return true;
        }
        failed.insert(source.to_owned());
        false
    });
}

/// Persist discovered Maildir subdirectory mtimes into `dirs`.
///
/// # Errors
/// Returns `MailError::Db` on `SQLite` failure.
pub fn save_dir_mtimes(conn: &mut Connection, subdirs: &[MaildirSubdir], started: i64) -> Result<(), MailError> {
    let tx = conn.transaction()?;
    {
        let mut stmt = tx.prepare_cached(
            "INSERT OR REPLACE INTO dirs (path, mtime_sec, mtime_nsec) VALUES (?1, ?2, ?3)",
        )?;
        for sub in subdirs {
            // A negative nanosecond never equals a filesystem timestamp.
            // Replace even a previously trusted entry so we check again.
            let ns = if crate::maildir::recent_mtime(sub.mtime_sec, started) { -1 } else { sub.mtime_nsec };
            stmt.execute(params![sub.dir_path.to_string_lossy().as_ref(), sub.mtime_sec, ns])?;
        }
    }
    tx.commit()?;
    Ok(())
}

/// Load indexed file paths directly inside Maildir subdirectory `dir`.
///
/// # Errors
/// Returns `MailError::Db` on `SQLite` failure.
pub fn load_files_in_dir(conn: &Connection, dir: &Path) -> Result<FxHashSet<String>, MailError> {
    let prefix = format!("{}/", dir.to_string_lossy());
    let upper = format!("{}0", &prefix[..prefix.len() - 1]);
    let mut stmt = conn.prepare("SELECT path FROM files WHERE path >= ?1 AND path < ?2")?;
    let rows = stmt.query_map(params![prefix, upper], |r| r.get::<_, String>(0))?;
    let mut set = FxHashSet::default();
    for r in rows {
        set.insert(r?);
    }
    Ok(set)
}

/// The id notmuch gives a message without a Message-ID: the SHA-1 of the file.
/// Stable across flag renames, and it matches a notmuch dump.
#[must_use]
pub fn content_message_id(bytes: &[u8]) -> String {
    format!("notmuch-sha1-{}", digest(bytes))
}

/// The SHA-1 of a file's `bytes`, which says it is the file that was read.
#[must_use]
pub fn digest(bytes: &[u8]) -> String {
    use sha1::Digest;
    data_encoding::HEXLOWER.encode(&sha1::Sha1::digest(bytes))
}

/// `f` over `items` on up to `READERS` threads, results in order.
pub fn par_map<T: Sync, R: Send + Default + Clone>(items: &[T], f: impl Fn(&T) -> R + Sync) -> Vec<R> {
    let per = items.len().div_ceil(READERS).max(1);
    std::thread::scope(|scope| {
        let chunks: Vec<_> = items
            .chunks(per)
            .map(|chunk| (chunk.len(), scope.spawn(|| chunk.iter().map(&f).collect::<Vec<R>>())))
            .collect();
        chunks
            .into_iter()
            .flat_map(|(len, h)| h.join().unwrap_or_else(|_| vec![R::default(); len]))
            .collect()
    })
}

#[cfg(test)]
mod tests {
    #[test]
    fn content_message_id_matches_notmuch() {
        assert_eq!(
            super::content_message_id(b"abc"),
            "notmuch-sha1-a9993e364706816aba3e25717850c26c9cd0d89d"
        );
    }
}
