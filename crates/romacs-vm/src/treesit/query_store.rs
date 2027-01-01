//! The decisions of query analysis (`query::GrammarGraphs`) on disk:
//! `STORE/queries/ENGINE/GRAMMAR`, in the compiled-Lisp store, a file of
//! records for each bundled grammar. ENGINE digests the query compiler's
//! sources and the locked grammars, all a decision depends on besides the
//! text, so another build keeps the decisions unless one of those changed.
//!
//! Records are appended whole, each with its checksum. A file with a
//! damaged one is removed, and its queries analysed again. A failure to
//! read or write costs an analysis, never a wrong answer. The user's own
//! grammars are not kept: nothing cheap identifies their tables.
use super::native::Language;
use crate::host;
use std::io::{Read, Write};
use std::path::PathBuf;

const ENGINE: &str = env!("ROMACS_QUERY_ENGINE");

/// LANGUAGE's file, for a bundled grammar in a process with a store.
fn file(language: &Language) -> Option<PathBuf> {
    let store = crate::compiled_lisp::store_dir()?;
    let bundled = super::bundled_grammars().iter()
        .find(|grammar| Language::from_function(grammar.language).address() == language.address())?;
    Some(store.join("queries").join(ENGINE).join(bundled.name))
}

/// The records kept for LANGUAGE.
pub(super) fn read(language: &Language) -> Vec<u8> {
    let mut bytes = Vec::new();
    // HOST(via lookup): reached from the store's entry
    if let Some(mut file) = file(language).and_then(|path| host::open_store_file(path, host::StoreOpen::Read).ok())
        && file.read_to_end(&mut bytes).is_err()
    {
        bytes.clear();
    }
    bytes
}

/// Add RECORDS to LANGUAGE's, in one write, so another process's fall
/// before or after them.
pub(super) fn append(language: &Language, records: &[u8]) {
    let Some(path) = file(language) else { return };
    // HOST(via publish): reached from the store's entry
    let _ = path.parent().map_or(Ok(()), host::create_dir_all)
        // HOST(via publish): reached from the store's entry
        .and_then(|()| host::open_store_file(&path, host::StoreOpen::Append))
        .and_then(|mut file| file.write_all(records));
}

/// Forget LANGUAGE's records, one of them damaged.
pub(super) fn remove(language: &Language) {
    if let Some(path) = file(language) {
        // HOST(via prune): reached from the store's entry
        let _ = host::remove_file(path);
    }
}
