//! The files a drag from another program brings, by the names in its URI
//! list. Only a file of this machine is one: nothing here is a request to
//! fetch, browse or insert what a program happened to drag.
use std::sync::Arc;

/// What became of the files let go as the drop NUMBER, counted from the
/// first of the session.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct FileDrop {
    pub number: u64,
    pub step: DropStep,
}

/// A drop's two steps, in this order. Only the first is the user's: input
/// that came between them came after the drop.
#[derive(Clone, Debug, PartialEq, Eq)]
pub enum DropStep {
    LetGo,
    Named(Arc<DroppedFiles>),
}

/// What a drag brings. Both lists empty, its names never came.
#[derive(Clone, Debug, Default, PartialEq, Eq)]
pub struct DroppedFiles {
    /// Absolute local names, in the source's order.
    pub paths: Vec<String>,
    /// The entries that name no local file, as they came.
    pub refused: Vec<String>,
}

impl DroppedFiles {
    /// The files of ENTRIES, a `text/uri-list` dropped on the machine HOST.
    #[must_use]
    pub fn from_uris(entries: Vec<String>, host: &str) -> Self {
        let mut files = Self::default();
        for entry in entries.into_iter().filter(|entry| !entry.is_empty() && !entry.starts_with('#')) {
            match local_path(&entry, host) {
                Some(path) => files.paths.push(path),
                None => files.refused.push(entry),
            }
        }
        files
    }
}

/// The local file ENTRY names. `AppKit`'s older lists hold names, not URIs:
/// `/a%20b` there is a file with a percent sign.
fn local_path(entry: &str, host: &str) -> Option<String> {
    let path = if entry.starts_with('/') { entry.to_owned() } else { uri_path(entry, host)? };
    (!path.contains('\0')).then_some(path)
}

/// The path of the `file` URI, decoded once: `file:/p`, `file:///p` or
/// `file://HOST/p`. Sources leave `#` and `?` unescaped, so they end nothing.
fn uri_path(uri: &str, host: &str) -> Option<String> {
    let (scheme, rest) = uri.split_once(':')?;
    if !scheme.eq_ignore_ascii_case("file") { return None; }
    let path = match rest.strip_prefix("//") {
        Some(rest) => {
            let (authority, path) = rest.split_at(rest.find('/')?);
            if !is_here(authority, host) { return None; }
            path
        }
        None => rest,
    };
    if path.starts_with('/') { percent_decoded(path) } else { None }
}

fn is_here(authority: &str, host: &str) -> bool {
    authority.is_empty()
        || authority.eq_ignore_ascii_case("localhost")
        || !host.is_empty() && authority.eq_ignore_ascii_case(host)
}

/// TEXT with each `%XX` its byte: None for an escape cut short, or bytes
/// that are no UTF-8.
fn percent_decoded(text: &str) -> Option<String> {
    let (mut bytes, mut decoded) = (text.bytes(), Vec::with_capacity(text.len()));
    while let Some(byte) = bytes.next() {
        decoded.push(if byte == b'%' { (hex(bytes.next()?)? << 4) | hex(bytes.next()?)? } else { byte });
    }
    String::from_utf8(decoded).ok()
}

fn hex(digit: u8) -> Option<u8> {
    char::from(digit).to_digit(16).and_then(|value| u8::try_from(value).ok())
}

#[cfg(test)]
mod tests {
    use super::DroppedFiles;

    fn dropped(entry: &str) -> DroppedFiles { DroppedFiles::from_uris(vec![entry.into()], "Desk") }

    /// Decoded once, whatever a name holds, and only of this machine.
    #[test]
    fn an_entry_is_the_local_file_it_names() {
        for (entry, path) in [
            ("file:///tmp/a.txt", "/tmp/a.txt"),
            ("file:/tmp/a.txt", "/tmp/a.txt"),
            ("FILE://localhost/tmp/a.txt", "/tmp/a.txt"),
            ("file://desk/tmp/a.txt", "/tmp/a.txt"),
            ("file:///tmp/%CE%B1%20%2B%23.txt", "/tmp/α +#.txt"),
            ("file:///tmp/+%20α?#b.txt", "/tmp/+ α?#b.txt"),
            // The file is named `a%20b`: decoded twice it would be another.
            ("file:///tmp/a%2520b", "/tmp/a%20b"),
            ("file:///tmp/dir/", "/tmp/dir/"),
            ("/tmp/a%20b", "/tmp/a%20b"),
        ] {
            assert_eq!(dropped(entry), DroppedFiles { paths: vec![path.into()], refused: vec![] }, "{entry}");
        }
        for entry in [
            "https://example.org/a.txt", "file://elsewhere/tmp/a.txt", "file://desk.evil/tmp/a", "file:a.txt",
            "file:./a.txt", "file://localhost", "a.txt", "~/a.txt", "file:///tmp/%", "file:///tmp/%2", "file:///tmp/%zz",
            "file:///tmp/%+1", "file:///tmp/%ff", "file:///tmp/a%00b", "/tmp/a\0b", "javascript:alert(1)",
        ] {
            assert_eq!(dropped(entry), DroppedFiles { paths: vec![], refused: vec![entry.into()] }, "{entry}");
        }
        // A machine that does not know its name is not every machine.
        assert_eq!(DroppedFiles::from_uris(vec!["file:///a".into()], "").refused.len(), 0);
        assert_eq!(DroppedFiles::from_uris(vec!["file://x/a".into()], "").refused.len(), 1);
    }

    /// One bad entry costs only itself, and the rest keep their order.
    #[test]
    fn a_bad_entry_leaves_the_others() {
        let entries = ["# from a file manager", "file:///c", "ftp://h/x", "file:///a", "", "file:///b"].map(String::from);
        assert_eq!(DroppedFiles::from_uris(entries.into(), "desk"), DroppedFiles {
            paths: ["/c", "/a", "/b"].map(String::from).into(),
            refused: vec!["ftp://h/x".into()],
        });
    }
}
