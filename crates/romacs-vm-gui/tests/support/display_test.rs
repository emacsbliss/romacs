//! Shared helpers for isolated Wayland (`labwc` + `wtype`) and X11 (`Xvfb` + `x11rb`) GUI tests.

use std::ffi::OsStr;
use std::hash::{DefaultHasher, Hash, Hasher};
use std::io::{self, Write};
use std::os::unix::fs::MetadataExt;
use std::path::{Path, PathBuf};
use std::process::{Child, Command, Stdio};

use romacs_infra::display::{DisplaySession, start_labwc, start_xvfb};
use x11rb::connection::Connection;
use x11rb::protocol::xproto::{ConnectionExt, MapState, Window};
use x11rb::reexports::x11rb_protocol::parse_display::parse_display;
use x11rb::rust_connection::{DefaultStream, RustConnection};

pub fn editor_binary() -> PathBuf {
    std::path::absolute(env!("CARGO_BIN_EXE_romacs-vm-gui")).expect("resolve editor binary")
}

/// What `DisplaySession::isolated_command` passes on from this process. A
/// world binds the environment its build reads, so its builder gets the same.
const INHERITED: [&str; 4] = ["PATH", "ROMACS_GNU_SOURCE", "WGPU_BACKEND", "LD_LIBRARY_PATH"];

/// Boot CMD, an editor on its command line already, from the shared world,
/// or from source where there is none. Compiled Lisp stays off either way.
pub fn configure_gui_world(cmd: &mut Command) {
    match gui_world_store() {
        Some(store) => cmd.arg("--world-store").arg(store).env("ROMACS_COMPILED_LISP", "off"),
        None => cmd.env("ROMACS_WORLD", "off"),
    };
}

/// The store of the GUI world the display tests' sessions share, on disk in
/// the target's test directory, or None with `ROMACS_WORLD=off` or where no
/// image can be made. The first test process to ask builds the world, before
/// its session's own time limits start; the others wait for the lock.
pub fn gui_world_store() -> Option<PathBuf> {
    if std::env::var_os("ROMACS_WORLD").as_deref() == Some(OsStr::new("off"))
        || !romacs_vm::world::arena::images_possible()
    {
        return None;
    }
    let base = Path::new(env!("CARGO_TARGET_TMPDIR")).join("gui-test-worlds-cache");
    std::fs::create_dir_all(&base).expect("create the shared world's directory");
    // A world store refuses a path through a symlink.
    let base = base.canonicalize().expect("resolve the shared world's directory");
    let lock = std::fs::File::create(base.join("lock")).expect("open the shared world's lock");
    lock.lock().expect("lock the shared world");
    let (store, prepared, stamp) = (base.join("store"), base.join("prepared"), world_stamp());
    let has_image = || {
        std::fs::read_dir(&store).is_ok_and(|entries| {
            entries.flatten().any(|entry| entry.path().extension().is_some_and(|kind| kind == "rwi"))
        })
    };
    if std::fs::read_to_string(&prepared).ok().as_ref() != Some(&stamp) || !has_image() {
        build_gui_world(&base.join("builder-home"), &store);
        // Whole or not at all: a killed run leaves no stamp for a half-made one.
        let new = base.join("prepared.new");
        std::fs::write(&new, stamp).and_then(|()| std::fs::rename(&new, &prepared)).expect("record the shared world");
    }
    Some(store)
}

/// Build the world in STORE as a test's session would find it: in that
/// session's environment, with no login name, but in the private HOME.
fn build_gui_world(home: &Path, store: &Path) {
    let mut builder = Command::new(editor_binary());
    builder.args(["--loadup", "--world-store"]).arg(store).arg("--world-build").env_clear()
        .envs(INHERITED.iter().filter_map(|name| Some((name, std::env::var_os(name)?))))
        .env("ROMACS_RUNTIME_ROOT", romacs_infra::workspace_root())
        .env("ROMACS_NO_OWN_PAGES", "1").env("ROMACS_COMPILED_LISP", "off").env("LC_ALL", "C.UTF-8");
    for (name, dir) in [
        ("HOME", "home"), ("XDG_RUNTIME_DIR", "runtime"), ("XDG_CACHE_HOME", "cache"), ("XDG_STATE_HOME", "state"),
        ("XDG_CONFIG_HOME", "config"), ("XDG_DATA_HOME", "data"), ("TMPDIR", "tmp"),
    ] {
        std::fs::create_dir_all(home.join(dir)).expect("create the builder's directories");
        builder.env(name, home.join(dir));
    }
    let output = builder.current_dir(home).output().expect("run the world builder");
    let said = String::from_utf8_lossy(&output.stderr);
    let clean = said.lines().any(|line| {
        line.contains("\"mode\":\"prepared\"") && line.contains("launch loadup live") && line.contains("\"lisp_errors\":[]")
    });
    assert!(output.status.success() && clean, "the shared GUI world was not built ({})\nstderr: {said}\nstdout: {}",
        output.status, String::from_utf8_lossy(&output.stdout));
}

/// What the shared world holds for: the executable, the Lisp it loads and
/// the environment its builder inherits.
fn world_stamp() -> String {
    let mut hash = DefaultHasher::new();
    INHERITED.map(std::env::var_os).hash(&mut hash);
    let root = romacs_infra::workspace_root();
    let mut paths = vec![editor_binary(), root.join("lisp"), root.join("etc")];
    while let Some(path) = paths.pop() {
        if path.is_dir() {
            let mut entries: Vec<_> = std::fs::read_dir(&path).unwrap().map(|entry| entry.unwrap().path()).collect();
            entries.sort();
            paths.extend(entries);
        } else if let Ok(meta) = std::fs::metadata(&path) {
            (path, meta.len(), meta.ino(), meta.mtime(), meta.mtime_nsec()).hash(&mut hash);
        }
    }
    format!("{:016x}", hash.finish())
}

pub fn wtype() -> PathBuf {
    std::env::var_os("ROMACS_TEST_WTYPE").map_or_else(|| "wtype".into(), PathBuf::from)
}

fn tool_present(program: &Path) -> bool {
    !matches!(
        Command::new(program)
            .arg("--help")
            .stdout(Stdio::null())
            .stderr(Stdio::null())
            .status(),
        Err(error) if error.kind() == io::ErrorKind::NotFound
    )
}

pub fn start_xvfb_or_skip(root: &Path) -> Option<DisplaySession> {
    let configured = std::env::var_os("ROMACS_DISPLAY_TOOLS").is_some();
    match start_xvfb(root) {
        Ok(session) => Some(session),
        Err(error) if !configured && error.kind() == io::ErrorKind::NotFound => {
            let _ = writeln!(io::stderr(), "skipped: {error}");
            None
        }
        Err(error) => panic!("start isolated Xvfb: {error}"),
    }
}

fn wayland_tools_configured() -> bool {
    std::env::var_os("ROMACS_TEST_WTYPE").is_some() || std::env::var_os("ROMACS_TEST_LABWC").is_some()
}

/// A labwc session and the `wtype` that types into it.
pub fn start_labwc_or_skip(root: &Path, config: &str) -> Option<(DisplaySession, PathBuf)> {
    let wtype_bin = wtype();
    if !tool_present(&wtype_bin) {
        assert!(!wayland_tools_configured(), "missing wtype in configured Wayland run: {}", wtype_bin.display());
        let _ = writeln!(io::stderr(), "skipped: wtype not found ({})", wtype_bin.display());
        return None;
    }
    start_untyped_labwc_or_skip(root, config).map(|session| (session, wtype_bin))
}

/// A keyboard on a labwc session's seat until dropped. The seat has none of
/// its own, and without one no window there gets the focus: a `wtype` that
/// types brings its keyboard, and takes it along when it ends.
pub struct Keyboard(Child);

impl Keyboard {
    pub fn hold(root: &Path, session: &DisplaySession, wtype: &Path) -> Self {
        Self(session.isolated_command(root, &wtype.to_string_lossy()).expect("prepare the seat's keyboard")
            .args(["-s", "120000", "-k", "Shift_L"]).spawn().expect("hold the seat's keyboard"))
    }
}

impl Drop for Keyboard {
    fn drop(&mut self) {
        let _ = self.0.kill();
        let _ = self.0.wait();
    }
}

/// A labwc session for a test that types nothing, so needs no `wtype`.
pub fn start_untyped_labwc_or_skip(root: &Path, config: &str) -> Option<DisplaySession> {
    match start_labwc(root, config) {
        Ok(session) => Some(session),
        Err(error) if !wayland_tools_configured() && error.kind() == io::ErrorKind::NotFound => {
            let _ = writeln!(io::stderr(), "skipped: labwc not found ({error})");
            None
        }
        Err(error) => panic!("start isolated headless labwc: {error}"),
    }
}

pub fn x11_display_and_authority(session: &DisplaySession) -> (&str, PathBuf) {
    let display = session
        .env()
        .iter()
        .find_map(|(key, value)| (key == "DISPLAY").then_some(value.as_str()))
        .expect("Xvfb session publishes DISPLAY");
    let authority = session
        .env()
        .iter()
        .find_map(|(key, value)| (key == "XAUTHORITY").then_some(PathBuf::from(value)))
        .expect("Xvfb session publishes XAUTHORITY");
    (display, authority)
}

fn read_xauth_string(bytes: &mut &[u8]) -> io::Result<Vec<u8>> {
    if bytes.len() < 2 {
        return Err(io::Error::new(io::ErrorKind::UnexpectedEof, "truncated Xauthority length"));
    }
    let len = usize::from(u16::from_be_bytes([bytes[0], bytes[1]]));
    *bytes = &bytes[2..];
    if bytes.len() < len {
        return Err(io::Error::new(io::ErrorKind::UnexpectedEof, "truncated Xauthority field"));
    }
    let (field, rest) = bytes.split_at(len);
    *bytes = rest;
    Ok(field.to_vec())
}

pub fn connect_x11(
    display: &str,
    authority: &Path,
) -> Result<(RustConnection, usize), Box<dyn std::error::Error>> {
    let raw = std::fs::read(authority)?;
    let mut cursor = raw.as_slice();
    if cursor.len() < 2 {
        return Err("empty Xauthority".into());
    }
    cursor = &cursor[2..]; // family
    let _address = read_xauth_string(&mut cursor)?;
    let _number = read_xauth_string(&mut cursor)?;
    let auth_name = read_xauth_string(&mut cursor)?;
    let auth_data = read_xauth_string(&mut cursor)?;

    let parsed = parse_display(Some(display))?;
    let screen = usize::from(parsed.screen);
    let mut last_err = None;
    for addr in parsed.connect_instruction() {
        match DefaultStream::connect(&addr) {
            Ok((stream, _)) => {
                let conn = RustConnection::connect_to_stream_with_auth_info(
                    stream,
                    screen,
                    auth_name,
                    auth_data,
                )?;
                return Ok((conn, screen));
            }
            Err(err) => last_err = Some(err),
        }
    }
    Err(last_err.map_or_else(|| "no X11 connect address".into(), Into::into))
}

pub fn find_viewable_window(
    conn: &RustConnection,
    screen: usize,
    width: u32,
) -> Result<Window, Box<dyn std::error::Error>> {
    let tree = conn.query_tree(conn.setup().roots[screen].root)?.reply()?;
    let mut framed = Vec::new();
    for window in tree.children {
        if conn.get_window_attributes(window)?.reply()?.map_state == MapState::VIEWABLE
            && u32::from(conn.get_geometry(window)?.reply()?.width) == width
        {
            framed.push(window);
        }
    }
    let [window] = framed.as_slice() else {
        return Err(format!("Expected one visible {width}px X11 window, found {framed:?}").into());
    };
    Ok(*window)
}
