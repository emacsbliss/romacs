//! The live Lisp startup sequence, including restored sessions.
use crate::{cli, diagnostics, echo, leave_evaluator_busy, prompt, startup, user_init, world};
use romacs_display_runtime::paint_host::PaintSender;
use romacs_vm::Vm;
use romacs_vm_gui::stderr::diagnostic_line;
use std::cell::RefCell;

pub(super) fn initialize(
    vm: &mut Vm,
    session: &super::Session<'_>,
    carry: Option<world::Carry>,
    store_problem: Option<&str>,
    window: &mut crate::launch::Window,
) -> Result<bool, String> {
    let options = session.options;
    // Only an interactive prompt can take the early window from the
    // loading screen before the server chooses its landing or first file.
    if options.server.name.is_some() {
        session.host.borrow_mut().server = Some(prompt::ServerWindow {
            state: prompt::ServerState::Starting { frame: options.server.frame }, title: "romacs".into(),
        });
    }
    let (started, font) = start(vm, carry)?;
    startup::mark_phase("session-lisp");
    if matches!(window, crate::launch::Window::Opening(_)) {
        let mut host = session.host.borrow_mut();
        if window.ready(&mut host, session.sender.input(), &session.native_ready)? {
            startup::mark_phase("surface-ready");
        } else if matches!(window, crate::launch::Window::Closed) {
            host.end_loading();
            host.discard = None;
            if let Some(server) = &mut host.server { server.state = prompt::ServerState::Starting { frame: false }; }
            startup::mark_phase("surface-closed");
        } else {
            return Ok(false);
        }
    }
    if let Err(error) = echo::install(vm) { diagnostic_line(&format!("romacs: echo area: {error}")); }
    // This process's command log, from before the init (lisp/session/romacs-usage-log.el).
    if let Err(error) = vm.eval_source("(romacs-usage-log-start)") {
        diagnostic_line(&format!("romacs: usage log: {error}"));
    }
    let flags: Vec<_> = options.restart.flags.iter().map(|arg| startup::lisp_string(arg)).collect();
    vm.eval_source(&format!("(setq romacs--restart-flags '({}))", flags.join(" ")))?;
    if options.restart.restoring { vm.eval_source("(setq romacs-checkpoint--inhibit-recovery t)")?; }
    startup::before_init(vm, options.init == cli::Init::Quick)?;
    // The user's settings, packages, init and what runs after it are
    // Lisp that may not end: C-g quits it, as GNU's startup lets it
    // (the evaluator is busy to the input thread until its first wait).
    // Each step goes on past a quit; Romacs's own defaults before them
    // are not quit (a C-g then waits as a key).
    vm.enter_busy();
    if options.init == cli::Init::User {
        user_init::configure(vm);
    }
    if interrupted(vm, session) { return Ok(false); }
    finish(vm, session.sender, &started, store_problem);
    if interrupted(vm, session) { return Ok(false); }
    report(&started);
    geometry(vm, &session.engine, font.as_ref())?;
    Ok(true)
}

// A termination signal stops a startup read. Release its owner before
// running kill-emacs. Display loss has its own save path.
fn interrupted(vm: &mut Vm, session: &super::Session<'_>) -> bool {
    if !session.options.server.launches_frame() || !session.host.borrow().closed || !crate::termination_pending() { return false; }
    if !crate::display_loss::pending() { vm.acknowledge_terminal_close(); }
    true
}

fn start(vm: &mut Vm, carry: Option<world::Carry>) -> Result<(startup::Started, Option<world::LaunchFont>), String> {
    if carry.is_none() {
        vm.eval_source(world::INTERPROGRAM)?;
    }
    // The launch font's face, as source: declared BEFORE GNU's Lisp, so
    // GNU's own `defface' (custom.el) leaves the declared face alone. A
    // restored session sets it first, as no world holds it.
    let font = world::LaunchFont::from_env()?;
    let started = if let Some(carry) = carry {
        if let Some(font) = &font { vm.eval_source(&font.restored())?; }
        // As a fresh process takes the per-process startup steps.
        vm.eval_source("(romacs-world-restart)")?;
        startup::mark_phase("world-restart");
        startup::resume_loadup(vm, carry.loadup)?
    } else {
        startup::initialize_loadup(vm, font.as_ref().map(world::LaunchFont::declaration).as_deref())?
    };
    Ok((started, font))
}

fn finish(vm: &mut Vm, sender: &PaintSender, started: &startup::Started, store_problem: Option<&str>) {
    startup::mark_phase("user-init");
    if let Some(reason) = store_problem && let Err(error) = vm.eval_source(&world::store_warning_form(reason)) {
        diagnostic_line(&format!("romacs: world store warning: {error}"));
    }
    // Romacs's own Lisp that failed to load, which the launch went on without.
    if let Err(error) = startup::report_lisp_errors(vm) {
        diagnostic_line(&format!("romacs: Lisp errors: {error}"));
    }
    let finished = startup::finish_loadup(vm, started);
    // The startup Lisp a C-g could quit has run: one typed late waits
    // for the first read.
    leave_evaluator_busy(vm, sender);
    // As GNU's command loop reports an error that ends `command-line-1';
    // else startup's own message is shown, as GNU's first redisplay
    // shows it before the command loop's first timer runs.
    match finished {
        Err(error) => {
            diagnostic_line(&format!("romacs: startup after init failed: {error}"));
            // Shown with the first Lisp error startup went past, often its cause.
            let shown = startup::first_noted_lisp_error().map_or_else(|| error.clone(),
                |first| format!("Romacs Lisp failed: {first}; then: {error}"));
            let _ = echo::show(vm, &shown);
        }
        Ok(()) => {
            // A session that came up degraded says why first.
            if let Some(first) = startup::first_noted_lisp_error() {
                let _ = echo::show(vm, &format!("Romacs Lisp failed: {first}"));
            // Not fatal: a quit typed late (`quit-flag') may end it.
            } else if let Err(error) = echo::show_current_message(vm) {
                diagnostic_line(&format!("romacs: startup message: {error}"));
            }
        }
    }
    startup::mark_phase("finish-loadup");
}

fn report(started: &startup::Started) {
    diagnostic_line(&format!("romacs: {}", started.status()));
    if diagnostics() {
        for line in started.loadup.table().lines() { diagnostic_line(&format!("romacs-loadup: {line}")); }
    }
}

/// The selected root takes the default face's cell, at the size the VM has
/// for it: an init read may have consumed its window's configure.
fn geometry(vm: &mut Vm, engine: &RefCell<romacs_layout::LayoutEngine>, font: Option<&world::LaunchFont>) -> Result<(), String> {
    let face = vm.display_default_face()?;
    if let Some(font) = font {
        diagnostic_line(&format!("romacs: font family={} points={} pixels={}", face.family, font.points, face.pixel_size));
    } else {
        diagnostic_line(&format!("romacs: font family={} pixels={}", face.family, face.pixel_size));
    }
    let (lh, cw) = engine.borrow_mut().frame_metrics(&face)?;
    let (width, height) = vm.host_size(vm.selected_root_id()).ok_or("no frame is selected")?;
    vm.set_frame_geometry(width, height, lh, cw)
}

/// A server listens before its first window, which a client asks for
/// (lisp/session/romacs-server.el); one that cannot listen ends here.
pub(super) fn listen(vm: &mut Vm, host: &RefCell<prompt::Shared>, server: &cli::Server) -> Result<(), String> {
    let Some(name) = &server.name else { return Ok(()) };
    if let Some(window) = &mut host.borrow_mut().server {
        window.state = prompt::ServerState::Hidden;
    }
    vm.eval_source(&format!("(progn (require 'romacs-server) (romacs-server-start {}))", startup::lisp_string(name)))
        .map_err(|error| format!("server {name}: {error}"))?;
    // `daemonp' kept startup from showing the screen, and the window
    // paints before the client that asked for it is served.
    if server.landing && let Err(error) = vm.eval_source("(romacs-server--landing)") {
        diagnostic_line(&format!("romacs: landing: {error}"));
    }
    startup::mark_phase("server");
    Ok(())
}

#[test]
fn startup_read_resize_belongs_to_its_root() {
    use romacs_vm::{CommandEvent, HostEvent, HostFrame, HostInput, WindowEnd};
    struct Reader(Option<HostEvent>);
    impl HostInput for Reader {
        fn top_level_frames(&mut self) -> bool { true }
        fn input_pending(&mut self) -> bool { false }
        fn redisplay(&mut self, _: HostFrame<'_>) -> Result<Vec<WindowEnd>, String> { Ok(Vec::new()) }
        fn next_event(&mut self, _: Option<std::time::Duration>) -> Result<HostEvent, String> {
            Ok(self.0.take().unwrap_or(HostEvent::Key(CommandEvent::Character(120))))
        }
    }
    let mut vm = Vm::new();
    vm.install_lisp_prelude().unwrap();
    let requested = (1280, 900);
    let engine = RefCell::new(romacs_vm_gui::bundled_fonts::layout_engine().unwrap());
    let launched = |vm: &mut Vm| {
        geometry(vm, &engine, None).unwrap();
        vm.host_size(vm.selected_root_id()).unwrap()
    };
    vm.set_frame_geometry(requested.0, requested.1, 20, 10).unwrap();
    vm.set_host_input(Some(Box::new(Reader(Some(HostEvent::Resize { stamp: 0, width: 480, height: 360, scale: 1.0 })))));
    assert_eq!(launched(&mut vm), requested);
    vm.eval_source("(read-event)").unwrap();
    assert_eq!(launched(&mut vm), (480, 360));

    vm.eval_source("(set-buffer (window-buffer)) (select-frame (romacs--create-frame nil))").unwrap();
    assert_ne!(vm.selected_root_id(), romacs_display_runtime::paint_host::INITIAL_FRAME);
    vm.set_frame_geometry(640, 400, 20, 10).unwrap();
    assert_eq!(launched(&mut vm), (640, 400));
}
