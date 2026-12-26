use std::sync::Arc;
use std::time::{Duration, Instant};

use alacritty_terminal::event::{VoidListener, WindowSize};
use alacritty_terminal::event_loop::EventLoop;
use alacritty_terminal::index::Line;
use alacritty_terminal::sync::FairMutex;
use alacritty_terminal::term::{Config, Term, test::TermSize};
use alacritty_terminal::tty::{self, Options, Shell};
use rustix::event::{PollFd, PollFlags, Timespec, poll};

/// The first screen row after a child printing FORMAT exited, all of it read
/// while a publisher held the terminal.
fn row_after_exit(format: &str) -> String {
    let command = vec!["-c".into(), format!("printf '{format}'")];
    let options = Options {
        shell: Some(Shell::new("/bin/sh".into(), command)),
        drain_on_exit: true,
        ..Options::default()
    };
    let size = WindowSize {
        num_lines: 4,
        num_cols: 20,
        cell_width: 1,
        cell_height: 1,
    };
    let pty = tty::new(&options, size, 0).unwrap();
    let master = pty.file().try_clone().unwrap();
    let terminal = Arc::new(FairMutex::new(Term::new(
        Config::default(),
        &TermSize::new(20, 4),
        VoidListener,
    )));
    let publisher = terminal.lock();
    let reader = EventLoop::new(terminal.clone(), VoidListener, pty, true, false)
        .unwrap()
        .spawn();
    let deadline = Instant::now() + Duration::from_secs(20);
    let wait = Timespec {
        tv_sec: 0,
        tv_nsec: 100_000_000,
    };
    loop {
        assert!(Instant::now() < deadline, "the child's output was not read");
        let mut state = [PollFd::new(&master, PollFlags::IN)];
        poll(&mut state, Some(&wait)).unwrap();
        if state[0].revents().contains(PollFlags::HUP)
            && !state[0].revents().contains(PollFlags::IN)
        {
            break;
        }
        std::thread::yield_now();
    }
    drop(publisher);
    drop(reader.join().unwrap());
    let terminal = terminal.lock();
    let row: String = terminal.grid()[Line(0)]
        .into_iter()
        .map(|cell| cell.c)
        .collect();
    row.trim_end().into()
}

#[test]
fn an_exit_keeps_the_last_output() {
    assert_eq!(row_after_exit("last words"), "last words");
    // A synchronized update the program never ended.
    assert_eq!(row_after_exit("\\033[?2026hlast words"), "last words");
}
