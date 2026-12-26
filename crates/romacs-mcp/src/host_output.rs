//! Drain the harness's stdout before publishing exit, even when sending
//! an earlier batch to the editor took longer than the harness ran.

use rustix::event::{PollFd, PollFlags, poll};
use std::io::{self, Read, Take};
use std::os::unix::net::UnixStream;
use std::process::ChildStdout;

struct Output {
    pipe: Take<ChildStdout>,
    exit: Option<UnixStream>,
}

pub(super) fn until_exit(stdout: ChildStdout, exit: UnixStream) -> impl Read {
    Output {
        pipe: stdout.take(u64::MAX),
        exit: Some(exit),
    }
}

impl Read for Output {
    fn read(&mut self, buf: &mut [u8]) -> io::Result<usize> {
        if let Some(exit) = &self.exit {
            let pipe = self.pipe.get_ref();
            let mut ready = [
                PollFd::new(pipe, PollFlags::IN),
                PollFd::new(exit, PollFlags::IN),
            ];
            poll(&mut ready, None)?;
            // A descendant can keep writing. Freeze the remaining byte
            // count once the harness is gone, including a partial line.
            if !ready[1].revents().is_empty() {
                self.exit = None;
                self.pipe.set_limit(rustix::io::ioctl_fionread(pipe)?);
            }
        }
        self.pipe.read(buf)
    }
}
