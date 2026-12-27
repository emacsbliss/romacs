//! What a request gets whose answering panics: an error, and the daemon goes on.

use super::{Client, reply};
use crate::model::MailError;
use crate::proto::RpcRequest;
use std::panic::{AssertUnwindSafe, catch_unwind};

/// A query, a tag removed or, once that is committed, added: as this, a test's
/// request panics there.
#[cfg(test)]
pub(crate) const PLANTED: &str = "planted-panic";

/// Panic if a test planted that among `texts`.
#[cfg(test)]
pub(crate) fn planted<T: AsRef<str>>(texts: &[T]) {
    assert!(!texts.iter().any(|text| text.as_ref() == PLANTED));
}

/// Run `work`, or `None` when it panics.  What it leaves is then as whole as
/// after an error: a transaction and file renames not kept are undone as they
/// are dropped, and `lock` says what a panic under a lock means.
pub(super) fn survive<T>(work: impl FnOnce() -> T) -> Option<T> {
    catch_unwind(AssertUnwindSafe(work)).ok()
}

/// The error for a request of `method` that was cut short.  A `send` can have
/// reached the server: nothing may offer to send it again unseen.
pub(super) fn error(method: &str) -> MailError {
    if method == "send" {
        MailError::Unconfirmed("internal error in the mail helper: the mail may have been sent".into())
    } else {
        MailError::Internal("internal error in the mail helper: this was not finished".into())
    }
}

impl Client {
    /// Answer `req`; whether the client is still there.
    pub(super) fn answer(&self, req: RpcRequest) -> bool {
        let (id, method) = (req.id.clone(), req.method.clone());
        survive(|| self.dispatch(req)).unwrap_or_else(|| reply(&self.out, &id, Err(error(&method))))
    }
}
