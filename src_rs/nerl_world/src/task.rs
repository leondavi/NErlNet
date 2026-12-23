//! One-shot background jobs whose result is polled from the UI thread.

use crate::proc::Waker;
use std::sync::mpsc::{channel, Receiver};

/// A running background computation producing one `T`.
pub struct Task<T> {
    rx: Receiver<T>,
}

impl<T: Send + 'static> Task<T> {
    /// Run `f` on a new thread; the UI is woken when it finishes.
    pub fn spawn(waker: Waker, f: impl FnOnce() -> T + Send + 'static) -> Task<T> {
        let (tx, rx) = channel();
        std::thread::spawn(move || {
            let _ = tx.send(f());
            waker();
        });
        Task { rx }
    }

    /// The result, once available (returns it only once).
    pub fn poll(&self) -> Option<T> {
        self.rx.try_recv().ok()
    }
}

/// Poll an optional task in place, clearing it when it completes.
pub fn take_done<T: Send + 'static>(slot: &mut Option<Task<T>>) -> Option<T> {
    let out = slot.as_ref()?.poll();
    if out.is_some() {
        *slot = None;
    }
    out
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::sync::Arc;
    use std::time::{Duration, Instant};

    #[test]
    fn delivers_once() {
        let mut slot = Some(Task::spawn(Arc::new(|| {}), || 41 + 1));
        let deadline = Instant::now() + Duration::from_secs(5);
        let mut got = None;
        while got.is_none() && Instant::now() < deadline {
            got = take_done(&mut slot);
            std::thread::sleep(Duration::from_millis(5));
        }
        assert_eq!(got, Some(42));
        assert!(slot.is_none());
    }
}
