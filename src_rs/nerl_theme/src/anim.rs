//! Animation helpers with a global "reduce motion" switch.
//!
//! Animations only request repaints while they are visible, and every helper
//! returns a static value when reduce-motion is on.

use egui::{Context, Id};
use std::time::Duration;

fn key() -> Id {
    Id::unique("nerl_theme.reduce_motion")
}

/// Turn decorative motion (pulses, particles, flowing dashes) on or off.
pub fn set_reduce_motion(ctx: &Context, reduce: bool) {
    ctx.data_mut(|d| d.insert_temp(key(), reduce));
}

pub fn reduce_motion(ctx: &Context) -> bool {
    ctx.data(|d| d.get_temp::<bool>(key())).unwrap_or(false)
}

/// Seconds since start (frozen at 0 with reduce-motion).
pub fn time(ctx: &Context) -> f64 {
    if reduce_motion(ctx) {
        0.0
    } else {
        ctx.input(|i| i.time)
    }
}

/// A smooth 0→1→0 pulse with the given period (seconds).
pub fn pulse(ctx: &Context, period: f64) -> f32 {
    if reduce_motion(ctx) {
        return 0.5;
    }
    let t = ctx.input(|i| i.time);
    (0.5 - 0.5 * (t * std::f64::consts::TAU / period).cos()) as f32
}

/// A 0→1 sawtooth phase (for flowing particles).
pub fn phase(ctx: &Context, period: f64) -> f32 {
    if reduce_motion(ctx) {
        return 0.0;
    }
    (ctx.input(|i| i.time) / period).fract() as f32
}

/// Eased hover/selection value (0..1) for an id.
pub fn hover(ctx: &Context, id: Id, on: bool) -> f32 {
    if reduce_motion(ctx) {
        return if on { 1.0 } else { 0.0 };
    }
    ctx.animate_bool_with_time(id, on, 0.16)
}

/// Frame interval of decorative motion while the window is focused (~30 fps:
/// smooth for flowing dashes and pulses, a fraction of the display rate's cost).
pub const DECORATIVE_FRAME: Duration = Duration::from_millis(33);

/// When the next decorative frame is due: `None` pauses the motion (window in
/// the background or minimized). The motion is time-based, so it resumes in
/// phase when the window is focused again; real updates (data, input, workers)
/// still repaint through their own requests.
pub fn decorative_frame_delay(focused: bool, minimized: bool) -> Option<Duration> {
    if minimized || !focused {
        None
    } else {
        Some(DECORATIVE_FRAME)
    }
}

/// Request the next frame while something animates. Decorative motion is
/// capped at ~30 fps and paused when the window is unfocused or minimized, so
/// an idle window does not keep a CPU core busy.
pub fn keep_alive(ctx: &Context) {
    if reduce_motion(ctx) {
        return;
    }
    let (focused, minimized) = ctx.input(|i| {
        let vp = i.viewport();
        (vp.focused.unwrap_or(true), vp.minimized.unwrap_or(false))
    });
    if let Some(delay) = decorative_frame_delay(focused, minimized) {
        ctx.request_repaint_after(delay);
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn decorative_motion_is_capped_and_paused_in_background() {
        assert_eq!(decorative_frame_delay(true, false), Some(DECORATIVE_FRAME));
        assert!(DECORATIVE_FRAME >= Duration::from_millis(30));
        assert_eq!(decorative_frame_delay(false, false), None);
        assert_eq!(decorative_frame_delay(true, true), None);
        assert_eq!(decorative_frame_delay(false, true), None);
    }
}
