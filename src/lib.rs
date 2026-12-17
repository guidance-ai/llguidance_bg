mod constraint;
pub mod ffi;
// Links the `llg_*` functions into libllguidance_bg for C++ callers.
extern crate llguidance_c_impl;
pub use constraint::{BgCancellationHandle, BgConstraint, MaskCallback};
