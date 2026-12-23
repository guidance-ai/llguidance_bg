mod constraint;
pub mod ffi;
// Links the `llg_*` functions into libllguidance_bg for C++ callers.
extern crate llguidance_c_impl;

// C++ passes objects created by llg_* functions (from llguidance_c_impl's
// llguidance) to bllg_* functions (which use this crate's llguidance). This
// fails to compile if the two dependencies resolve to different llguidance
// sources, whose types could have different layouts.
const _: fn(llguidance::ffi::LlgTokenizer) -> llguidance_c_impl::LlgTokenizer =
    |tokenizer| tokenizer;
pub use constraint::{BgCancellationHandle, BgConstraint, MaskCallback};
