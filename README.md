# Background LLGuidance

This crate wraps [llguidance](https://github.com/guidance-ai/llguidance) to
compute token masks on background threads. It provides a Rust API, a C API
(`bllg_*`), and a C++ wrapper. The static library also includes llguidance's own
C API (`llg_*`).

## Cancelling mask computation

Cancellation directly exposes the cooperative cancellation mechanism provided by `llguidance`.
Obtain a thread-safe handle with `bllg_get_cancellation_handle()`, request cancellation with
`bllg_cancel()`, and release the handle with `bllg_free_cancellation_handle()`. Obtain the handle
before starting background work so the underlying parser is cancellation-aware. The handle remains
valid after the constraint is freed. The handle allocation must remain valid during cancellation
and status checks; do not free it while another thread is accessing it.

`bllg_cancel()` permanently sets the underlying cancellation flag. It does not wait for queued or
active work, wake mask waiters, or provide callback-lifetime synchronization. A mask computation
still returns a ticket when cancellation has already been requested. Use
`bllg_wait_mask_ready()` to wait for that background operation to finish and observe its
cancellation error. A timeout only stops waiting; it does not cancel the operation.
Operations that do not report `llguidance` errors retain their existing behavior. In particular,
`bllg_compute_ff_tokens()` returns an empty result after cancellation; use `bllg_is_cancelled()` if
that must be distinguished from a constraint with no forced tokens.

Cloning follows `llguidance` semantics: the clone receives an independent snapshot of the current
cancellation state. Clone before cancellation to create an unaffected constraint.

## Using from C++

Build the static library with `cargo build --release`, then link
`target/release/libllguidance_bg.a`, add `cpp/` to your include path, and
include `llguidance_bg_cpp.h`, the C++ wrapper around the C API. `cpp/` also
contains the C headers it uses: `llguidance_bg.h` for this crate's functions and
`llguidance.h` for llguidance's.

`make -C cpp` builds the library, then compiles and runs the C++ test in
`cpp/test.cpp`. It requires a C++20 compiler.

## Updating the C headers

`cargo build` fails if a header in `cpp/` is out of date, and prints the command
that updates it:

- After changing the exported `bllg_*` functions or types, regenerate
  `cpp/llguidance_bg.h` with cbindgen 0.28.
- After updating the llguidance dependency, copy the new `llguidance.h` into
  `cpp/`. The build error shows its location.
