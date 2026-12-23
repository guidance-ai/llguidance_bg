#ifndef LLGUIDANCE_BG_H
#define LLGUIDANCE_BG_H

#include <stdarg.h>
#include <stdbool.h>
#include <stddef.h>
#include <stdint.h>
#include <stdlib.h>

typedef struct BllgCancellationHandle BllgCancellationHandle;

typedef struct BllgConstraint BllgConstraint;

typedef struct BllgConstraintMgr BllgConstraintMgr;

typedef size_t (*BllgMaskReady)(const void *user_data,
                                const uint32_t *mask_ptr,
                                size_t mask_byte_len);

#ifdef __cplusplus
extern "C" {
#endif // __cplusplus

/**
 * Create a new constraint manager with given parameters.
 * # Safety
 * Should be called only from C code.
 */
struct BllgConstraintMgr *bllg_new_constraint_mgr(const LlgConstraintInit *init,
                                                  size_t num_threads,
                                                  char *error_string,
                                                  size_t error_string_len);

/**
 * Destroy the constraint manager.
 * # Safety
 * Should be called only from C code.
 */
void bllg_free_constraint_mgr(struct BllgConstraintMgr *mgr);

/**
 * Create a new constraint from a grammar JSON string
 * Always returns a non-null value. Call bllg_get_error() on the result to check for errors.
 * # Safety
 * Should be called only from C code.
 */
struct BllgConstraint *bllg_new_constraint(const struct BllgConstraintMgr *mgr,
                                           const uint8_t *grammar_data,
                                           size_t grammar_size);

/**
 * Check if given grammar is valid.
 * This about twice as fast as creating a matcher (which also validates).
 * See llg_new_matcher() for the grammar format.
 * Returns 0 on success and -1 on error and 1 on warning.
 * The error message or warning is written to message, which is message_len bytes long.
 * It's always NUL-terminated.
 * # Safety
 * This function should only be called from C code.
 */
int32_t bllg_validate_grammar(const struct BllgConstraintMgr *mgr,
                              const uint8_t *grammar_data,
                              size_t grammar_size,
                              char *message,
                              size_t message_len);

/**
 * Get the error message from the constraint or null if there is no error.
 * After it returns a non-null value, it will always return it until the constraint is freed
 * using bllg_free_constraint() (at which point the pointer will be invalid).
 */
const char *bllg_get_error(const struct BllgConstraint *cc);

/**
 * Check if constraint is stopped (cannot be extended further).
 * Returns true also if the constraint is in an error state.
 */
bool bllg_check_stop(const struct BllgConstraint *cc);

/**
 * Set maximum number of threads (cores) to use for mask computation.
 * Has to be called before starting mask computation, otherwise defaults will be used (usually all cores).
 * Returns 0 on success and -1 on error (which will be a string copied into error_string).
 * # Safety
 * Should be called only from C code.
 */
int32_t bllg_set_num_threads(size_t max_threads,
                             char *error_string,
                             size_t error_string_len);

/**
 * Start mask computation process.
 * The function will be called with mask data when ready.
 * Returns a positive "mask ticket" on success and -1 on error (use bllg_get_error() to get the exact error).
 */
int32_t bllg_start_compute_mask(struct BllgConstraint *cc,
                                BllgMaskReady mask_ready,
                                const void *mask_ready_userdata);

/**
 * Get a thread-safe cancellation handle for a constraint.
 * Call this before bllg_start_compute_mask() so cancellation is enabled before work is queued.
 * The returned handle remains valid after the constraint is freed and must be freed with
 * bllg_free_cancellation_handle().
 * Returns null on error (use bllg_get_error() to get the exact error).
 */
struct BllgCancellationHandle *bllg_get_cancellation_handle(struct BllgConstraint *cc);

/**
 * Permanently cancel queued or active work for the associated constraint.
 * This function is thread-safe and may run concurrently with mask computation.
 * This function does not wait for active work or callbacks to finish.
 * The handle must remain valid for the duration of this call and must not be freed concurrently.
 */
void bllg_cancel(const struct BllgCancellationHandle *handle);

/**
 * Check whether cancellation has been requested.
 * The handle must remain valid for the duration of this call and must not be freed concurrently.
 */
bool bllg_is_cancelled(const struct BllgCancellationHandle *handle);

/**
 * Free a cancellation handle.
 * # Safety
 * - The handle must be null or returned by bllg_get_cancellation_handle().
 * - The handle must not have been freed already.
 * - No other thread may access the handle during this call.
 */
void bllg_free_cancellation_handle(struct BllgCancellationHandle *handle);

/**
 * Commit the token(s) sampled.
 * If any of the tokens is invalid (according to constraint),
 * the constraint will enter error state and never leave it.
 * Returns 0 on success and -1 on error (use bllg_get_error() to get the exact error).
 * # Safety
 * Should be called only from C code.
 */
int32_t bllg_consume_tokens(struct BllgConstraint *cc, const LlgToken *tokens, size_t tokens_len);

/**
 * Commit as many of the tokens as the mask allows.
 * Returns the number of tokens consumed, or -1 on error (use bllg_get_error() to get the exact error).
 * The returned number can be 0.
 * # Safety
 * Should be called only from C code.
 */
int32_t bllg_try_consume_tokens(struct BllgConstraint *cc,
                                const LlgToken *tokens,
                                size_t tokens_len);

/**
 * Undo the last N tokens consumed.
 * This will not get the constraint out of an error state,
 * but will get it out of the stop state.
 * EOS tokens are best not consumed and not rolled back.
 * Returns 0 on success and -1 on error (use bllg_get_error() to get the exact error).
 */
int32_t bllg_rollback_tokens(struct BllgConstraint *cc, size_t num_tokens);

/**
 * Check how many of the tokens can be consumed, without actually consuming them.
 * Returns the number of tokens consumed, or -1 on error (use bllg_get_error() to get the exact error).
 * The returned number can be 0.
 * # Safety
 * Should be called only from C code.
 */
int32_t bllg_validate_tokens(struct BllgConstraint *cc,
                             const LlgToken *tokens,
                             size_t tokens_len);

/**
 * Wait for the mask computation to be ready.
 * Returns 0 on success, 1 on timeout, and -1 on error (use bllg_get_error() to get the exact error).
 * The '1' result does not put the constraint into error state.
 */
int32_t bllg_wait_mask_ready(struct BllgConstraint *cc,
                             int32_t ticket,
                             uint64_t duration_us);

/**
 * Copy data from the last computed mask into the provided buffer.
 * You need to call bllg_wait_mask_ready() first to ensure the mask is ready.
 * Returns 0 on success and -1 on error (use bllg_get_error() to get the exact error).
 * The buffer is filled with 0s if the mask is smaller than the buffer.
 * # Safety
 * Should be called only from C code.
 */
int32_t bllg_get_last_mask(struct BllgConstraint *cc, uint32_t *mask_ptr, size_t mask_byte_len);

/**
 * Return any forced tokens in the current state.
 * The returned pointer is valid until the next call to this function.
 * Returns the number of tokens (which can be 0), or -1 on error (use bllg_get_error() to get the exact error).
 * As in llguidance, cancellation produces an empty result; use bllg_is_cancelled() to distinguish it.
 * # Safety
 * Should be called only from C code.
 */
int32_t bllg_compute_ff_tokens(struct BllgConstraint *cc,
                               const LlgToken **tokens_out);

/**
 * Clone all the mutable state of the constraint.
 * The cloned constraint will not share any mutexes with the current constraint.
 * Returns a pointer to the cloned constraint, or null on error (use bllg_get_error()
 * on the original constraint to get the exact error).
 * # Safety
 * Should be called only from C code.
 */
struct BllgConstraint *bllg_clone_constraint(const struct BllgConstraint *cc);

/**
 * Free the constraint
 * # Safety
 * Should be called only from C code.
 */
void bllg_free_constraint(struct BllgConstraint *cc);

#ifdef __cplusplus
}  // extern "C"
#endif  // __cplusplus

#endif  /* LLGUIDANCE_BG_H */
