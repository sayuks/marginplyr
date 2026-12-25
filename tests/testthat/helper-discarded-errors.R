# Evaluates `code` without letting rlang build a backtrace for each error raised
# under it. For a test that catches errors in bulk and reads only their
# messages: the caller holds that every such error is caught under `code` and
# that nothing reads its `trace`.
#
# The option is rlang's own and undocumented; an rlang that stops reading it
# makes the callers slower and changes nothing else.
without_backtraces <- function(code) {
  rlang::with_options(code, `rlang:::disable_trace_capture` = TRUE)
}
