# `code`'s value, or the error it raised. A test of a structure as deep as
# plain dplyr takes runs the deep call under this, so that a walk making one R
# call per level fails as the stack error it raises: left to testthat's own
# handler, the traceback it captures at that depth does not return (#1851).
caught <- function(code) {
  tryCatch(code, error = identity)
}
