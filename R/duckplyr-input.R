# A duckplyr frame is a data frame, so it takes the local path, where a Margin
# verb computes in R through duckplyr's dplyr methods and evaluates every
# summary with dplyr's data-frame method (ADR 0044). The two refusals below
# point at `duckplyr::as_tbl()` where that path cannot serve; the converted
# table is an ordinary DuckDB input.

# Refuse a summary of a duckplyr frame that calls `dd$name(...)` while `dd` is
# not bound where the expression was written, before any work (ADR 0005). The
# local path evaluates summaries in R, where only duckplyr's translation reads
# that spelling. A `dd` the caller bound is ordinary R and is left alone.
check_duckplyr_summaries <- function(dots, .data) {
  if (!inherits(.data, "duckplyr_df")) {
    return(invisible(NULL))
  }
  for (quo in dots) {
    name <- duckplyr_dd_call(rlang::quo_get_expr(quo), rlang::quo_get_env(quo))
    if (!is.null(name)) {
      abort_marginplyr(c(
        "Can't call {.code dd${name}()} in a summary of a duckplyr frame.",
        i = paste0(
          "A Margin verb summarizes a duckplyr frame in R, where ",
          "{.code dd} is not bound."
        ),
        i = paste0(
          "Convert the input with {.code duckplyr::as_tbl()} first and call ",
          "{.code {name}()} without {.code dd$}, so DuckDB evaluates it."
        )
      ))
    }
  }
  invisible(NULL)
}

# The name of the first `dd$name(...)` call in `expr` whose `dd` is unbound in
# the environment it is resolved from, or NULL. A quosure inside `expr` is
# read in its own environment.
duckplyr_dd_call <- function(expr, env) {
  if (rlang::is_quosure(expr)) {
    return(duckplyr_dd_call(
      rlang::quo_get_expr(expr), rlang::quo_get_env(expr)
    ))
  }
  if (!is.call(expr)) {
    return(NULL)
  }
  head <- expr[[1L]]
  if (is.call(head) && identical(head[[1L]], quote(`$`)) &&
        identical(head[[2L]], quote(dd)) &&
        !rlang::env_has(env, "dd", inherit = TRUE)) {
    return(as.character(head[[3L]]))
  }
  parts <- as.list(expr)
  for (i in seq_along(parts)) {
    if (!identical(parts[[i]], quote(expr = ))) {
      name <- duckplyr_dd_call(parts[[i]], env)
      if (!is.null(name)) return(name)
    }
  }
  NULL
}

# Evaluate one stage of a Margin verb on `.data`, restating a failure duckplyr
# raises for a prudent frame, stingy or thrifty, as a pointer to
# `duckplyr::as_tbl()`, with duckplyr's condition as its parent. Whether
# duckplyr will refuse to materialize cannot be asked in advance, and its
# condition has no class of its own, so its origin is read from the backtrace
# rlang recorded when it was raised: the innermost frame outside rlang and cli
# is duckplyr's own. A summary's error passes through duckplyr's frames too,
# but dplyr raises it.
with_duckplyr_prudence <- function(.data, call, expr) {
  if (!inherits(.data, "prudent_duckplyr_df")) {
    return(expr)
  }
  withCallingHandlers(expr, error = function(cnd) {
    namespaces <- cnd$trace$namespace
    namespaces <- namespaces[!namespaces %in% c("rlang", "cli")]
    if (!inherits(cnd, "marginplyr_error") &&
          identical(utils::tail(namespaces, 1L), "duckplyr")) {
      abort_marginplyr(c(
        "Can't compute this Margin operation on a prudent duckplyr frame.",
        i = paste0(
          "duckplyr refused to materialize the frame for a step the Margin ",
          "verb takes in R."
        ),
        i = paste0(
          "Convert the input with {.code duckplyr::as_tbl()} first, so the ",
          "Margin verb builds a DuckDB query instead."
        )
      ), parent = cnd, call = call)
    }
  })
}
