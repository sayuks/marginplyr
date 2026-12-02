# A duckplyr frame is a data frame, so it takes the local path, where a Margin
# verb computes in R through duckplyr's dplyr methods and evaluates every
# summary with dplyr's data-frame method (ADR 0044). The two refusals below
# point at `duckplyr::as_tbl()` where that path cannot serve; the converted
# table is an ordinary DuckDB input.

# Refuse a summary of a duckplyr frame that calls `dd$name(...)` while `dd` is
# unbound where it is called, before any work (ADR 0005). The local path
# evaluates summaries in R, where only duckplyr's translation reads that
# spelling. A `dd` the caller or the expression binds is ordinary R and is left
# alone.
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

# The name of the first `dd$name(...)` call in `expr` whose `dd` is unbound
# where it is called, or NULL. A `dd` is bound there by an enclosing
# `function`'s formal, for its defaults and body; by an earlier `dd <- ...`,
# `dd = ...` or `for (dd in ...)` statement of an enclosing `{`; by a `for`
# loop's index, for its body; or else by the environment the expression is
# resolved from. Other binders are not read, so a `dd` they bind is refused. A
# quosure inside `expr` is read in its own environment. The walk holds its own
# worklist (ADR 0044's amendment, #1860).
duckplyr_dd_call <- function(expr, env) {
  search_language(
    expr, visit_duckplyr_dd_call, list(env = env, bound = FALSE),
    first = TRUE
  )
}

# The `search_language()` visit for `duckplyr_dd_call()`. `state` holds the
# environment `dd` is resolved from and whether the expression binds `dd`
# around the node. A part whose state differs from its siblings' is wrapped
# by `duckplyr_dd_scope()`.
visit_duckplyr_dd_call <- function(node, state) {
  if (rlang::is_missing(node)) {
    return(NULL)
  }
  if (inherits(node, "marginplyr_dd_scope")) {
    return(list(
      parts = list(node$expr),
      state = list(env = state$env, bound = node$bound)
    ))
  }
  if (rlang::is_quosure(node)) {
    return(list(
      parts = list(rlang::quo_get_expr(node)),
      state = list(env = rlang::quo_get_env(node), bound = FALSE)
    ))
  }
  if (!is.call(node)) {
    return(NULL)
  }
  head <- node[[1L]]
  if (is.call(head) && identical(head[[1L]], quote(`$`)) &&
        identical(head[[2L]], quote(dd)) && !state$bound &&
        !rlang::env_has(state$env, "dd", inherit = TRUE)) {
    return(list(value = as.character(head[[3L]])))
  }
  if (identical(head, quote(`function`))) {
    # The srcref R keeps as a fourth part is not code.
    formals <- as.list(node[[2L]])
    return(list(
      parts = c(unname(formals), list(node[[3L]])),
      state = list(
        env = state$env, bound = state$bound || "dd" %in% names(formals)
      )
    ))
  }
  if (identical(head, quote(`for`)) && length(node) == 4L &&
        identical(node[[2L]], quote(dd))) {
    return(list(parts = list(node[[3L]], duckplyr_dd_scope(node[[4L]], TRUE))))
  }
  if (identical(head, quote(`{`))) {
    bound <- state$bound
    parts <- list()
    for (statement in as.list(node)[-1L]) {
      parts[[length(parts) + 1L]] <- duckplyr_dd_scope(statement, bound)
      bound <- bound || (
        rlang::is_call(statement, c("<-", "=", "for")) &&
          identical(statement[[2L]], quote(dd))
      )
    }
    return(list(parts = parts))
  }
  list(parts = as.list(node))
}

# `expr` visited by `visit_duckplyr_dd_call()` with `bound` in place of its
# parent's.
duckplyr_dd_scope <- function(expr, bound) {
  structure(list(expr = expr, bound = bound), class = "marginplyr_dd_scope")
}

# `summarize(.data)`, where `summarize` is a one-argument function running
# `dplyr::summarize()` on what it is given. A duckplyr frame is handed over
# without its duckplyr classes, so R evaluates every summary whether or not
# duckplyr could translate the call (#1880), and the result is returned as a
# lavish duckplyr frame, as duckplyr's own fallback returns it. Any other input
# is handed over unchanged.
summarize_duckplyr_as_data_frame <- function(.data, summarize) {
  if (!inherits(.data, "duckplyr_df")) {
    return(summarize(.data))
  }
  input <- .data
  class(input) <- setdiff(class(.data), c("prudent_duckplyr_df", "duckplyr_df"))
  attr(input, "prudence") <- NULL
  result <- summarize(input)
  class(result) <- c("duckplyr_df", class(result))
  result
}

# Evaluate one stage of a Margin verb on `.data`, restating a failure duckplyr
# raises for a prudent frame, stingy or thrifty, as a pointer to
# `duckplyr::as_tbl()`, with duckplyr's condition as its parent. Whether
# duckplyr will refuse to materialize cannot be asked in advance, and its
# condition has no class of its own, so its origin is read from the backtrace
# rlang recorded when it was raised: the innermost frame outside rlang and cli
# is duckplyr's own.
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
