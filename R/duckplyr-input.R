# A duckplyr frame is a data frame, so it takes the local path. Once the frame
# has materialized, `summarize_with_margins()` and `expand_with_margins()`
# compute every step on the plain data frame it holds and give the finished
# result its duckplyr class back (ADR 0044's #1880 and #1888 amendments). The
# two refusals below point at `duckplyr::as_tbl()` where that path cannot
# serve; the converted table is an ordinary DuckDB input.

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

# `.data`, which `dplyr::ungroup()` has just returned, without its duckplyr
# classes and prudence. duckplyr's `ungroup()` asks for the frame's row count,
# which materializes the frame or raises duckplyr's refusal of a prudent one,
# so stripping after it keeps that refusal for `with_duckplyr_prudence()`;
# stripped before it, the same frame fails in duckdb with no duckplyr frame on
# the stack. Any other input is returned unchanged.
plain_duckplyr_frame <- function(.data) {
  if (!inherits(.data, "duckplyr_df")) {
    return(.data)
  }
  class(.data) <- setdiff(class(.data), c("prudent_duckplyr_df", "duckplyr_df"))
  attr(.data, "prudence") <- NULL
  .data
}

# `result`, a Margin verb's result computed on the plain frame of `.data`, with
# the duckplyr class that verb returns for `.data`: a summary is a lavish frame,
# as duckplyr's own `summarise()` returns one it evaluated in R, and an
# expansion keeps `.data`'s classes and prudence, as duckplyr's `union_all()`
# of its rows does. An expansion whose rows a prudent `.data` would refuse to
# materialize is refused, as it is when duckplyr computes it: duckplyr is asked
# to materialize a frame of the result's shape and that prudence, inside
# `with_duckplyr_prudence()`. A `.data` that is not a duckplyr frame returns
# `result` unchanged.
as_duckplyr_result <- function(result, .data, expansion, call) {
  if (!inherits(.data, "duckplyr_df")) {
    return(result)
  }
  if (!expansion) {
    class(result) <- c("duckplyr_df", class(result))
    return(result)
  }
  prudence <- attr(.data, "prudence", exact = TRUE)
  if (inherits(.data, "prudent_duckplyr_df")) {
    # Integer columns of the result's shape: the limit counts rows and cells,
    # and duckplyr converts every class of the result's own columns. duckplyr's
    # `ungroup()` method has run on `.data`, so its namespace is loaded.
    shape <- rep(list(integer(nrow(result))), ncol(result))
    names(shape) <- paste0("x", seq_along(shape))
    with_duckplyr_prudence(.data, call, dplyr::ungroup(
      duckplyr::as_duckdb_tibble(shape, prudence = prudence)
    ))
  }
  class(result) <- unique(c(
    intersect(class(.data), c("prudent_duckplyr_df", "duckplyr_df")),
    class(result)
  ))
  attr(result, "prudence") <- prudence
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

# `expr`, one Margin verb's work, evaluated with dplyr's own data-frame methods
# registered where duckplyr has registered its own for every data frame, as
# `library(duckplyr)` does (ADR 0044's #2152 amendment). The caller has forced
# `.data`, so the pipeline that made it ran under the session's methods.
#
# The methods are replaced in the tables that hold them, since
# `registerS3method()` and duckplyr's own `methods_restore()` each leave a
# record in the session on every call. The replacement runs under suspended
# interrupts so that duckplyr's methods always return, and `expr` alone is
# interruptible (`design/architecture.md`, *Exit actions and interrupt
# suspension*).
with_dplyr_methods <- function(expr) {
  overwritten <- duckplyr_overwritten_methods()
  if (length(overwritten) == 0L) {
    return(expr)
  }
  register <- function(owner) {
    for (method in overwritten) {
      assign(method$name, method[[owner]], envir = method$table)
    }
  }
  scoped <- function() {
    on.exit(register("duckplyr"), add = TRUE)
    register("dplyr")
    allowInterrupts(expr)
  }
  suspendInterrupts(scoped())
}

# The data-frame methods duckplyr has registered in place of dplyr's: for each,
# its name, the table that holds it, and both functions. The set operations are
# generics of the generics package, whose table holds their methods.
duckplyr_overwritten_methods <- function() {
  if (!isNamespaceLoaded("duckplyr")) {
    return(list())
  }
  duckplyr <- asNamespace("duckplyr")
  dplyr <- asNamespace("dplyr")
  overwritten <- list()
  for (package in c("dplyr", "generics")) {
    table <- asNamespace(package)[[".__S3MethodsTable__."]]
    for (name in ls(table, pattern = "[.]data[.]frame$")) {
      method <- get(name, envir = table, inherits = FALSE)
      if (identical(environment(method), duckplyr)) {
        overwritten[[length(overwritten) + 1L]] <- list(
          name = name, table = table, duckplyr = method,
          dplyr = get(name, envir = dplyr, inherits = FALSE)
        )
      }
    }
  }
  overwritten
}
