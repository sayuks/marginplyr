#!/usr/bin/env Rscript
# Does a dtplyr `across()` with `.names` and one function return what native
# dtplyr returns, and keep what the merge-base returns (#2116, #2119)?
# *Around the implementers* in `design/agents/implement-spec.md` says when to
# run it.
#
#   Rscript tools/hunt/dtplyr-across-list-matrix.R BASE_LIBRARY HEAD_LIBRARY
#
# Each library holds one build. Every cell is one `summarize_with_margins()`
# call, run on both builds. On a dtplyr step its oracle is native `summarise()`
# at each grouping set's keys, bound (ADR 0044); on any other input it is BASE.
#
# A name the function leaves free is read from a column, from the caller, or
# from the frame the step was made in, so `frames` crosses which of the two
# frames binds the names, and `shadows` whether the caller also binds the names
# of a payload column and a key. Among the names are `q`, `scale` and `range`,
# which the search path binds too. Both frames enclose the global environment,
# and this script binds there no name a cell reads. `unset` is an argument the
# caller was not given.
#
# A violation is a cell that returned on BASE and fails on HEAD, one whose
# value on HEAD is neither BASE's nor the oracle's, or one that failed on BASE
# and returns something else than the oracle on HEAD. Violations print one line
# per function, kind of form and outcome, with their count and their first cell.

literals <- c(
  argument = "function(x) sum(x)",
  column = "function(x) sum(x * w)",
  column_twice = "function(x) stats::weighted.mean(x, w) + max(u)",
  local = "function(x) sum(x * k)",
  local_function = "function(x) sum(h(x))",
  local_field = "function(x) sum(x * o$a)",
  local_field_column = "function(x) sum(x * o$w)",
  local_field_index = "function(x) sum(x * o[['w']])",
  column_local = "function(x) sum(x * w * k)",
  column_local_function = "function(x) sum(h(x) * w)",
  column_local_operator = "function(x) sum(x %h% w)",
  column_local_field = "function(x) sum(x * w * o$w)",
  column_function_value = "function(x) sum(vapply(x, h, 1) * w)",
  column_function_twice = "function(x) { h <- h(x); sum(h * w) }",
  column_caller_branch = "function(x) if (length(x) > 9) k else sum(x * w)",
  local_column_branch = "function(x) if (length(x) > 9) w else sum(x * k)",
  column_false_branch = "function(x) if (FALSE) k else sum(x * w)",
  nested_column = "function(x) sum(vapply(x, function(y) sum(y * w), 1))",
  nested_local = "function(x) sum(vapply(x, function(y) y * k, 1))",
  nested_formal = "function(x) sum(vapply(x, function(w) w * k, 1))",
  nested_formal_column =
    "function(x) sum(vapply(x, function(k) k * 2, 1) * w)",
  nested_lambda =
    "function(x) sum(sapply(x, rlang::as_function(~ .x * 2)) * w)",
  inner_function = "function(x) { h <- function(y) y * w; sum(h(x)) }",
  formal_column = "function(x, w = 2) sum(x * w)",
  formal_local = "function(x, k = 2) sum(x * k * w)",
  formal_function = "function(x, h = max) h(x) * sum(w)",
  default_column = "function(x, y = w) sum(x * y)",
  default_local = "function(x, y = k) sum(x * y)",
  assigned_column = "function(x) { w <- 2; sum(x * w) }",
  reassigned_column = "function(x) { w <- w / sum(w); sum(x * w) }",
  assigned_local = "function(x) { k <- w / sum(w); sum(x * k) }",
  read_then_assigned = "function(x) { y <- k; k <- 2; sum(x * y * k * w) }",
  data_pronoun = "function(x) sum(x * .data$w)",
  data_pronoun_index = "function(x) sum(x * .data[['w']])",
  env_pronoun = "function(x) sum(x * .env$k)",
  env_pronoun_column = "function(x) sum(x * w * .env$k)",
  get_column = "function(x) sum(x * get('w'))",
  get_local = "function(x) sum(x * w * get('k'))",
  get_name = "function(x) sum(x * w * get(p))",
  eval_local = "function(x) sum(x * w * eval(q))",
  quoted_column = "function(x) sum(x) * nchar(deparse(quote(w)))",
  empty_string = "function(x) paste0(sum(x * w), '')",
  absent = "function(x) sum(x * absent_name)",
  base_name = "function(x) sum(x * w * scale)",
  base_function = "function(x) range(x)[1] * sum(w)",
  base_name_argument = "function(x) sum(x * scale)",
  column_argument = "function(x) if (length(x) > 9) unset else sum(x * w)",
  column_head = "function(x) sum(w(x))",
  row_count = "function(x) sum(x * w) / .N",
  key = "function(x) sum(x) + nchar(max(g))",
  key_rows = "function(x) paste(sum(x), g)",
  key_column = "function(x) paste(sum(x * w), g)",
  key_column_first = "function(x) paste(sum(x * w), g[1])",
  key_local = "function(x) paste(sum(x * k), g[1])"
)
entries <- c(
  symbol = "mean", string = "'mean'", namespaced = "base::max",
  parenthesized = "(mean)", symbol_local = "h", null = "NULL",
  call = "identity(mean)", lambda_column = "~ sum(.x * w)",
  lambda_local = "~ sum(.x * k)", lambda_key = "~ paste(sum(.x), g[1])",
  parenthesized_literal = "(function(x) sum(x * w))",
  injected_function = "!!max",
  injected_closure = "!!(function(x) sum(x * k))",
  injected_quosure = "!!rlang::quo(function(x) sum(x * k))"
)
functions <- c(literals, entries)

# `%f` is the function.
forms <- c(
  list = "across(v, list(%f), .names = 's_{.col}')",
  named = "across(v, list(m = %f), .names = '{.fn}_{.col}')",
  columns = "across(c(v, w), list(%f), .names = '{.col}_s')",
  renamed = "across(c(z = v), list(%f), .names = '{.col}')",
  share = paste0(
    "across(v, list(%f), .names = 's_{.col}'), ",
    "p = marginplyr::share_of_total(s_v)"
  ),
  nested = "t = across(v, list(%f), .names = 's_{.col}')",
  dots = "across(v, list(%f), na.rm = TRUE, .names = 's_{.col}')",
  bare = "across(v, %f, .names = 's_{.col}')",
  two = "across(v, list(%f, max), .names = '{.col}_{.fn}')",
  unnamed = "across(v, list(%f))",
  empty = "across(v, list(%f), .names = '')",
  empty_named = "across(v, list(m = %f), .names = '')",
  empty_bare = "across(v, %f, .names = '')",
  empty_one =
    "across(c(v, w), list(%f), .names = \"{ifelse(.col == 'v', '', .col)}\")"
)
groupings <- list(
  by = list(tail = ".by = g", sets = list("g")),
  rollup = list(
    tail = ".grouping = marginplyr::rollup(g)", sets = list("g", character())
  ),
  cube = list(
    tail = ".grouping = marginplyr::cube(g, j)",
    sets = list(c("g", "j"), "g", "j", character())
  ),
  group = list(tail = "", sets = list("g")),
  none = list(tail = "", sets = list(character()))
)
# Which frame binds the names that are no column: the caller's, the one the
# step is made in, both with the same or other values, or neither.
frames <- c("caller", "step", "one", "other", "neither")
inputs <- c("local", "duckplyr", "arrow", "dataset", "duckdb", "sqlite",
            "postgres")
rows <- data.frame(
  g = c("a", "a", "b", "b"), j = c("p", "q", "p", "p"), v = c(1, 2, 4, 9),
  w = c(1, 3, 1, 2), u = c(2, 5, 3, 7)
)

cell_table <- function() {
  core <- c("list", "named", "columns", "renamed")
  cells <- expand.grid(
    fn = names(functions), form = names(forms), grouping = names(groupings),
    frame = frames, shadow = c(FALSE, TRUE), input = "dtplyr",
    stringsAsFactors = FALSE
  )
  # The forms beside the issue's own cross every function and frame under one
  # grouping.
  cells <- cells[cells$form %in% core | cells$grouping == "rollup", ]
  others <- expand.grid(
    fn = names(functions), form = c("list", "empty"), grouping = "rollup",
    frame = "caller", shadow = c(FALSE, TRUE), input = inputs,
    stringsAsFactors = FALSE
  )
  rbind(cells, others)
}

bind_names <- function(env, scale = 1) {
  env$k <- 10 * scale
  env$h <- function(y) y * 3 * scale
  env[["%h%"]] <- function(y, z) y * z * 5 * scale
  env$o <- list(a = 4 * scale, w = 6 * scale)
  env$p <- "k"
  env$q <- quote(k)
  env$scale <- 2 * scale
  env$range <- function(y) max(y) * scale
  env
}
# The frames of one cell: where its call is written and where its step is made.
cell_frames <- function(frame, shadow) {
  caller <- new.env(parent = globalenv())
  step <- if (identical(frame, "one")) caller else new.env(parent = globalenv())
  if (frame %in% c("caller", "one", "other")) bind_names(caller)
  if (identical(frame, "step")) bind_names(step)
  if (identical(frame, "other")) bind_names(step, scale = 7)
  caller$unset <- quote(expr = )
  if (shadow) {
    caller$w <- 100
    caller$g <- "caller"
  }
  list(caller = caller, step = step)
}

# A result as sorted rows of text, so a data frame column compares too.
row_text <- function(x) {
  x <- as.data.frame(dplyr::collect(x))
  x <- do.call(data.frame, c(as.list(x), check.names = FALSE))
  columns <- lapply(x[order(names(x))], function(column) {
    vapply(column, function(value) format(value, digits = 12), "")
  })
  c(toString(names(columns)), sort(do.call(paste, c(columns, sep = " | "))))
}
attempt <- function(code) {
  tryCatch(suppressWarnings(row_text(code)), error = function(cnd) {
    structure(list(
      message = sub("\n.*", "", conditionMessage(cnd)), class = class(cnd)
    ), class = "failure")
  })
}

run_cells <- function(cells) {
  suppressMessages({
    loadNamespace("marginplyr")
    library(dplyr)
  })
  data.table::setDTthreads(1L)
  options(duckdb.home = file.path(tempdir(), "duckdb"))
  remote <- remote_inputs()
  run_one <- function(index) {
    cell <- cells[index, ]
    grouping <- groupings[[cell$grouping]]
    tail <- if (nzchar(grouping$tail)) paste0(", ", grouping$tail) else ""
    dots <- sub("%f", functions[[cell$fn]], forms[[cell$form]], fixed = TRUE)
    frame <- cell_frames(cell$frame, cell$shadow)
    run <- function(call, input) {
      frame$caller$input <- input
      eval(parse(text = call), frame$caller)
    }
    margin_call <- paste0(
      "marginplyr::summarize_with_margins(input, ", dots, tail,
      ", .margin_label = 'margin')"
    )
    if (cell$input != "dtplyr") {
      return(list(margin = attempt(run(margin_call, remote[[cell$input]]()))))
    }
    frame$step$cell_rows <- rows
    step <- eval(quote(dtplyr::lazy_dt(cell_rows)), frame$step)
    keys <- unique(unlist(grouping$sets))
    list(
      margin = attempt(run(margin_call, if (cell$grouping == "group") {
        dplyr::group_by(step, .data$g)
      } else {
        step
      })),
      oracle = attempt(do.call(dplyr::bind_rows, lapply(
        grouping$sets, function(set) {
          if (cell$form == "share") stop("A share has no native call.")
          by <- if (length(set) > 0L) {
            sprintf(", .by = c(%s)", toString(set))
          } else {
            ""
          }
          result <- as.data.frame(run(
            paste0("dplyr::summarise(input, ", dots, by, ")"), step
          ))
          omitted <- setdiff(keys, set)
          result[omitted] <- rep(
            list(rep("margin", nrow(result))), length(omitted)
          )
          result
        }
      )))
    )
  }
  # A forked child cannot use the parent's connections or Arrow's threads.
  is_dtplyr <- cells$input == "dtplyr"
  results <- vector("list", nrow(cells))
  results[is_dtplyr] <- parallel::mclapply(
    which(is_dtplyr), run_one, mc.cores = as.integer(
      Sys.getenv("MARGINPLYR_SWEEP_WORKERS", "8")
    )
  )
  results[!is_dtplyr] <- lapply(which(!is_dtplyr), run_one)
  results
}

remote_inputs <- function() {
  # duckplyr otherwise records each fallback in a file of the user's cache.
  Sys.setenv(DUCKPLYR_FALLBACK_COLLECT = "0")
  write <- function(con) {
    if (inherits(con, "error")) return(function() stop(con))
    DBI::dbWriteTable(con, "across_list_matrix", rows, temporary = TRUE)
    function() dplyr::tbl(con, "across_list_matrix")
  }
  path <- tempfile("across-list-matrix-")
  arrow::write_dataset(rows, path)
  list(
    local = function() rows,
    duckplyr = function() duckplyr::as_duckdb_tibble(rows),
    arrow = function() arrow::arrow_table(rows),
    dataset = function() arrow::open_dataset(path),
    duckdb = write(DBI::dbConnect(duckdb::duckdb())),
    sqlite = write(DBI::dbConnect(RSQLite::SQLite(), ":memory:")),
    postgres = write(tryCatch(
      DBI::dbConnect(RPostgres::Postgres()), error = identity
    ))
  )
}

failed <- function(x) inherits(x, "failure")
# A failure carries the labels and the expression of its own call, so two
# builds' failures compare by class.
same_result <- function(a, b) {
  if (failed(a) && failed(b)) return(identical(a$class, b$class))
  identical(a, b)
}
describe <- function(x) {
  if (failed(x)) return(paste("error:", substr(x$message, 1L, 45L)))
  paste(x[-1L], collapse = " ; ")
}

args <- commandArgs(trailingOnly = TRUE)
cells <- cell_table()
if (identical(args[[1L]], "--worker")) {
  .libPaths(c(args[[2L]], .libPaths()))
  saveRDS(run_cells(cells), args[[3L]])
  quit(save = "no")
}

script <- sub("^--file=", "", grep(
  "^--file=", commandArgs(trailingOnly = FALSE), value = TRUE
))
run_build <- function(library) {
  out <- tempfile(fileext = ".rds")
  status <- system2(file.path(R.home("bin"), "Rscript"), shQuote(c(
    script, "--worker", normalizePath(library), out
  )))
  if (status != 0L) stop("A worker failed for ", library, ".")
  readRDS(out)
}
base <- run_build(args[[1L]])
head <- run_build(args[[2L]])

outcomes <- vapply(seq_len(nrow(cells)), function(i) {
  before <- base[[i]]$margin
  after <- head[[i]]$margin
  oracle <- if (cells$input[[i]] == "dtplyr") head[[i]]$oracle else before
  native <- same_result(after, oracle)
  if (same_result(before, after)) {
    if (native) return("same, the oracle's")
    if (failed(after)) return("same, fails where the oracle returns")
    return(if (failed(oracle)) {
      "same, returns where the oracle fails"
    } else {
      "same, another value than the oracle's"
    })
  }
  if (failed(after)) {
    return(if (failed(before)) {
      "another error"
    } else if (failed(oracle)) {
      "VIOLATION: fails, as the oracle does"
    } else {
      "VIOLATION: fails"
    })
  }
  if (native) return("now the oracle's")
  if (failed(before)) return("VIOLATION: returned, not the oracle's")
  "VIOLATION: another value"
}, "")
violations <- grep("^VIOLATION", outcomes)
family <- paste(
  cells$fn, ifelse(startsWith(cells$form, "empty"), "empty name", "named"),
  ifelse(cells$shadow, "shadowed", "unshadowed"), outcomes, sep = " | "
)
for (members in split(violations, family[violations])) {
  i <- members[[1L]]
  cell <- cells[i, ]
  cat(sprintf(
    "%s | %d cells\n  %s\n    base %s\n    head %s\n    oracle %s\n",
    family[[i]], length(members),
    paste(c(cell$input, cell$form, cell$grouping, cell$frame), collapse = ":"),
    describe(base[[i]]$margin), describe(head[[i]]$margin),
    describe(head[[i]]$oracle %||% base[[i]]$margin)
  ))
}
cat(nrow(cells), "cells\n")
is_dtplyr <- cells$input == "dtplyr"
print(table(
  outcome = outcomes,
  input = ifelse(is_dtplyr, "dtplyr", "other inputs")
))
# The outcome of each function in the forms the two issues are about.
in_issue <- is_dtplyr & cells$form %in%
  c("list", "named", "columns", "renamed")
print(table(fn = cells$fn[in_issue], outcome = outcomes[in_issue]))
returned <- vapply(head, function(x) !failed(x$margin), NA)
print(table(input = cells$input, returned = returned))
if (length(args) > 2L) {
  saveRDS(list(cells = cells, base = base, head = head, outcomes = outcomes),
          args[[3L]])
}
