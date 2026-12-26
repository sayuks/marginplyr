#!/usr/bin/env Rscript
# Does the dtplyr check on a held grouping key read keep every value native
# dtplyr makes, and refuse every other number of rows (#2118)?
# `design/agents/implement-spec.md` and `design/agents/triage.md` say when to
# run it.
#
#   Rscript tools/hunt/dtplyr-key-read-matrix.R BASE_LIBRARY HEAD_LIBRARY
#
# Each library holds one build. Every cell is one `summarize_with_margins()`
# call, run on both builds. On a dtplyr step its oracle is native `summarise()`
# at each grouping set's keys, bound (ADR 0044), and a `share` cell, which has
# no native call, is compared between the builds alone. `unattached` cells run
# in a process that never attaches dplyr.
#
# A violation is a cell that returned on BASE and fails on HEAD, one whose
# value on HEAD is neither BASE's nor the oracle's, or one that failed on BASE
# and returns something else than the oracle on HEAD. A `refused` violation is
# #1969's refusal, and its line says whether BASE returned the oracle's rows:
# where it did not, the refusal is the rule. On an input that is no dtplyr
# step the oracle is BASE.

# `%s` is the key as the position spells it, `%v` the position's column.
reads <- c(
  bare = "%s",
  pasted = "paste0(max(%v), %s)",
  pronoun = "paste0(.data$g, '!')",
  t = "t(%s)",
  rbind = "rbind(%s)",
  matrix_row = "matrix(paste0(%s, '!'), nrow = 1)",
  matrix_constant = "matrix(c(first(%s), 'z'), nrow = 1)",
  matrix_one = "matrix(max(%s), 1, 1)",
  list_whole = "list(%s)",
  frame_row = "data.frame(a = max(%s), b = 1)",
  frame_one = "data.frame(a = max(%s))",
  null = "if (max(%s) == 'none') 1",
  first = "first(%s)",
  last = "last(%s)",
  first_namespaced = "dplyr::first(%s)",
  first_dollar = "first(.data$g)",
  last_index = "last(.data[['g']])",
  first_index_var = "first(.data[[key_name]])",
  first_quosure = "first(!!rlang::quo(g))",
  first_parenthesized = "first((%s))",
  first_two = "first(%s, NULL)",
  first_list = "first(list(%s))",
  last_list = "last(list(%s))",
  first_list_namespaced = "dplyr::first(list(%s))",
  first_t = "first(t(%s))",
  first_lapply = "first(lapply(%v, function(x) paste(%s, x)))",
  first_paste = "first(paste0(%s, '!'))",
  max = "max(%s)",
  unique = "unique(%s)",
  index = "%s[1]",
  no_key = "max(%v)",
  no_key_rows = "paste0(%v, '!')",
  no_key_matrix = "t(%v)",
  no_key_first_list = "first(list(%v))",
  unseen_get = "get('g')"
)
# `%b` is the read. A position's `column` and `key` are its `%v` and `%s`.
positions <- list(
  summary = list(text = "x = %b", column = "v", key = "g"),
  lambda = list(text = "across(v, ~ %b)", column = ".x", key = "g"),
  lambda_parenthesized = list(
    text = "across(v, (~ %b))", column = ".data$.x", key = ".data$g"
  ),
  lambda_identity = list(
    text = "across(v, identity(~ %b))", column = ".data$.x", key = ".data$g"
  ),
  lambda_braces = list(
    text = "across(v, { ~ %b })", column = ".data$.x", key = ".data$g"
  ),
  lambda_bare_names = list(
    text = "across(v, (~ %b))", column = ".x", key = "g"
  ),
  lambda_held = list(
    text = "across(v, (local({ f <- ~ %b; f })))", column = ".data$.x",
    key = ".data$g"
  ),
  forwarded_identity = list(
    text = "across(v, identity(function(value, key) %b), g)",
    column = "value", key = "key"
  ),
  forwarded_reduced = list(
    text = "across(v, identity(function(value, key) %b), max(g))",
    column = "value", key = "key"
  ),
  list_lambda = list(
    text = "across(v, list(a = ~ %b))", column = ".x", key = "g"
  ),
  literal = list(
    text = "across(v, function(value) %b)", column = "value", key = "g"
  ),
  list_literal = list(
    text = "across(v, list(a = function(value) %b))",
    column = "value", key = "g"
  ),
  list_literal_unnamed = list(
    text = "across(v, list(function(value) %b, max))",
    column = "value", key = "g"
  ),
  list_literal_return = list(
    text = "across(v, list(a = function(value) { return(%b) }))",
    column = "value", key = "g"
  ),
  list_literal_names = list(
    text = paste0(
      "across(c(v, i), list(m = max, a = function(value) %b), ",
      ".names = '{.fn}_{.col}')"
    ),
    column = "value", key = "g"
  ),
  list_literal_pronoun = list(
    text = "across(v, list(a = function(.x) %b))", column = ".x", key = "g"
  ),
  list_literal_inner = list(
    text = paste0(
      "across(v, list(a = function(value) { ",
      "twice <- vapply(value, function(.x) .x * 2, 1); %b }))"
    ),
    column = "twice", key = "g"
  ),
  list_literal_substitute = list(
    text = paste0(
      "across(v, list(a = function(value) { ",
      "label <- deparse(substitute(value)); ",
      "value <- paste0(label, max(value)); %b }))"
    ),
    column = "value", key = "g"
  ),
  list_literal_dots = list(
    text = paste0(
      "across(v, list(m = max, a = function(value, extra) ",
      "{ value <- pmax(value, extra); %b }), 2)"
    ),
    column = "value", key = "g"
  ),
  list_literal_shadow = list(
    text = "across(v, list(a = function(value, g = 'k') %b))",
    column = "value", key = "g"
  ),
  list_literal_default = list(
    text = "k = max(g), across(v, list(a = function(value, key = g) %b))",
    column = "value", key = "key"
  ),
  list_literal_default_unread = list(
    text = "across(v, list(a = function(value, key = g, other = key) %b))",
    column = "value", key = "value"
  ),
  list_literal_default_chain = list(
    text = paste0(
      "k = max(g), ",
      "across(v, list(a = function(value, key = g, other = key) %b))"
    ),
    column = "value", key = "other"
  ),
  list_literal_default_nested = list(
    text = paste0(
      "k = max(g), across(v, list(a = function(value, key = g) ",
      "(function(inner = key) %b)()))"
    ),
    column = "value", key = "inner"
  ),
  list_literal_call = list(
    text = paste0(
      "across(v, list(a = function(value) { ",
      "label <- paste(deparse(match.call()$value), deparse(sys.call()[[2]]), ",
      "'v' %in% ls(parent.frame())); ",
      "value <- paste0(label, max(value)); %b }))"
    ),
    column = "value", key = "g"
  ),
  summary_default = list(
    text = "k = max(g), x = (function(value, key = g) %b)(v)",
    column = "value", key = "key"
  ),
  summary_default_unread = list(
    text = "x = (function(value, key = g) %b)(v)",
    column = "value", key = "value"
  ),
  dots = list(
    text = "across(v, list(a = function(value, key) %b), g)",
    column = "value", key = "key"
  ),
  dots_first = list(
    text = "across(v, list(a = function(value, key) %b), first(rev(g)))",
    column = "value", key = "key"
  )
)
companions <- c(
  alone = "", sum = "s = sum(v), ", median = "m = median(i), ",
  share = "s = sum(v), p = marginplyr::share_of_total(s), "
)
groupings <- list(
  by = list(tail = ".by = g", sets = list("g")),
  by_rollup = list(
    tail = ".by = g, .grouping = marginplyr::rollup(h)",
    sets = list(c("g", "h"), "g")
  ),
  rollup_key = list(
    tail = ".grouping = marginplyr::rollup(g)", sets = list("g", character())
  ),
  group = list(tail = "", sets = list("g"))
)
frames <- list(
  rows = data.frame(
    g = c("a", "a", "b"), h = c("p", "q", "p"), v = c(1, 2, 4),
    i = c(1L, 2L, 4L)
  ),
  single = data.frame(
    g = c("a", "b"), h = c("p", "p"), v = c(1, 2), i = c(1L, 2L)
  )
)

cell_table <- function() {
  cells <- expand.grid(
    read = names(reads), position = names(positions),
    companion = names(companions), grouping = names(groupings),
    frame = names(frames), input = "dtplyr", attached = c(TRUE, FALSE),
    stringsAsFactors = FALSE
  )
  pronoun <- cells$read %in% c(
    "pronoun", "first_dollar", "last_index", "first_index_var",
    "first_quosure"
  )
  # A share needs a dimension, and a pronoun never reads a formal. The
  # single-row groups and the unattached process each cross every read with
  # every position, under fewer companions and groupings.
  keep <- !(cells$companion == "share" & cells$grouping %in% c("by", "group")) &
    (cells$frame == "rows" |
       (cells$companion == "sum" & cells$grouping == "by_rollup")) &
    (cells$attached |
       (cells$companion %in% c("sum", "median") &
          cells$grouping == "by_rollup")) &
    !(pronoun & cells$position %in% c(
      "dots", "dots_first", "list_literal_default",
      "list_literal_default_chain",
      "list_literal_default_nested", "summary_default"
    ))
  others <- expand.grid(
    read = names(reads),
    position = c("summary", "list_lambda", "list_literal"),
    companion = "sum", grouping = c("by_rollup", "rollup_key"),
    frame = "rows",
    input = c("local", "duckplyr", "arrow", "dataset", "duckdb", "sqlite",
              "postgres"),
    attached = TRUE, stringsAsFactors = FALSE
  )
  rbind(cells[keep, ], others)
}

fill <- function(cell) {
  spec <- positions[[cell$position]]
  read <- gsub("%s", spec$key, reads[[cell$read]], fixed = TRUE)
  read <- gsub("%v", spec$column, read, fixed = TRUE)
  paste0(companions[[cell$companion]], sub("%b", read, spec$text, fixed = TRUE))
}

# A result as sorted rows of text, so a list or matrix column compares too.
row_text <- function(x) {
  x <- as.list(dplyr::collect(x))
  size <- max(lengths(lapply(x, function(column) {
    if (is.data.frame(column)) seq_len(nrow(column)) else column
  })))
  columns <- lapply(x[order(names(x))], function(column) {
    vapply(seq_len(size), function(i) {
      paste(deparse(
        if (is.data.frame(column)) as.list(column[i, ]) else column[[i]]
      ), collapse = " ")
    }, "")
  })
  c(toString(names(columns)), sort(do.call(paste, c(columns, sep = " | "))))
}
attempt <- function(code) {
  tryCatch(suppressWarnings(row_text(code)), error = function(cnd) {
    structure(
      list(refused = inherits(cnd, "marginplyr_key_read_cardinality_error"),
           message = sub("\n.*", "", conditionMessage(cnd))),
      class = "failure"
    )
  })
}

# Runs the cells of one attachment under the library first on `.libPaths()`.
run_cells <- function(cells, attached) {
  suppressMessages({
    loadNamespace("marginplyr")
    if (attached) library(dplyr)
  })
  options(duckdb.home = file.path(tempdir(), "duckdb"))
  remote <- if (attached) remote_inputs()
  evaluate <- function(text, input) {
    env <- new.env(parent = globalenv())
    env$key_name <- "g"
    env$input <- input
    eval(parse(text = text), env)
  }
  run_one <- function(index) {
    cell <- cells[index, ]
    data <- frames[[cell$frame]]
    dots <- fill(cell)
    grouping <- groupings[[cell$grouping]]
    tail <- if (nzchar(grouping$tail)) paste0(", ", grouping$tail) else ""
    call <- paste0("marginplyr::summarize_with_margins(input, ", dots, tail,
                   ", .margin_label = 'margin')")
    if (cell$input != "dtplyr") {
      return(list(margin = attempt(
        evaluate(call, remote[[cell$input]](data))
      )))
    }
    step <- dtplyr::lazy_dt(data)
    list(
      margin = attempt(evaluate(call, if (cell$grouping == "group") {
        dplyr::group_by(step, .data$g)
      } else {
        step
      })),
      oracle = attempt(do.call(dplyr::bind_rows, lapply(
        grouping$sets, function(set) {
          if (cell$companion == "share") stop("A share has no native call.")
          by <- if (length(set) > 0L) {
            sprintf(", .by = c(%s)", toString(set))
          } else {
            ""
          }
          result <- as.data.frame(evaluate(
            paste0("dplyr::summarise(input, ", dots, by, ")"), step
          ))
          result[setdiff(unique(unlist(grouping$sets)), set)] <-
            rep(list(rep("margin", nrow(result))),
                length(setdiff(unique(unlist(grouping$sets)), set)))
          result
        }
      )))
    )
  }
  # A forked child cannot use the parent's connections or Arrow's threads.
  dtplyr_cells <- which(cells$input == "dtplyr")
  results <- vector("list", nrow(cells))
  results[dtplyr_cells] <- parallel::mclapply(
    dtplyr_cells, run_one, mc.cores = as.integer(
      Sys.getenv("MARGINPLYR_SWEEP_WORKERS", "8")
    )
  )
  others <- which(cells$input != "dtplyr")
  results[others] <- lapply(others, run_one)
  results
}

remote_inputs <- function() {
  # duckplyr otherwise records each fallback in a file of the user's cache.
  Sys.setenv(DUCKPLYR_FALLBACK_COLLECT = "0")
  duck <- DBI::dbConnect(duckdb::duckdb())
  # Several threads return a list column and a first() in no fixed order.
  DBI::dbExecute(duck, "SET threads = 1")
  lite <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  post <- tryCatch(DBI::dbConnect(RPostgres::Postgres()), error = identity)
  write <- function(con) {
    function(data) {
      if (inherits(con, "error")) stop(con)
      DBI::dbWriteTable(con, "key_read_matrix", data, overwrite = TRUE,
                        temporary = TRUE)
      dplyr::tbl(con, "key_read_matrix")
    }
  }
  list(
    local = identity,
    duckplyr = function(data) duckplyr::as_duckdb_tibble(data),
    arrow = function(data) arrow::arrow_table(data),
    dataset = function(data) {
      path <- tempfile("key-read-matrix-")
      arrow::write_dataset(data, path)
      arrow::open_dataset(path)
    },
    duckdb = write(duck), sqlite = write(lite), postgres = write(post)
  )
}

failed <- function(x) inherits(x, "failure")
describe <- function(x) {
  if (!failed(x)) return(paste(length(x) - 1L, "rows"))
  if (x$refused) "refused" else paste("error:", x$message)
}

args <- commandArgs(trailingOnly = TRUE)
cells <- cell_table()
if (identical(args[[1L]], "--worker")) {
  .libPaths(c(args[[2L]], .libPaths()))
  attached <- identical(args[[4L]], "TRUE")
  saveRDS(run_cells(cells[cells$attached == attached, ], attached),
          args[[3L]])
  quit(save = "no")
}

script <- sub("^--file=", "", grep(
  "^--file=", commandArgs(trailingOnly = FALSE), value = TRUE
))
run_build <- function(library) {
  results <- vector("list", nrow(cells))
  for (attached in c(TRUE, FALSE)) {
    out <- tempfile(fileext = ".rds")
    status <- system2(file.path(R.home("bin"), "Rscript"), shQuote(c(
      script, "--worker", normalizePath(library), out, attached
    )))
    if (status != 0L) stop("A worker failed for ", library, ".")
    results[cells$attached == attached] <- readRDS(out)
  }
  results
}
if (!all(file.exists(file.path(args[1:2], "marginplyr", "DESCRIPTION")))) {
  stop("BASE_LIBRARY and HEAD_LIBRARY must each hold marginplyr.",
       call. = FALSE)
}
base <- run_build(args[[1L]])
head <- run_build(args[[2L]])

outcomes <- vapply(seq_len(nrow(cells)), function(i) {
  before <- base[[i]]$margin
  after <- head[[i]]$margin
  is_dtplyr <- cells$input[[i]] == "dtplyr"
  oracle <- if (is_dtplyr) head[[i]]$oracle else before
  if (identical(before, after)) {
    return(if (failed(after) || failed(oracle) || identical(after, oracle)) {
      "same"
    } else {
      "same, not the oracle's"
    })
  }
  matched <- !failed(before) && identical(before, oracle)
  if (failed(after)) {
    if (failed(before)) return("another error")
    if (after$refused && !matched) return("refused, base not the oracle's")
    return(if (after$refused) {
      "VIOLATION: refused, base the oracle's"
    } else {
      "VIOLATION: fails"
    })
  }
  if (identical(after, oracle)) return("now the oracle's")
  "VIOLATION: another value"
}, "")
for (i in which(!outcomes %in% "same")) {
  cell <- cells[i, ]
  cat(sprintf(
    "%-60s | base %s | head %s | %s\n",
    paste(c(cell$input, if (!cell$attached) "unattached", cell$frame,
            cell$grouping, cell$companion, cell$position, cell$read),
          collapse = ":"),
    describe(base[[i]]$margin), describe(head[[i]]$margin), outcomes[[i]]
  ))
}
cat(nrow(cells), "cells\n")
print(table(input = cells$input, outcome = outcomes))
returned <- vapply(head, function(x) !failed(x$margin), NA)
print(table(input = cells$input, returned = returned))
