#!/usr/bin/env Rscript
# What does a call nested in a summary, over the group's rows, read for a
# grouping key beside its data (#2219)?
# `design/agents/implement-spec.md` and `design/agents/triage.md` say when to
# run it.
#
#   Rscript tools/hunt/nested-sd-key-matrix.R BASE_LIBRARY HEAD_LIBRARY [RDS]
#
# Each library holds one build. Every cell is one `summarize_with_margins()`
# call, run on both builds. On a dtplyr step its oracle is native `summarise()`
# at each grouping set's keys, bound; on any other input the oracle is BASE.
#
# A violation, counted for each build, is a cell that returns another value than
# the oracle, or that fails where the oracle returns or returns where it fails.

# `READ` is the read of the key, `KEY` the key's name and `CALL` one of `calls`.
reads <- c(
  name = "KEY", dollar = ".data$KEY", index = ".data[[nm_KEY]]",
  get = "get('KEY')", env = ".env$KEY", quosure = "!!rlang::quo(KEY)",
  quosure_dollar = "!!rlang::quo(.data$KEY)",
  quosure_env = "!!rlang::quo(.env$KEY)"
)
wraps <- c(
  none = "CALL", formal = "(function(KEY) CALL)('b')",
  assigned = "local({ KEY <- 'b'; CALL })", literal = "(function(x) CALL)(1)",
  by_name = "(function(x) { assign('KEY', 'b'); CALL })(1)",
  delayed = "(function(x) { delayedAssign('KEY', 'b'); CALL })(1)",
  piped = "(function(x) { KEY %<>% (function(y) 'b'); CALL })(1)",
  locked = paste0(
    "(function(x) { KEY <- 'b'; lockBinding('KEY', environment()); CALL })(1)"
  ),
  distinct = "n_distinct(CALL)", unique = "data.table::uniqueN(CALL)"
)
calls <- c(
  verb = "nrow(filter(DATA, READ == 'a'))",
  grouped_verb = "nrow(filter(DATA, READ == 'a', .by = v))",
  with = "with(DATA, sum(v * (READ == 'a')))",
  index = "NROW(DATA[READ == 'a', 'v'])",
  exposed = "(DATA %$% sum(v * (READ == 'a')))",
  expand = "nrow(filter(expand(DATA, v, z = READ), z == 'a'))",
  assignment = paste0(
    "local({ kept <- DATA; kept[READ == 'a', 'v'] <- 0; sum(kept$v) })"
  ),
  assigned_rows = paste0(
    "local({ kept <- DATA; kept[READ == 'a', ]$v <- 0; sum(kept$v) })"
  ),
  assigned_index = paste0(
    "local({ x <- 1:6 + 0; x[[nrow(filter(DATA, READ == 'a')) + 1]] <- 9; ",
    "sum(x * 1:6) })"
  ),
  assigned_bracket = paste0(
    "local({ x <- 1:6 + 0; x[nrow(filter(DATA, READ == 'a')) + 1] <- 9; ",
    "sum(x * 1:6) })"
  ),
  element = "sum(filter(DATA, READ == 'a')$v)",
  within_with = paste0(
    "NROW(filter(with(DATA, data.frame(v = v[rep_len(READ == 'a', ",
    "length(v))])), v > 0))"
  ),
  counted = paste0(
    "local({ calls <- 0; at <- function() { calls <<- calls + 1; 1 }; ",
    "kept <- list(DATA); kept[[at()]][READ == 'a', 'v'] <- 0; ",
    "100 * calls + sum(kept[[1]]$v) })"
  )
)
nested <- c(
  rows = "ROWS", fewer = "head(ROWS, 1L)", grouped = "group_by(ROWS, v)",
  no_frame = "as.list(ROWS)"
)
groupings <- list(
  by = list(tail = ".by = g", key = "g", sets = list("g")),
  rollup = list(
    tail = ".grouping = marginplyr::rollup(g), .margin_label = 'margin'",
    key = "g", sets = list("g", character())
  ),
  two_keys = list(
    tail = ".grouping = marginplyr::rollup(g, h), .margin_label = 'margin'",
    key = "h", sets = list(c("g", "h"), "g", character())
  )
)
cross <- function(wrap, nested, grouping, input, caller = TRUE) {
  expand.grid(
    call = names(calls), read = names(reads), wrap = wrap, nested = nested,
    grouping = grouping, input = input, caller = caller,
    stringsAsFactors = FALSE
  )
}
# `caller` says whether the caller defines a variable named like the key.
cells <- unique(rbind(
  cross(c("none", "formal", "assigned"), names(nested), names(groupings),
        "dtplyr"),
  cross(names(wraps), c("rows", "fewer"), "rollup", "dtplyr",
        c(TRUE, FALSE)),
  cross(c("none", "formal"), "rows", "rollup", c(
    "local", "duckplyr", "arrow", "dataset", "duckdb", "sqlite", "postgres"
  ))
))
cells$text <- vapply(split(cells, seq_len(nrow(cells))), function(cell) {
  text <- sub("CALL", calls[[cell$call]], wraps[[cell$wrap]], fixed = TRUE)
  text <- sub("DATA", nested[[cell$nested]], text, fixed = TRUE)
  text <- sub(
    "ROWS", if (cell$input == "dtplyr") ".SD" else "pick(v)", text,
    fixed = TRUE
  )
  text <- sub("READ", reads[[cell$read]], text, fixed = TRUE)
  gsub("KEY", groupings[[cell$grouping]]$key, text, fixed = TRUE)
}, "", USE.NAMES = FALSE)

rows <- data.frame(
  g = c("a", "a", "a", "b", "b"), h = c("a", "b", "b", "a", "a"),
  v = c(1, 2, 4, 8, 3)
)
row_text <- function(x) {
  x <- as.data.frame(dplyr::collect(x))
  columns <- lapply(x[order(names(x))], function(column) {
    vapply(column, function(value) format(value, digits = 12), "")
  })
  c(toString(names(columns)), sort(do.call(paste, c(columns, sep = " | "))))
}
attempt <- function(code) {
  tryCatch(
    suppressWarnings(suppressMessages(row_text(code))),
    error = function(cnd) {
      structure(sub("\n.*", "", conditionMessage(cnd)), class = "failure")
    }
  )
}

make_inputs <- function() {
  # duckplyr otherwise records each fallback in a file of the user's cache.
  Sys.setenv(DUCKPLYR_FALLBACK_COLLECT = "0")
  write <- function(con) {
    if (inherits(con, "error")) return(function() stop(con))
    DBI::dbWriteTable(con, "nested_sd_key", rows, temporary = TRUE)
    function() dplyr::tbl(con, "nested_sd_key")
  }
  path <- tempfile("nested-sd-key-")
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

run_cells <- function() {
  suppressMessages({
    loadNamespace("marginplyr")
    library(dplyr)
    library(tidyr)
  })
  data.table::setDTthreads(1L)
  options(
    lifecycle_verbosity = "quiet", duckdb.home = file.path(tempdir(), "duckdb")
  )
  others <- make_inputs()
  run_one <- function(index) {
    cell <- cells[index, ]
    grouping <- groupings[[cell$grouping]]
    # `lazy_dt()` records the frame it is called in.
    caller <- list2env(
      c(
        if (cell$caller) list(g = "a", h = "a"),
        list(nm_g = "g", nm_h = "h", `%$%` = magrittr::`%$%`,
             `%<>%` = magrittr::`%<>%`)
      ),
      parent = globalenv()
    )
    if (cell$input == "dtplyr") {
      caller$input <- eval(rlang::expr(dtplyr::lazy_dt(!!rows)), caller)
    } else {
      made <- tryCatch(others[[cell$input]](), error = identity)
      if (inherits(made, "error")) {
        stop("No ", cell$input, " input: ", conditionMessage(made))
      }
      caller$input <- made
    }
    evaluate <- function(text) eval(str2lang(text), caller)
    list(
      margins = attempt(evaluate(sprintf(
        "marginplyr::summarize_with_margins(input, w = %s, %s)", cell$text,
        grouping$tail
      ))),
      oracle = if (cell$input == "dtplyr") {
        attempt(do.call(rbind, lapply(grouping$sets, function(set) {
          out <- as.data.frame(evaluate(sprintf(
            "dplyr::summarise(input, w = %s%s)", cell$text,
            if (length(set) > 0L) {
              sprintf(", .by = c(%s)", toString(set))
            } else {
              ""
            }
          )))
          out[setdiff(unlist(grouping$sets), set)] <- "margin"
          out[order(names(out))]
        })))
      }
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
  if (!all(lengths(results) == 2L)) stop("A cell gave no result.")
  results
}

failed <- function(x) inherits(x, "failure")
same_result <- function(a, b) failed(a) && failed(b) || identical(a, b)
describe <- function(x) {
  if (failed(x)) return(paste("error:", substr(x, 1L, 60L)))
  paste(x[-1L], collapse = " ; ")
}

args <- commandArgs(trailingOnly = TRUE)
if (identical(args[[1L]], "--worker")) {
  .libPaths(c(args[[2L]], .libPaths()))
  saveRDS(run_cells(), args[[3L]])
  quit(save = "no")
}
if (!all(file.exists(file.path(args[1:2], "marginplyr", "DESCRIPTION")))) {
  stop("BASE_LIBRARY and HEAD_LIBRARY must each hold marginplyr.",
       call. = FALSE)
}
script <- sub("^--file=", "", grep(
  "^--file=", commandArgs(trailingOnly = FALSE), value = TRUE
))
builds <- lapply(c(base = args[[1L]], head = args[[2L]]), function(library) {
  out <- tempfile(fileext = ".rds")
  status <- system2(file.path(R.home("bin"), "Rscript"), shQuote(c(
    script, "--worker", normalizePath(library), out
  )))
  if (status != 0L) stop("A worker failed for ", library, ".")
  readRDS(out)
})

oracles <- Map(
  function(base, head) head$oracle %||% base$margins, builds$base, builds$head
)
outcomes <- vapply(builds, function(results) {
  unlist(Map(function(result, oracle) {
    if (same_result(result$margins, oracle)) {
      if (failed(oracle)) "both fail" else "the oracle's value"
    } else if (failed(result$margins)) {
      "VIOLATION: fails"
    } else if (failed(oracle)) {
      "VIOLATION: returns"
    } else {
      "VIOLATION: another value"
    }
  }, results, oracles))
}, character(nrow(cells)))
violations <- grep("^VIOLATION", outcomes[, "head"])
family <- paste(cells$input, cells$call, cells$read, cells$wrap,
                outcomes[, "head"], sep = " | ")
for (members in split(violations, family[violations])) {
  i <- members[[1L]]
  cat(sprintf(
    "%s | %d cells\n  %s\n    base %s\n    head %s\n    oracle %s\n",
    family[[i]], length(members), cells$text[[i]],
    describe(builds$base[[i]]$margins), describe(builds$head[[i]]$margins),
    describe(oracles[[i]])
  ))
}
cat(nrow(cells), "cells\n")
for (build in colnames(outcomes)) {
  print(table(outcome = outcomes[, build], input = cells$input,
              dnn = c(build, "input")))
}
if (length(args) > 2L) {
  saveRDS(list(cells = cells, builds = builds, outcomes = outcomes),
          args[[3L]])
}
