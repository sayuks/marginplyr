#!/usr/bin/env Rscript
# Does a Margin verb return the same rows whatever a dimension is called?
# `design/agents/bug-hunt.md` says when to run it.
#
#   Rscript tools/hunt/dimension-name-sweep.R LIBRARY
#
# LIBRARY is the private library holding the pinned build (step 1). Each probe
# gives one of two dimensions a name that means something to a verb the
# package writes for the caller (a pronoun, a function a generated expression
# calls, a data.table symbol, a constant an engine reads), puts it first or
# last in the specification, and runs one call on one backend. The oracle is
# the same call on the same backend with that dimension named `d`, its result
# renamed: a name is not data, so the two are the same rows. A probe counts
# only where the backend itself groups by the name, which a native
# `count()` of the two columns shows. A miss is a probe that fails or differs
# where the oracle returns.
args <- commandArgs(trailingOnly = TRUE)
.libPaths(c(args[[1L]], .libPaths()))
options(duckdb.home = file.path(tempdir(), "duckdb"))
Sys.setenv(LANGUAGE = "en")
suppressMessages({
  library(marginplyr)
  library(dplyr)
})

special <- c(
  # Pronouns and placeholders of the data mask and of purrr-style lambdas.
  ".data", ".env", ".", ".x", ".y", "..1",
  # Arguments of the verbs the package calls.
  ".by", ".groups", ".keep", ".before", ".rows",
  # Functions a generated expression calls.
  "sum", "as.character", "==", "if_else", "is.na", "n", "c", "min", "max",
  "desc", "coalesce", "ifelse", "paste0", "rep", "length",
  # data.table's symbols.
  ".N", ".SD", ".I", ".GRP", ".BY", ".EACHI",
  # Constants R or an engine reads.
  "T", "F", "TRUE", "FALSE", "NULL", "NA", "Inf", "rowid"
)

rows <- function(name) {
  out <- data.frame(
    d = c("x", "y", "x"), b = c("p", "q", "q"), v = c(1, 2, 4),
    stringsAsFactors = FALSE
  )
  names(out)[[1L]] <- name
  out
}
backends <- list(
  data.frame = function(frame) frame,
  dtplyr = function(frame) dtplyr::lazy_dt(data.table::as.data.table(frame)),
  sqlite = function(frame) {
    con <- DBI::dbConnect(RSQLite::SQLite())
    DBI::dbWriteTable(con, "t", frame)
    tbl(con, "t")
  },
  duckdb = function(frame) {
    con <- DBI::dbConnect(duckdb::duckdb())
    DBI::dbWriteTable(con, "t", frame)
    tbl(con, "t")
  },
  arrow = function(frame) arrow::Table$create(frame)
)
backends <- backends[vapply(
  c(data.frame = "base", dtplyr = "dtplyr", sqlite = "RSQLite",
    duckdb = "duckdb", arrow = "arrow")[names(backends)],
  function(package) nzchar(system.file(package = package)), logical(1)
)]

# `dims` is the two dimension names in specification order.
calls <- list(
  summary = function(input, dims) {
    summarize_with_margins(input, s = sum(v, na.rm = TRUE),
                           .grouping = rollup(all_of(dims)))
  },
  summary_null_label = function(input, dims) {
    summarize_with_margins(input, s = sum(v, na.rm = TRUE),
                           .grouping = rollup(all_of(dims)),
                           .margin_label = NULL)
  },
  summary_sets = function(input, dims) {
    summarize_with_margins(
      input, s = sum(v, na.rm = TRUE),
      .grouping = grouping_sets(c(), all_of(dims[[1L]]), all_of(dims[[2L]]))
    )
  },
  summary_checked = function(input, dims) {
    summarize_with_margins(input, s = sum(v, na.rm = TRUE),
                           .grouping = cube(all_of(dims)),
                           .check_margin_label = TRUE)
  },
  summary_sorted_id = function(input, dims) {
    summarize_with_margins(input, s = sum(v, na.rm = TRUE),
                           .grouping = rollup(all_of(dims)),
                           .sort = "first", .id = "set")
  },
  expansion = function(input, dims) {
    expand_with_margins(input, .grouping = rollup(all_of(dims)))
  },
  expansion_checked = function(input, dims) {
    expand_with_margins(input, .grouping = cube(all_of(dims)),
                        .check_margin_label = TRUE)
  }
)

# A result as a plain frame, or the error's first line.
outcome <- function(expr) {
  tryCatch(
    suppressWarnings(as.data.frame(collect(expr))),
    error = function(cnd) {
      strsplit(conditionMessage(cnd), "\n", fixed = TRUE)[[1L]][[1L]]
    }
  )
}
# Columns by name and rows by value, with `d` renamed first: Arrow and SQL
# promise no order for an unsorted result.
canonical <- function(value, name) {
  if (is.character(value)) {
    return(value)
  }
  names(value)[names(value) == "d"] <- name
  value <- value[, sort(names(value), method = "radix"), drop = FALSE]
  key <- lapply(value, function(column) {
    text <- as.character(column)
    text[is.na(text)] <- "\001"
    text
  })
  value <- value[do.call(order, c(unname(key), list(method = "radix"))), ,
                 drop = FALSE]
  rownames(value) <- NULL
  value
}
native <- function(input, dims) {
  outcome(count(input, !!!lapply(dims, rlang::data_sym)))
}
describe <- function(value) {
  if (is.character(value)) {
    return(paste("error:", substr(value, 1L, 50L)))
  }
  paste(nrow(value), "rows")
}

misses <- 0L
for (backend in names(backends)) {
  for (position in c("first", "last")) {
    order_dims <- function(name) {
      if (position == "first") c(name, "b") else c("b", name)
    }
    oracles <- lapply(calls, function(call) {
      outcome(call(backends[[backend]](rows("d")), order_dims("d")))
    })
    for (name in special) {
      dims <- order_dims(name)
      input <- tryCatch(backends[[backend]](rows(name)),
                        error = function(cnd) NULL)
      held <- !is.null(input) && !is.character(native(input, dims))
      if (!held) {
        cat(sprintf("%-10s %-5s %-12s | the backend does not group by it\n",
                    backend, position, name))
        next
      }
      for (call in names(calls)) {
        oracle <- canonical(oracles[[call]], name)
        margin <- canonical(
          outcome(calls[[call]](backends[[backend]](rows(name)), dims)), name
        )
        miss <- !is.character(oracle) &&
          !isTRUE(all.equal(margin, oracle, check.attributes = FALSE))
        misses <- misses + miss
        cat(sprintf(
          "%-10s %-5s %-12s %-18s | oracle: %-8s | named: %-57s%s\n",
          backend, position, name, call, describe(oracle), describe(margin),
          if (miss) " | MISS" else ""
        ))
      }
    }
  }
}
cat(misses, "probes whose result changes with the dimension's name\n")
