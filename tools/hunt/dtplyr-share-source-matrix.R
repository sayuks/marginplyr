#!/usr/bin/env Rscript
# Does an `across()` that a share is taken from read on a dtplyr step what it
# reads on the local data frame, where its function is a `~` lambda in
# parentheses or a call in its `list()` (#2179, #2197)?
# `design/agents/implement-spec.md` and `design/agents/triage.md` say when to
# run it.
#
#   Rscript tools/hunt/dtplyr-share-source-matrix.R BASE_LIBRARY HEAD_LIBRARY
#
# Each library holds one build. Every cell is one `summarize_with_margins()`
# call, run on both builds. On a dtplyr step its references are the same call on
# the data frame; HEAD's value for a lambda without its parentheses; BASE's
# value where `lazy_dt()` is called in the caller's frame; without a share,
# native `summarise()` at each grouping set's keys, bound; and, for a call that
# returns a function of another environment than the one it is evaluated in, the
# data frame's value with that function in place of the call. On any other input
# the reference is BASE.
#
# A violation is a cell that returned on BASE and fails on HEAD, one whose value
# on HEAD is neither BASE's nor a reference's, or one that failed on BASE and
# returns something else than a reference on HEAD. Violations print by function,
# binding and outcome, with their count and their first cell.

lambdas <- c(
  plain = "sum(%c)", column = "sum(%c * w)", key = "sum(%c) + nchar(max(g))",
  filter = "sum(%c) * nrow(filter(tb, z > k))",
  filter_column = "sum(%c) * nrow(filter(tb, z >= min(w)))",
  sd = "sum(%c) + nrow(filter(.SD, w >= k))",
  pick = "sum(%c) + nrow(filter(pick(w), w >= k))",
  pipe = "sum(%c) + (tb %>% filter(z > k) %>% nrow())",
  native_pipe = "sum(%c) + (tb |> filter(z > k) |> nrow())",
  twice = "sum(%c) + nrow(filter(filter(tb, z > 1), z < k))",
  literal = "sum(%c) + sum(sapply(1:2, function(i) nrow(filter(tb, z > k))))",
  literal_across = paste0(
    "sum(%c) + sum(unlist(mutate(pick(w), across(everything(), ",
    "function(x) x + 1))))"
  ),
  across_literal = paste0(
    "sum(%c) + sum(unlist(mutate(pick(w), across(w, ",
    "list(a = (function(x) x + k))))))"
  ),
  across_second = paste0(
    "sum(%c) + sum(unlist(mutate(pick(w), across(w, ",
    "list(b = max, a = (function(x) x + k))))))"
  ),
  across_list = paste0(
    "sum(%c) + sum(unlist(mutate(pick(w), across(w, ",
    "(list(a = function(x) x + k))))))"
  ),
  across_lambda = paste0(
    "sum(%c) + sum(unlist(mutate(pick(w), across(w, ",
    "(list(a = ~ . + k))))))"
  ),
  across_sd = paste0(
    "sum(%c) + sum(unlist(mutate(.SD, across(w, ",
    "list(a = (function(x) x + k))))))"
  ),
  table = "sum(%c) + tab[TRUE, nrow(filter(.SD, z >= min(w)))]",
  dollar = "sum(%c) + filter(tb, z > k)$z[1]",
  bit = "sum(%c) + marginplyr::grouping_bit(g) * nrow(filter(tb, z > k))"
)
heads <- c(
  written = "~ %f", paren = "(~ %f)", double = "((~ %f))",
  identity = "identity(~ %f)", literal = "function(.x) %f",
  literal_paren = "(function(.x) %f)",
  literal_identity = "identity(function(.x) %f)"
)
calls <- c(
  times = "times(k)", constant = "times(2)", key = "times(nchar(max(g)))",
  literal = "identity(function(x) sum(x * w))",
  lambda = "identity(~ sum(.x * w))",
  condition = "if (max(w) > 2) function(x) sum(x * w) else sum",
  as_function = "as.function(alist(x = , sum(x * w)))",
  composed = "purrr::compose(function(x) sum(x * w), abs)",
  composed_lambda = "purrr::compose(~ sum(.x * w), abs)",
  composed_dot = "purrr::compose(~ sum(. * w), abs)",
  composed_free = "purrr::compose(function(x) sum(x), abs)",
  composed_key = "purrr::compose(function(x) sum(x) + nchar(max(g)), abs)",
  composed_names = "purrr::compose(sum, abs)",
  composed_formal = "purrr::compose(function(w) sum(w), abs)",
  composed_default = "purrr::compose(function(x, y = w) sum(x * y), abs)",
  composed_quote = "purrr::compose(function(x) sum(x * eval(quote(w))), abs)",
  composed_get = "purrr::compose(function(x) sum(x * get('w')), abs)",
  composed_eval =
    "purrr::compose(function(x) sum(x * eval(str2lang('w'))), abs)",
  composed_count = "purrr::compose(function(x) sum(x) * .N, abs)",
  partial = "purrr::partial(function(x, n) sum(x * w) * n, n = 2)",
  partial_column = "purrr::partial(function(x, n) sum(x * w) * n, n = max(w))",
  partial_name = "purrr::partial(sum, max(w))",
  local = "local(function(x) sum(x * w))",
  forced = "(function(n) { force(n); function(x) sum(x * w) * n })(max(k))",
  forced_free = "(function(n) { force(n); function(x) sum(x) * n })(max(k))",
  forced_first =
    "(function(n) { force(n); function(x) sum(x * w) * n[1] })(k)",
  set = "{ z <- 3; function(x) sum(x) * z }",
  set_local = "local({ z <- 3; function(x) sum(x) * z })",
  returned = "weighted()",
  made = "make(k, function(x) sum(x))",
  made_subset = "make(k, function(x) sum(subset(data.frame(v = x), v > 1)$v))",
  made_lambda = "make(k, ~ sum(.x))",
  made_column = "make(k, function(x) sum(x * w))",
  made_quosure = "make(k, !!rlang::quo(function(x) sum(x * 3)))",
  formula = "fit(v ~ w, k)", formula_all = "fit(v ~ ., k)",
  formula_one = "fit(~ w, k)",
  chosen = "chosen(function(x) sum(x), function(x) max(x * w))",
  chosen_column = "chosen(function(x) sum(x * w), function(x) max(x))",
  empty = "fit(tb[1, ], k)"
)
places <- c(
  bare = "across(v, %f)", list = "across(v, list(a = %f), .names = '{.col}')",
  two = "across(v, list(v = %f, b = max), .names = '{.fn}')",
  paren_list = "across(v, (list(a = %f)), .names = '{.col}')"
)
groupings <- list(
  by = list(tail = ".by = g", sets = list("g")),
  rollup = list(
    tail = ".grouping = marginplyr::rollup(g)", sets = list("g", character())
  )
)
inputs <- c("local", "duckplyr", "arrow", "dataset", "duckdb", "sqlite",
            "postgres")
rows <- data.frame(
  g = c("a", "a", "b"), v = c(1, 2, 4), w = c(1, 3, 1), k = c(10, 20, 30)
)

cell_table <- function() {
  written <- expand.grid(
    fn = names(lambdas), column = c(".x", ".data$.x"), head = names(heads),
    stringsAsFactors = FALSE
  )
  written$kind <- "lambda"
  written$text <- mapply(function(fn, column, head) {
    body <- gsub("%c", column, lambdas[[fn]], fixed = TRUE)
    sub("%f", body, heads[[head]], fixed = TRUE)
  }, written$fn, written$column, written$head)
  called <- data.frame(
    fn = names(calls), column = "", head = "call", kind = "call",
    text = unname(calls)
  )
  functions <- rbind(written, called)
  functions$id <- seq_len(nrow(functions))
  cells <- rbind(
    expand.grid(
      id = functions$id, place = names(places), share = c(TRUE, FALSE),
      grouping = names(groupings), binds = c(TRUE, FALSE),
      step = c("here", "elsewhere", "other"), input = "dtplyr",
      stringsAsFactors = FALSE
    ),
    expand.grid(
      id = functions$id, place = "list", share = TRUE, grouping = "rollup",
      binds = TRUE, step = "here", input = inputs, stringsAsFactors = FALSE
    )
  )
  cells <- cbind(functions[cells$id, names(functions) != "id"], cells[-1L])
  rownames(cells) <- NULL
  cells <- cells[cells$kind == "lambda" | cells$share & cells$place != "bare", ]
  in_list <- cells$place == "paren_list" | cells$head %in% c(
    "identity", "literal", "literal_paren", "literal_identity"
  )
  cells <- cells[
    !in_list | cells$place %in% c("list", "paren_list") &
      cells$column != ".data$.x" & cells$grouping == "rollup" &
      cells$head != "double",
  ]
  cells[cells$kind == "call" | cells$binds, ]
}

row_text <- function(x) {
  x <- as.data.frame(dplyr::collect(x))
  x <- x[setdiff(names(x), "p")]
  columns <- lapply(x[order(names(x))], function(column) {
    vapply(column, function(value) format(value, digits = 12), "")
  })
  c(toString(names(columns)), sort(do.call(paste, c(columns, sep = " | "))))
}
attempt <- function(code) {
  tryCatch(
    suppressWarnings(suppressMessages(row_text(code))),
    error = function(cnd) {
      structure(list(
        message = sub("\n.*", "", conditionMessage(cnd)), class = class(cnd)
      ), class = "failure")
    }
  )
}

cell_frames <- function(cell) {
  caller <- new.env(parent = globalenv())
  caller$tb <- data.frame(z = 1:4)
  caller$tab <- data.table::as.data.table(caller$tb)
  caller$times <- function(k) {
    force(k)
    function(x) sum(x) * k[1]
  }
  caller$make <- function(k, f) {
    force(k)
    f <- rlang::as_function(f)
    function(x) f(x) * k[1]
  }
  caller$fit <- function(formula, k) caller$times(k)
  caller$chosen <- function(first, second) first
  caller$weighted <- eval(quote(function() function(x) sum(x * w)), caller)
  if (cell$binds) {
    caller$k <- 3
    caller$w <- 5
  }
  step <- if (cell$step == "here") caller else new.env(parent = globalenv())
  if (cell$step == "other") {
    step$k <- 1
    step$w <- 7
    step$tb <- data.frame(z = 1:9)
    step$tab <- data.table::as.data.table(step$tb)
    step$times <- function(k) function(x) -1
    step$make <- step$fit <- step$chosen <- step$weighted <-
      function(...) function(x) -1
  }
  list(caller = caller, step = step)
}

made_elsewhere <- function(text, caller) {
  frame <- new.env(parent = caller)
  fn <- tryCatch(
    eval(rlang::call2(rlang::inject, str2lang(text), frame), frame),
    error = function(cnd) NULL
  )
  if (rlang::is_formula(fn)) fn <- rlang::as_function(fn)
  if (is.function(fn) && !identical(environment(fn), frame)) fn
}

# `pass` is `base`, `head`, which also runs the references, or `beside`, which
# calls `lazy_dt()` in the caller's frame.
run_cells <- function(cells, pass) {
  suppressMessages({
    loadNamespace("marginplyr")
    library(dplyr)
  })
  data.table::setDTthreads(1L)
  options(
    lifecycle_verbosity = "quiet", duckdb.home = file.path(tempdir(), "duckdb")
  )
  remote <- remote_inputs()
  run_one <- function(index) {
    cell <- cells[index, ]
    if (pass == "beside") cell$step <- "here"
    grouping <- groupings[[cell$grouping]]
    frames <- cell_frames(cell)
    data <- if (cell$kind == "call") rows else rows[names(rows) != "k"]
    margins <- function(input, text = cell$text) {
      frames$caller$input <- input
      attempt(eval(parse(text = paste0(
        "marginplyr::summarize_with_margins(input, ",
        sub("%f", text, places[[cell$place]], fixed = TRUE),
        if (cell$share) ", p = marginplyr::share_of_total(v)",
        ", ", grouping$tail, ", .margin_label = 'margin')"
      )), frames$caller))
    }
    if (cell$input != "dtplyr") {
      return(list(margin = margins(remote[[cell$input]](data))))
    }
    frames$step$cell_rows <- data
    step <- eval(quote(dtplyr::lazy_dt(cell_rows)), frames$step)
    if (pass != "head") return(list(margin = margins(step)))
    references <- list(local = margins(data))
    if (cell$head %in% c("paren", "double")) {
      body <- gsub("%c", cell$column, lambdas[[cell$fn]], fixed = TRUE)
      references$twin <- margins(step, paste("~", body))
    }
    if (cell$kind == "call") {
      frames$caller$fn <- made_elsewhere(cell$text, frames$caller)
      if (!is.null(frames$caller$fn)) references$made <- margins(data, "fn")
    }
    if (!cell$share) {
      references$native <- attempt(do.call(dplyr::bind_rows, lapply(
        grouping$sets, function(set) {
          frames$caller$input <- step
          result <- as.data.frame(eval(parse(text = paste0(
            "dplyr::summarise(input, ",
            sub("%f", cell$text, places[[cell$place]], fixed = TRUE),
            if (length(set) > 0L) ", .by = g", ")"
          )), frames$caller))
          if (length(set) == 0L) result$g <- "margin"
          result
        }
      )))
    }
    list(margin = margins(step), references = references)
  }
  is_dtplyr <- cells$input == "dtplyr" &
    (pass != "beside" | cells$step != "here")
  results <- vector("list", nrow(cells))
  results[is_dtplyr] <- parallel::mclapply(
    which(is_dtplyr), run_one, mc.cores = as.integer(
      Sys.getenv("MARGINPLYR_SWEEP_WORKERS", "8")
    )
  )
  if (pass != "beside") {
    results[!is_dtplyr] <- lapply(which(!is_dtplyr), run_one)
  }
  results
}

remote_inputs <- function() {
  Sys.setenv(DUCKPLYR_FALLBACK_COLLECT = "0")
  write <- function(con) {
    if (inherits(con, "error")) return(function(data) stop(con))
    function(data) {
      DBI::dbWriteTable(
        con, "share_source_matrix", data, temporary = TRUE, overwrite = TRUE
      )
      dplyr::tbl(con, "share_source_matrix")
    }
  }
  list(
    local = identity,
    duckplyr = function(data) duckplyr::as_duckdb_tibble(data),
    arrow = function(data) arrow::arrow_table(data),
    dataset = function(data) {
      path <- tempfile("share-source-matrix-")
      arrow::write_dataset(data, path)
      arrow::open_dataset(path)
    },
    duckdb = write(DBI::dbConnect(duckdb::duckdb())),
    sqlite = write(DBI::dbConnect(RSQLite::SQLite(), ":memory:")),
    postgres = write(tryCatch(
      DBI::dbConnect(RPostgres::Postgres()), error = identity
    ))
  )
}

failed <- function(x) inherits(x, "failure")
same_result <- function(a, b) {
  if (failed(a) && failed(b)) return(identical(a$class, b$class))
  identical(a, b)
}
describe <- function(x) {
  if (failed(x)) return(paste("error:", substr(x$message, 1L, 60L)))
  paste(x[-1L], collapse = " ; ")
}

args <- commandArgs(trailingOnly = TRUE)
cells <- cell_table()
if (identical(args[[1L]], "--worker")) {
  .libPaths(c(args[[2L]], .libPaths()))
  saveRDS(run_cells(cells, args[[4L]]), args[[3L]])
  quit(save = "no")
}

script <- sub("^--file=", "", grep(
  "^--file=", commandArgs(trailingOnly = FALSE), value = TRUE
))
run_build <- function(library, pass) {
  out <- tempfile(fileext = ".rds")
  status <- system2(file.path(R.home("bin"), "Rscript"), shQuote(c(
    script, "--worker", normalizePath(library), out, pass
  )))
  if (status != 0L) stop("A worker failed for ", library, ".")
  readRDS(out)
}
if (!all(file.exists(file.path(args[1:2], "marginplyr", "DESCRIPTION")))) {
  stop("BASE_LIBRARY and HEAD_LIBRARY must each hold marginplyr.",
       call. = FALSE)
}
base <- run_build(args[[1L]], "base")
head <- run_build(args[[2L]], "head")
beside <- run_build(args[[1L]], "beside")

outcomes <- vapply(seq_len(nrow(cells)), function(i) {
  before <- base[[i]]$margin
  after <- head[[i]]$margin
  if (same_result(before, after)) return("same")
  if (failed(after)) {
    return(if (failed(before)) "another error" else "VIOLATION: fails")
  }
  references <- head[[i]]$references
  references$beside <- beside[[i]]$margin
  matches <- vapply(references, same_result, NA, b = after)
  if (any(matches)) {
    return(paste("now a reference's:", names(references)[matches][[1L]]))
  }
  if (failed(before)) return("VIOLATION: returned, no reference's")
  "VIOLATION: another value"
}, "")
violations <- grep("^VIOLATION", outcomes)
family <- paste(
  cells$fn, cells$head, ifelse(cells$binds, "bound", "unbound"), outcomes,
  sep = " | "
)
for (members in split(violations, family[violations])) {
  i <- members[[1L]]
  cell <- cells[i, ]
  cat(sprintf(
    "%s | %d cells\n  %s\n  %s\n    base %s\n    head %s\n    local %s\n",
    family[[i]], length(members), cell$text,
    paste(c(cell$input, cell$place, cell$grouping, cell$step,
            if (cell$share) "share"), collapse = ":"),
    describe(base[[i]]$margin), describe(head[[i]]$margin),
    describe(head[[i]]$references$local %||% base[[i]]$margin)
  ))
}
cat(nrow(cells), "cells\n")
print(table(
  outcome = outcomes,
  input = ifelse(cells$input == "dtplyr", "dtplyr", "other inputs")
))
returned <- vapply(head, function(x) !failed(x$margin), NA)
print(table(input = cells$input, returned = returned))
if (length(args) > 2L) {
  saveRDS(list(cells = cells, base = base, head = head, beside = beside,
               outcomes = outcomes), args[[3L]])
}
