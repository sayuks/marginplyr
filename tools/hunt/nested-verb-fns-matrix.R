#!/usr/bin/env Rscript
# Whose variables do the arguments of the `across()`, `if_any()` or `if_all()`
# of a nested dplyr verb read on a dtplyr step (#2196)?
# `design/agents/implement-spec.md` and `design/agents/triage.md` say when to
# run it.
#
#   Rscript tools/hunt/nested-verb-fns-matrix.R BASE_LIBRARY HEAD_LIBRARY [RDS]
#
# Each library holds one build. Every cell is one `summarize_with_margins()`
# call, run on both builds. On a dtplyr step its oracle is native `summarise()`
# at each grouping set's keys, bound, without the share, and a second reference
# is BASE's value where `lazy_dt()` is called in the caller's frame; on any
# other input the oracle is BASE.
#
# A violation is a cell that returned on BASE and fails on HEAD where the oracle
# does not fail with the same class, one whose value on HEAD is neither BASE's,
# the oracle's nor the second reference's, or one that failed on BASE and
# returns something else than those two on HEAD.

functions <- c(
  entry = "list(a = LITERAL)", first = "list(a = LITERAL, b = ~ .x > 0)",
  later = "list(b = ~ .x > 0, a = LITERAL)",
  qualified = "base::list(a = LITERAL)", entry_paren = "list(a = (LITERAL))",
  list_paren = "(list(a = LITERAL))",
  entry_call = "list(a = identity(LITERAL))", alone = "LITERAL",
  alone_paren = "(LITERAL)", lambda = "LAMBDA",
  entry_lambda = "list(a = LAMBDA)", name = "NAME",
  entry_name = "list(a = NAME)", entry_string = "list(a = STRING)",
  body = "~ HELPER(COLUMN, list(LITERAL))",
  entry_body = "list(~ HELPER(COLUMN, list(LITERAL)))",
  body_part = "~ .x > 0 & HELPER(COLUMN, list(LITERAL))",
  factory = "FACTORY", entry_factory = "list(a = FACTORY)",
  braces = "{ FACTORY }", field = "FIELD", entry_field = "list(a = FIELD)",
  index = "INDEX", compose = "purrr::compose(LITERAL, identity)",
  headed = "function(x) HEADED", entry_headed = "list(a = function(x) HEADED)",
  headed_lambda = "~ HEADED", entry_headed_lambda = "list(a = ~ HEADED)",
  field_lambda = "~ READS", entry_field_literal = "list(a = function(x) READS)",
  default = "DEFAULT", entry_default = "list(a = DEFAULT)"
)
naming <- c(
  names_field = "~ .x, .names = kit$names",
  names_call = "~ .x, .names = paste0(kit$names, k)"
)
predicate <- c(
  LITERAL = "function(x) x > k", LAMBDA = "~ .x > k", NAME = "p",
  FACTORY = "over(k)", FIELD = "kit$p", INDEX = "kit[['p']]",
  HEADED = "up(ITEM, k) > 9", READS = "(ITEM * k > kit$m)",
  DEFAULT = "function(x, y = k) x > y", STRING = "'is.finite'"
)
helpers <- list(
  across = c(
    LITERAL = "function(x) x * k", LAMBDA = "~ .x * k", NAME = "f",
    FACTORY = "times(k)", FIELD = "kit$f", INDEX = "kit[['f']]",
    HEADED = "up(ITEM, k)", READS = "(ITEM * k * kit$m)",
    DEFAULT = "function(x, y = k) x * y", STRING = "'abs'", HELPER = "across"
  ),
  if_any = c(predicate, HELPER = "if_any"),
  if_all = c(predicate, HELPER = "if_all")
)
forms <- c(
  positional = "HELPER(COLUMN, FNS)", held = "HELPER(all_of(HELD), FNS)",
  held_field = "HELPER(all_of(kit$HELD), FNS)",
  held_call = "HELPER(all_of(column(HELD, k)), FNS)",
  named = "HELPER(.fns = FNS, .cols = COLUMN)",
  namespaced = "dplyr::HELPER(COLUMN, FNS)"
)
frames <- c(
  SD = ".SD", pick = "pick(v)", dot = ".", select = "select(.SD, v)",
  shared = "lookup", own = "other"
)
verbs <- list(
  call = c(across = "sum(unlist(transmute(FRAME, CALL)))",
           filter = "nrow(filter(FRAME, CALL))",
           names = "toString(names(transmute(FRAME, CALL)))"),
  pipe = c(across = "(FRAME %>% transmute(CALL) %>% unlist() %>% sum())",
           filter = "(FRAME %>% filter(CALL) %>% nrow())",
           names = "(FRAME %>% transmute(CALL) %>% names() %>% toString())"),
  input = c(across = "sum(unlist(mutate(transmute(FRAME, CALL), z = 1)))",
            filter = "nrow(mutate(filter(FRAME, CALL), z = 1))",
            names = "toString(names(mutate(transmute(FRAME, CALL), z = 1)))")
)
places <- list(
  alone = c("call", "w = VERB"), lambda = c("call", "across(v, ~ VERB)"),
  literal = c("call", "w = sapply(1, function(i) VERB)"),
  listed = c("call", "across(v, list(a = function(z) VERB))"),
  pipe = c("pipe", "w = VERB"), input = c("input", "w = VERB"),
  owned = c("call", "w = nrow(filter(lookup, v < VERB))"),
  share = c("call", "w = VERB, p = marginplyr::share_of_total(w)"),
  share_lambda = c(
    "call", "across(v, ~ VERB), p = marginplyr::share_of_total(v)"
  )
)
groupings <- list(
  by = list(tail = ".by = g", sets = list("g")),
  rollup = list(
    tail = ".grouping = marginplyr::rollup(g), .margin_label = 'margin'",
    sets = list("g", character())
  )
)

fill <- function(text, values) {
  for (name in names(values)) {
    text <- gsub(paste0("\\b", name, "\\b"), values[[name]], text, perl = TRUE)
  }
  text
}
cell_text <- function(cell) {
  values <- helpers[[cell$helper]]
  own <- cell$frame == "own"
  written <- c(functions, naming)[[cell$fns]]
  item <- if (grepl("function(x)", written, fixed = TRUE)) "x" else ".x"
  call <- fill(forms[[cell$form]], c(FNS = written))
  call <- fill(call, c(
    values, ITEM = item, COLUMN = if (own) "aa" else "v",
    HELD = if (own) "nm_own" else "nm"
  ))
  place <- places[[cell$place]]
  verb <- verbs[[place[[1L]]]][[
    if (cell$fns %in% names(naming)) {
      "names"
    } else if (cell$helper == "across") {
      "across"
    } else {
      "filter"
    }
  ]]
  verb <- fill(verb, c(FRAME = frames[[cell$frame]], CALL = call))
  fill(place[[2L]], c(VERB = verb))
}
cell_table <- function() {
  cross <- function(form = "positional", frame = names(frames),
                    place = names(places), step = "other", grouping = "by",
                    input = "dtplyr") {
    expand.grid(
      fns = names(c(functions, naming)), helper = names(helpers), form = form,
      frame = frame, place = place, step = step, grouping = grouping,
      input = input, stringsAsFactors = FALSE
    )
  }
  cells <- rbind(
    cross(), cross(place = c("alone", "lambda"), step = "none"),
    cross(
      place = c("alone", "lambda", "share", "share_lambda"), grouping = "rollup"
    ),
    cross(form = setdiff(names(forms), "positional"), place = "alone"),
    cross(
      frame = c("pick", "shared", "own"), place = "alone",
      input = c(
        "local", "duckplyr", "arrow", "dataset", "duckdb", "sqlite", "postgres"
      )
    )
  )
  numeric_places <- c("owned", "share", "share_lambda")
  cells <- cells[
    !cells$fns %in% names(naming) |
      cells$helper == "across" & !cells$place %in% numeric_places,
  ]
  cells$text <- vapply(
    split(cells, seq_len(nrow(cells))), cell_text, "", USE.NAMES = FALSE
  )
  cells
}

rows <- data.frame(g = c("a", "a", "a", "b", "b"), v = c(1, 2, 4, 8, 3))
times_by <- function(by) {
  function(k) {
    force(k)
    function(x) x * k * by
  }
}
over_by <- function(compare) {
  function(k) {
    force(k)
    function(x) compare(x, k)
  }
}
bindings <- list(
  caller = list(
    k = 3, f = function(x) x * 3, p = function(x) x > 3, nm = "v",
    nm_own = "aa", lookup = data.frame(v = c(1, 2, 5)),
    other = data.frame(aa = 1:4), times = times_by(1), over = over_by(`>`),
    up = function(x, k) x * k + 1,
    column = function(name, k) if (k == 3) name else "none",
    kit = list(
      f = function(x) x * 3, p = function(x) x > 3, m = 5, nm = "v",
      nm_own = "aa", names = "{.col}_caller"
    )
  ),
  other = list(
    k = 1, f = function(x) x * 100, p = function(x) x > 1, nm = "v",
    nm_own = "aa", lookup = data.frame(v = c(1, 2, 5, 6)),
    other = data.frame(aa = 1:9), times = times_by(100), over = over_by(`<`),
    up = function(x, k) x * k + 1000,
    column = function(name, k) if (k == 1) name else "none",
    kit = list(
      f = function(x) x * 100, p = function(x) x < 2, m = 7, nm = "none",
      nm_own = "none", names = "{.col}_step"
    )
  )
)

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

# `pass` is `base`, `head`, which also runs the oracle, or `beside`, which calls
# `lazy_dt()` in the caller's frame and leaves the cells on other inputs `NULL`.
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
    grouping <- groupings[[cell$grouping]]
    caller <- list2env(bindings$caller, parent = globalenv())
    margins <- function(input) {
      attempt({
        caller$input <- input
        eval(str2lang(sprintf(
          "marginplyr::summarize_with_margins(input, %s, %s)", cell$text,
          grouping$tail
        )), caller)
      })
    }
    if (cell$input != "dtplyr") {
      return(list(margin = margins(remote[[cell$input]]())))
    }
    made_in <- if (pass == "beside") {
      caller
    } else {
      list2env(as.list(bindings[[cell$step]]), parent = globalenv())
    }
    # The caller's frame gets no variable that the other passes' lacks.
    step <- eval(rlang::expr(dtplyr::lazy_dt(!!rows)), made_in)
    list(
      margin = margins(step),
      oracle = if (pass == "head") {
        caller$input <- step
        text <- sub(", p = .*", "", cell$text)
        attempt(do.call(rbind, lapply(grouping$sets, function(set) {
          out <- as.data.frame(eval(str2lang(sprintf(
            "dplyr::summarise(input, %s%s)", text,
            if (length(set) > 0L) ", .by = g" else ""
          )), caller))
          if (length(set) == 0L) out$g <- "margin"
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
  if (pass != "beside") {
    results[!is_dtplyr] <- lapply(which(!is_dtplyr), run_one)
  }
  results
}

remote_inputs <- function() {
  # duckplyr otherwise records each fallback in a file of the user's cache.
  Sys.setenv(DUCKPLYR_FALLBACK_COLLECT = "0")
  write <- function(con) {
    if (inherits(con, "error")) return(function() stop(con))
    DBI::dbWriteTable(con, "nested_verb_fns", rows, temporary = TRUE)
    function() dplyr::tbl(con, "nested_verb_fns")
  }
  path <- tempfile("nested-verb-fns-")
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
  native <- same_result(after, head[[i]]$oracle %||% before)
  if (same_result(before, after)) {
    return(if (native) "same, the oracle's" else "same, not the oracle's")
  }
  if (native) return("now the oracle's")
  second <- !is.null(beside[[i]]) && same_result(after, beside[[i]]$margin)
  if (failed(after)) {
    if (!failed(before)) return("VIOLATION: fails")
    return(paste0("another error", if (second) ", the second reference's"))
  }
  if (second) return("now the second reference's")
  if (failed(before)) return("VIOLATION: returned, neither reference's")
  "VIOLATION: another value"
}, "")
violations <- grep("^VIOLATION", outcomes)
family <- paste(cells$input, cells$frame, cells$fns, outcomes, sep = " | ")
for (members in split(violations, family[violations])) {
  i <- members[[1L]]
  cat(sprintf(
    paste0("%s | %d cells\n  %s\n    base %s\n    head %s\n    oracle %s\n",
           "    second reference %s\n"),
    family[[i]], length(members), cells$text[[i]],
    describe(base[[i]]$margin), describe(head[[i]]$margin),
    describe(head[[i]]$oracle %||% base[[i]]$margin),
    describe(beside[[i]]$margin %||% base[[i]]$margin)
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
