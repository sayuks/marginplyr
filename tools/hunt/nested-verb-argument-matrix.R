#!/usr/bin/env Rscript
# Does an argument of a dplyr verb whose input is made from `.` or `pick()`
# mean on a dtplyr step what it means to native dtplyr (#2157), and is a
# variable in it the caller's (#2196)?
# `design/agents/implement-spec.md` and `design/agents/triage.md` say when to
# run it.
#
#   Rscript tools/hunt/nested-verb-argument-matrix.R BASE_LIBRARY HEAD_LIBRARY
#
# Each library holds one build. Every cell is one `summarize_with_margins()`
# call grouped by `g`, run on both builds. On a dtplyr step its oracle is native
# `summarise()`, and a second reference is BASE's value where `lazy_dt()` is
# called in the caller's frame; on any other input the oracle is BASE. The frame
# `lazy_dt()` was called in otherwise and the caller's bind `k` and `f` to
# different values.
#
# A violation is a cell that returned on BASE and fails on HEAD, one whose value
# on HEAD is neither BASE's, the oracle's nor the second reference's, or one
# that failed on BASE and returns something else than those two on HEAD.
# Violations print by input, verb and outcome, with their count and their first
# cell.

frames <- c(
  pick = "pick(v, w)", dot = "select(as.data.frame(.), v, w)",
  everything = "pick(everything())", SD = "select(.SD, v, w)",
  piped = "as.data.frame(.) %>% select(v, w)"
)
functions <- c(
  name = "abs", lambda = "~ .x + 1", lambda_local = "~ .x + k",
  literal = "function(x) x + k", default = "function(x, y = k) x + y",
  short = "\\(x) x * 2", list = "list(abs)", named = "list(a = abs)",
  list_literal = "list(a = function(x) x + k)",
  list_lambda = "list(a = ~ .x + k)",
  list_two = "list(a = ~ .x + 1, b = function(x) x + k)", held = "fs['a']",
  local = "f", parens = "(~ .x + 1)",
  lambda_pick = "~ .x + ncol(pick(everything()))",
  nested = paste0(
    "~ .x + sum(unlist(mutate(other, ",
    "across(v, list(a = function(x) x + k), .names = 'z'))))"
  ),
  namespaced = "base::abs", strings = "c(a = 'abs')"
)
selections <- c(
  column = "v", everything = "everything()", renamed = "c(j = v)",
  held = "all_of(nm)", where = "where(is.numeric)", negated = "-w",
  string = "'v'", range = "v:w", prefix = "starts_with('v')", position = "1",
  any_of = "any_of(c('v', 'zz'))"
)
options_across <- c(
  none = "", template = ", .names = 'z{.col}'",
  template_fn = ", .names = '{.fn}_{.col}'",
  template_local = ", .names = paste0('n', k, '{.col}')",
  template_shared = ", .names = 'z'", forwarded = ", k",
  unpack = ", .unpack = TRUE",
  template_null = ", .names = NULL"
)
predicates <- c(
  lambda = "~ .x > 1", literal = "function(x) x > k",
  literal_context = "function(x) x > n()", name = "is.numeric",
  lambda_pick = "~ .x > min(pick(v)$v)", parens = "(~ .x > 1)",
  list = "list(~ .x > 1)"
)
verbs_helper <- c(
  mutate = "mutate(X, q = 1, E)", transmute = "transmute(X, E)",
  summarise = "summarise(X, E)", arrange = "arrange(X, E)",
  group_by = "group_by(X, E)", named = "mutate(X, y = E)",
  wrapped = "mutate(X, y = rowSums(E))",
  other = "mutate(X, y = nrow(mutate(other, E)))",
  deep = "mutate(X, y = sum(unlist(mutate(pick(v), E))))",
  distinct = "distinct(X, E)", filter = "filter(X, rowSums(E) > 2)"
)
verbs_value <- c(
  mutate = "mutate(X, y = E)", summarise = "summarise(X, y = sum(E))",
  reframe = "reframe(X, y = E)", filter = "filter(X, E > 1)",
  arrange = "arrange(X, E)", count = "count(X, y = E)",
  distinct = "distinct(X, y = E)", slice_max = "slice_max(X, E)",
  group_by = "group_by(X, y = E) %>% summarise(m = n(), .groups = 'drop')",
  rowwise = "rowwise(X) %>% mutate(y = sum(E)) %>% ungroup()",
  grouped = "group_by(X, w) %>% mutate(y = sum(E)) %>% ungroup()",
  by = "mutate(X, y = sum(E), .by = w)", uncount = "tidyr::uncount(X, E)",
  pull = "data.frame(y = pull(mutate(X, y = E), y))",
  after = "mutate(X, k = 3, y = E)", with = "with(X, data.frame(y = E))",
  transform = "transform(X, y = E)", add_count = "add_count(X, wt = E)",
  join = "left_join(mutate(X, v = v + 0), mutate(other, y = max(E)), by = 'v')",
  table = "data.table::as.data.table(X)[TRUE, mutate(.SD, y = E)]"
)
values <- c(
  "n()", "row_number()", "row_number(v)", "cur_group_id()", "nrow(cur_group())",
  "cur_group_rows()", "ncol(cur_data())", ".data$v", ".data[['v']]", ".data$k",
  ".env$k", "k", "kk", "!!k", "!!sel", "lag(v)", "first(v)", "n_distinct(v)",
  "n_distinct(w, v)", "if_else(v > 1, k, 0)",
  "case_when(v > k ~ 1, TRUE ~ n() + 0)", "case_match(v, 1 ~ k, .default = 9)",
  "nrow(filter(other, aa <= n()))", "nrow(filter(other, aa < k))",
  "nrow(filter(other, aa < v[1]))", "sapply(v, function(z) z + k)",
  "sapply(v, function(z) z + n())", "purrr::map_dbl(v, ~ .x + k)", "f(v)",
  "local({ k <- 7; v + k })", "{ z <- k; v + z }", "with(list(v = 5), v + k)",
  "v %>% sum()", "v %>% { . + k }", "other %>% filter(aa < k) %>% nrow()",
  "c_across(v)", "ncol(across(everything()))", "ncol(pick(everything()))",
  "rowSums(pick(v, w))", "pick(v)$v", "nchar(glue::glue('{k}{v}'))",
  "nchar(stringr::str_glue('{k}{v}'))", "other$v[1]", "other[['v']][1]",
  "nrow(pick(v))", "max(g)", "nrow(.)", ".$v", "nrow(.SD)", ".N", ".BY$g",
  ".GRP", "nrow(get('other'))", "mget('k', envir = environment())[[1]]",
  "eval(quote(k))", "deparse(substitute(k))", "if_any(v, ~ .x > k)",
  "if_all(everything(), is.numeric)", "ntile(v, 2)", "cumsum(v)",
  "between(v, 1, k)", "na_if(v, k)", "coalesce(v, k)", "consecutive_id(v)",
  "desc(v)", "pmin(v, k)"
)

call_across <- function(head, cols, fns, option) {
  sprintf("%s(%s, %s%s)", head, cols, fns, option)
}
helper_calls <- function() {
  grid <- expand.grid(
    head = c("across", "dplyr::across"),
    cols = c("column", "renamed", "everything"),
    fns = names(functions), option = names(options_across),
    stringsAsFactors = FALSE
  )
  c(
    call_across(
      grid$head, selections[grid$cols], functions[grid$fns],
      options_across[grid$option]
    ),
    sprintf("across(%s, abs)", selections[!names(selections) %in% "column"]),
    sprintf("across(%s)", selections), sprintf("pick(%s)", selections),
    "across(.fns = abs, .cols = v)", "across(, abs)", "across(.fns = abs)"
  )
}
cell_table <- function() {
  cross <- function(input, frame, verbs, expression) {
    cells <- expand.grid(
      input = input, frame = frame, verb = names(verbs),
      expression = expression, stringsAsFactors = FALSE
    )
    cells$template <- unname(verbs[cells$verb])
    cells
  }
  filters <- expand.grid(
    helper = c("if_any", "if_all"), cols = selections, fns = predicates,
    stringsAsFactors = FALSE
  )
  cells <- rbind(
    cross("dtplyr", c("pick", "dot"), verbs_helper, helper_calls()),
    cross(
      "dtplyr", c("pick", "dot"), c(filter_helper = "filter(X, E)"),
      sprintf("%s(%s, %s)", filters$helper, filters$cols, filters$fns)
    ),
    cross("dtplyr", names(frames), verbs_value, values),
    cross(
      c(
        "local", "duckplyr", "arrow", "dataset", "duckdb", "sqlite", "postgres"
      ),
      c("pick", "dot"), verbs_value["mutate"], values
    )
  )
  cells
}

rows <- data.frame(
  g = c("a", "a", "b"), v = c(1, 2, 4), w = c(3, 1, 2), kk = c(5, 6, 7)
)

attempt <- function(expr) {
  tryCatch(
    suppressWarnings(suppressMessages(expr)),
    error = function(cnd) {
      structure(
        list(class = class(cnd), message = conditionMessage(cnd)),
        class = "failure"
      )
    }
  )
}

# `pass` is `base`, `head`, which also runs the oracle, or `beside`, which calls
# `lazy_dt()` in the caller's frame and leaves the cells on other inputs `NULL`.
run_cells <- function(cells, pass) {
  suppressMessages(library(dplyr))
  options(
    lifecycle_verbosity = "quiet", duckdb.home = file.path(tempdir(), "duckdb")
  )
  remote <- remote_inputs()
  caller <- list2env(list(
    k = 2, other = data.frame(v = c(1, 5), aa = 1:2), nm = "v",
    fs = list(a = abs, b = sum), f = function(x, ...) x + 1, sel = quote(v)
  ), parent = globalenv())
  made_in <- list2env(
    list(k = 0, f = function(x, ...) x + 10, cell_rows = rows),
    parent = globalenv()
  )
  step <- if (pass == "beside") {
    # The caller's frame gets no variable that the other passes' lacks.
    eval(rlang::expr(dtplyr::lazy_dt(!!rows)), caller)
  } else {
    eval(quote(dtplyr::lazy_dt(cell_rows)), made_in)
  }
  run_one <- function(index) {
    cell <- cells[index, ]
    text <- gsub("\\bX\\b", frames[[cell$frame]], cell$template)
    escaped <- gsub("\\", "\\\\", cell$expression, fixed = TRUE)
    text <- sub("\\bE\\b", escaped, text)
    # One string holds the frame's names and values, whatever its rows.
    text <- sprintf(paste(
      "{ r <- as.data.frame(%s);",
      "paste(c(names(r), unlist(r)), collapse = ' ') }"
    ), text)
    summary <- rlang::new_quosure(str2lang(text), caller)
    run <- function(verb, input) {
      attempt({
        out <- collect(verb(input, w0 = !!summary, .by = "g"))
        out$w0[order(out$g)]
      })
    }
    margin_verb <- marginplyr::summarize_with_margins
    if (cell$input != "dtplyr") {
      return(list(margin = run(margin_verb, remote[[cell$input]]())))
    }
    list(
      margin = run(margin_verb, step),
      oracle = if (pass == "head") run(dplyr::summarise, step)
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
    DBI::dbWriteTable(con, "nested_verb_matrix", rows, temporary = TRUE)
    function() dplyr::tbl(con, "nested_verb_matrix")
  }
  path <- tempfile("nested-verb-matrix-")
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
  if (failed(x)) return(paste("error:", substr(x$message, 1L, 60L)))
  paste(x, collapse = " ; ")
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
  oracle <- head[[i]]$oracle %||% before
  native <- same_result(after, oracle)
  if (same_result(before, after)) {
    if (native) return("same, the oracle's")
    return("same, not the oracle's")
  }
  if (native) return("now the oracle's")
  second <- !is.null(beside[[i]]) && same_result(after, beside[[i]]$margin)
  if (failed(after)) {
    if (!failed(before)) return("VIOLATION: fails")
    return(paste0("another error", if (second) ", the second reference's"))
  }
  if (second) return("now the second reference's")
  if (failed(before)) return("VIOLATION: returned, not the oracle's")
  "VIOLATION: another value"
}, "")
violations <- grep("^VIOLATION", outcomes)
family <- paste(cells$input, cells$frame, cells$verb, outcomes, sep = " | ")
for (members in split(violations, family[violations])) {
  i <- members[[1L]]
  cat(sprintf(
    "%s | %d cells\n  %s\n    base %s\n    head %s\n    oracle %s\n",
    family[[i]], length(members), cells$expression[[i]],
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
cat("Violating expressions:\n")
print(table(cells$expression[violations]))
oracle_returns <- vapply(head, function(x) !failed(x$oracle), NA) & is_dtplyr
agrees <- function(build) {
  sum(vapply(which(oracle_returns), function(i) {
    same_result(build[[i]]$margin, head[[i]]$oracle)
  }, NA))
}
cat(sprintf(
  "The oracle returns in %d dtplyr cells; BASE agrees in %d, HEAD in %d.\n",
  sum(oracle_returns), agrees(base), agrees(head)
))
returned <- vapply(head, function(x) !failed(x$margin), NA)
print(table(input = cells$input, returned = returned))
if (length(args) > 2L) {
  saveRDS(list(cells = cells, base = base, head = head, beside = beside,
               outcomes = outcomes), args[[3L]])
}
