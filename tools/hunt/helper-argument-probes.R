# Probes for `regression-sweep.R` and `adapter-parity-sweep.R`: a Grouping
# helper in an argument a dbplyr translation evaluates in R rather than renders
# as SQL (#2120), beside the helper in arguments that reach the SQL.
#
# PostgreSQL is reached through the libpq environment variables (`PGHOST`,
# `PGPORT`, `PGUSER`, `PGDATABASE`); without a server its probes fail alike
# in both builds, and `context` reports which happened.
#
# For `regression-sweep.R` the file leaves a crossed matrix: every `cases`
# entry, the summary dots of one call, under every `plans` entry, its grouping
# arguments, on every `inputs` entry. `rows` is the collected default call,
# `portable` the same call forced onto the portable adapter with `.id` and
# `.duplicates = "keep"`, `render` the query of an SQL input, and `agree`
# stops unless `rows` and `portable` hold the same values, so a repair shows
# there and a new disagreement is a miss.
#
# For `adapter-parity-sweep.R --probe-file` it leaves `parity_shapes` and
# `parity_probes`, texts over that sweep's columns `k`, `g` and `v`.
suppressMessages(library(dplyr))

parity_shapes <- c(
  "f(grouping_bit(k))", "f(grouping_bit(k), 1L)", "f(grouping_bit(k), 'a')",
  "f(sum(v), grouping_bit(k))", "f(max(g), grouping_bit(k))",
  "f(grouping_bit(k), max(g))", "f(max(g), grouping_id(g, k))",
  "f(max(g), 'a', grouping_bit(k))", "f(max(g), 1L, grouping_bit(k))",
  "f(max(g), grouping_bit(k), 'a')", "f(sum(v), c(grouping_bit(k)))",
  "f(c(grouping_bit(k)), 1L)"
)
parity_probes <- c(
  "c(grouping_bit(k))", "c(grouping_id(g, k))", "c(grouping_id())",
  "1L %in% c(grouping_bit(k), 5L)", "grouping_bit(k) %in% c(0L, 5L)",
  "if_else(c(grouping_bit(k)) == 1L, 'm', 'd')",
  "case_when(c(grouping_bit(k)) == 1L ~ 'm', .default = 'd')",
  "case_match(grouping_bit(k), 1L ~ 'm', .default = 'd')",
  "case_match(sum(v), c(grouping_bit(k), 4L) ~ 'm', .default = 'd')",
  "round(sum(v) / 8, grouping_bit(k))", "round(sum(v) / 8, grouping_id(g, k))",
  "str_pad(max(g), grouping_id(g, k), side = 'right', pad = '*')",
  "str_pad(max(g), 3L, pad = as.character(grouping_bit(k)))",
  "grepl(grouping_bit(k), '10', ignore.case = TRUE)",
  "grepl(grouping_bit(k), max(g), ignore.case = TRUE)",
  "str_detect(max(g), 'a', negate = grouping_bit(k))",
  "paste(max(g), 'x', sep = c(grouping_bit(k)))",
  "grouping_bit(k) + c(grouping_bit(g))"
)

data <- data.frame(g = c("a", "a", "b", "b"), h = c("x", "y", "x", "y"),
                   v = c(1.26, 2.5, 4.75, 8.125), e = c("0", "0", "1", "1"))
duck <- DBI::dbConnect(duckdb::duckdb())
lite <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
DBI::dbWriteTable(duck, "d", data)
DBI::dbWriteTable(lite, "d", data)
pg <- tryCatch({
  con <- DBI::dbConnect(RPostgres::Postgres())
  DBI::dbWriteTable(con, "helper_argument_d", data, temporary = TRUE)
  con
}, error = function(cnd) cnd)
context <- c(postgres = !inherits(pg, "error"))

inputs <- list(
  duckdb = function() tbl(duck, "d"),
  postgres = function() {
    if (inherits(pg, "error")) stop(pg)
    tbl(pg, "helper_argument_d")
  },
  sqlite = function() tbl(lite, "d"),
  sql_other = function() {
    dbplyr::tbl_lazy(data, con = dbplyr::simulate_mssql())
  },
  local = function() data,
  dtplyr = function() dtplyr::lazy_dt(data),
  arrow = function() arrow::arrow_table(data)
)
sql_inputs <- c("duckdb", "postgres", "sqlite", "sql_other")

cases <- list(
  c_bit = rlang::exprs(y = c(grouping_bit(h))),
  c_id = rlang::exprs(y = c(grouping_id(g, h))),
  c_bare_id = rlang::exprs(y = c(grouping_id())),
  c_one_column_id = rlang::exprs(y = c(grouping_id(h))),
  c_unnamed = rlang::exprs(c(grouping_bit(h))),
  c_nested = rlang::exprs(y = c(c(grouping_bit(h)))),
  c_arithmetic = rlang::exprs(y = c(grouping_bit(h)) + 1L),
  c_two = rlang::exprs(y = 1L %in% c(grouping_bit(g), grouping_bit(h))),
  c_in = rlang::exprs(y = 1L %in% c(grouping_bit(h), 5L)),
  c_if_else = rlang::exprs(y = if_else(c(grouping_bit(h)) == 1L, "m", "d")),
  c_case_when = rlang::exprs(
    y = case_when(c(grouping_bit(h)) == 1L ~ "m", .default = "d")
  ),
  c_across = rlang::exprs(across(v, ~ c(grouping_bit(h)))),
  c_across_function = rlang::exprs(across(v, function(x) c(grouping_bit(h)))),
  c_across_list = rlang::exprs(
    across(v, list(lost = ~ c(grouping_bit(h)), kept = ~ grouping_bit(h)))
  ),
  c_quosure = rlang::exprs(y = c(!!rlang::quo(grouping_bit(h)))),
  quosure_c = rlang::exprs(y = !!rlang::quo(c(grouping_bit(h)))),
  c_parenthesized = rlang::exprs(y = (c((grouping_bit(h))))),
  c_qualified = rlang::exprs(y = c(marginplyr::grouping_bit(h))),
  c_constant = rlang::exprs(y = sum(v) * c(2)),
  c_beside_kept = rlang::exprs(y = c(grouping_bit(h)), z = grouping_bit(g)),
  kept_beside_c = rlang::exprs(z = grouping_bit(g), y = c(grouping_bit(h))),
  kept_plus_c = rlang::exprs(y = grouping_bit(g) + c(grouping_bit(h))),
  round_bit = rlang::exprs(y = round(sum(v), grouping_bit(h))),
  round_id = rlang::exprs(y = round(sum(v), grouping_id(g, h))),
  round_plus = rlang::exprs(y = round(sum(v), grouping_bit(h) + 1L)),
  round_subject = rlang::exprs(y = round(grouping_bit(h) / 4, 1L)),
  round_across = rlang::exprs(
    across(v, ~ round(sum(.x), grouping_bit(h)))
  ),
  pad_id = rlang::exprs(
    y = str_pad(max(e), grouping_id(g, h), side = "right", pad = "*")
  ),
  pad_bit = rlang::exprs(y = str_pad(max(e), grouping_bit(h))),
  pad_character = rlang::exprs(
    y = str_pad(max(e), 3L, pad = as.character(grouping_bit(h)))
  ),
  grepl_ignore = rlang::exprs(
    y = grepl(grouping_bit(h), max(e), ignore.case = TRUE)
  ),
  grepl_plain = rlang::exprs(
    y = grepl(as.character(grouping_bit(h)), max(e))
  ),
  detect_negate = rlang::exprs(
    y = str_detect(max(e), "1", negate = grouping_bit(h))
  ),
  substr_stop = rlang::exprs(y = substr(max(e), 1L, grouping_bit(h))),
  substr_beside_c = rlang::exprs(
    y = substr(max(e), 1L, grouping_bit(h)), z = c(grouping_bit(h))
  ),
  no_column_beside_c = rlang::exprs(
    y = c(grouping_bit(h)), z = grouping_bit(g) + no_such_column
  ),
  no_column_kept = rlang::exprs(y = grouping_bit(h) + no_such_column),
  c_column = rlang::exprs(y = c(max(v), grouping_bit(h))),
  bare = rlang::exprs(y = grouping_bit(h)),
  bare_id = rlang::exprs(y = grouping_id(g, h)),
  bare_unnamed = rlang::exprs(grouping_bit(h)),
  plus = rlang::exprs(y = grouping_bit(h) + 1L),
  subject = rlang::exprs(
    y = case_match(grouping_bit(h), 1L ~ "m", .default = "d")
  ),
  if_else = rlang::exprs(y = if_else(grouping_bit(h) == 1L, "m", "d")),
  case_when = rlang::exprs(
    y = case_when(grouping_bit(h) == 1L ~ max(e), .default = "d")
  ),
  paste = rlang::exprs(y = paste0(max(e), "GROUPING", grouping_bit(h))),
  bare_across = rlang::exprs(across(c(v, e), ~ grouping_bit(h) * 2L)),
  across_none = rlang::exprs(
    across(starts_with("zz"), ~ grouping_bit(h)), z = sum(v)
  ),
  across_none_beside_key = rlang::exprs(
    across(starts_with("zz"), ~ sum(.x) * grouping_bit(h)),
    y = dbplyr::sql("g || '!'")
  ),
  across_one_beside_key = rlang::exprs(
    across(v, ~ sum(.x) * grouping_bit(h)), y = dbplyr::sql("g || '!'")
  ),
  if_any_none_beside_key = rlang::exprs(
    z = if_any(starts_with("zz"), ~ sum(.x) > grouping_bit(h)),
    y = dbplyr::sql("g || '!'")
  ),
  na_rm_beside_key = rlang::exprs(
    z = pmax(sum(v), 5, na.rm = grouping_bit(h)), y = dbplyr::sql("g || '!'")
  ),
  c_beside_key = rlang::exprs(
    z = c(grouping_bit(h)), y = dbplyr::sql("g || '!'")
  ),
  in_aggregate_beside_key = rlang::exprs(
    z = sum(v * grouping_bit(h)), y = dbplyr::sql("g || '!'")
  ),
  in_aggregate = rlang::exprs(y = sum(v * grouping_bit(h))),
  window_beside_c = rlang::exprs(
    y = c(grouping_bit(h)), n = dbplyr::sql("COUNT(*) OVER ()")
  ),
  window_beside_kept = rlang::exprs(
    y = grouping_bit(h), n = dbplyr::sql("COUNT(*) OVER ()")
  ),
  share_beside_c = rlang::exprs(
    s = sum(v), y = c(grouping_bit(h)), p = share_of_total(s)
  ),
  share_beside_kept = rlang::exprs(
    s = sum(v), y = grouping_bit(h), p = share_of_total(s)
  ),
  no_helper = rlang::exprs(y = round(sum(v), 1L), z = c("text"))
)

plans <- list(
  rollup = rlang::exprs(.grouping = rollup(g, h)),
  cube = rlang::exprs(.grouping = cube(g, h)),
  by = rlang::exprs(.by = g, .grouping = rollup(h)),
  one_set = rlang::exprs(.grouping = grouping_set(g, h)),
  by_only = rlang::exprs(.by = c(g, h)),
  repeated = rlang::exprs(
    .grouping = grouping_sets(grouping_set(g, h), grouping_set(g, h),
                              grouping_set(g)),
    .duplicates = "drop"
  ),
  sorted = rlang::exprs(.grouping = rollup(g, h), .sort = "last",
                        .margin_label = NULL, .id = "set")
)

margin <- function(input, case, plan, portable = FALSE) {
  arguments <- plans[[plan]]
  if (portable) {
    arguments$.id <- "set"
    arguments$.duplicates <- "keep"
    # The default call drops the repeated set, so the kept one is not written.
    if (plan == "repeated") {
      arguments$.grouping <- quote(
        grouping_sets(grouping_set(g, h), grouping_set(g))
      )
    }
  }
  call <- rlang::call2("summarize_with_margins", quote(input), !!!cases[[case]],
                       !!!arguments)
  eval(call)
}

# Rows in a fixed order with the set id dropped, and each number a double, so
# two adapters returning the same values in another order or class agree.
ordered <- function(rows) {
  rows <- as.data.frame(collect(rows))
  rows$set <- NULL
  rows[] <- lapply(rows, function(column) {
    if (is.numeric(column)) as.numeric(column) else as.vector(column)
  })
  rows <- rows[do.call(order, c(unname(as.list(rows)), na.last = TRUE)), ,
               drop = FALSE]
  rownames(rows) <- NULL
  rows
}

# `code`'s value, or its error as a value, which `kept()` raises again.
attempt <- function(code) tryCatch(code, error = identity)
kept <- function(value) {
  if (inherits(value, "error")) stop(value)
  value
}

# The two calls of one input, case and plan, each made and collected once for
# the outputs that read it.
call_group <- function(input, case, plan) {
  force(input)
  force(case)
  force(plan)
  executes <- input != "sql_other"
  outputs <- list(
    rows = function(calls) kept(calls$rows$default),
    portable = function(calls) kept(calls$rows$portable),
    agree = function(calls) {
      rows <- lapply(calls$rows, kept)
      if (!isTRUE(all.equal(rows$default, rows$portable))) {
        stop("differs from the portable adapter", call. = FALSE)
      }
      TRUE
    },
    render = function(calls) {
      as.character(dbplyr::sql_render(kept(calls$built$default)))
    }
  )
  outputs <- outputs[c(rep(executes, 3L), input %in% sql_inputs)]
  names(outputs) <- paste(input, plan, case, names(outputs), sep = "|")
  list(
    setup = function() {
      built <- list(
        default = attempt(margin(inputs[[input]](), case, plan)),
        portable = if (executes) {
          attempt(margin(inputs[[input]](), case, plan, portable = TRUE))
        }
      )
      list(built = built, rows = if (executes) {
        lapply(built, function(result) attempt(ordered(kept(result))))
      })
    },
    outputs = outputs
  )
}

probe_groups <- list()
for (input in names(inputs)) {
  for (plan in names(plans)) {
    for (case in names(cases)) {
      probe_groups <- c(probe_groups, list(call_group(input, case, plan)))
    }
  }
}

# A PostgreSQL simulator whose `round()` lets the caller's time limit expire
# the first time dbplyr translates it, where `expires` is `TRUE`.
slow_round_input <- function(expires) {
  pending <- expires
  registerS3method(
    "sql_translation", "helper_argument_slow_round",
    function(con) {
      base <- dbplyr::sql_translation(dbplyr::simulate_postgres())
      round <- function(x, digits = 0L) {
        if (pending) {
          pending <<- FALSE
          setTimeLimit(elapsed = 0.1, transient = TRUE)
          deadline <- proc.time()[["elapsed"]] + 0.5
          while (proc.time()[["elapsed"]] < deadline) NULL
          for (i in seq_len(1e4)) NULL
        }
        base$scalar$round(x, digits)
      }
      dbplyr::sql_variant(
        dbplyr::sql_translator(.parent = base$scalar, round = round),
        base$aggregate, base$window
      )
    },
    envir = asNamespace("dbplyr")
  )
  con <- dbplyr::simulate_postgres()
  dialect <- dbplyr::sql_dialect(con)
  class(dialect) <- c("helper_argument_slow_round", class(dialect))
  attr(con, "dbplyr_dialect") <- dialect
  dbplyr::tbl_lazy(data, con = con)
}
slow_round_outcome <- function(expires, case) {
  jit <- compiler::enableJIT(0)
  on.exit(compiler::enableJIT(jit))
  on.exit(setTimeLimit(elapsed = Inf), add = TRUE)
  input <- slow_round_input(expires)
  tryCatch(
    as.character(dbplyr::sql_render(margin(input, case, "rollup"))),
    error = function(cnd) {
      reached <- gettext("reached elapsed time limit", domain = "R")
      if (identical(conditionMessage(cnd), reached)) reached else stop(cnd)
    }
  )
}
probes <- list()
for (case in c("round_bit", "round_id", "round_subject")) {
  probes[[paste("time_limit", case, "expires", sep = "|")]] <- local({
    case <- case
    function() {
      outcome <- slow_round_outcome(TRUE, case)
      if (grepl("SELECT", outcome, fixed = TRUE)) {
        stop("the time limit was consumed", call. = FALSE)
      }
      outcome
    }
  })
  probes[[paste("time_limit", case, "unlimited", sep = "|")]] <- local({
    case <- case
    function() slow_round_outcome(FALSE, case)
  })
}
