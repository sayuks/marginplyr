# Probes for `regression-sweep.R` and `adapter-parity-sweep.R`: a Grouping
# helper a magrittr pipe hands to a call (#2128).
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
# For `adapter-parity-sweep.R --probe-file` it leaves `parity_shapes`, empty,
# and `parity_probes`, texts over that sweep's columns `k`, `g` and `v`. That
# sweep substitutes only the dialect's scalars, and only at the start of a
# shape, so the piped texts are written out here over the aggregates too.
suppressMessages(library(dplyr))

data <- data.frame(g = c("a", "a", "b"), h = c("x", "y", "x"),
                   v = c(1, 2, 4))
duck <- DBI::dbConnect(duckdb::duckdb())
lite <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
DBI::dbWriteTable(duck, "d", data)
DBI::dbWriteTable(lite, "d", data)
pg <- tryCatch({
  server <- DBI::dbConnect(RPostgres::Postgres())
  DBI::dbWriteTable(server, "piped_helper_d", data, temporary = TRUE)
  server
}, error = function(cnd) cnd)
context <- c(postgres = !inherits(pg, "error"))

inputs <- list(
  duckdb = function() tbl(duck, "d"),
  postgres = function() {
    if (inherits(pg, "error")) stop(pg)
    tbl(pg, "piped_helper_d")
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

parity_shapes <- character()
# Heads that are no function of a value, or whose value differs between runs.
no_value <- c(
  "if", "switch", "case_when", "case_match", "desc", "runif", "random",
  "now", "today", "str_glue", "str_glue_data", "str_interp", "fixed", "as",
  "sql", "pg_sleep"
)
parity_heads <- setdiff(
  unique(unlist(lapply(
    list(duck, dbplyr::simulate_postgres()),
    function(dialect) {
      translation <- dbplyr::sql_translation(dialect)
      c(ls(translation$scalar), ls(translation$aggregate))
    }
  ))),
  no_value
)
parity_probes <- unlist(lapply(
  c(
    "grouping_bit(k) %%>%% `%s`()",
    "(v * grouping_bit(k)) %%>%% `%s`()",
    "(v * grouping_bit(k)) %%>%% `%s`(na.rm = TRUE)",
    "(v * grouping_bit(k)) %%>%% abs() %%>%% `%s`(1L)",
    "sum(v) %%>%% `%s`(grouping_bit(k))"
  ),
  sprintf, parity_heads
))

# The pipe is the syntax under test.
# nolint start: pipe_consistency_linter.
cases <- list(
  sum_na_rm = rlang::exprs(
    y = (v * grouping_bit(h)) %>% sum(na.rm = TRUE)
  ),
  sum = rlang::exprs(y = (v * grouping_bit(h)) %>% sum()),
  sum_qualified = rlang::exprs(
    y = (v * grouping_bit(h)) %>% base::sum(na.rm = TRUE)
  ),
  pipe_qualified = rlang::exprs(
    y = magrittr::`%>%`(v * grouping_bit(h), sum(na.rm = TRUE))
  ),
  helper_qualified = rlang::exprs(
    y = (v * marginplyr::grouping_bit(h)) %>% sum(na.rm = TRUE)
  ),
  abs_sum = rlang::exprs(
    y = (v * grouping_bit(h)) %>% abs() %>% sum(na.rm = TRUE)
  ),
  sum_round = rlang::exprs(
    y = (v * grouping_bit(h)) %>% sum(na.rm = TRUE) %>% round(1L)
  ),
  times_sum = rlang::exprs(
    y = v %>% `*`(grouping_bit(h)) %>% sum(na.rm = TRUE)
  ),
  across_formula = rlang::exprs(
    across(v, ~ (.x * grouping_bit(h)) %>% sum(na.rm = TRUE))
  ),
  across_function = rlang::exprs(
    across(v, function(x) (x * grouping_bit(h)) %>% sum(na.rm = TRUE))
  ),
  across_list = rlang::exprs(across(v, list(
    piped = ~ (.x * grouping_bit(h)) %>% sum(na.rm = TRUE),
    kept = ~ grouping_bit(h)
  ))),
  across_forwarded = rlang::exprs(across(
    v, ~ sum(.x, na.rm = TRUE) %>% `*`(grouping_bit(h))
  )),
  quosure = rlang::exprs(
    y = !!rlang::quo((v * grouping_bit(h)) %>% sum(na.rm = TRUE))
  ),
  quosure_scalar = rlang::exprs(
    y = grouping_bit(h) %>% !!rlang::quo(abs())
  ),
  quosure_scalar_beside_key = rlang::exprs(
    y = grouping_bit(h) %>% !!rlang::quo(abs()), z = dbplyr::sql("g || '!'")
  ),
  quosure_sum = rlang::exprs(
    y = (v * grouping_bit(h)) %>% !!rlang::quo(sum(na.rm = TRUE))
  ),
  reversed = rlang::exprs(
    y = magrittr::`%>%`(rhs = sum(na.rm = TRUE), lhs = v * grouping_bit(h))
  ),
  reversed_beside_key = rlang::exprs(
    y = magrittr::`%>%`(rhs = abs(), lhs = grouping_bit(h)),
    z = dbplyr::sql("g || '!'")
  ),
  partial_names_sum = rlang::exprs(
    y = magrittr::`%>%`(r = sum(na.rm = TRUE), l = v * grouping_bit(h))
  ),
  partial_names_scalar = rlang::exprs(
    y = magrittr::`%>%`(r = abs(), l = grouping_bit(h))
  ),
  partial_names_beside_key = rlang::exprs(
    y = magrittr::`%>%`(r = abs(), l = grouping_bit(h)),
    z = dbplyr::sql("g || '!'")
  ),
  unnamed = rlang::exprs((v * grouping_bit(h)) %>% sum(na.rm = TRUE)),
  id_sum = rlang::exprs(
    y = (v * grouping_id(g, h)) %>% sum(na.rm = TRUE)
  ),
  bare_id_sum = rlang::exprs(
    y = (v * grouping_id()) %>% sum(na.rm = TRUE)
  ),
  mean = rlang::exprs(y = (v * grouping_bit(h)) %>% mean(na.rm = TRUE)),
  max = rlang::exprs(y = (v * grouping_bit(h)) %>% max(na.rm = TRUE)),
  constant_max = rlang::exprs(y = grouping_bit(h) %>% max(na.rm = TRUE)),
  scaled_sum = rlang::exprs(
    y = 2 * ((v * grouping_bit(h)) %>% sum(na.rm = TRUE))
  ),
  sum_beside_bit = rlang::exprs(
    y = (v * grouping_bit(h)) %>% sum(na.rm = TRUE), z = grouping_bit(g)
  ),
  inside_sum = rlang::exprs(
    y = sum(v %>% `*`(grouping_bit(h)), na.rm = TRUE)
  ),
  helper_as_argument = rlang::exprs(
    y = v %>% sum(grouping_bit(h), na.rm = TRUE)
  ),
  if_else_sum = rlang::exprs(
    y = if_else(grouping_bit(h) == 1L, v, 0) %>% sum(na.rm = TRUE)
  ),
  c = rlang::exprs(y = grouping_bit(h) %>% c()),
  round_digits = rlang::exprs(
    y = sum(v, na.rm = TRUE) %>% round(grouping_bit(h))
  ),
  hex = rlang::exprs(y = grouping_bit(h) %>% hex()),
  hex_beside_key = rlang::exprs(
    y = grouping_bit(h) %>% hex(), z = dbplyr::sql("g || '!'")
  ),
  sum_beside_key = rlang::exprs(
    y = (v * grouping_bit(h)) %>% sum(na.rm = TRUE),
    z = dbplyr::sql("g || '!'")
  ),
  scalar_beside_key = rlang::exprs(
    y = grouping_bit(h) %>% as.character(), z = dbplyr::sql("g || '!'")
  ),
  character = rlang::exprs(y = grouping_bit(h) %>% as.character()),
  abs = rlang::exprs(y = grouping_bit(h) %>% abs()),
  abs_round = rlang::exprs(y = grouping_bit(h) %>% abs() %>% round(1L)),
  plus_sum = rlang::exprs(
    y = grouping_bit(h) %>% `+`(sum(v, na.rm = TRUE))
  ),
  sum_times = rlang::exprs(
    y = sum(v, na.rm = TRUE) %>% `*`(grouping_bit(h))
  ),
  piped_sum_times = rlang::exprs(
    y = (v %>% sum(na.rm = TRUE)) * grouping_bit(h)
  ),
  if_else_subject = rlang::exprs(
    y = (grouping_bit(h) == 1L) %>% if_else("m", "d")
  ),
  call_sum = rlang::exprs(y = sum(v * grouping_bit(h), na.rm = TRUE)),
  call_hex_beside_key = rlang::exprs(
    y = hex(grouping_bit(h)), z = dbplyr::sql("g || '!'")
  ),
  no_helper = rlang::exprs(y = v %>% sum(na.rm = TRUE)),
  bare_function = rlang::exprs(y = (v * grouping_bit(h)) %>% sum),
  parenthesized = rlang::exprs(y = (v * grouping_bit(h)) %>% (sum)),
  braced = rlang::exprs(
    y = (v * grouping_bit(h)) %>% {
      sum(., na.rm = TRUE)
    }
  ),
  dot = rlang::exprs(y = (v * grouping_bit(h)) %>% sum(., na.rm = TRUE)),
  onto_helper = rlang::exprs(y = h %>% grouping_bit()),
  onto_helper_function = rlang::exprs(y = h %>% grouping_bit),
  no_column = rlang::exprs(
    y = (no_such_column * grouping_bit(h)) %>% sum(na.rm = TRUE)
  ),
  tee = rlang::exprs(
    y = magrittr::`%T>%`(v * grouping_bit(h), sum(na.rm = TRUE))
  ),
  eager = rlang::exprs(
    y = magrittr::`%!>%`(v * grouping_bit(h), sum(na.rm = TRUE))
  )
)
# nolint end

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
