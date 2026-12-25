# Probes for `regression-sweep.R`: a grouped input whose later step left its
# group out of the columns, by a join that renames it, `rename_with()` or
# `select()` (#2131, #2108), beside steps that keep it. `native` is dplyr's own
# summary of the same input, and `refusal` is what a verb's refusal says.
#
# PostgreSQL is reached through the libpq environment variables; `context`
# keeps a run without a server apart.
suppressMessages(library(dplyr))
Sys.setenv(DUCKPLYR_FALLBACK_COLLECT = "0", DUCKPLYR_FALLBACK_AUTOUPLOAD = "0")

a <- tibble(k = c("a", "b", "a"), y = c(1, 2, 2), v = c(3, 4, 5),
            r = c("E", "W", "W"))
o <- tibble(k = c("p", "q"), y = c(1, 2))
duck <- DBI::dbConnect(duckdb::duckdb())
lite <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
for (con in list(duck, lite)) {
  DBI::dbWriteTable(con, "stale_a", as.data.frame(a))
  DBI::dbWriteTable(con, "stale_o", as.data.frame(o))
}
pg <- tryCatch({
  con <- DBI::dbConnect(RPostgres::Postgres())
  DBI::dbWriteTable(con, "stale_a", as.data.frame(a), temporary = TRUE)
  DBI::dbWriteTable(con, "stale_o", as.data.frame(o), temporary = TRUE)
  con
}, error = function(cnd) cnd)
context <- c(postgres = !inherits(pg, "error"))
source(file.path("tests", "testthat", "helper-other-backend.R"), local = TRUE)

inputs <- list(
  local = function(d, name) d,
  duckplyr = function(d, name) duckplyr::as_duckdb_tibble(d),
  other = function(d, name) other_backend_input(d),
  dtplyr = function(d, name) dtplyr::lazy_dt(d),
  dtplyr_mutable = function(d, name) {
    dtplyr::lazy_dt(data.table::as.data.table(d), immutable = FALSE)
  },
  table = function(d, name) arrow::arrow_table(d),
  batch = function(d, name) arrow::record_batch(d),
  duckdb = function(d, name) tbl(duck, name),
  sqlite = function(d, name) tbl(lite, name),
  postgres = function(d, name) {
    if (inherits(pg, "error")) stop(pg)
    tbl(pg, name)
  }
)
keys <- list(k = "k", kr = c("k", "r"))
join <- function(verb, ...) {
  force(verb)
  function(a, o) verb(a, o, by = "y", ...)
}
shapes <- list(
  whole = function(a, o) a,
  left = join(left_join), right = join(right_join),
  inner = join(inner_join), full = join(full_join),
  semi = join(semi_join), anti = join(anti_join),
  cross = function(a, o) cross_join(a, o),
  keep = function(a, o) left_join(a, o, by = "k", keep = TRUE),
  suffix_left = join(left_join, suffix = c("", "_o")),
  suffix_right = join(left_join, suffix = c("_a", "")),
  inner_suffix_right = join(inner_join, suffix = c("_a", "")),
  grouped_right = function(a, o) {
    left_join(ungroup(a), group_by(o, k), by = "y")
  },
  left_filter = function(a, o) filter(left_join(a, o, by = "y"), v > 3),
  inner_filter = function(a, o) filter(inner_join(a, o, by = "y"), v > 3),
  left_restored = function(a, o) mutate(left_join(a, o, by = "y"), k = k.x),
  left_ungrouped = function(a, o) ungroup(left_join(a, o, by = "y")),
  inner_ungrouped = function(a, o) ungroup(inner_join(a, o, by = "y")),
  inner_regrouped = function(a, o) {
    group_by(ungroup(inner_join(a, o, by = "y")), k.x)
  },
  rename = function(a, o) rename(a, k2 = k),
  rename_with = function(a, o) rename_with(a, toupper),
  select_minus = function(a, o) select(a, -k),
  select_renamed = function(a, o) select(a, k2 = k, y, v, r)
)
dimension <- function(x) if ("R" %in% tbl_vars(x)) "R" else "r"
measure <- function(x) if ("V" %in% tbl_vars(x)) "V" else "v"
calls <- list(
  summarize_alone = function(x) summarize_with_margins(x, z = n()),
  summarize = function(x) {
    summarize_with_margins(x, z = sum(!!as.name(measure(x)), na.rm = TRUE),
                           .grouping = rollup(all_of(dimension(x))))
  },
  expand_alone = function(x) expand_with_margins(x),
  expand = function(x) {
    expand_with_margins(x, .grouping = rollup(all_of(dimension(x))))
  },
  nest = function(x) nest_with_margins(x, .grouping = rollup(y)),
  nest_by = function(x) nest_by_with_margins(x, .grouping = rollup(y)),
  inspect_alone = function(x) inspect_grouping(x),
  inspect = function(x) {
    inspect_grouping(x, .grouping = rollup(all_of(dimension(x))))
  },
  inspect_group = function(x) inspect_grouping(x, .grouping = rollup(k)),
  inspect_unknown = function(x) inspect_grouping(x, .grouping = rollup(nope)),
  inspect_bare = function(x) inspect_grouping(x, .grouping = r),
  summarize_by = function(x) summarize_with_margins(x, z = n(), .by = y),
  native = function(x) summarise(x, z = n(), .groups = "drop")
)
sorted <- function(x) {
  x <- as.data.frame(ungroup(collect(x)))
  plain <- !vapply(x, is.list, NA)
  if (any(plain)) {
    x <- x[do.call(order, unname(as.list(x[plain]))), , drop = FALSE]
  }
  rownames(x) <- NULL
  x
}
probe_groups <- list()
cases <- expand.grid(shape = names(shapes), key = names(keys),
                     input = names(inputs), stringsAsFactors = FALSE)
for (i in seq_len(nrow(cases))) {
  input <- cases$input[[i]]
  key <- cases$key[[i]]
  shape <- cases$shape[[i]]
  for (call in names(calls)) {
    name <- paste(input, key, shape, call, sep = "|")
    probe_groups[[name]] <- local({
      build <- inputs[[input]]
      columns <- keys[[key]]
      step <- shapes[[shape]]
      run <- calls[[call]]
      outputs <- list(
        result = function(s) {
          if (inherits(s$value, "error")) stop(s$value)
          s$value
        },
        refusal = function(s) {
          if (!inherits(s$value, "error")) return(NULL)
          list(stale = s$stale,
               package = inherits(s$value, "marginplyr_error"),
               names_group = grepl("`k`", conditionMessage(s$value),
                                   fixed = TRUE),
               backstop = grepl("Unknown `.by`", conditionMessage(s$value),
                                fixed = TRUE))
        }
      )
      names(outputs) <- paste(name, names(outputs), sep = "|")
      list(setup = function() {
        x <- step(group_by(build(a, "stale_a"), !!!rlang::syms(columns)),
                  build(o, "stale_o"))
        stale <- length(setdiff(group_vars(x), tbl_vars(x))) > 0L
        list(stale = stale,
             value = tryCatch(sorted(run(x)), error = function(cnd) cnd))
      }, outputs = outputs)
    })
  }
}
probe_groups <- unname(probe_groups)
