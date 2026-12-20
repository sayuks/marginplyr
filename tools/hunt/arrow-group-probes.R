# Probes for `regression-sweep.R`: an input's existing groups as fixed keys,
# where an Arrow query has dropped a grouping column (#2108) or the caller
# holds a grouped Arrow Table or RecordBatch (#2115), beside the same groups on
# every other input. `arrow-group-sweep.R` runs the same cases against their
# reference.
#
# Each case builds its own input, because the call under test can change it,
# and makes the same call on it twice. A call's `...` is empty here; it is
# where `arrow-group-sweep.R` supplies the reference's `.by`. `result` and
# `again` are the two calls' rows, `groups` is the input's `group_vars()` after
# each, and `refusal` is what the first call's refusal says, which `compare`
# would otherwise pass over as an error in both builds.
#
# PostgreSQL is reached through the libpq environment variables (`PGHOST`,
# `PGPORT`, `PGUSER`, `PGDATABASE`); without a server its probes fail alike
# in both builds, and `context` keeps such a run's results apart.
suppressMessages(library(dplyr))
Sys.setenv(DUCKPLYR_FALLBACK_COLLECT = "0", DUCKPLYR_FALLBACK_AUTOUPLOAD = "0")

d <- tibble(
  y = c(1, 1, 2, 2), k = c("p", "q", "p", "q"), r = c("E", "W", "E", "W"),
  v = c(1, 2, 3, 4)
)
duck <- DBI::dbConnect(duckdb::duckdb())
lite <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
DBI::dbWriteTable(duck, "d", as.data.frame(d))
DBI::dbWriteTable(lite, "d", as.data.frame(d))
pg <- tryCatch({
  con <- DBI::dbConnect(RPostgres::Postgres())
  DBI::dbWriteTable(con, "arrow_group_d", as.data.frame(d), temporary = TRUE)
  con
}, error = function(cnd) cnd)
context <- c(postgres = !inherits(pg, "error"))
directory <- tempfile("arrow-group-")
arrow::write_dataset(d, directory)

# `other_backend_input()`, which `grouping_backend()` classifies as `other`.
source(file.path("tests", "testthat", "helper-other-backend.R"), local = TRUE)

regroup <- function(x, keys) {
  if (length(keys) == 0L) x else group_by(x, !!!rlang::syms(keys))
}
inputs <- list(
  table_query = function(keys) regroup(arrow::arrow_table(d), keys),
  batch_query = function(keys) regroup(arrow::record_batch(d), keys),
  dataset_query = function(keys) {
    regroup(arrow::open_dataset(directory), keys)
  },
  filtered_query = function(keys) {
    regroup(filter(arrow::arrow_table(d), v > 0), keys)
  },
  reader_query = function(keys) {
    regroup(arrow::as_record_batch_reader(arrow::arrow_table(d)), keys)
  },
  table_held = function(keys) arrow::arrow_table(regroup(d, keys)),
  batch_held = function(keys) arrow::record_batch(regroup(d, keys)),
  table_computed = function(keys) {
    compute(regroup(arrow::arrow_table(d), keys))
  },
  table_parquet = function(keys) {
    file <- tempfile(fileext = ".parquet")
    on.exit(unlink(file))
    arrow::write_parquet(regroup(d, keys), file)
    arrow::read_parquet(file, as_data_frame = FALSE, mmap = FALSE)
  },
  local = function(keys) regroup(d, keys),
  sf = function(keys) {
    regroup(sf::st_as_sf(d, geometry = sf::st_sfc(
      lapply(1:4, function(i) sf::st_point(c(i, i)))
    )), keys)
  },
  duckplyr = function(keys) regroup(duckplyr::as_duckdb_tibble(d), keys),
  dtplyr = function(keys) regroup(dtplyr::lazy_dt(d), keys),
  duckdb = function(keys) regroup(tbl(duck, "d"), keys),
  sqlite = function(keys) regroup(tbl(lite, "d"), keys),
  postgres = function(keys) {
    if (inherits(pg, "error")) stop(pg)
    regroup(tbl(pg, "arrow_group_d"), keys)
  },
  other = function(keys) other_backend_input(regroup(d, keys))
)
keys <- list(none = character(), k = "k", yk = c("y", "k"))
shapes <- list(
  whole = identity,
  select = function(x) select(x, any_of("y"), r, v),
  select_minus = function(x) select(x, -k),
  select_kept = function(x) select(x, k, y, v, r),
  select_renamed = function(x) select(x, y, k2 = k, r, v),
  bracket = function(x) x[c("y", "r", "v")],
  select_filter = function(x) filter(select(x, y, r, v), v > 1),
  select_distinct = function(x) distinct(select(x, y, r, v)),
  select_relocate = function(x) relocate(select(x, y, r, v), v),
  select_mutate = function(x) mutate(select(x, y, r, v), w = v),
  select_collapse = function(x) collapse(select(x, y, r, v)),
  select_compute = function(x) compute(select(x, y, r, v)),
  select_head = function(x) head(arrange(select(x, y, r, v), v), 3)
)
calls <- list(
  summarize = function(x, ...) {
    summarize_with_margins(x, z = sum(v), .grouping = rollup(r), ...)
  },
  summarize_sets = function(x, ...) {
    summarize_with_margins(x, z = sum(v), .id = "id",
                           .grouping = rollup(r), ...)
  },
  summarize_alone = function(x, ...) summarize_with_margins(x, z = sum(v), ...),
  expand = function(x, ...) expand_with_margins(x, .grouping = rollup(r), ...),
  nest = function(x, ...) nest_with_margins(x, .grouping = rollup(r), ...),
  nest_by = function(x, ...) {
    nest_by_with_margins(x, .grouping = rollup(r), ...)
  },
  inspect = function(x, ...) inspect_grouping(x, .grouping = rollup(r), ...),
  inspect_where = function(x, ...) {
    inspect_grouping(x, .grouping = rollup(where(is.character) & !any_of(
      c("k", "k2")
    )), ...)
  }
)
refused_calls <- list(
  summarize_overlap = function(x, ...) {
    summarize_with_margins(x, z = sum(v), .grouping = rollup(k), ...)
  },
  summarize_unknown = function(x, ...) {
    summarize_with_margins(x, z = sum(v), .grouping = rollup(nope), ...)
  },
  summarize_bare = function(x, ...) {
    summarize_with_margins(x, z = sum(v), .grouping = r, ...)
  },
  summarize_by = function(x, ...) {
    summarize_with_margins(x, z = sum(v), .by = r, ...)
  },
  summarize_summary = function(x, ...) {
    summarize_with_margins(x, z = sum(nope), .grouping = rollup(r), ...)
  },
  expand_overlap = function(x, ...) {
    expand_with_margins(x, .grouping = rollup(k), ...)
  },
  expand_unknown = function(x, ...) {
    expand_with_margins(x, .grouping = rollup(nope), ...)
  },
  expand_bare = function(x, ...) expand_with_margins(x, .grouping = r, ...),
  expand_option = function(x, ...) {
    expand_with_margins(x, .grouping = rollup(r), .sort = "nope", ...)
  },
  inspect_overlap = function(x, ...) {
    inspect_grouping(x, .grouping = rollup(k), ...)
  },
  inspect_unknown = function(x, ...) {
    inspect_grouping(x, .grouping = rollup(nope), ...)
  },
  inspect_bare = function(x, ...) inspect_grouping(x, .grouping = r, ...),
  nest_overlap = function(x, ...) {
    nest_with_margins(x, .grouping = rollup(k), ...)
  }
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
attempt <- function(expr) tryCatch(expr, error = function(cnd) cnd)
answer <- function(outcome) {
  if (inherits(outcome, "error")) stop(outcome)
  outcome
}

cases <- list()
for (input in names(inputs)) {
  for (key in names(keys)) {
    for (shape in names(shapes)) {
      if (key == "none" && !shape %in% c("whole", "select_kept")) {
        next
      }
      both <- if (shape %in% c("whole", "select", "bracket")) {
        c(calls, refused_calls)
      } else {
        calls
      }
      for (call in names(both)) {
        cases[[paste(input, key, shape, call, sep = "|")]] <- list(
          make = local({
            build <- inputs[[input]]
            narrow <- shapes[[shape]]
            columns <- keys[[key]]
            function() narrow(build(columns))
          }),
          call = both[[call]],
          input = input, key = key, shape = shape, name = call
        )
      }
    }
  }
}

run_case <- function(case) {
  x <- case$make()
  before <- group_vars(x)
  first <- attempt(sorted(case$call(x)))
  after_first <- group_vars(x)
  again <- attempt(sorted(case$call(x)))
  list(first = first, again = again, before = before,
       after = list(after_first, group_vars(x)))
}
probe_groups <- lapply(names(cases), function(name) {
  outputs <- list(
    result = function(state) answer(state$first),
    again = function(state) answer(state$again),
    groups = function(state) state$after,
    refusal = function(state) {
      if (!inherits(state$first, "error")) {
        return(NULL)
      }
      list(
        package = inherits(state$first, "marginplyr_error"),
        names_k = grepl("`k`", conditionMessage(state$first), fixed = TRUE)
      )
    }
  )
  names(outputs) <- paste(name, names(outputs), sep = "|")
  list(setup = function() run_case(cases[[name]]), outputs = outputs)
})
