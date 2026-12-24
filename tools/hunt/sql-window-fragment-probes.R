# Probes for `regression-sweep.R` (#1976, #2161). PostgreSQL connects through
# the libpq environment variables (`PGHOST`, `PGPORT`, `PGUSER`, `PGDATABASE`).
# `context` reports whether that connection succeeded, so a kept result is
# reused only for a run that did the same.
#
# A `ref` probe stops unless the Margin verb's rows equal what
# `dplyr::summarise()` with the same summaries returns at each explicit grain
# of the plan, the grains combined with `union_all()`, and a `share_of_total()`
# beside the fragment returns what it returns without it; an agreement
# therefore shows as a repair or not at all. An `order` probe is the returned
# rows without the window columns, in the order the call returned them. `rows`
# is the collected rows in a fixed order, and `render` the rendered query. A
# `cost` probe is the rows of a call the change is expected to break.
suppressMessages(library(dplyr))

facts <- data.frame(g = c("a", "a", "b", "b"), h = c("x", "y", "x", "y"),
                    v = c(1L, 2L, 4L, 8L))
connect <- list(
  duckdb = function() DBI::dbConnect(duckdb::duckdb()),
  postgres = function() DBI::dbConnect(RPostgres::Postgres()),
  sqlite = function() DBI::dbConnect(RSQLite::SQLite(), ":memory:")
)
cons <- list()
for (backend in names(connect)) {
  con <- tryCatch(connect[[backend]](), error = function(cnd) NULL)
  if (is.null(con)) next
  if (backend == "postgres") {
    DBI::dbExecute(con, "SET client_min_messages = warning")
  }
  DBI::dbWriteTable(con, "facts_1976", facts, temporary = TRUE,
                    overwrite = TRUE)
  DBI::dbWriteTable(con, "over_1976",
                    data.frame(g = facts$g, OVER = facts$v), temporary = TRUE,
                    overwrite = TRUE)
  for (key in c(".env", "~", ".data", "k")) {
    DBI::dbWriteTable(con, paste0("key_2161_", key),
                      stats::setNames(facts, c(key, "h", "v")),
                      temporary = TRUE, overwrite = TRUE)
  }
  cons[[backend]] <- con
}
context <- c(postgres = "postgres" %in% names(cons))

share <- dbplyr::sql("SUM(v) * 1.0 / SUM(SUM(v)) OVER ()")

# Each shape: the summaries, the Margin verb's other arguments, and the plan's
# sets written out, which the reference summarises one at a time. `dims` are
# the Margin dimensions a set may omit.
shape <- function(dots, args, sets, by = character(), dims = c("g", "h"),
                  table = "facts_1976", backends = names(connect)) {
  list(dots = dots, args = args, sets = sets, by = by, dims = dims,
       table = table, backends = backends)
}
windows <- list(
  share_var = shape(
    rlang::quos(s = sum(v, na.rm = TRUE), p = share),
    list(.grouping = quote(rollup(g))), list("g", character()), dims = "g"
  ),
  share_inline = shape(
    rlang::quos(s = sum(v, na.rm = TRUE),
                p = sql("SUM(v) * 1.0 / SUM(SUM(v)) OVER ()")),
    list(.grouping = quote(rollup(g))), list("g", character()), dims = "g"
  ),
  share_lower = shape(
    rlang::quos(s = sum(v, na.rm = TRUE),
                p = sql("sum(v) * 1.0 / sum(sum(v)) over ()")),
    list(.grouping = quote(rollup(g))), list("g", character()), dims = "g"
  ),
  share_nested = shape(
    rlang::quos(s = sum(v, na.rm = TRUE),
                p = sum(v, na.rm = TRUE) / sql("SUM(SUM(v) * 1.0) OVER ()")),
    list(.grouping = quote(rollup(g))), list("g", character()), dims = "g"
  ),
  count_rollup = shape(
    rlang::quos(s = sum(v, na.rm = TRUE), n = sql("COUNT(*) OVER ()")),
    list(.grouping = quote(rollup(g, h))),
    list(c("g", "h"), "g", character())
  ),
  count_cube = shape(
    rlang::quos(s = sum(v, na.rm = TRUE), n = sql("COUNT(*) OVER ()")),
    list(.grouping = quote(cube(g, h))),
    list(c("g", "h"), "g", "h", character())
  ),
  rank_sets = shape(
    rlang::quos(s = sum(v, na.rm = TRUE),
                r = sql("RANK() OVER (ORDER BY SUM(v))")),
    list(.grouping = quote(grouping_sets(grouping_set(g), grouping_set(h),
                                         grouping_set()))),
    list("g", "h", character())
  ),
  share_by = shape(
    rlang::quos(s = sum(v, na.rm = TRUE), p = share),
    list(.by = quote(h), .grouping = quote(rollup(g))),
    list("g", character()), by = "h", dims = "g"
  ),
  share_sort_last = shape(
    rlang::quos(s = sum(v, na.rm = TRUE), p = share),
    list(.grouping = quote(rollup(g, h)), .sort = "last"),
    list(c("g", "h"), "g", character())
  ),
  share_sort_first = shape(
    rlang::quos(s = sum(v, na.rm = TRUE), p = share),
    list(.grouping = quote(cube(g, h)), .sort = "first"),
    list(c("g", "h"), "g", "h", character())
  ),
  share_id = shape(
    rlang::quos(s = sum(v, na.rm = TRUE), p = share),
    list(.grouping = quote(rollup(g)), .id = "sid"),
    list("g", character()), dims = "g"
  ),
  share_beside = shape(
    rlang::quos(s = sum(v, na.rm = TRUE), p = share,
                q = share_of_total(s)),
    list(.grouping = quote(rollup(g))), list("g", character()), dims = "g"
  ),
  bracket_duckdb = shape(
    rlang::quos(s = sum(v, na.rm = TRUE),
                p = sql("[SUM(v) * 1.0 / SUM(SUM(v)) OVER ()][1]")),
    list(.grouping = quote(rollup(g))), list("g", character()), dims = "g",
    backends = "duckdb"
  ),
  bracket_postgres = shape(
    rlang::quos(s = sum(v, na.rm = TRUE),
                p = sql("(ARRAY[SUM(v) * 1.0 / SUM(SUM(v)) OVER ()])[1]")),
    list(.grouping = quote(rollup(g))), list("g", character()), dims = "g",
    backends = "postgres"
  ),
  duplicate_keep = shape(
    rlang::quos(s = sum(v, na.rm = TRUE), n = sql("COUNT(*) OVER ()")),
    list(.grouping = quote(grouping_sets(grouping_set(g), grouping_set(g))),
         .duplicates = "keep"),
    list("g", "g"), dims = "g"
  ),
  share_beside_by = shape(
    rlang::quos(s = sum(v, na.rm = TRUE), p = share,
                q = share_of_total(s)),
    list(.by = quote(h), .grouping = quote(rollup(g))),
    list("g", character()), by = "h", dims = "g"
  )
)
controls <- list(
  no_window = shape(
    rlang::quos(s = sum(v, na.rm = TRUE), p = sql("SUM(v) * 2")),
    list(.grouping = quote(rollup(g, h))), NULL
  ),
  key_read = shape(
    rlang::quos(s = sum(v, na.rm = TRUE), k = sql("MIN(h || '!')"),
                b = sql("h || '!'")),
    list(.by = quote(h), .grouping = quote(rollup(g))), NULL
  ),
  over_literal = shape(
    rlang::quos(s = sum(v, na.rm = TRUE),
                t = sql("CAST(COUNT(*) AS VARCHAR(20)) || ' game OVER '")),
    list(.grouping = quote(rollup(g, h))), NULL
  ),
  over_comment = shape(
    rlang::quos(s = sum(v, na.rm = TRUE),
                t = sql("/* OVER () */ SUM(v) * 3")),
    list(.grouping = quote(rollup(g, h))), NULL
  ),
  over_identifier = shape(
    rlang::quos(s = sql('SUM("OVER")')),
    list(.grouping = quote(rollup(g))), NULL, table = "over_1976"
  ),
  single_set = shape(
    rlang::quos(s = sum(v, na.rm = TRUE), p = share),
    list(.grouping = quote(grouping_set(g))), NULL
  ),
  single_by = shape(
    rlang::quos(s = sum(v, na.rm = TRUE), p = share),
    list(.by = quote(g)), NULL
  ),
  keep_id = shape(
    rlang::quos(s = sum(v, na.rm = TRUE), p = share),
    list(.grouping = quote(rollup(g)), .duplicates = "keep", .id = "sid"),
    NULL
  ),
  duplicate_drop = shape(
    rlang::quos(s = sum(v, na.rm = TRUE), n = sql("COUNT(*) OVER ()")),
    list(.grouping = quote(grouping_sets(grouping_set(g), grouping_set(g))),
         .duplicates = "drop"),
    NULL
  ),
  share_alone = shape(
    rlang::quos(s = sum(v, na.rm = TRUE), q = share_of_total(s)),
    list(.grouping = quote(rollup(g, h))), NULL
  )
)

costs <- list(
  partition_grouping = shape(
    rlang::quos(s = sum(v, na.rm = TRUE),
                n = sql("COUNT(*) OVER (PARTITION BY GROUPING(g))")),
    list(.grouping = quote(rollup(g))), NULL
  ),
  partition_by_key = shape(
    rlang::quos(s = sum(v, na.rm = TRUE),
                n = sql("SUM(SUM(v)) OVER (PARTITION BY h)")),
    list(.by = quote(h), .grouping = quote(rollup(g))), NULL
  )
)

# A `once` probe stops unless the Margin verb reports its warning once; a
# `count` probe is how many it reports.
# `warn_once()` and `deprecated_once()` raise a warning once per
# `frequency_id` in a session, so each probe takes a fresh one, and
# `warn_interrupted()` raises a warning and then an interrupt.
coerce_text <- "a"
state <- new.env(parent = emptyenv())
state$frequency_id <- "unset"
state$frequency_count <- 0L
warn_once <- function() {
  rlang::warn("a once-per-session warning", .frequency = "once",
              .frequency_id = state$frequency_id)
  1
}
deprecated_once <- function() {
  lifecycle::deprecate_warn("1.0.0", "deprecated_once()",
                            id = state$frequency_id)
  1
}
warn_interrupted <- function() {
  warning("a warning before an interrupt", call. = FALSE)
  rlang::interrupt()
  1
}
warned <- list(
  window = shape(
    rlang::quos(s = sum(v, na.rm = TRUE) * local(as.numeric(coerce_text)),
                n = sql("COUNT(*) OVER ()")),
    list(.grouping = quote(rollup(g))), NULL
  ),
  window_once = shape(
    rlang::quos(s = sum(v, na.rm = TRUE) * local(warn_once()),
                n = sql("COUNT(*) OVER ()")),
    list(.grouping = quote(rollup(g))), NULL
  ),
  window_deprecated = shape(
    rlang::quos(s = sum(v, na.rm = TRUE) * local(deprecated_once()),
                n = sql("COUNT(*) OVER ()")),
    list(.grouping = quote(rollup(g))), NULL
  ),
  interrupt_window = shape(
    rlang::quos(s = sum(v, na.rm = TRUE) * local(warn_interrupted()),
                n = sql("COUNT(*) OVER ()")),
    list(.grouping = quote(rollup(g))), NULL
  ),
  interrupt_no_window = shape(
    rlang::quos(s = sum(v, na.rm = TRUE) * local(warn_interrupted())),
    list(.grouping = quote(rollup(g))), NULL
  ),
  interrupt_single_set = shape(
    rlang::quos(s = sum(v, na.rm = TRUE) * local(warn_interrupted())),
    list(.grouping = quote(grouping_set(g))), NULL
  )
)
warned_controls <- list(
  keep_id = shape(
    warned$window$dots,
    list(.grouping = quote(rollup(g)), .duplicates = "keep", .id = "sid"),
    NULL
  ),
  no_window = shape(
    warned$window$dots["s"], list(.grouping = quote(rollup(g))), NULL
  ),
  single_set = shape(
    warned$window$dots, list(.grouping = quote(grouping_set(g))), NULL
  ),
  once_no_window = shape(
    warned$window_once$dots["s"], list(.grouping = quote(rollup(g))), NULL
  ),
  interrupt_keep_id = shape(
    warned$interrupt_no_window$dots,
    list(.grouping = quote(rollup(g)), .duplicates = "keep", .id = "sid"),
    NULL
  )
)

# A `lines` probe stops unless the Margin verb prints what
# `dplyr::summarise()` prints at one grain; a `text` probe is what it prints. A
# `grains` probe stops unless the Margin verb prints what
# `dplyr::summarise()` prints at each grain of the plan.
informing <- rlang::quos(
  s = sum(v, na.rm = TRUE) *
    local({
      rlang::inform("one")
      rlang::inform("two")
      1
    })
)
informed <- list(
  rollup = shape(informing, list(.grouping = quote(rollup(g, h))), NULL,
                 backends = c("duckdb", "postgres")),
  single_set = shape(informing, list(.grouping = quote(grouping_set(g))), NULL,
                     backends = c("duckdb", "postgres")),
  by_only = shape(informing, list(.by = quote(g)), NULL,
                  backends = c("duckdb", "postgres"))
)
informed_windows <- list(
  rollup = shape(c(informing, rlang::quos(n = sql("COUNT(*) OVER ()"))),
                 list(.grouping = quote(rollup(g))), list("g", character()),
                 backends = c("duckdb", "postgres")),
  cube = shape(c(informing, rlang::quos(n = sql("COUNT(*) OVER ()"))),
               list(.grouping = quote(cube(g, h))),
               list(c("g", "h"), "g", "h", character()),
               backends = c("duckdb", "postgres"))
)
informed_controls <- list(
  keep_id = shape(
    informing,
    list(.grouping = quote(rollup(g)), .duplicates = "keep", .id = "sid"),
    NULL
  )
)

# A warning a session shows once, and a deprecation, raised while dbplyr
# translates a summary beside a window; each takes its frequency key from
# `id`, so that no probe consumes another's.
once_warning <- function(id) {
  rlang::warn("shown once", .frequency = "once", .frequency_id = id)
  1
}
deprecated_call <- function(id) {
  lifecycle::deprecate_warn("1.0.0", paste0(id, "()"))
  1
}
frequency_dots <- function(helper, id, window = TRUE) {
  # `v` is an NSE column name quoted for `summarize_with_margins()`.
  # nolint next: object_usage_linter.
  dots <- rlang::quos(s = sum(v, na.rm = TRUE) * local((!!helper)(!!id)))
  if (window) dots <- c(dots, rlang::quos(n = sql("COUNT(*) OVER ()")))
  dots
}
frequency_shapes <- list(
  window = list(args = list(.grouping = quote(rollup(g))), window = TRUE),
  keep_id = list(args = list(.grouping = quote(rollup(g)),
                             .duplicates = "keep", .id = "sid"),
                 window = TRUE),
  no_window = list(args = list(.grouping = quote(rollup(g))), window = FALSE)
)
frequency_helpers <- list(once = quote(once_warning),
                          deprecated = quote(deprecated_call))

# An `each` probe stops unless the Margin verb reports as many as were raised; a
# `text` probe is the warnings it reports for one raised by every grouping set.
state$evaluations <- 0L
warn_each <- function() {
  state$evaluations <- state$evaluations + 1L
  warning(paste("evaluation", state$evaluations), call. = FALSE)
  1
}
inform_each <- function() {
  state$evaluations <- state$evaluations + 1L
  message("evaluation ", state$evaluations)
  1
}
warn_every_set <- function() {
  warning("raised by every grouping set", call. = FALSE)
  1
}
beside <- list(
  window = rlang::quos(n = sql("COUNT(*) OVER ()")),
  helper = rlang::quos(b = sum(grouping_bit(g) * v, na.rm = TRUE)),
  native = rlang::quos()
)
evaluated_shape <- function(helper, route) {
  shape(
    # `v` is an NSE column name quoted for `summarize_with_margins()`.
    # nolint next: object_usage_linter.
    c(rlang::quos(s = sum(v, na.rm = TRUE) * local((!!helper)())),
      beside[[route]]),
    list(.grouping = quote(rollup(g, h))), NULL,
    backends = c("duckdb", "postgres")
  )
}
evaluated_helpers <- list(warning = quote(warn_each),
                          message = quote(inform_each))

build <- function(con, spec) {
  call_args <- c(list(tbl(con, spec$table)), spec$dots, spec$args)
  # `do.call()` inlines each quoted `.by` and `.grouping` into the call, where
  # the verb captures it as the caller's code.
  do.call(summarize_with_margins, call_args)
}

# Every column as text in a fixed row order, so an integer64 sum and a double
# one, or two orders of the same rows, compare equal.
normal <- function(rows, order = TRUE) {
  rows <- as.data.frame(rows)
  for (name in names(rows)) {
    value <- rows[[name]]
    if (inherits(value, "integer64") || is.numeric(value)) {
      value <- format(signif(as.numeric(value), 12L), scientific = FALSE,
                      trim = TRUE)
    }
    rows[[name]] <- as.character(value)
  }
  if (order) {
    rows <- rows[do.call(base::order, unname(as.list(rows))), , drop = FALSE]
  }
  rownames(rows) <- NULL
  rows
}

reference <- function(con, spec) {
  dots <- spec$dots[!vapply(spec$dots, function(quo) {
    rlang::is_call(rlang::quo_get_expr(quo), "share_of_total")
  }, NA)]
  parts <- lapply(spec$sets, function(set) {
    grain <- summarise(group_by(tbl(con, spec$table),
                                across(all_of(c(spec$by, set)))),
                       !!!dots, .groups = "drop")
    for (dim in setdiff(spec$dims, set)) {
      grain <- mutate(grain, !!dim := "Total")
    }
    select(grain, all_of(c(spec$by, spec$dims, names(dots))))
  })
  collect(Reduce(union_all, parts))
}

window_probe <- function(con, spec, output) {
  force(con)
  force(spec)
  force(output)
  switch(
    output,
    ref = function() {
      rows <- collect(build(con, spec))
      expected <- reference(con, spec)
      if ("q" %in% names(rows)) {
        alone <- spec
        alone$dots <- spec$dots[c("s", "q")]
        alone <- collect(build(con, alone))
        if (!identical(normal(rows[names(alone)]), normal(alone))) {
          stop("the share beside differs from the share alone", call. = FALSE)
        }
      }
      if (!identical(normal(rows[names(expected)]), normal(expected))) {
        stop("differs from summarise() at each grain", call. = FALSE)
      }
      TRUE
    },
    order = function() {
      rows <- collect(build(con, spec))
      normal(rows[intersect(names(rows), c(spec$by, spec$dims, "s"))],
             order = FALSE)
    }
  )
}

control_probe <- function(con, spec, output) {
  force(con)
  force(spec)
  force(output)
  switch(
    output,
    rows = function() normal(collect(build(con, spec))),
    render = function() as.character(dbplyr::sql_render(build(con, spec)))
  )
}

warnings_raised <- function(expr) {
  raised <- 0L
  state$frequency_count <- state$frequency_count + 1L
  state$frequency_id <- paste0(
    "sql-window-fragment-probes-", state$frequency_count
  )
  tryCatch(
    withCallingHandlers(expr, warning = function(cnd) {
      raised <<- raised + 1L
      invokeRestart("muffleWarning")
    }),
    interrupt = function(cnd) NULL
  )
  raised
}

warning_probe <- function(con, spec, output) {
  force(con)
  force(spec)
  force(output)
  switch(
    output,
    once = function() {
      raised <- warnings_raised(build(con, spec))
      if (raised != 1L) {
        stop("reports the warning ", raised, " times", call. = FALSE)
      }
      TRUE
    },
    count = function() warnings_raised(build(con, spec))
  )
}

each_probe <- function(con, spec, kind) {
  force(con)
  force(spec)
  force(kind)
  function() {
    state$evaluations <- 0L
    reported <- 0L
    withCallingHandlers(
      build(con, spec),
      warning = function(cnd) {
        if (kind == "warning") {
          reported <<- reported + 1L
          invokeRestart("muffleWarning")
        }
      },
      message = function(cnd) {
        if (kind == "message") {
          reported <<- reported + 1L
          invokeRestart("muffleMessage")
        }
      }
    )
    if (reported != state$evaluations) {
      stop("reports ", reported, " of ", state$evaluations, " ", kind, "s",
           call. = FALSE)
    }
    TRUE
  }
}

warning_text_probe <- function(con, spec) {
  force(con)
  force(spec)
  function() {
    reported <- character()
    withCallingHandlers(build(con, spec), warning = function(cnd) {
      reported <<- c(reported, conditionMessage(cnd))
      invokeRestart("muffleWarning")
    })
    reported
  }
}

printed_messages <- function(expr) {
  utils::capture.output(expr, type = "message")
}

message_probe <- function(con, spec, output) {
  force(con)
  force(spec)
  force(output)
  switch(
    output,
    lines = function() {
      printed <- printed_messages(build(con, spec))
      expected <- printed_messages(
        # `g` is an NSE column name evaluated by `group_by()`.
        # nolint next: object_usage_linter.
        summarise(group_by(tbl(con, spec$table), g), !!!spec$dots)
      )
      if (!identical(printed, expected)) {
        stop("prints ", paste(printed, collapse = " | "), call. = FALSE)
      }
      TRUE
    },
    text = function() printed_messages(build(con, spec)),
    grains = function() {
      printed <- printed_messages(build(con, spec))
      expected <- unlist(lapply(spec$sets, function(set) {
        printed_messages(summarise(group_by(tbl(con, spec$table),
                                            across(all_of(set))),
                                   !!!spec$dots, .groups = "drop"))
      }))
      if (!identical(printed, expected)) {
        stop("prints ", length(printed), " lines where summarise() at ",
             "each grain prints ", length(expected), call. = FALSE)
      }
      TRUE
    }
  )
}

# A `key` probe stops unless the Margin verb over a window grouped by the column
# `key` does what dbplyr does with that input: both fail, or both render.
key_verbs <- list(
  summarize = function(input) {
    summarize_with_margins(input, n = n(), .grouping = rollup(h))
  },
  expand = function(input) expand_with_margins(input, .grouping = rollup(h))
)
key_probe <- function(con, key, verb) {
  force(con)
  force(key)
  force(verb)
  renders <- function(query) {
    tryCatch({
      dbplyr::sql_render(query)
      TRUE
    }, error = function(cnd) FALSE)
  }
  function() {
    # `v` is an NSE column name evaluated by `mutate()`.
    # nolint next: object_usage_linter.
    input <- mutate(tbl(con, paste0("key_2161_", key)), z = v + 1L,
                    .by = all_of(key))
    if (renders(key_verbs[[verb]](input)) != renders(input)) {
      stop("differs from dbplyr over the same input", call. = FALSE)
    }
    TRUE
  }
}

constants <- list(raw = as.raw(1), complex = 1i,
                  difftime = as.difftime(1, units = "mins"), number = 1,
                  asis = I("a"), as_is_number = I(1), noquote = noquote("x"),
                  roman = utils::as.roman("X"), glue = glue::as_glue("x"),
                  invalid = rawToChar(as.raw(255)), text = "a")
# A `constant` probe is whether the Margin verb fails over an input whose layer
# holds a constant ahead of a window, and the warnings raised until then.
constant_probe <- function(table, constant, verb) {
  force(table)
  force(constant)
  force(verb)
  function() {
    withr::local_options(rlib_warning_verbosity = "verbose")
    withr::local_envvar(TESTTHAT = "")
    # `v` is an NSE column name evaluated by `mutate()`.
    # nolint next: object_usage_linter.
    input <- mutate(table, p = !!constant, s = sum(v))
    raised <- character()
    failed <- tryCatch(
      withCallingHandlers({
        dbplyr::sql_render(key_verbs[[verb]](input))
        FALSE
      }, warning = function(cnd) {
        raised <<- c(raised, conditionMessage(cnd))
        invokeRestart("muffleWarning")
      }),
      error = function(cnd) TRUE
    )
    list(failed = failed, raised = raised)
  }
}

filters <- list(two = sql(c("1 = 1", "2 = 2")), none = sql(character()),
                one = sql("1 = 1"), call = quote(1 == 1))
# A `having` probe is the warnings raised over an input whose summary, itself
# warned about, is filtered by its value and by `filter`.
having_probe <- function(table, filter, verb) {
  force(table)
  force(filter)
  force(verb)
  function() {
    withr::local_options(rlib_warning_verbosity = "verbose")
    withr::local_envvar(TESTTHAT = "")
    # `v`, `s`, `g` and `h` are NSE column names evaluated by the verbs.
    # nolint start: object_usage_linter.
    input <- filter(summarise(table, s = sum(v), .by = c(g, h)), s > 1,
                    !!filter)
    # nolint end
    raised <- character()
    withCallingHandlers(
      dbplyr::sql_render(key_verbs[[verb]](input)),
      warning = function(cnd) {
        raised <<- c(raised, conditionMessage(cnd))
        invokeRestart("muffleWarning")
      }
    )
    raised
  }
}

own_select <- list(
  keep = function(table, ...) {
    relocate(select(table, ..., any_of("g")), any_of("g"), .after = last_col())
  },
  hide = function(table, ...) select(select(table, -any_of("v")), ...),
  reverse = function(table, ...) {
    selected <- select(table, ...)
    select(selected, all_of(rev(colnames(selected))))
  }
)
own_select_calls <- list(
  inspect = function(table) {
    inspect_grouping(table, .grouping = rollup(!v), .format = "list")$included
  },
  across = function(table) {
    collect(arrange(summarize_with_margins(
      table, across(everything(), ~ max(.x, na.rm = TRUE)),
      .grouping = rollup(h)
    ), h))
  },
  text = function(table) {
    as.character(dbplyr::sql_render(
      summarize_with_margins(table, n = n(), .grouping = rollup(h))
    ))
  }
)
for (name in names(own_select)) {
  local({
    own <- own_select[[name]]
    own_class <- paste0("marginplyr_probe_", name)
    registerS3method("select", own_class, function(.data, ...) {
      classes <- class(.data)
      class(.data) <- setdiff(classes, own_class)
      selected <- own(.data, ...)
      class(selected) <- classes
      selected
    }, envir = asNamespace("dplyr"))
  })
}
own_select_probe <- function(table, name, call) {
  force(table)
  force(call)
  class(table) <- c(paste0("marginplyr_probe_", name), class(table))
  function() own_select_calls[[call]](table)
}

own_methods <- list(
  proxy = list("tidyselect_data_proxy", "tidyselect", function(x) {
    proxy <- NextMethod()
    proxy[setdiff(names(proxy), "v")]
  }),
  groups = list("group_vars", "dplyr", function(x) {
    intersect("g", dbplyr::op_vars(x))
  }),
  build = list("sql_build", "dbplyr", function(op, con, ...) {
    built <- NextMethod()
    if (inherits(built, "select_query")) built$limit <- 1000
    built
  })
)
for (name in names(own_methods)) {
  own <- own_methods[[name]]
  registerS3method(own[[1L]], paste0("marginplyr_probe_own_", name), own[[3L]],
                   envir = asNamespace(own[[2L]]))
}
own_method_calls <- list(
  inspect = function(table) {
    inspect_grouping(table, .grouping = rollup(everything()),
                     .format = "list")$included
  },
  across = function(table) {
    dbplyr::sql_render(summarize_with_margins(
      table, across(everything(), ~ max(.x, na.rm = TRUE)),
      .grouping = rollup(h)
    ))
  },
  count = function(table) {
    dbplyr::sql_render(
      summarize_with_margins(table, n = n(), .grouping = rollup(h))
    )
  }
)
own_method_probe <- function(table, name, call) {
  force(call)
  class(table) <- c(paste0("marginplyr_probe_own_", name), class(table))
  function() {
    given <- character()
    value <- withCallingHandlers(
      own_method_calls[[call]](table),
      message = function(cnd) {
        given <<- c(given, conditionMessage(cnd))
        invokeRestart("muffleMessage")
      }
    )
    list(value = if (is.list(value)) value else as.character(value),
         given = given)
  }
}

wrap_with_depth <- function(con, from, name = NULL, ..., lvl = 0) {
  wrapped <- NextMethod()
  if (inherits(from, "sql")) {
    wrapped <- dbplyr::sql(paste0(wrapped, " /* ", lvl, " */"))
  }
  wrapped
}
registerS3method("sql_query_wrap", "marginplyr_probe_wraps", wrap_with_depth,
                 envir = asNamespace("dbplyr"))
# An `own_wrap` probe is the SQL for a connection of `class`, whose own
# `sql_query_wrap()` writes the depth it is given where one is registered.
own_wrap_probe <- function(class, verb) {
  force(class)
  force(verb)
  function() {
    input <- dbplyr::tbl_lazy(facts, dbplyr::simulate_dbi(class))
    as.character(dbplyr::sql_render(key_verbs[[verb]](input)))
  }
}

# A `table_name` probe is the number of warnings from rendering the Margin
# verb over the SQLite table `name`, quoted by the caller. dbplyr warns each
# time it reads an alias from a name of the caller's that holds one backtick.
table_name_probe <- function(con, name, verb) {
  force(con)
  force(verb)
  DBI::dbWriteTable(con, name, facts, temporary = TRUE, overwrite = TRUE)
  function() {
    query <- suppressWarnings(
      key_verbs[[verb]](tbl(con, I(paste0("\"", name, "\""))))
    )
    warnings_raised(dbplyr::sql_render(query))
  }
}

raising <- list(stops = quote(stop("raised")), none = NULL)
# An `expression` probe is whether the Margin verb fails over an input that
# dbplyr warns about where the `warning.expression` option is `expression`.
expression_probe <- function(dialect, expression, verb) {
  force(dialect)
  force(expression)
  run <- key_verbs[[verb]]
  environment(run) <- globalenv()
  function() {
    # The sweep muffles a warning before R reads the option, so another process
    # runs the verb.
    callr::r(function(facts, dialect, expression, run) {
      suppressMessages(library(dplyr))
      library(marginplyr)
      options(rlib_warning_verbosity = "verbose",
              warning.expression = expression)
      con <- getExportedValue("dbplyr", dialect)()
      # `v` is an NSE column name evaluated by `mutate()`.
      # nolint next: object_usage_linter.
      input <- mutate(dbplyr::tbl_lazy(facts, con), s = sum(v))
      tryCatch({
        dbplyr::sql_render(run(input))
        FALSE
      }, error = function(cnd) TRUE)
    }, list(facts, dialect, expression, run), env = c(TESTTHAT = ""))
  }
}

registerS3method("tbl_vars", "marginplyr_probe_hides_s", function(x) {
  setdiff(NextMethod(), "s")
}, envir = asNamespace("dplyr"))
# An `own_vars` probe is the columns of a summary `s` of a lazy table, whose
# class answers `tbl_vars()` without `s` where `hides` is `TRUE`.
own_vars_probe <- function(table, hides) {
  if (hides) {
    class(table) <- c("marginplyr_probe_hides_s", class(table))
  }
  function() {
    # `v` and `h` are NSE column names evaluated by the Margin verb.
    # nolint start: object_usage_linter.
    dbplyr::op_vars(summarize_with_margins(
      table, s = sum(v, na.rm = TRUE), n = n(), .grouping = rollup(h)
    ))
    # nolint end
  }
}

probes <- list()
for (dialect in c("simulate_sqlite", "simulate_postgres", "simulate_mssql")) {
  for (name in names(raising)) {
    for (verb in names(key_verbs)) {
      probes[[paste(dialect, "expression", name, verb, sep = "|")]] <-
        expression_probe(dialect, raising[[name]], verb)
    }
  }
}
for (backend in names(cons)) {
  con <- cons[[backend]]
  for (hides in c(TRUE, FALSE)) {
    probes[[paste(backend, "own_vars", hides, sep = "|")]] <-
      own_vars_probe(tbl(con, "facts_1976"), hides)
  }
  for (call in names(own_select_calls)) {
    for (name in c(names(own_select), "none")) {
      probes[[paste(backend, "own_select", name, call, sep = "|")]] <-
        own_select_probe(tbl(con, "facts_1976"), name, call)
    }
  }
  for (name in names(filters)) {
    for (verb in names(key_verbs)) {
      probes[[paste(backend, "having", name, verb, sep = "|")]] <-
        having_probe(tbl(con, "facts_1976"), filters[[name]], verb)
    }
  }
  for (key in c(".env", "~", ".data", "k")) {
    for (verb in names(key_verbs)) {
      probes[[paste(backend, "key", key, verb, sep = "|")]] <-
        key_probe(con, key, verb)
    }
  }
  for (name in names(constants)) {
    for (verb in names(key_verbs)) {
      probes[[paste(backend, "constant", name, verb, sep = "|")]] <-
        constant_probe(tbl(con, "facts_1976"), constants[[name]], verb)
    }
  }
  for (name in names(windows)) {
    if (!backend %in% windows[[name]]$backends) next
    outputs <- "ref"
    if (!is.null(windows[[name]]$args$.sort)) outputs <- c(outputs, "order")
    for (output in outputs) {
      probes[[paste(backend, "window", name, output, sep = "|")]] <-
        window_probe(con, windows[[name]], output)
    }
  }
  for (name in names(controls)) {
    for (output in c("rows", "render")) {
      probes[[paste(backend, "control", name, output, sep = "|")]] <-
        control_probe(con, controls[[name]], output)
    }
  }
  for (name in names(costs)) {
    probes[[paste(backend, "cost", name, "rows", sep = "|")]] <-
      control_probe(con, costs[[name]], "rows")
  }
  for (name in names(warned)) {
    probes[[paste(backend, "warning", name, "once", sep = "|")]] <-
      warning_probe(con, warned[[name]], "once")
  }
  for (name in names(warned_controls)) {
    probes[[paste(backend, "warning", name, "count", sep = "|")]] <-
      warning_probe(con, warned_controls[[name]], "count")
  }
  for (name in names(informed)) {
    if (!backend %in% informed[[name]]$backends) next
    probes[[paste(backend, "message", name, "lines", sep = "|")]] <-
      message_probe(con, informed[[name]], "lines")
  }
  for (name in names(informed_windows)) {
    if (!backend %in% informed_windows[[name]]$backends) next
    probes[[paste(backend, "message", name, "grains", sep = "|")]] <-
      message_probe(con, informed_windows[[name]], "grains")
  }
  for (name in names(informed_controls)) {
    probes[[paste(backend, "message", name, "text", sep = "|")]] <-
      message_probe(con, informed_controls[[name]], "text")
  }
  for (kind in names(evaluated_helpers)) {
    for (route in names(beside)) {
      spec <- evaluated_shape(evaluated_helpers[[kind]], route)
      if (!backend %in% spec$backends) next
      probes[[paste(backend, kind, paste0("each_", route), "each",
                    sep = "|")]] <- each_probe(con, spec, kind)
    }
  }
  for (route in c("window", "helper")) {
    spec <- evaluated_shape(quote(warn_every_set), route)
    if (!backend %in% spec$backends) next
    probes[[paste(backend, "warning", paste0("every_set_", route), "text",
                  sep = "|")]] <- warning_text_probe(con, spec)
  }
  for (helper in names(frequency_helpers)) {
    for (name in names(frequency_shapes)) {
      frequency <- frequency_shapes[[name]]
      spec <- shape(
        frequency_dots(frequency_helpers[[helper]],
                       paste("probe_1976", backend, helper, name, sep = "_"),
                       window = frequency$window),
        frequency$args, NULL
      )
      output <- if (name == "window") "once" else "count"
      probes[[paste(backend, helper, name, output, sep = "|")]] <-
        warning_probe(con, spec, output)
    }
  }
}
for (class in c("marginplyr_probe_wraps", "marginplyr_probe_plain")) {
  for (verb in names(key_verbs)) {
    probes[[paste("dbi", "own_wrap", class, verb, sep = "|")]] <-
      own_wrap_probe(class, verb)
  }
}
if ("sqlite" %in% names(cons)) {
  for (name in c(backtick = "facts`2161", plain = "facts_2161")) {
    for (verb in names(key_verbs)) {
      probes[[paste("sqlite", "table_name", name, verb, sep = "|")]] <-
        table_name_probe(cons$sqlite, name, verb)
    }
  }
}
own_method_tables <- c(
  lapply(cons, tbl, "facts_1976"),
  lapply(c(mssql = "simulate_mssql", postgres_dialect = "simulate_postgres"),
         function(dialect) {
           dbplyr::tbl_lazy(facts, getExportedValue("dbplyr", dialect)())
         })
)
for (backend in names(own_method_tables)) {
  for (name in c(names(own_methods), "none")) {
    for (call in names(own_method_calls)) {
      probes[[paste(backend, "own_method", name, call, sep = "|")]] <-
        own_method_probe(own_method_tables[[backend]], name, call)
    }
  }
}
for (verb in names(key_verbs)) {
  for (name in c("infinite", "finite")) {
    probes[[paste("mssql", "constant", name, verb, sep = "|")]] <-
      constant_probe(
        dbplyr::tbl_lazy(facts, con = dbplyr::simulate_mssql()),
        c(infinite = Inf, finite = 1)[[name]], verb
      )
  }
}
