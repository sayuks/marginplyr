# ADR 0020 says marginplyr sends no query that reads a lazy input's data
# unless the caller asked for one, with two enumerated exemptions. That rule
# is not readable from any one file -- it is a property of the call graph
# from the public verbs down to whatever function actually executes a query
# -- so this file asserts it structurally instead of describing it.
#
# `R/` is not installed, so scanning the shipped package would find nothing
# to grep. The readers below walk `body()` of every function bound in the
# loaded marginplyr namespace instead, which is why every test here needs the
# package loaded via `pkgload::load_all()` or an installed dev build, not a
# CRAN-style installed copy of a release. The enumeration of those functions
# and the recursion over one body are shared with every other structural gate
# and come from `helper-namespace-walk.R`.

# The name each call below `expr` is to. A head that is not a symbol names no
# target of its own, and the shared visitor reaches the call it holds anyway.
call_targets <- function(expr) {
  targets <- character()
  visit_calls(expr, function(node) {
    head <- node[[1]]
    if (!is.name(head)) {
      return(invisible(NULL))
    }
    head_chr <- as.character(head)
    if (
      (identical(head_chr, "::") || identical(head_chr, ":::")) &&
        length(node) == 3
    ) {
      targets[[length(targets) + 1L]] <<- paste0(
        as.character(node[[2]]), "::", as.character(node[[3]])
      )
    } else {
      targets[[length(targets) + 1L]] <<- head_chr
    }
  })
  unique(targets)
}

# `backend_capabilities()` (`R/grouping-backend.R`) is the one place the
# backend-kind universe and the `collect_selection_proxy` grant are recorded,
# in a local `enabled <- list(...)` assignment. It is a self-contained
# literal, so finding that assignment's right-hand side and evaluating it
# reads the same table the package reads, rather than a copy of it kept here
# by hand.
#
# Whichever such assignment the walk reaches last, the visitor stopping at
# none of them. `backend_capabilities()` holds exactly one, and a body that
# held two would be a body with two tables in it -- a state this reading does
# not have to resolve, because the assertion below evaluates what it returns,
# so the wrong one of two shows up as a changed snapshot and not as a pass.
find_local_assignment <- function(fn, var_name) {
  found <- NULL
  visit_calls(body(fn), function(node) {
    if (
      identical(as.character(node[[1]]), "<-") &&
        length(node) == 3 &&
        is.symbol(node[[2]]) &&
        identical(as.character(node[[2]]), var_name)
    ) {
      found <<- node[[3]]
    }
  })
  found
}

# Enumerated rather than derived from a shape, exactly as ADR 0020 enumerates
# its two exemptions rather than deriving them: an execution entry point is
# whatever a vendor's client library exposes for running a query and reading
# a result, and no static property of a function distinguishes one from an
# ordinary query-building call. `dplyr::show_query()` is deliberately absent
# -- ADR 0020 states that it runs nothing.
#
# `tibble::as_tibble` is a member because it is the generic that receives the
# caller's lazy object on a conversion path where `as.data.frame` receives only
# a local one: converting a dtplyr step evaluates the step first and converts
# the resulting `data.table`, so the read goes uncounted (#301).
# `as.data.frame()` written directly against that same input is counted, dtplyr
# registering a method the base generic dispatches from, so what this entry
# covers is the conversion and not the backend. It is traced at the generic
# rather than at `as_tibble.dtplyr_step`, for the reason given below for
# `dplyr::collect`.
#
# `subject_test` says whether counting an invocation requires knowing what the
# call was applied to, and it is enumerated for the same reason the membership
# is. `as.data.frame` needs one because its name is also how unrelated code
# converts unrelated objects -- a verb reads its input's schema through it
# repeatedly, and no such conversion reaches a backend. `as_tibble` needs one
# for the same reason, and reaches it on the path this entry exists for:
# converting a dtplyr step invokes the generic twice, once on the step and once
# on the local table it produced. No `DBI::` entry takes one: invoking it is
# itself a read, and its first argument is a connection rather than the caller's
# data, so a subject test there would count nothing at all.
#
# `arrow::as_arrow_table` is a member because it consumes a reader while
# materializing it, which is exactly the execution #510 refuses inspection to
# hide behind its normalization.
#
# `dplyr::explain` and `dbplyr::remote_query_plan` are members because each
# reaches `DBI::dbGetQuery()` from inside dbplyr, where the walk over `R/`
# cannot follow (ADR 0027). Neither takes a positive control: one for
# "marginplyr does not call this" would be marginplyr calling it.
# `DBI::dbExistsTable()` sends destination metadata queries during explicit
# SQLite compute; the catalog keeps that call visible if it moves into lazy
# construction.
lazy_execution_entry_points <- function() {
  data.frame(
    package = c(
      "dplyr", "dplyr", "dplyr", "dplyr", "base", "tibble",
      "DBI", "DBI", "DBI", "DBI", "DBI", "DBI", "DBI",
      "dbplyr", "dbplyr", "dbplyr", "arrow"
    ),
    name = c(
      "collect", "compute", "pull", "explain", "as.data.frame", "as_tibble",
      "dbGetQuery", "dbSendQuery", "dbSendStatement", "dbFetch", "dbReadTable",
      "dbExecute", "dbExistsTable", "db_collect", "db_compute",
      "remote_query_plan",
      "as_arrow_table"
    ),
    subject_test = c(
      FALSE, FALSE, FALSE, FALSE, TRUE, TRUE,
      FALSE, FALSE, FALSE, FALSE, FALSE, FALSE, FALSE,
      FALSE, FALSE, FALSE, FALSE
    ),
    stringsAsFactors = FALSE
  )
}

# Both spellings of every entry, because a call target is whatever `R/` wrote.
# `as.data.frame` is spelled bare there and `dplyr::collect` qualified, so a
# derivation producing one form would stop matching the other -- and which form
# a call site uses is not a property this catalog knows.
entry_point_targets <- function() {
  catalog <- lazy_execution_entry_points()
  unique(c(catalog$name, paste0(catalog$package, "::", catalog$name)))
}

# The functions reaching an entry point directly, plus every function calling
# one of those, to a fixed point -- the call graph is not asserted to be
# acyclic, so growing the reachable set once is not enough.
functions_reaching_entry_point <- function(call_graph, entry_points) {
  reaches <- function(targets, allowed) any(targets %in% allowed)
  reach <- names(call_graph)[
    vapply(call_graph, reaches, logical(1), allowed = entry_points)
  ]
  repeat {
    grown <- names(call_graph)[
      vapply(call_graph, reaches, logical(1), allowed = reach)
    ]
    grown <- union(reach, grown)
    if (setequal(grown, reach)) {
      break
    }
    reach <- grown
  }
  sort(reach)
}

test_that("the scanned entry-point set is the ADR 0020 execution catalog", {
  expect_snapshot(lazy_execution_entry_points())
})

test_that("marginplyr functions reaching an execution entry point", {
  ns <- asNamespace("marginplyr")
  internal_functions <- namespace_functions(ns)
  call_graph <- stats::setNames(
    lapply(internal_functions, function(name) {
      call_targets(body(get(name, envir = ns)))
    }),
    internal_functions
  )

  reach <- functions_reaching_entry_point(
    call_graph,
    entry_point_targets()
  )

  expect_snapshot(cat(reach, sep = "\n"))
})

# ADR 0020's subject is a read marginplyr *causes*, not one it issues. Every
# reading above walks `R/`, so all of them are structurally blind to a read
# another package performs on marginplyr's behalf -- and one such read exists:
# an Arrow input absorbs an expression its own engine cannot evaluate by
# collecting the whole input while the verb runs. The scans above reported a
# clean result throughout, which reads exactly like a package that causes no
# such read, and is the failure mode this gate closes (#254).
#
# Watching the reads as they happen is what the question needs. Nothing
# marginplyr holds afterwards says whether a row was read: an absorbed summary
# answers with a local frame, and so does a summary the caller collected
# themselves. The trace is installed around one expression and removed on exit,
# so a failure here leaves nothing behind for the rest of the file.
#
# Derived from the catalog above rather than listed again, and traced at the
# *generic* rather than at a backend's methods. `trace()` rewrites a namespace
# binding, while S3 dispatch reaches the copy `registerS3method()` left in the
# methods table, so tracing `arrow:::collect.ArrowTabular` sees only Arrow's own
# by-name call and misses every `dplyr::collect()` a caller or `R/` makes --
# which is the read this gate exists to see. Measured on arrow 25.0.1: a plain
# `dplyr::collect()` of an Arrow table counted 0 that way and counts 1 this way.
#
# Every entry the catalog names is traced, including the base one; what varies
# is whether its tracer counts unconditionally or asks what the call was applied
# to. The subject is read from the traced function's signature rather than
# recorded beside it, so a formal is written down once, in the package that
# defines it. An entry asking for a subject test on a function with no formals
# is an error: it would otherwise install a tracer that counts nothing and reads
# as one that found nothing.
traced_execution_entry_points <- function() {
  catalog <- lazy_execution_entry_points()
  reachable <- vapply(
    seq_len(nrow(catalog)),
    function(row) {
      package <- catalog$package[[row]]
      isNamespaceLoaded(package) &&
        exists(catalog$name[[row]], envir = asNamespace(package))
    },
    logical(1)
  )
  available <- catalog[reachable, , drop = FALSE]
  # The flag is resolved into a subject here and not carried onto the record:
  # `$subject` partially matches `subject_test`, so a record holding both sends
  # an unfiltered entry down the filtered branch with `FALSE` for a name.
  lapply(seq_len(nrow(available)), function(row) {
    package <- available$package[[row]]
    name <- available$name[[row]]
    subject <- NULL
    if (available$subject_test[[row]]) {
      formal_names <- names(formals(get(name, envir = asNamespace(package))))
      if (length(formal_names) == 0L) {
        stop("No subject to test on ", package, "::", name, call. = FALSE)
      }
      subject <- formal_names[[1L]]
    }
    list(package = package, name = name, subject = subject)
  })
}

# Whether an object is a lazy input marginplyr accepts, asked of the package's
# classifier rather than of the classes it reads.
#
# `local` is excluded because no external system is involved, and `other`
# because it is where every unrelated conversion lands -- an `arrow::schema()`,
# a list, an integer. Both kind names are spelled here rather than derived, and
# the two negative controls below hold them: renaming either starts counting
# what it excludes. An unrecognised lazy object materialised this way goes
# uncounted, which is a bound this gate states rather than one it hides.
#
# Nothing on this path is caught, here or at the subject read below. Every
# assertion either serves expects a zero, so answering "not a backend" for an
# object that could not be read or classified is the one wrong answer
# available: it turns a read this gate exists to see into a passing test.
is_lazy_backend_input <- function(x) {
  !grouping_backend(x)$kind %in% c("local", "other")
}

# One installation per entry binding, in a frame of its own.
#
# The tracer has to be a function *literal* written at the `trace()` call, and a
# variable holding the same closure is not the same thing. `trace()` substitutes
# this argument: a literal is inserted as the expression it is and resolves
# where it was installed, while a variable is inserted as its bare name and
# looked up in the traced function's own namespace, where it does not exist.
#
# A literal cannot be parameterized, so per-entry state comes from this frame
# rather than from a loop variable, which every tracer would read after the loop
# had stopped on its last entry. This frame outlives the call because the
# installed literal holds it.
install_read_tracer <- function(entry, counter, where) {
  subject <- entry$subject
  if (is.null(subject)) {
    # jarl-ignore implicit_assignment: trace() requires a function literal.
    suppressMessages(trace(
      entry$name,
      where = where,
      tracer = function() counter$count <- counter$count + 1L,
      print = FALSE
    ))
    return(invisible(NULL))
  }
  suppressMessages(trace(
    entry$name,
    where = where,
    tracer = function() {
      # Read into a name of its own first. `parent.frame()` answers from the
      # call stack, so writing it as an argument to a call this frame does not
      # make would answer for whichever frame forced the promise.
      frame <- parent.frame()
      value <- local({
        # `.doTrace()` disables tracing while a tracer runs. Re-enable it only
        # while this promise is forced, so an entry point in the argument is
        # observed without counting calls made by the classifier below.
        was_tracing <- base::tracingState(TRUE)
        on.exit(base::tracingState(was_tracing), add = TRUE)
        get(subject, envir = frame, inherits = FALSE)
      })
      if (is_lazy_backend_input(value)) {
        counter$count <- counter$count + 1L
      }
    },
    print = FALSE
  ))
  invisible(NULL)
}

# An environment rather than a local integer, because the count is written from
# a frame that is not this one.
count_entry_point_invocations <- function(expr) {
  counter <- new.env(parent = emptyenv())
  counter$count <- 0L
  entries <- traced_execution_entry_points()
  # A namespace trace updates imports but not an attached `package:*` binding.
  # Trace each distinct attached binding holding the same function too, since a
  # bare call can reach it through either its owner or a re-exporting package.
  traces <- unlist(lapply(entries, function(entry) {
    locations <- list(asNamespace(entry$package))
    target <- get(entry$name, envir = locations[[1L]])
    attached_names <- grep("^package:", search(), value = TRUE)
    for (attached_name in attached_names) {
      attached <- as.environment(attached_name)
      holds_target <- exists(entry$name, envir = attached, inherits = FALSE) &&
        identical(get(entry$name, envir = attached), target)
      already_recorded <- any(vapply(locations, function(location) {
        identical(location, attached)
      }, logical(1)))
      if (holds_target && !already_recorded) {
        locations[[length(locations) + 1L]] <- attached
      }
    }
    lapply(locations, function(where) list(entry = entry, where = where))
  }), recursive = FALSE)
  # Registered before the first trace is installed rather than after the last.
  # `trace()` failing part-way through the loop would otherwise leave every
  # trace already installed in place for the rest of the run -- a whole suite,
  # not a file -- each one incrementing a counter in a frame that has gone.
  # `untrace()` on a function that was never traced is a no-op, so removing
  # more than was installed is safe and removing less is not.
  on.exit(
    for (installed in traces) {
      suppressMessages(untrace(
        installed$entry$name,
        where = installed$where
      ))
    },
    add = TRUE
  )
  for (installed in traces) {
    install_read_tracer(installed$entry, counter, installed$where)
  }
  force(expr)
  counter$count
}

test_that("the counter reports entry-point invocations rather than reads", {
  skip_if_suggest_absent("duckdb", "DBI")
  con <- duckdb_test_connection()
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  table <- dplyr::copy_to(
    con,
    data.frame(k = c("E", "W"), v = c(1, 2)),
    "entry_point_invocations",
    overwrite = TRUE,
    temporary = TRUE
  )

  # This asserts below the public-verb seam because a materialized result says
  # only that one read finished, not how many traced entry points it crossed.
  expect_gt(
    count_entry_point_invocations(dplyr::collect(table)),
    1L
  )
})

test_that("cyclic specifications are refused before any lazy execution", {
  skip_if_suggest_absent("RSQLite", "DBI")
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  source <- dplyr::copy_to(
    con, data.frame(region = "E", units = 2), "cyclic_grouping_input"
  )
  expect_gt(count_entry_point_invocations(dplyr::collect(source)), 0L)
  s <- grouping_sets(s, grouping_set())

  expect_identical(count_entry_point_invocations({
    expect_error(
      inspect_grouping(source, .grouping = s),
      class = "marginplyr_error"
    )
    expect_error(
      summarize_with_margins(source, total = sum(units), .grouping = s),
      class = "marginplyr_error"
    )
  }), 0L)
})

test_that("SQLite destination inspection starts only at explicit compute", {
  skip_if_suggest_absent("RSQLite", "DBI")
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  source <- dplyr::copy_to(
    con, data.frame(g = c("a", "b"), v = c(2, 5)),
    "query_policy_sqlite_source", temporary = TRUE
  )
  expect_identical(count_entry_point_invocations(
    summarize_with_margins(
      source, z = sum(v, na.rm = TRUE), .grouping = rollup(g),
      .id = "sid", .sort = "last"
    )
  ), 0L)
  query <- summarize_with_margins(
    source, z = sum(v, na.rm = TRUE), .grouping = rollup(g),
    .id = "sid", .sort = "last"
  )
  expect_gt(count_entry_point_invocations(dplyr::compute(
    query, name = "query_policy_sqlite_target", temporary = FALSE
  )), 0L)
  for (id in c(".data", "sid", ".env")) {
    expect_identical(count_entry_point_invocations(expand_with_margins(
      source, .grouping = rollup(g), .id = id, .margin_label = NULL,
      .sort = "last"
    )), 0L)
  }
})

test_that("SQLite limited Margin inputs add no construction read", {
  skip_if_suggest_absent("RSQLite", "DBI")
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  source <- dplyr::copy_to(
    con, data.frame(g = c("a", "b"), v = c(2L, 9L), `TRUE` = c("x", "y"),
                    check.names = FALSE), "limited_input"
  )
  limited <- head(dplyr::arrange(source, dplyr::desc(.data$v)), 1L)
  for (input in list(limited, dplyr::collapse(limited))) {
    expect_identical(count_entry_point_invocations(
      summarize_with_margins(
        input, z = sum(.data$v, na.rm = TRUE), .grouping = rollup("g"),
        .id = "sid", .sort = "last"
      )
    ), 0L)
    expect_identical(count_entry_point_invocations(
      expand_with_margins(
        input, .grouping = rollup("g"), .id = "sid", .sort = "last"
      )
    ), 0L)
    # Qualified constructors avoid testthat's cloned lazy bindings.
    expect_identical(count_entry_point_invocations(
      expand_with_margins(
        input,
        .grouping = grouping_sets(
          marginplyr::grouping_set(), marginplyr::grouping_set("g")
        ),
        .margin_label = NULL
      )
    ), 0L)
  }
})

test_that("DuckDB limited expansion adds no construction read", {
  skip_if_suggest_absent("duckdb", "DBI")
  con <- duckdb_test_connection()
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  source <- dplyr::copy_to(
    con, data.frame(g = c("c", "b", "a"), v = 1:3), "limited_expansion"
  )
  ordinary <- count_entry_point_invocations(
    expand_with_margins(source, .grouping = rollup("g"), .id = "sid")
  )
  # DuckDB's zero-row type read is permitted by ADR 0020.
  expect_gt(ordinary, 0L)
  limited <- head(dplyr::arrange(source, .data$v), 2L)
  for (input in list(limited, dplyr::collapse(limited))) {
    for (spec in list(
      rollup("g"), grouping_sets(grouping_set(), grouping_set("g"))
    )) {
      expect_identical(count_entry_point_invocations(
        expand_with_margins(
          input, .grouping = spec, .margin_label = NULL, .id = "sid"
        )
      ), ordinary)
    }
  }
})

test_that("SQLite .env summary keys add no construction read", {
  skip_if_suggest_absent("RSQLite", "DBI")
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  source <- dplyr::copy_to(
    con,
    data.frame(.env = c("east", NA_character_), g = c("a", "b"),
               check.names = FALSE),
    "query_policy_env_keys", temporary = TRUE
  )
  expect_gt(count_entry_point_invocations(dplyr::collect(source)), 0L)
  expect_identical(count_entry_point_invocations(
    summarize_with_margins(
      source, rows = dplyr::n(),
      .grouping = rollup(tidyselect::all_of(".env")), .sort = "last"
    )
  ), 0L)
  expect_identical(count_entry_point_invocations(
    summarize_with_margins(
      source, rows = dplyr::n(),
      .by = tidyselect::all_of(".env"), .grouping = rollup(g),
      .sort = "first"
    )
  ), 0L)
})

test_that("DuckDB .env summary keys add no construction read", {
  skip_if_suggest_absent("duckdb", "DBI")
  con <- duckdb_test_connection()
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  source <- dplyr::copy_to(
    con,
    data.frame(.env = c("east", NA_character_), g = c("a", "b"),
               check.names = FALSE),
    "query_policy_duckdb_env_keys", temporary = TRUE
  )
  control <- dplyr::copy_to(
    con,
    data.frame(key = c("east", NA_character_), g = c("a", "b")),
    "query_policy_duckdb_control_keys", temporary = TRUE
  )

  for (role in c("dimension", "fixed")) {
    for (plan in c("one", "rollup")) {
      count <- function(data, key) {
        grouping <- if (identical(role, "dimension")) {
          if (identical(plan, "one")) {
            grouping_set(tidyselect::all_of(key))
          } else {
            rollup(tidyselect::all_of(key))
          }
        } else if (identical(plan, "one")) {
          grouping_set(g)
        } else {
          rollup(g)
        }
        count_entry_point_invocations(
          if (identical(role, "dimension")) {
            summarize_with_margins(
              data, rows = dplyr::n(), .grouping = grouping,
              .id = "sid", .sort = "last"
            )
          } else {
            summarize_with_margins(
              data, rows = dplyr::n(),
              .by = tidyselect::all_of(key), .grouping = grouping,
              .id = "sid", .sort = "last"
            )
          }
        )
      }
      expect_identical(count(source, ".env"), count(control, "key"),
                       info = paste(role, plan))
    }
  }
})

test_that("SQL pronoun and dot-dot outputs add no construction read", {
  skip_if_suggest_absent("duckdb", "DBI")
  con <- duckdb_test_connection()
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  source <- dplyr::copy_to(
    con, data.frame(g = "east", value = 2L),
    "query_policy_env_summary_output", temporary = TRUE
  )
  for (sort in c("none", "first", "last")) {
    ordinary <- count_entry_point_invocations(
      summarize_with_margins(
        source, rows = dplyr::n(),
        .grouping = rollup(g), .sort = sort
      )
    )
    # DuckDB's zero-row type read is permitted by ADR 0020.
    expect_gt(ordinary, 0L)
    for (output in c(".env", "..+0", "..+1", ".. 1")) {
      expect_identical(count_entry_point_invocations({
        query <- summarize_with_margins(
          source, !!output := dplyr::n(),
          .grouping = rollup(g), .sort = sort
        )
        dbplyr::sql_render(query)
      }), ordinary, info = paste(output, sort))
    }
  }
})

test_that("DuckDB scalar missing labels add no construction read", {
  skip_if_suggest_absent("duckdb", "DBI")
  con <- duckdb_test_connection()
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  source <- dplyr::tbl(con, dbplyr::sql(paste(
    "SELECT TIME '12:30:00' AS clock,",
    "INTERVAL '2 days 3 hours' AS elapsed, 'abc'::BLOB AS binary"
  )))
  # Instrument backend entry points because collected rows cannot establish
  # the construction-time read bound. ADR 0020 permits this zero-row read.
  metadata <- count_entry_point_invocations(
    dplyr::collect(utils::head(source, n = 0L))
  )
  expect_gt(metadata, 0L)
  for (label in list(NULL, NA_character_)) {
    expect_identical(count_entry_point_invocations({
      query <- expand_with_margins(
        source, .grouping = rollup(clock, elapsed, binary),
        .margin_label = label
      )
      dbplyr::sql_render(query)
    }), metadata)
  }
})

test_that("SQLite .env expansion payload adds no construction read", {
  skip_if_suggest_absent("RSQLite", "DBI")
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  source <- dplyr::copy_to(
    con,
    data.frame(g = c("east", "west"), .env = c("red", "blue"),
               check.names = FALSE),
    "query_policy_env_expansion", temporary = TRUE
  )

  expect_identical(count_entry_point_invocations(
    expand_with_margins(
      source, .grouping = rollup(g), .id = "sid", .sort = "last"
    )
  ), 0L)
})

test_that("the exempt selection proxy materializes no caller rows", {
  skip_if_suggest_absent("duckdb", "DBI")
  capture <- new.env(parent = emptyenv())
  # No materialization and a zero-row materialization are both contract-safe.
  capture$rows <- 0L
  probe_head <- function(x, ...) {
    result <- NextMethod()
    class(result) <- unique(c("margin_zero_row_probe", class(result)))
    result
  }
  probe_collect <- function(x, ...) {
    result <- NextMethod()
    capture$rows <- capture$rows + nrow(result)
    result
  }
  registerS3method(
    "head",
    "margin_zero_row_probe",
    probe_head,
    envir = asNamespace("utils")
  )
  registerS3method(
    "collect",
    "margin_zero_row_probe",
    probe_collect,
    envir = asNamespace("dplyr")
  )

  con <- duckdb_test_connection()
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  table <- dplyr::copy_to(
    con,
    data.frame(k = c("E", "W"), v = c(1, 2)),
    "zero_row_selection_proxy",
    overwrite = TRUE,
    temporary = TRUE
  )
  class(table) <- c("margin_zero_row_probe", class(table))

  summarize_with_margins(
    table,
    total = sum(v, na.rm = TRUE),
    .grouping = rollup(where(is.character)),
    .margin_label = NULL
  )
  expansion_table <- dplyr::copy_to(
    con,
    data.frame(k = c("E", "W"), .env = c("red", "blue"),
               check.names = FALSE),
    "zero_row_env_expansion", temporary = TRUE
  )
  class(expansion_table) <- c("margin_zero_row_probe", class(expansion_table))
  expand_with_margins(
    expansion_table, .grouping = rollup(k), .id = "sid", .sort = "first"
  )
  limited <- head(dplyr::arrange(table, .data$v), 1L)
  expand_with_margins(
    limited, .grouping = grouping_sets(grouping_set(), grouping_set("k")),
    .margin_label = NULL, .id = "sid"
  )

  expect_identical(capture$rows, 0L)
})

# The Arrow inputs the two blocks below take come from
# `helper-arrow-shapes.R`.
test_that("no Arrow read happens while a Margin verb runs", {
  skip_if_suggest_absent("arrow")
  data <- arrow_input_data()
  absorbing <- absorbing_arrow_inputs(data)
  table <- absorbing$table

  # The mechanism, asserted before anything is concluded from it. Every
  # expectation below is a zero, so a counter that counted nothing would report
  # exactly what a package that reads nothing reports -- which is the shape
  # `AGENTS.md` rules out for every derived gate, and the shape this counter
  # had while it traced Arrow's methods.
  expect_gt(count_entry_point_invocations(dplyr::collect(table)), 0L)
  expect_gt(
    count_entry_point_invocations(
      arrow::as_arrow_table(multi_batch_arrow_reader())
    ),
    0L
  )

  # The same mechanism for the one entry counted by what it was applied to. Both
  # directions are asserted, because a subject test that answered `TRUE` for
  # everything and one that answered `FALSE` for everything would each leave the
  # zeroes below reading exactly as they do now. The negative control converts
  # what `grouping_selection_proxy()` converts, so the call it must not count is
  # one the package actually makes.
  expect_gt(count_entry_point_invocations(as.data.frame(table)), 0L)
  expect_identical(
    count_entry_point_invocations(as.data.frame(arrow::schema(table))),
    0L
  )
  expect_identical(count_entry_point_invocations(as.data.frame(data)), 0L)

  # A summary Arrow evaluates itself: the verb builds a query and returns it.
  expect_identical(
    count_entry_point_invocations(summarize_with_margins(
      table,
      total = sum(v),
      .grouping = rollup(k)
    )),
    0L
  )

  expect_identical(
    count_entry_point_invocations(summarize_with_margins(
      table, dplyr::across(c(s = v), sum), .grouping = rollup(k)
    )),
    0L
  )

  offset <- function() {
    warning("the caller is not pulling data into R", call. = FALSE)
    1
  }
  expect_identical(
    count_entry_point_invocations(suppressWarnings(summarize_with_margins(
      table, total = sum(v) + offset(), .grouping = rollup(k)
    ))),
    0L
  )

  expect_identical(
    count_entry_point_invocations(
      expand_with_margins(table, .grouping = rollup(k))
    ),
    0L
  )

  source <- dplyr::mutate(table, computed = v + 1)
  query <- NULL
  expect_identical(count_entry_point_invocations({
    query <- expand_with_margins(source, .grouping = rollup(k))
    invisible(utils::capture.output(dplyr::show_query(query)))
  }), 0L)
  expect_gt(count_entry_point_invocations(dplyr::collect(query)), 0L)

  expect_identical(
    count_entry_point_invocations(
      inspect_grouping(
        multi_batch_arrow_reader(),
        .grouping = rollup(k)
      )
    ),
    0L
  )

  # And the refusing path reads nothing, which is the criterion the refuse
  # disposition of #254 is held to. Over every input class that absorbs rather
  # than over the one: what raises the refusal before the read is a class check,
  # so a class it stopped recognising would be read by Arrow and caught only
  # afterwards by the guard -- a difference invisible in the condition the
  # caller receives, both arms raising the same refusal, and visible only here.
  # `try()` keeps the refusal from leaving before the count is read.
  for (shape in names(absorbing)) {
    expect_identical(
      count_entry_point_invocations(try(
        summarize_with_margins(
          absorbing[[shape]],
          joined = paste(s, collapse = ","),
          .grouping = rollup(k)
        ),
        silent = TRUE
      )),
      0L,
      info = shape
    )
  }
})

test_that("a caller warning does not hide a later Arrow absorption", {
  skip_if_suggest_absent("arrow")
  input <- arrow::Table$create(arrow_input_data())
  caller_cnd <- simpleWarning("the caller is not pulling data into R")
  offset <- function() {
    warning(caller_cnd)
    1
  }
  observed <- list()
  error <- NULL
  reads <- count_entry_point_invocations(withCallingHandlers(
    {
      error <- tryCatch(
        summarize_with_margins(
          input, total = sum(v) + offset(), joined = paste(s, collapse = ","),
          .grouping = rollup(k)
        ),
        error = identity
      )
    },
    warning = function(cnd) {
      observed[[length(observed) + 1L]] <<- cnd
      invokeRestart("muffleWarning")
    }
  ))

  expect_identical(reads, 0L)
  expect_identical(observed, list(caller_cnd))
  expect_s3_class(error, "marginplyr_error")
  expect_match(conditionMessage(error), "joined = paste(s, collapse = \",\")",
               fixed = TRUE)
})

# ADR 0025 promises the refusal before a row is read, and the handler that
# keeps it reads a warning rlang does not signal under `"quiet"` (#1918). The
# caller's option is the setting under which a read would otherwise happen.
test_that("an absorbed Arrow summary reads nothing under quiet verbosity", {
  skip_if_suggest_absent("arrow")
  absorbing <- absorbing_arrow_inputs(arrow_input_data())
  for (verbosity in c("quiet", "default", "verbose")) {
    withr::local_options(rlib_warning_verbosity = verbosity)
    for (shape in names(absorbing)) {
      info <- paste(verbosity, shape)
      error <- NULL
      reads <- count_entry_point_invocations({
        error <- tryCatch(
          suppressWarnings(summarize_with_margins(
            absorbing[[shape]], joined = paste(s, collapse = ","),
            total = sum(v), .grouping = rollup(k)
          )),
          error = identity
        )
      })
      expect_identical(reads, 0L, info = info)
      expect_s3_class(error, "marginplyr_error")
      text <- conditionMessage(error)
      expect_match(text, "joined = paste(s, collapse = \",\")", fixed = TRUE,
                   info = info)
      expect_false(grepl("total = sum(v)", text, fixed = TRUE), info = info)
      expect_identical(getOption("rlib_warning_verbosity"), verbosity)
    }
  }
})

test_that("an absorbed Arrow label mutation reads nothing under quiet", {
  skip_if_suggest_absent("arrow")
  absorbing <- absorbing_arrow_inputs(data.frame(.data = "x", b = "y"))
  local_untranslated_arrow_cast()
  for (verbosity in c("quiet", "default")) {
    withr::local_options(rlib_warning_verbosity = verbosity)
    for (shape in names(absorbing)) {
      for (summary in c(FALSE, TRUE)) {
        info <- paste(verbosity, shape, summary)
        error <- NULL
        reads <- count_entry_point_invocations({
          error <- tryCatch(
            suppressWarnings(if (summary) {
              summarize_with_margins(
                absorbing[[shape]], n = dplyr::n(),
                .grouping = grouping_set(dplyr::all_of(c(".data", "b")))
              )
            } else {
              expand_with_margins(
                absorbing[[shape]],
                .grouping = grouping_set(dplyr::all_of(c(".data", "b")))
              )
            }),
            error = identity
          )
        })
        expect_identical(reads, 0L, info = info)
        expect_s3_class(error, "marginplyr_error")
        expect_match(conditionMessage(error), "Margin label transformation",
                     fixed = TRUE, info = info)
        expect_identical(getOption("rlib_warning_verbosity"), verbosity)
      }
    }
  }
})

# The fifth Arrow shape and the query over it, which the loop above cannot
# reach: a `Dataset` does not absorb, so appending it to a list named for
# absorption would make that name and its comment false (#302).
#
# The zero is the same and the claim is not. Arrow refuses the expression at
# query-build time, so marginplyr's handler never fires and what holds the zero
# is Arrow refusing before it scans -- a claim about a shape whose rows need
# not be in this process's memory, which is the distinction ADR 0020's
# amendment draws a `Table` against.
#
# The drift this sees is that refusal moving to after a scan: same
# `arrow_not_supported` class, same text, raised later. The refusal test in
# `test-grouping-backends.R` asserts the condition and passes unchanged through
# such a move, and so does the block asserting Arrow still absorbs, which takes
# a `Table`. Nothing else in the suite is positioned to see it.
#
# The bound, which the zero does not state on its own: every reading here is an
# R-level entry point, so a scan Arrow performs without pulling into R reaches
# none of them and goes uncounted. What makes the assertion worth having anyway
# is that Arrow's existing mechanism for evaluating what it cannot translate is
# a fallback into R -- measured on arrow 25.0.1, an absorbed summary on a
# `Table` counts 1 through it -- so a release extending that fallback to
# Datasets, the likely form of the move, is counted.
test_that("no Arrow Dataset read happens while a Margin verb runs", {
  skip_if_suggest_absent("arrow")
  # What a `Dataset` may be behind is not what is asserted here; that it is
  # told apart from a `Table` is, and the class is what tells it apart.
  refusing <- refusing_arrow_inputs(arrow_input_data())
  dataset <- refusing$dataset
  query <- refusing$query

  # The mechanism on this shape, asserted before anything is concluded from it,
  # for the reason the readings above assert it on a `Table`: those controls
  # were measured against a different class, and a counter blind to this one
  # would report exactly what a shape that was not read reports.
  expect_gt(count_entry_point_invocations(dplyr::collect(dataset)), 0L)
  expect_gt(count_entry_point_invocations(dplyr::collect(query)), 0L)

  for (shape in names(refusing)) {
    expect_identical(
      count_entry_point_invocations(try(
        summarize_with_margins(
          refusing[[shape]],
          joined = paste(s, collapse = ","),
          .grouping = rollup(k)
        ),
        silent = TRUE
      )),
      0L,
      info = shape
    )
  }
})

# The conversion path the catalog's `tibble::as_tibble` entry exists for, and
# the backend that takes it.
#
# The two deprecated spellings are asserted because one entry covering all three
# is the reason there is one entry: both delegate to the generic from inside
# tibble's own namespace, so the caller's spelling does not decide whether the
# traced binding is reached.
test_that("a dtplyr materialization through the as_tibble family is counted", {
  skip_if_suggest_absent("dtplyr")
  data <- data.frame(
    k = c("E", "E", "W"),
    v = c(1, 2, 3),
    stringsAsFactors = FALSE
  )

  expect_gt(
    count_entry_point_invocations(
      tibble::as_tibble(dtplyr::lazy_dt(data))
    ),
    0L
  )
  expect_gt(
    count_entry_point_invocations(
      dplyr::as_tibble(dtplyr::lazy_dt(data))
    ),
    0L
  )
  expect_gt(
    count_entry_point_invocations(
      suppressWarnings(tibble::as.tibble(dtplyr::lazy_dt(data)))
    ),
    0L
  )
  expect_gt(
    count_entry_point_invocations(
      suppressWarnings(tibble::as_data_frame(dtplyr::lazy_dt(data)))
    ),
    0L
  )

  # The other direction, for the reason the `as.data.frame` controls give
  # above: a subject test answering `TRUE` for everything leaves every zero in
  # this file reading exactly as it does now.
  expect_identical(
    count_entry_point_invocations(tibble::as_tibble(data)),
    0L
  )
})

# A raw key is collected before nesting and a character key after the deferred
# fold (#1883); the counter sees the two reads alike.
test_that("dtplyr nest_by_with_margins() reads a raw-keyed step as any other", {
  skip_if_suggest_absent("dtplyr")
  data <- data.frame(
    k = c("E", "E", "W"),
    z = as.raw(c(1, 1, 2)),
    v = c(1, 2, 3),
    stringsAsFactors = FALSE
  )
  raw <- count_entry_point_invocations(
    nest_by_with_margins(dtplyr::lazy_dt(data), .grouping = rollup(z))
  )
  expect_gt(raw, 0L)
  expect_identical(
    raw,
    count_entry_point_invocations(
      nest_by_with_margins(dtplyr::lazy_dt(data), .grouping = rollup(k))
    )
  )
})

test_that("inspection of a Mutable step invokes no execution entry point", {
  skip_if_suggest_absent("dtplyr")
  data <- data.table::data.table(
    region = c("East", "West"),
    value = c(1, 2)
  )
  root <- dtplyr::lazy_dt(data, immutable = FALSE)
  inputs <- list(root = root, derived = dplyr::select(root, region, value))
  specifications <- list(
    named = rollup(region),
    typed = rollup(where(is.character))
  )

  # The positive control is the same backend and input root as the zeroes, so a
  # counter blind to dtplyr materialization cannot make inspection look clean.
  expect_gt(count_entry_point_invocations(tibble::as_tibble(root)), 0L)
  for (shape in names(inputs)) {
    for (selection in names(specifications)) {
      expect_identical(
        count_entry_point_invocations(inspect_grouping(
          inputs[[shape]],
          .grouping = specifications[[selection]]
        )),
        0L,
        info = paste(shape, selection)
      )
    }
  }
})

test_that("an attached execution entry point is counted", {
  skip_if_suggest_absent("dtplyr")
  data <- data.frame(k = c("E", "E", "W"), v = c(1, 2, 3))
  was_attached <- "package:dplyr" %in% search()
  if (!was_attached) {
    suppressPackageStartupMessages(library("dplyr", character.only = TRUE))
    on.exit(detach("package:dplyr", unload = FALSE), add = TRUE)
  }

  # This asserts below the public-verb seam because a namespace-only trace
  # reports a false-clean zero while this attached re-export materializes its
  # input.
  expect_gt(
    count_entry_point_invocations(as_tibble(dtplyr::lazy_dt(data))),
    0L
  )
})

test_that("an execution entry point in a subject argument is counted", {
  skip_if_suggest_absent("dtplyr")
  data <- data.frame(k = c("E", "E", "W"), v = c(1, 2, 3))

  # This asserts below the public-verb seam because the outer subject test can
  # hide the inner materialization and leave the counter at a false-clean zero.
  expect_gt(
    count_entry_point_invocations(
      as.data.frame(tibble::as_tibble(dtplyr::lazy_dt(data)))
    ),
    0L
  )
})

test_that("backend kinds granted the collect_selection_proxy capability", {
  ns <- asNamespace("marginplyr")
  enabled_expr <- find_local_assignment(
    get("backend_capabilities", envir = ns),
    "enabled"
  )
  enabled <- eval(enabled_expr, envir = baseenv())

  kinds_with_proxy <- sort(names(enabled)[
    vapply(enabled, function(capabilities) {
      "collect_selection_proxy" %in% capabilities
    }, logical(1))
  ])

  expect_snapshot(kinds_with_proxy)
})

test_that("partition expansion and inspection read no source rows", {
  skip_if_suggest_absent("arrow")
  fixture <- arrow_partition_fixture(c(2L, 1L, 1L), 1:3)
  on.exit(unlink(fixture$path, recursive = TRUE))
  expect_gt(count_entry_point_invocations(dplyr::collect(fixture$source)), 0L)
  for (sort in c("none", "first", "last")) {
    expect_identical(count_entry_point_invocations(expand_with_margins(
      fixture$source, .grouping = rollup(p), .id = "occurrence",
      .sort = sort, .margin_label = NULL
    )), 0L)
    expect_identical(count_entry_point_invocations(expand_with_margins(
      fixture$source, .grouping = rollup(p), .sort = sort,
      .margin_label = "Total"
    )), 0L)
  }
  expect_identical(count_entry_point_invocations(inspect_grouping(
    fixture$source, .grouping = rollup(p)
  )), 0L)
  expect_identical(tools::md5sum(fixture$files), fixture$hashes)
})

test_that("hidden partition expansion reads no source rows", {
  skip_if_suggest_absent("arrow")
  fixture <- arrow_hidden_partition_fixture(c(
    "sid", "..marginplyr_arrow_dimension_1", "..marginplyr_arrow_id_1",
    "..marginplyr_sort_1"
  ))
  on.exit(unlink(fixture$path, recursive = TRUE))
  expect_gt(count_entry_point_invocations(dplyr::collect(fixture$source)), 0L)
  expect_identical(count_entry_point_invocations({
    for (sort in c("none", "first", "last")) {
      for (id in list(NULL, "sid", "..1")) {
        expand_with_margins(
          fixture$source, .grouping = rollup(g), .id = id,
          .sort = sort, .margin_label = NULL
        )
      }
    }
  }), 0L)
})

test_that("fixed-size-list expansion and inspection read no source rows", {
  skip_if_suggest_absent("arrow")
  type <- arrow::fixed_size_list_of(arrow::int32(), 2L)
  for (values in list(list(1:2, 3:4), list())) {
    source <- arrow::Table$create(
      g = arrow::Array$create(values, type = type)
    )
    expect_gt(count_entry_point_invocations(dplyr::collect(source)), 0L)
    for (label in list(NULL, NA_character_)) {
      for (grouping in list(grouping_set(g), rollup(g))) {
        expect_identical(count_entry_point_invocations(expand_with_margins(
          source, .grouping = grouping, .margin_label = label,
          .id = "occurrence"
        )), 0L)
      }
    }
    expect_identical(count_entry_point_invocations(inspect_grouping(
      source, .grouping = grouping_set(where(is.list))
    )), 0L)
  }
})

test_that("dictionary Margin preparation and inspection read no source rows", {
  skip_if_suggest_absent("arrow")
  for (values in arrow_dictionary_values()) {
    for (empty in c(FALSE, TRUE)) {
      for (source in arrow_dictionary_sources(values, empty)) {
        expect_gt(count_entry_point_invocations(suppressWarnings(
          dplyr::collect(source)
        )), 0L)
        reads <- count_entry_point_invocations(suppressWarnings({
          for (label in list(NULL, NA_character_, "Total")) {
            for (grouping in list(grouping_set(g), rollup(g))) {
              expand_with_margins(
                source, .grouping = grouping, .margin_label = label,
                .id = "occurrence"
              )
              summarize_with_margins(
                source, n = dplyr::n(), .grouping = grouping,
                .margin_label = label, .id = "occurrence"
              )
            }
          }
          inspect_grouping(source, .grouping = rollup(where(is.factor)))
        }))
        expect_identical(reads, 0L)
      }
    }
  }
})

test_that("re-expanding Arrow Margin results reads no source rows", {
  skip_if_suggest_absent("arrow")
  path <- tempfile(fileext = ".parquet")
  on.exit(unlink(path))
  for (empty in c(FALSE, TRUE)) {
    for (source in arrow_reexpansion_sources(path, empty)) {
      expect_gt(count_entry_point_invocations(dplyr::collect(source)), 0L)
      reads <- count_entry_point_invocations({
        for (summary in c(FALSE, TRUE)) {
          for (first_sort in c("none", "first", "last")) {
            for (id in list(NULL, "first")) {
              first <- arrow_reexpansion_first(source, summary, first_sort, id)
              for (sort in c("none", "first", "last")) {
                query <- expand_with_margins(
                  first, .grouping = rollup(h), .margin_label = NULL,
                  .id = "second", .sort = sort
                )
                expect_s3_class(query, "arrow_dplyr_query")
              }
            }
          }
        }
      })
      expect_identical(reads, 0L)
    }
  }
})

test_that("ordering numeric dictionary fixed keys reads no source rows", {
  skip_if_suggest_absent("arrow")
  values <- c(9L, 10L, -2L, 2L, NA_integer_)
  for (source in arrow_dictionary_sources(values, FALSE)) {
    expect_gt(count_entry_point_invocations(suppressWarnings(
      dplyr::collect(source)
    )), 0L)
    for (sort in c("first", "last")) {
      expect_identical(count_entry_point_invocations(suppressWarnings(
        expand_with_margins(source, .by = g, .sort = sort)
      )), 0L)
      expect_identical(count_entry_point_invocations(suppressWarnings(
        summarize_with_margins(
          source, row_id = sum(row_id), .by = g, .sort = sort
        )
      )), 0L)
    }
  }
})

check_special_sql_reads <- function(source, portable = FALSE) {
  build <- function(special) {
    for (sort in c("none", "first", "last")) {
      for (plan in list(NULL, rollup(tidyselect::all_of("g")))) {
        for (role in c("output", "identifier")) {
          for (name in c(".", ".da", ".dat", "..0", "..00", "..01", "..-1")) {
            output <- if (special && role == "output") name else "amount"
            id <- if (role == "identifier") {
              if (special) name else "sid"
            } else {
              if (portable) "sid" else NULL
            }
            query <- summarize_with_margins(
              source, !!output := sum(.data$v, na.rm = TRUE), .grouping = plan,
              .id = id, .sort = sort,
              .duplicates = if (portable) "keep" else "drop"
            )
            dbplyr::sql_render(query)
          }
        }
      }
    }
  }
  control <- count_entry_point_invocations(build(FALSE))
  if (inherits(dbplyr::remote_con(source), "SQLiteConnection")) {
    expect_identical(control, 0L)
  }
  # DuckDB retains only its ordinary zero-row metadata read (ADR 0020).
  expect_identical(count_entry_point_invocations(build(TRUE)), control)
}

test_that("SQLite special summary outputs add no construction read", {
  skip_if_suggest_absent("RSQLite", "DBI")
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  source <- dplyr::copy_to(con, data.frame(g = "a", v = 1))
  check_special_sql_reads(source)
})

test_that("DuckDB special summary outputs add no construction read", {
  skip_if_suggest_absent("duckdb", "DBI")
  con <- duckdb_test_connection()
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  source <- dplyr::copy_to(con, data.frame(g = "a", v = 1))
  check_special_sql_reads(source)
  check_special_sql_reads(source, portable = TRUE)
})

test_that("DuckDB structured missing labels keep the typed metadata budget", {
  skip_if_suggest_absent("duckdb", "DBI")
  con <- duckdb_test_connection(array = "matrix")
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  rlang::local_options(marginplyr.audit_sql = TRUE)
  # Catalog acquisition reads system metadata, independently of the input's
  # sole zero-row typed snapshot (ADR 0020, relation-resolution amendment).
  catalog <- count_entry_point_invocations(DBI::dbGetQuery(
    con, "SELECT schema_name FROM system.main.duckdb_tables()"
  ))
  expect_gt(catalog, 0L)
  for (expr in c("struct_pack(x := v)", "CAST([v, v + 1] AS INTEGER[2])")) {
    source <- dplyr::tbl(con, dbplyr::sql(paste(
      "SELECT", expr, "AS g FROM (VALUES (1), (2)) t(v)"
    )))
    # Backend instrumentation observes construction reads, per ADR 0020.
    metadata <- count_entry_point_invocations(
      dplyr::collect(utils::head(source, n = 0L))
    )
    expect_gt(metadata, 0L)
    for (label in list(NULL, NA_character_)) {
      expect_identical(count_entry_point_invocations({
        query <- summarize_with_margins(
          source, rows = dplyr::n(), .grouping = rollup(g),
          .margin_label = label, .id = "sid", .duplicates = "keep"
        )
        dbplyr::sql_render(query)
      }), catalog + metadata)
      internal <- last_sent_queries(FALSE, TRUE)
      expect_identical(
        internal$purpose, c("relation_catalog", "selection_proxy")
      )
      expect_identical(internal$status, c("returned", "returned"))
      expect_identical(count_entry_point_invocations({
        query <- expand_with_margins(
          source, .grouping = rollup(g), .margin_label = label,
          .id = "sid", .sort = "first"
        )
        dbplyr::sql_render(query)
      }), catalog + metadata)
      internal <- last_sent_queries(FALSE, TRUE)
      expect_identical(
        internal$purpose, c("relation_catalog", "selection_proxy")
      )
      expect_identical(internal$status, c("returned", "returned"))
    }
  }
})

test_that("Arrow STRUCT missing labels construct without reading input", {
  skip_if_suggest_absent("arrow")
  type <- arrow::struct(x = arrow::int16(), y = arrow::utf8())
  table <- arrow::Table$create(
    g = arrow::Array$create(data.frame(x = 1L, y = "a"), type = type)
  )
  dataset <- arrow::InMemoryDataset$create(table)
  inputs <- list(
    table, arrow::as_record_batch(table), dataset,
    dplyr::select(table, dplyr::everything()),
    dplyr::select(dataset, dplyr::everything())
  )
  # Backend instrumentation observes both the read bound (ADR 0020) and
  # the input schema snapshot (ADR 0002). The output also carries `sid`,
  # so its sorting schema read is distinguishable from the input's `g` alone.
  expect_gt(count_entry_point_invocations(dplyr::collect(table)), 0L)
  schema_reads <- 0L
  infer_schema <- getFromNamespace("infer_schema", "arrow")
  testthat::local_mocked_bindings(
    infer_schema = function(x) {
      if (identical(names(x), "g")) {
        schema_reads <<- schema_reads + 1L
      }
      infer_schema(x)
    },
    .package = "arrow"
  )
  for (source in inputs) {
    for (label in list(NULL, NA_character_)) {
      schema_reads <- 0L
      expect_identical(count_entry_point_invocations(expand_with_margins(
        source, .grouping = rollup(g), .margin_label = label,
        .id = "sid", .sort = "last"
      )), 0L)
      expect_identical(schema_reads, 1L)
    }
  }
})

test_that("Arrow dot-dot expansion identifiers cause no construction reads", {
  skip_if_suggest_absent("arrow")
  for (empty in c(FALSE, TRUE)) {
    data <- data.frame(g = c("b", "a"), value = 1:2)
    if (empty) data <- data[FALSE, , drop = FALSE]
    source <- arrow::arrow_table(data)
    expect_gt(count_entry_point_invocations(dplyr::collect(source)), 0L)
    reads <- count_entry_point_invocations({
      for (name in c("...", "..1", "..42")) {
        for (spec in list(NULL, grouping_set(g), rollup(g))) {
          for (label in list(NULL, "Total")) {
            for (sort in c("none", "first", "last")) {
              query <- expand_with_margins(
                source, .grouping = spec, .margin_label = label,
                .id = name, .sort = sort
              )
              expect_s3_class(query, "arrow_dplyr_query")
            }
          }
        }
      }
    })
    expect_identical(reads, 0L)
  }
})

test_that("arranged Arrow summaries read no source rows", {
  skip_if_suggest_absent("arrow")
  path <- tempfile(fileext = ".parquet")
  on.exit(unlink(path))
  for (source in arrow_reexpansion_sources(path)) {
    arranged <- dplyr::arrange(source, dplyr::desc(g))
    expect_gt(count_entry_point_invocations(dplyr::collect(arranged)), 0L)
    reads <- count_entry_point_invocations({
      for (sort in c("none", "first", "last")) {
        summarize_with_margins(
          arranged, total = sum(payload), .by = g, .sort = sort
        )
        for (grouping in list(grouping_set(g), rollup(g))) {
          summarize_with_margins(
            arranged, total = sum(payload), .grouping = grouping, .sort = sort
          )
        }
      }
    })
    expect_identical(reads, 0L)
  }
})

test_that("narrow Dataset expansion reads no source rows", {
  skip_if_suggest_absent("arrow")
  partitions <- c("sid", "..marginplyr_arrow_dimension_1",
                  "..marginplyr_arrow_id_1", "..marginplyr_sort_1")
  fixture <- arrow_hidden_partition_fixture(partitions)
  on.exit(unlink(fixture$path, recursive = TRUE))
  for (source in arrow_narrow_partition_sources(fixture, partitions)) {
    expect_gt(count_entry_point_invocations(dplyr::collect(source)), 0L)
    reads <- count_entry_point_invocations({
      for (sort in c("none", "first", "last")) {
        for (id in list(NULL, "sid", "..1")) {
          expand_with_margins(
            source, .grouping = rollup(g), .margin_label = NULL,
            .id = id, .sort = sort
          )
        }
      }
    })
    expect_identical(reads, 0L)
  }
})

test_that("DuckDB .env expansion and index validation add no reads", {
  skip_if_suggest_absent("duckdb", "DBI")
  con <- duckdb_test_connection()
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  source <- dplyr::copy_to(
    con, data.frame(g = c("a", "b"), v = c(1L, 2L), .env = c("x", "y"))
  )
  ordinary <- dplyr::select(source, tidyselect::all_of(c("g", "v")))
  # ADR 0020 permits the existing zero-row type read.
  baseline <- count_entry_point_invocations(
    expand_with_margins(ordinary, .grouping = rollup(g), .margin_label = NULL)
  )
  expect_gt(baseline, 0L)
  for (empty in c(FALSE, TRUE)) {
    input <- if (empty) dplyr::filter(source, FALSE) else source
    without_env <- dplyr::select(input, tidyselect::all_of(c("g", "v")))
    for (role in c("payload", "dimension", "fixed", "identifier")) {
      expect_identical(count_entry_point_invocations({
        query <- switch(role,
          payload = expand_with_margins(
            input, .grouping = rollup(g), .margin_label = NULL
          ),
          dimension = expand_with_margins(
            input, .grouping = rollup(tidyselect::all_of(".env")),
            .margin_label = NULL
          ),
          fixed = expand_with_margins(
            input, .by = tidyselect::all_of(".env"), .grouping = rollup(g),
            .margin_label = NULL
          ),
          identifier = expand_with_margins(
            without_env, .grouping = rollup(g), .margin_label = NULL,
            .id = ".env"
          )
        )
        query <- dplyr::arrange(dplyr::group_by(query, .data$g), .data$v)
        dbplyr::sql_render(query)
      }), baseline)
      for (arg in c("indexes", "unique_indexes")) {
        args <- list(x = query)
        args[[arg]] <- list("absent_column")
        # compute() counts once; its local validation executes nothing.
        expect_identical(count_entry_point_invocations(
          expect_error(do.call(dplyr::compute, args), "absent_column")
        ), 1L)
      }
    }
  }
})

test_that("caller-qualified Grouping selections add no lazy-input reads", {
  skip_if_suggest_absent("duckdb", "DBI")
  con <- duckdb_test_connection()
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  data <- data.frame(region = c("east", "west"), amount = 1:2)
  source <- dplyr::copy_to(con, data)
  reads <- 0L
  typed_selection <- function(...) {
    proxy <- tidyselect::peek_data()
    names(proxy)[vapply(proxy, is.character, logical(1))]
  }
  typed_operator <- function(package, name) typed_selection
  choose <- function(...) {
    reads <<- reads + 1L
    if (reads == 1L) "amount" else "region"
  }
  for (verb in list(inspect_grouping, expand_with_margins)) {
    baseline <- count_entry_point_invocations(verb(
      source, .by = where(is.character),
      .grouping = grouping_sets(amount, grouping_set())
    ))
    expect_gt(baseline, 0L)
    for (operator in c("::", ":::")) {
      typed_env <- rlang::env(rlang::current_env())
      retained_env <- rlang::env(rlang::current_env())
      assign(operator, typed_operator, typed_env)
      assign(operator, function(package, name) choose, retained_env)
      fixed <- rlang::new_quosure(rlang::call2(
        rlang::call2(operator, quote(dplyr), quote(all_of)), "amount"
      ), typed_env)
      nested <- rlang::new_quosure(rlang::call2(
        rlang::call2(operator, quote(marginplyr), quote(rollup))
      ), retained_env)
      reads <- 0L
      expect_identical(count_entry_point_invocations({
        actual <- verb(source, .by = !!fixed,
                       .grouping = grouping_sets(!!nested, grouping_set()))
      }), baseline)
      expect_identical(reads, 1L)
      if (identical(verb, inspect_grouping)) {
        expect_identical(actual$fixed, rep("(region)", 2L))
        expect_identical(actual$included, c("(amount)", "()"))
      } else {
        expect_s3_class(actual, "tbl_lazy")
      }
    }
  }
})

test_that("Directory partition isolation reads no source rows", {
  skip_if_suggest_absent("arrow")
  partitions <- c("sid", "..marginplyr_arrow_dimension_1",
                  "..marginplyr_arrow_id_1", "..marginplyr_sort_1",
                  "..marginplyr_arrow_boundary_1")
  fixture <- arrow_directory_fixture(partitions)
  on.exit(unlink(fixture$path, recursive = TRUE))
  for (source in fixture$sources) {
    expect_gt(count_entry_point_invocations(dplyr::collect(source)), 0L)
    reads <- count_entry_point_invocations({
      for (sort in c("none", "first", "last")) {
        for (id in list(NULL, "sid", "..1")) {
          expand_with_margins(
            source, .grouping = rollup(g), .margin_label = NULL,
            .id = id, .sort = sort
          )
        }
      }
    })
    expect_identical(reads, 0L)
  }
})
