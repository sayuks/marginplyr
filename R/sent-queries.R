# The latest outer call's state. Nested states live only in their call frames.
sent_queries <- new.env(parent = emptyenv())

# The values the local slot `name` holds in live package frames, outermost
# first. Only package frames own a slot; an identically named caller promise
# must not be inspected or forced. No calling frame is retained in the record.
live_sent_query_slots <- function(name) {
  frames <- sys.frames()
  namespace <- environment(live_sent_query_slots)
  slots <- list()
  for (index in seq_along(frames)) {
    fn <- sys.function(index)
    if (is.function(fn) && identical(environment(fn), namespace)) {
      slot <- get0(name, envir = frames[[index]], inherits = FALSE)
      if (!is.null(slot)) {
        slots[[length(slots) + 1L]] <- slot
      }
    }
  }
  slots
}

# Finds the innermost tracked call whose recording lifetime has begun.
active_sent_query_scope <- function() {
  scopes <- Filter(is.environment, live_sent_query_slots("sent_query_scope"))
  if (length(scopes) > 0L) scopes[[length(scopes)]]
}

# Returns the active call's state, or the latest outer call's after unwinding.
current_sent_query_scope <- function() {
  scope <- active_sent_query_scope()
  if (is.null(scope)) sent_queries$latest else scope
}

# Starts a complete record for the entry point's local recording slot. Entry
# points force `.data` first. Only an outer call replaces the retained record;
# nested ownership ends with its frame, without interruptible exit cleanup.
reset_sent_queries <- function() {
  scope <- new.env(parent = emptyenv())
  scope$audited <- identical(getOption("marginplyr.audit_sql"), TRUE)
  scope$is_sql <- FALSE
  scope$record <- new.env(parent = emptyenv())
  scope$record$rows <- dplyr::tibble(
    purpose = character(), sql = character(), source = character(),
    status = character(), conditions = list()
  )
  if (is.null(active_sent_query_scope())) {
    sent_queries$latest <- scope
  }
  scope
}

# Remembers whether this call's input is a SQL backend, reading the one field
# `grouping_backend()` computes for that. The caller holds the backend of the
# input the reset above was made for.
remember_sent_query_backend <- function(backend) {
  stopifnot(inherits(backend, "marginplyr_backend"))
  scope <- current_sent_query_scope()
  scope$is_sql <- isTRUE(backend$is_sql)
  invisible(NULL)
}

# An empty condition summary with the same column types as populated summaries.
empty_sent_query_conditions <- function() {
  dplyr::tibble(
    classes = list(), message = character(), phase = character(),
    handling = character()
  )
}

# A scalar diagnostic without attributes. Formatting belongs to the condition's
# class; a failing formatter falls back to its stored message without escaping
# into the backend operation or delivering its own conditions to the caller.
# R's time limit, raised while it formats, is re-signalled instead.
sent_query_condition_message <- function(cnd) {
  fallback <- if (is.list(cnd)) .subset2(cnd, "message") else NULL
  if (!is.character(fallback) || length(fallback) != 1L) {
    fallback <- NA_character_
  }
  text <- withRestarts(
    tryCatch(
      withCallingHandlers(
        conditionMessage(cnd),
        warning = function(cnd) invokeRestart("muffleWarning"),
        message = function(cnd) invokeRestart("muffleMessage"),
        condition = function(cnd) {
          if (!inherits(cnd, c("error", "interrupt"))) {
            invokeRestart("sent_query_format_unavailable")
          }
        }
      ),
      error = function(cnd) unless_time_limit(cnd, fallback)
    ),
    # Bare signals use these local exits rather than a caller's restarts.
    muffleWarning = function() fallback,
    muffleMessage = function() fallback,
    sent_query_format_unavailable = function() fallback
  )
  if (!is.character(text) || length(text) != 1L) {
    text <- fallback
  }
  attributes(text) <- NULL
  text
}

# Appends only text and classes to the owning row. `entry` identifies that row
# independently of whichever nested call currently owns the public record.
record_sent_query_condition <- function(entry, cnd, phase, handling) {
  text <- sent_query_condition_message(cnd)
  classes <- class(cnd)
  attributes(classes) <- NULL
  rows <- entry$record$rows
  rows$conditions[[entry$index]] <- dplyr::bind_rows(
    rows$conditions[[entry$index]],
    dplyr::tibble(
      classes = list(classes), message = text,
      phase = phase, handling = handling
    )
  )
  entry$record$rows <- rows
  invisible(NULL)
}

# Renders an audited row without consuming rlang message- or warning-frequency
# state or lifecycle state. Diagnostic warnings, messages and severity-free
# conditions stay local; the real operation owns delivery and warning
# conversion under caller settings.
render_sent_query_sql <- function(query, entry) {
  # The exit handler restoring the options belongs to `render()`, so it runs
  # inside the one suspension below and a pending cancellation is delivered
  # only after every option is restored (`design/architecture.md`, *Exit
  # actions and interrupt suspension*).
  render <- function() {
    old <- options(
      rlib_warning_verbosity = "quiet", lifecycle_verbosity = "quiet",
      rlib_message_verbosity = "quiet"
    )
    on.exit(options(old), add = TRUE)
    withRestarts(
      withCallingHandlers(
        as.character(dbplyr::sql_render(query)),
        condition = function(cnd) {
          if (inherits(cnd, "marginplyr_render_refusal")) {
            # record_sent_query() removes the row and raises the refusal.
            NULL
          } else if (inherits(cnd, "interrupt")) {
            record_sent_query_condition(entry, cnd, "render", "propagated")
          } else if (inherits(cnd, "warning")) {
            record_sent_query_condition(entry, cnd, "render", "suppressed")
            invokeRestart("muffleWarning")
          } else if (is_time_limit_error(cnd)) {
            record_sent_query_condition(entry, cnd, "render", "propagated")
          } else if (inherits(cnd, "error")) {
            record_sent_query_condition(entry, cnd, "render", "handled")
            invokeRestart("sent_query_render_unavailable")
          } else if (inherits(cnd, "message")) {
            invokeRestart("muffleMessage")
          } else {
            invokeRestart("sent_query_render_unavailable")
          }
        }
      ),
      sent_query_render_unavailable = function() NA_character_,
      # Bare signals end only this render, never a caller's condition handler.
      muffleWarning = function() NA_character_,
      muffleMessage = function() NA_character_
    )
  }
  # The error branch above would keep a time limit local (#1796); suspended
  # for the reason `probe_share_dialect_answer()` suspends its question.
  suspendInterrupts(render())
}

# Prepares a lazy query or literal row and returns its private update handle.
# A site needs neither a backend nor an audit check: inactive/non-SQL calls
# return NULL. A refused render retains a prepared row with missing SQL, unless
# the refusal is a `marginplyr_render_refusal` the call raises.
record_sent_query <- function(purpose, query) {
  stopifnot(rlang::is_string(purpose))
  scope <- current_sent_query_scope()
  if (!isTRUE(scope$audited) || !isTRUE(scope$is_sql)) {
    return(invisible(NULL))
  }
  record <- scope$record
  literal <- inherits(query, "sql")
  record$rows <- dplyr::bind_rows(record$rows, dplyr::tibble(
    purpose = purpose, sql = NA_character_,
    source = if (literal) "literal" else "render", status = "prepared",
    conditions = list(empty_sent_query_conditions())
  ))
  entry <- list(record = record, index = nrow(record$rows))
  sql <- if (literal) {
    as.character(query)
  } else {
    tryCatch(
      render_sent_query_sql(query, entry),
      # A statement its own render refuses is never sent, so it takes no row.
      marginplyr_render_refusal = function(cnd) {
        record$rows <- record$rows[-entry$index, ]
        stop(cnd)
      }
    )
  }
  stopifnot(is.character(sql), length(sql) == 1L)
  # A query the render itself sent, such as the DuckDB catalog read, precedes
  # this one in the order sent.
  last <- nrow(record$rows)
  if (last > entry$index) {
    order <- c(setdiff(seq_len(last), entry$index), entry$index)
    record$rows <- record$rows[order, ]
    entry$index <- last
  }
  record$rows$sql[[entry$index]] <- sql
  invisible(entry)
}

# Runs `reset` when any supplied operation frame returns normally. The caller
# supplies every frame above its owned boundary: recovery can unwind the
# signaller before a restart returns. Existing exit actions run first.
observe_sent_query_resumption <- function(frames, reset) {
  marker <- new.env(parent = emptyenv())
  action <- substitute(
    base::on.exit({
      if (!base::identical(base::returnValue(marker), marker)) reset()
    }, add = TRUE),
    list(marker = marker, reset = reset)
  )
  for (frame in frames) {
    # Bare evaluation attaches the exit action to this frame, not an eval frame.
    rlang::eval_bare(action, frame)
  }
  invisible(NULL)
}

# The record's rows as a reader sees them. A row is `"invoking"` only while
# the `with_sent_query()` frame holding its entry is live; one whose frame
# unwound without storing an outcome reads `"unknown"`. The stored rows are
# left as they are.
sent_query_rows <- function(record) {
  rows <- record$rows
  live <- integer()
  for (entry in live_sent_query_slots("sent_query_invocation")) {
    if (identical(entry$record, record)) {
      live <- c(live, entry$index)
    }
  }
  unwound <- rows$status == "invoking" & !seq_len(nrow(rows)) %in% live
  rows$status[unwound] <- "unknown"
  rows
}

# Observes one owned backend operation without catching or rethrowing it.
# `expr` is the backend call alone; its existing suppression/catch surrounds
# this seam and supplies the handling known there. Error handling can be a
# function of the observed error. Nonlocal unwinding without an observed
# error/interrupt leaves completion unknown.
with_sent_query <- function(purpose, query, expr,
                            error_handling = "propagated",
                            warning_handling = "propagated") {
  entry <- record_sent_query(purpose, query)
  if (is.null(entry)) {
    return(force(expr))
  }
  status <- "unknown"
  pending_interrupt <- NULL
  # Arm finalization before publishing an invocation. A cancellation pending
  # when this frame exits can leave before the store begins (ADR 0037,
  # amendment for #1871).
  on.exit(suspendInterrupts({
    entry$record$rows$status[[entry$index]] <- status
  }), add = TRUE)
  # The entry is read from this live frame by sent_query_rows().
  sent_query_invocation <- entry # nolint: object_usage_linter.
  entry$record$rows$status[[entry$index]] <- "invoking"
  value <- withCallingHandlers(
    force(expr),
    condition = function(cnd) {
      # Probe suppression precedes its error catch when a warning can be
      # muffled, including one that also inherits from error.
      if (inherits(cnd, "warning") &&
            identical(warning_handling, "suppressed") &&
            !is.null(findRestart("muffleWarning"))) {
        handling <- "suppressed"
      } else if (inherits(cnd, "error")) {
        handling <- if (is.function(error_handling)) {
          error_handling(cnd)
        } else {
          error_handling
        }
        status <<- "errored"
        pending_interrupt <<- NULL
      } else if (inherits(cnd, "interrupt")) {
        handling <- "propagated"
        status <<- "interrupted"
        observation <- new.env(parent = emptyenv())
        pending_interrupt <<- observation
        frames <- sys.frames()
        owner <- which(vapply(frames, identical, logical(1),
                              parent.env(environment())))
        observe_sent_query_resumption(
          frames[seq.int(owner + 1L, length(frames) - 1L)],
          function() {
            if (identical(pending_interrupt, observation)) status <<- "unknown"
          }
        )
      } else if (inherits(cnd, "warning")) {
        handling <- "propagated"
      } else {
        return(NULL)
      }
      record_sent_query_condition(entry, cnd, "invocation", handling)
    }
  )
  status <- "returned"
  value
}

# The first of the four answers below refers to the list of calls the
# description names rather than repeating it, so the page holds one enumeration
# and the two cannot disagree (ADR 0027, *one page states the contract and two
# point at it*). `test-documentation.R` holds that list to the entry points the
# code has.

#' Inspect SQL prepared by the last marginplyr call
#'
#' @description
#' With `options(marginplyr.audit_sql = TRUE)` set before a call, marginplyr
#' keeps a record of the SQL that call prepared, and this function reads it
#' back. Its internal rows are what marginplyr sent while building the call;
#' its `"result"` row is what your own [dplyr::collect()] will send.
#'
#' The call recorded is the most recent to [summarize_with_margins()],
#' [expand_with_margins()], [nest_with_margins()], [nest_by_with_margins()],
#' or [inspect_grouping()]. A call to one of those five functions is what this
#' page, and the errors it raises, call a *tracked call*. The record is started
#' afresh for every call, so what it holds belongs to that call alone. Piping
#' one Margin verb into another is two calls, and the outer one is the most
#' recent: the inner call is its input and records first, and the outer call
#' then starts a fresh record holding only its own SQL.
#'
#' @param include_result One nonmissing logical value. `TRUE` (the default)
#'   includes the prepared, unexecuted result SQL. `FALSE` selects internal
#'   rows only, whatever their purpose names.
#' @param details One nonmissing logical value. `FALSE` (the default) returns
#'   the two columns `purpose` and `sql`. `TRUE` selects the stored
#'   diagnostic details; it does not enable capture or repeat work.
#' @return A tibble in recording order. By default its two character columns
#'   are `purpose` and `sql`. With `details = TRUE` the columns are `purpose`,
#'   `sql`, `source`, `status`, and `conditions`, in that order. The first four
#'   are character; `conditions` is a list of condition-summary tibbles.
#'   Empty views retain these column types. Only `"result"` is a stable public
#'   purpose value; all other purpose names are descriptive.
#'   A failed diagnostic render leaves `NA_character_` in `sql`. Read a
#'   multi-line statement with `writeLines(x$sql[!is.na(x$sql)])`.
#'
#' @section What the record promises:
#' Only SQL prepared while the call builds its query is recorded. Finite
#' collection and direct materialization do not append LIMIT, destination
#' metadata, savepoint, DDL, INSERT, or ANALYZE statements, and computing an
#' older result leaves a newer call's record unchanged. An audited call on a
#' data frame, dtplyr, or Arrow table prepares no SQL and records nothing; that
#' zero-row answer is correct.
#'
#' An internal query is recorded before invoking the backend operation. The SQL
#' is a render, not a capture of DBI arguments or proof that the database
#' received or completed the query. A call that fails leaves its own earlier
#' rows readable.
#'
#' `include_result = FALSE` removes only the `"result"` rows, retaining
#' internal rows even when their SQL is missing. Reading either view does no
#' rendering, query, fetch, or EXPLAIN and changes neither the stored rows nor
#' a copy you already hold.
#'
#' With `.check_margin_label = TRUE`, an observed label check aggregates
#' collision counts in the database and retrieves one row, with one count per
#' checked column. It does not retrieve all unique values. On DuckDB, the
#' zero-row read of the input's column types and the system-catalog query
#' that first checks the input is safe to bind are separate internal
#' operations. Recording requests none of this work: a cache hit or a
#' label check with no columns adds no query.
#'
#' Two identical calls need not produce identical records: the answer to
#' whether a backend can compute a contextual share is cached per SQL dialect
#' for the session, so the query that asks it is sent once.
#' Savepoint controls used during RPostgres dialect detection are recorded too.
#' On DuckDB the dialect question and its control run on a private connection
#' opened from your connection's driver, not on your connection itself, and
#' are recorded all the same. A typed read of DuckDB SQL containing the word
#' `PIVOT` first sends its zero-row statement to a private, empty database,
#' recorded as `"dynamic_pivot"` after the `"dynamic_pivot_setup"` row of
#' the statement that turns off that database's file access: a dynamic `PIVOT` is refused there, with
#' that row `"errored"` and its error `"handled"`, and no `"selection_proxy"`
#' row is recorded, since nothing is sent on your connection. Any other
#' statement there usually ends in an error too, since the database is empty,
#' and the `"selection_proxy"` row that follows records your read.
#'
#' The record is a package environment, which is invisible across `fork`,
#' PSOCK, and callr workers, so a read after a parallel run reports the last
#' call made in this process and not one made in a worker.
#'
#' @section Diagnostic details:
#' Details are captured during an audited call even when you first read only
#' the default view. Both accessor arguments select stored rows and columns.
#' `source` is `"render"` for an attempted diagnostic render or `"literal"`
#' for SQL supplied by the package.
#'
#' `status` describes only the database operation marginplyr itself ran for
#' the row:
#' - `"prepared"`: a row exists but no invocation was observed. The
#'   `"result"` row, which records the query returned to you rather than one
#'   marginplyr ran, stays in this state.
#' - `"invoking"`: control reached the boundary immediately before the
#'   backend call, with no terminal observation yet. This can be read while
#'   the operation is active; it does not prove that the driver body ran.
#' - `"returned"`: the operation returned normally, possibly with warnings.
#' - `"errored"`: an error left the operation, even if package logic then
#'   handled it.
#' - `"interrupted"`: an interrupt left the operation.
#' - `"unknown"`: the call unwound without an established terminal observation
#'   for its invocation attempt.
#'
#' Each `conditions` element is an ordered tibble with `classes` (a list of
#' character class vectors), `message` (character), `phase` (`"render"` or
#' `"invocation"`), and `handling` (`"handled"`, `"suppressed"`,
#' `"propagated"`, or `"unknown"`). No observed conditions gives a typed empty
#' tibble. Summaries retain errors, warnings, and interrupts seen at the owned
#' boundary, without retaining condition objects, environments, results, or
#' connections. Handling describes that boundary: `"propagated"` allows user
#' code to catch the condition later, and handling is stated only when known.
#' Reading the record never signals these conditions again.
#'
#' Render failures retain their summaries independently of invocation status:
#' missing SQL and a `"returned"` operation can coexist. A failed dialect
#' question can have a handled error followed by a distinct, successful numeric
#' control. A warning the dialect question raises is muffled, as it is when
#' recording is off, and summarized with handling `"suppressed"`. Savepoint,
#' rollback, and release controls each have their own row.
#'
#' A label-count query can be `"returned"` before validation refuses a Margin
#' label collision. That public error belongs to the whole call and is not
#' attached to the successful SQL row: a status never reports the outcome of
#' the entire public call.
#'
#' @section Nested calls and evaluation order:
#' When user code inside a tracked call A invokes another tracked call B,
#' the record belongs to B while B runs, then to A again as soon as B exits.
#' A keeps its earlier rows and its own audit setting, including when it
#' catches B's error. After A returns or fails, the record is A's alone; B's
#' rows are not appended or retained separately. An error handler running
#' while B is still active can read B's partial record. This applies to
#' inspection as well as Margin verbs.
#'
#' The input `.data` is evaluated before that call starts recording. If the
#' input fails first, the outer call starts no record.
#'
#' @section Reading an empty or incomplete record:
#' - Nothing has been recorded in this session -- none of the calls the
#'   description above lists has begun -- and the call is refused with a
#'   `"marginplyr_error"`. A call that began and then refused your arguments
#'   has begun, so what is read after one is its own record, empty, and not
#'   this refusal.
#' - The last call was not audited, the option being unset or holding a value
#'   other than `TRUE` when the call began, and the call is refused with a
#'   `"marginplyr_error"` naming `marginplyr.audit_sql`. The option is read
#'   once, as the call begins; setting it afterwards does not audit a call
#'   already made.
#' - The call was audited but the selected view has no SQL rows: a zero-row
#'   tibble. This includes validation-only refusal and an internal-only view
#'   of a call that recorded just its result.
#' - A diagnostic render failed, and its row holds `NA` in `sql`. Recording
#'   does not raise that render error. The internal backend operation, or a
#'   later explicit render or collection of the result, may still fail. A
#'   time limit or an interrupt arriving during a diagnostic render is not a
#'   render error: it is delivered when that render ends.
#'
#' @section Writing the record out:
#' Copy or export the tibble before the next tracked call replaces the record.
#' marginplyr keeps no accumulated history and writes no file automatically:
#'
#' ```r
#' internal <- last_sent_queries(include_result = FALSE)
#' utils::write.csv(internal, path, row.names = FALSE)
#' ```
#'
#' The `details = TRUE` view's `conditions` column is a list, which
#' `write.csv()` cannot write. Drop that column first, or keep the whole view
#' with `saveRDS()`:
#'
#' ```r
#' detailed <- last_sent_queries(details = TRUE)
#' utils::write.csv(detailed[names(detailed) != "conditions"], path,
#'                  row.names = FALSE)
#' saveRDS(detailed, rds_path)
#' ```
#'
#' For a batch of calls, read the record after each one and bind the pieces:
#'
#' ```r
#' records <- lapply(specs, function(spec) {
#'   summarize_with_margins(sales_db, revenue = sum(revenue), .grouping = spec)
#'   last_sent_queries()
#' })
#' # `call` holds each record's name in `specs`, or its position there.
#' all_calls <- dplyr::bind_rows(records, .id = "call")
#' utils::write.csv(all_calls, path, row.names = FALSE)
#' ```
#'
#' @seealso *[When marginplyr queries your data][margin_verbs]* in
#'   [margin_verbs] for the queries a Margin verb sends without being asked,
#'   [dplyr::show_query()] for the result query alone, and *Record the SQL
#'   marginplyr prepares* in [Database and lazy backends][guide] for the
#'   record read against a live connection.
#'
#' [guide]: https://sayuks.github.io/marginplyr/vignettes/database_backends.html#record-the-sql-marginplyr-prepares
#' @export
#' @examples
#' # Recording uses the option's setting when the call begins. Restoring it
#' # afterwards leaves that call's record readable until the next tracked call.
#' # The guard keeps the example runnable without DuckDB.
#' source(system.file("suggests", "guard.R", package = "marginplyr"))
#' if (
#'   marginplyr_suggest_available("DBI") &&
#'   marginplyr_suggest_available("duckdb")
#' ) {
#'   old <- options(marginplyr.audit_sql = TRUE)
#'   # `shared_home = FALSE` keeps DuckDB's extension cache and stored secrets
#'   # inside the session's temporary directory instead of `~/.duckdb`.
#'   con <- DBI::dbConnect(duckdb::duckdb(shared_home = FALSE))
#'
#'   sales_db <- dplyr::copy_to(
#'     con,
#'     retail_sales,
#'     name = "retail_sales",
#'     temporary = TRUE,
#'     overwrite = TRUE
#'   )
#'   query <- summarize_with_margins(
#'     .data = sales_db,
#'     revenue = sum(revenue, na.rm = TRUE),
#'     .grouping = rollup(region, store),
#'     .check_margin_label = TRUE
#'   )
#'
#'   internal <- last_sent_queries(include_result = FALSE, details = TRUE)
#'   print(internal[c("purpose", "status")])
#'   writeLines(internal$sql[!is.na(internal$sql)])
#'   sent <- last_sent_queries()
#'   writeLines(sent$sql[sent$purpose == "result"])
#'   path <- tempfile(fileext = ".rds")
#'   saveRDS(internal, path)
#'
#'   # Read a failed call's record inside its error handler.
#'   tryCatch(
#'     summarize_with_margins(
#'       dplyr::mutate(sales_db, region = "Total"),
#'       revenue = sum(revenue, na.rm = TRUE),
#'       .grouping = rollup(region),
#'       .check_margin_label = TRUE
#'     ),
#'     marginplyr_error = function(cnd) {
#'       # The label-count query returned before validation refused the call.
#'       failed <- last_sent_queries(include_result = FALSE, details = TRUE)
#'       print(failed[c("purpose", "status")])
#'     }
#'   )
#'   # `internal` and its exported copy still describe the first call.
#'   print(identical(readRDS(path), internal))
#'   unlink(path)
#'
#'   # A cold DuckDB dialect question errors and the numeric control returns.
#'   # A cached dialect skips both operations, leaving no artificial rows.
#'   summarize_with_margins(
#'     sales_db, revenue = sum(revenue, na.rm = TRUE),
#'     share = share_of_total(revenue), .grouping = rollup(region)
#'   )
#'   details <- last_sent_queries(include_result = FALSE, details = TRUE)
#'   print(details[c("purpose", "status")])
#'   DBI::dbDisconnect(con)
#'   options(old)
#'   # The last call remains readable under its saved entry-time setting.
#'   last <- last_sent_queries(include_result = FALSE, details = TRUE)
#'   print(last[c("purpose", "status")])
#' }
last_sent_queries <- function(include_result = TRUE, details = FALSE) {
  if (!rlang::is_bool(include_result)) {
    abort_marginplyr(
      "{.arg include_result} must be one non-missing logical value."
    )
  }
  if (!rlang::is_bool(details)) {
    abort_marginplyr(
      "{.arg details} must be one non-missing logical value."
    )
  }
  scope <- current_sent_query_scope()
  if (is.null(scope)) {
    abort_marginplyr(c(
      "No tracked call has run in this session.",
      i = "Run a Margin verb or {.fun inspect_grouping} first."
    ))
  }
  if (!isTRUE(scope$audited)) {
    abort_marginplyr(c(
      "The last tracked call was not audited.",
      i = paste0(
        "Set {.code options(marginplyr.audit_sql = TRUE)} ",
        "before the call to record its queries."
      )
    ))
  }
  rows <- sent_query_rows(scope$record)
  if (!include_result) {
    rows <- rows[rows$purpose != "result", , drop = FALSE]
  }
  columns <- c("purpose", "sql")
  if (details) {
    columns <- c(columns, "source", "status", "conditions")
  }
  rows[, columns, drop = FALSE]
}
