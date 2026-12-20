#' Conditions a Margin operation reports, replays, and leaves to you
#'
#' A Margin operation can summarize your expression once per grouping set,
#' buffers the warnings that raises, and on SQLite may roll back a write it
#' started. This topic states what the `"marginplyr_error"` class promises and
#' what reaches your handlers when that work raises conditions: how an error
#' or warning from your expressions is reported, what an interrupt carries
#' when it competes with an earlier error, how buffered warnings are replayed,
#' where R's own handler boundary limits those guarantees and how to keep your
#' own warning callback's failure apart from them, and what a failed SQLite
#' cleanup reports. It applies to
#' local and lazy inputs alike.
#'
#' @section The marginplyr_error class:
#' `"marginplyr_error"` is the only package-specific class marginplyr promises.
#' Narrower subclasses and the wording of any message are implementation details
#' that can change without a deprecation cycle, so match on the class rather
#' than on message text. No field the promised class carries names the
#' argument it refuses; only the message does. A field that some subclass
#' carries, such as the name of a share's source summary, is an implementation
#' detail as that subclass is.
#'
#' Errors raised by tidyselect, by dplyr, or by a database backend fall outside
#' the class and propagate with their original class, diagnostic, and cause
#' intact. So do marginplyr's internal invariant checks, which report a defect
#' no change to your call can avoid; please report those at
#' <https://github.com/sayuks/marginplyr/issues>. marginplyr itself raises no
#' warning: it states what it will not do by refusing.
#'
#' @section How your conditions are reported:
#' The columns, values, and arguments a marginplyr error quotes are yours, and
#' it spells them as you spelled them. Two spellings it cannot keep: a line
#' break and a no-break space inside a name are both shown as an ordinary
#' space. This says nothing about the
#' errors marginplyr does not write.
#'
#' What a Margin verb does adjust, for an error and a warning alike, is the
#' context reported around one, because a Margin operation may summarize
#' your expression once per grouping set. Such a condition reports its grouping
#' values under the columns you named rather than under internal ones, quotes
#' the argument as you spelled it rather than as marginplyr rewrote it to
#' compute the grouping sets, and an error blames the Margin verb you wrote
#' rather than the internal summary that ran it. A warning still names that
#' internal summary, because the name is part of a sentence dplyr renders
#' before marginplyr sees the warning at all. Where the expression dplyr quoted
#' cannot be matched -- a long one dplyr shortens to `+...`, or a diagnostic a
#' later dplyr lays out differently -- the quotation stays as dplyr wrote it.
#'
#' A warning that every grouping set raises is reported once, saying how many
#' further grouping sets raised it; warnings that differ from each other are
#' reported one by one. This covers what is raised while the verb runs, and when
#' a function of yours runs is the backend's choice. A data frame and Arrow run
#' it while the verb runs, except that Arrow runs a function registered with
#' `arrow::register_scalar_function()` when you collect the result. dtplyr runs
#' it when you collect, so what it raises there is the collecting call's to
#' report. A database does not run a function that dbplyr translates into SQL:
#' it raises no R warning, and collecting fails where the database has no
#' function of that name.
#'
#' One case reports less. When a call would run as one native
#' `GROUPING SETS` query but a window clause in a `sql()` fragment, or a
#' [grouping_bit()] or [grouping_id()] in an argument dbplyr evaluates in R,
#' sends it to the portable adapter, code dbplyr runs in R while it
#' translates, such as `local()`, runs once more than there are grouping sets.
#' A warning that extra run raises is reported once, without saying how many
#' grouping sets raised it, and a message it prints stands for the same
#' message from one grouping set.
#'
#' @section Interrupts and earlier errors:
#' When marginplyr catches competing conditions, successful cleanup is followed
#' by the first interrupt, retaining any earlier execution error. An enriched
#' interrupt inherits `"interrupt"` and `"condition"`, not `"error"` or
#' `"marginplyr_error"`. Its `$interrupt` holds the original interrupt and its
#' `$parent` holds the earlier execution error, including that error's own
#' cause chain. A lone interrupt needs no wrapper.
#'
#' With no exiting interrupt handler, interruption retains native R recovery
#' and interruption hooks. A returning calling handler first receives the
#' enriched condition, when one is needed, and may then receive a bare native
#' notification for the same cancellation.
#'
#' @section Warning replay:
#' Buffered warnings are replayed in first-occurrence order during exit.
#' Calling warning handlers can observe and muffle them normally. A caught
#' replay error or further interrupt ends replay; remaining warnings need not
#' be delivered. During cancellation, `$replay_error` retains a caught replay
#' error separately from the execution-error parent. Further caught interrupts
#' keep the first interrupt. Without interruption, an earlier execution error
#' takes precedence over a caught replay error. Warning-only work still fails
#' under `options(warn = 2)`; marginplyr does not change that option.
#'
#' @section R's handler boundary:
#' These guarantees follow R's handler boundary. While R invokes a calling
#' warning handler registered outside the Margin operation, newer handlers,
#' including marginplyr's catchers, are unavailable. An error or interrupt
#' raised there can therefore replace the pending outcome without retaining
#' it. Other nonlocal transfers, such as invoking your own restart, also
#' follow R's ordinary behavior.
#'
#' If you own the warning callback, put its catcher inside the callback, as
#' `guard_warning_callback()` in the examples does. That helper is ordinary
#' caller code, not a marginplyr function. It returns the operation's value or
#' condition and the callback's first failure separately, and muffles the
#' warning whose callback failed and every warning after it. It also catches
#' an interrupt raised inside the callback. A returning callback leaves
#' ordinary warning handling intact, including `warn = 2` conversion, and can
#' still invoke `muffleWarning` itself; the helper changes neither the `warn`
#' option nor existing caller restarts.
#'
#' Without a pending error or interrupt, muffling after a callback failure lets
#' the summary finish, so inspect `callback_failure` before accepting the
#' value. The protection covers only the callback you wrapped: if it signals
#' another condition and an older, unwrapped calling handler fails, that
#' failure can still bypass the catcher, and a caller restart that exits the
#' helper takes control as usual.
#'
#' `saveRDS()` can keep the captured outcome for later inspection. Catch a
#' write failure separately so the outcome stays available; deserializing does
#' not preserve environment reference identity.
#'
#' @section SQLite cleanup failure:
#' Failed SQLite cleanup takes precedence over conditions marginplyr caught.
#' It is an error outside `"marginplyr_error"`, identifying the failed rollback
#' or release step. Its `$cleanup` holds that step's condition, and `$parent`
#' holds the triggering execution error or interrupt outcome above. Further
#' caught interrupts do not replace a cleanup failure already observed. See
#' [summarize_with_margins()] for the materialization boundary and recovery
#' limits.
#'
#' @seealso [summarize_with_margins()] for the SQLite materialization these
#'   cleanup fields describe.
#' @examples
#' # Caller code, not a marginplyr function: keeps a failure of `handler`
#' # apart from the value or condition `expr` ends with.
#' guard_warning_callback <- function(expr, handler) {
#'   callback_failure <- NULL
#'   operation <- tryCatch({
#'     value <- withCallingHandlers(expr, warning = function(cnd) {
#'       muffle <- findRestart("muffleWarning")
#'       if (!is.null(callback_failure)) invokeRestart(muffle)
#'       failure <- tryCatch({
#'         handler(cnd)
#'         NULL
#'       }, error = identity, interrupt = identity)
#'       if (!is.null(failure)) {
#'         callback_failure <<- failure
#'         invokeRestart(muffle)
#'       }
#'     })
#'     list(value = value)
#'   }, error = function(cnd) list(condition = cnd),
#'   interrupt = function(cnd) list(condition = cnd))
#'   list(operation = operation, callback_failure = callback_failure)
#' }
#'
#' # The store and regional summaries warn differently, and the grand total
#' # simulates cancellation with `rlang::interrupt()`, which the helper
#' # catches. The warning logger then fails during replay.
#' logger_failure <- errorCondition(
#'   "The warning logger failed",
#'   parent = simpleError("The logging destination is unavailable")
#' )
#' summary_interrupt <- NULL
#' callback_calls <- 0L
#' cancelled <- guard_warning_callback(
#'   summarize_with_margins(
#'     retail_sales,
#'     revenue = {
#'       if (grouping_bit(region) == 1L) {
#'         withCallingHandlers(rlang::interrupt(), interrupt = function(cnd) {
#'           summary_interrupt <<- cnd
#'         })
#'       }
#'       warning(if (grouping_bit(store) == 0L) {
#'         "Check store revenue"
#'       } else {
#'         "Check regional revenue"
#'       })
#'       sum(revenue)
#'     },
#'     .grouping = rollup(region, store)
#'   ),
#'   handler = function(cnd) {
#'     callback_calls <<- callback_calls + 1L
#'     stop(logger_failure)
#'   }
#' )
#'
#' # Both outcomes remain available.
#' c(
#'   original_interrupt_retained =
#'     identical(cancelled$operation$condition, summary_interrupt),
#'   logger_failure_retained =
#'     identical(cancelled$callback_failure, logger_failure),
#'   callback_ran_once = callback_calls == 1L
#' )
#' \dontshow{
#' stopifnot(
#'   inherits(summary_interrupt, "interrupt"),
#'   identical(cancelled$operation$condition, summary_interrupt),
#'   identical(cancelled$callback_failure, logger_failure),
#'   callback_calls == 1L
#' )
#' }
#'
#' # With nothing pending, the summary finishes despite the failed callback.
#' completed <- guard_warning_callback(
#'   summarize_with_margins(
#'     retail_sales,
#'     revenue = {
#'       warning("Check the revenue source")
#'       sum(revenue)
#'     },
#'     .grouping = rollup(region)
#'   ),
#'   handler = function(cnd) stop(logger_failure)
#' )
#'
#' c(
#'   returned_summary = is.data.frame(completed$operation$value),
#'   logger_failure_retained =
#'     identical(completed$callback_failure, logger_failure)
#' )
#' \dontshow{
#' stopifnot(
#'   is.data.frame(completed$operation$value),
#'   identical(completed$callback_failure, logger_failure)
#' )
#' }
#'
#' # An interrupt that arrives after an error keeps that error. The grand
#' # total fails, then `warning.expression` simulates cancellation while the
#' # regional warning is replayed. The simulation needs that warning to reach
#' # R's default handling, which knitr prevents by handling every warning
#' # itself, so it runs outside a knitr document.
#' if (!isTRUE(getOption("knitr.in.progress"))) {
#'   old <- options(warning.expression = quote(rlang::interrupt()))
#'   enriched <- tryCatch(
#'     summarize_with_margins(
#'       retail_sales,
#'       revenue = {
#'         if (grouping_bit(region) == 1L) stop("The grand total failed")
#'         warning("Check regional revenue")
#'         sum(revenue)
#'       },
#'       .grouping = rollup(region)
#'     ),
#'     interrupt = function(cnd) {
#'       list(interrupt = cnd$interrupt, earlier_error = cnd$parent)
#'     }
#'   )
#'   options(old)
#'
#'   print(conditionMessage(enriched$earlier_error))
#'   \dontshow{
#'   stopifnot(
#'     inherits(enriched$interrupt, "interrupt"),
#'     identical(
#'       conditionMessage(enriched$earlier_error$parent),
#'       "The grand total failed"
#'     )
#'   )
#'   }
#' }
#' @name marginplyr_conditions
NULL
