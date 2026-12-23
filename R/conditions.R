# The only constructor for Package conditions. Every error a caller can avoid by
# rewriting the call within the documented public interface goes through here;
# unreachable invariants and upstream defects use bare `stop()` or `stopifnot()`
# instead. The rule and the reasoning behind it are recorded in
# design/adr/0015-separate-package-conditions-from-internal-invariants.md, and
# the contract it promises is documented in `?marginplyr`.
#
# `class` adds a narrower subclass for handlers marginplyr itself needs. Those
# subclasses stay implementation details; `marginplyr_error` is the promised
# public class.
#
# It is also the interpolating entry point: `message` is a cli template a call
# site passes unexpanded, and `env` is what lets cli evaluate the template's
# `{}` expressions in that site's own frame. ADR 0023 is authoritative for the
# idiom every template is authored in.
#
# The template is expanded here, as the condition is raised, rather than when
# the condition is read, which is what keeps a subject spelled the way the
# caller spelled it. ADR 0024 is authoritative for that decision and its costs.
#
# `format_inline()` is the inline half of cli and does not consult the width, so
# every element comes back as the one line it was written as. Names carry the
# bullet markers and are reattached, `vapply()` having dropped them.
abort_marginplyr <- function(message,
                             ...,
                             class = NULL,
                             call = rlang::caller_call()) {
  env <- rlang::caller_env()
  expanded <- vapply(
    message,
    if (cli_writes_plainly()) known_diagnostic_line else cli::format_inline,
    character(1),
    .envir = env,
    USE.NAMES = FALSE
  )
  names(expanded) <- names(message)
  rlang::abort(
    message = expanded,
    ...,
    class = c(class, "marginplyr_error"),
    call = call,
    # Spelled although `rlang::abort()` has a default, because the default is
    # this function's own caller as seen from `abort()` -- one frame deeper than
    # the site -- which leaves the raising call in the backtrace that
    # `cli_abort(.envir =)` trimmed.
    .frame = env
  )
}

# Whether cli writes a line in plain text: in no colour, with no link, and
# under no theme or open container but its own. A template, its values and the
# session's character encoding then decide the line.
cli_writes_plainly <- function() {
  if (cli::num_ansi_colors() > 1L || cli::ansi_has_hyperlink_support() ||
        !is.null(getOption("cli.theme")) ||
        !is.null(getOption("cli.user_theme")) ||
        isTRUE(getOption("cli.warn_inline_newlines")) ||
        nzchar(Sys.getenv("CLI_NO_BUILTIN_THEME"))) {
    return(FALSE)
  }
  if (is.null(cli::default_app())) {
    # cli starts one under the options read above.
    return(TRUE)
  }
  themes <- Filter(nrow, cli::cli_list_themes())
  length(themes) == 1L && all(themes[[1L]]$cnt %in% c(NA, "body"))
}

# `cli::format_inline(template, .envir = .envir)`, where the caller holds a
# `cli_writes_plainly()` session. cli matches each rule of its theme against
# every span it styles, so the line is kept and answers for the same template
# and values again.
known_diagnostic_line <- function(template, .envir) {
  values <- diagnostic_values(template, .envir)
  if (is.null(values)) {
    return(cli::format_inline(template, .envir = .envir))
  }
  key <- rlang::hash(list(template, values, cli::is_utf8_output(),
                          Sys.getlocale("LC_CTYPE")))
  line <- diagnostic_lines[[key]]
  if (is.null(line)) {
    line <- cli::format_inline(template, .envir = .envir)
    if (length(diagnostic_lines) >= 256L) {
      rm(list = names(diagnostic_lines), envir = diagnostic_lines)
    }
    diagnostic_lines[[key]] <- line
  }
  line
}

diagnostic_lines <- new.env(parent = emptyenv())

# The values `template` interpolates, or NULL where one is neither plain text,
# an integer nor a `cli::qty()`, or where the template holds a brace that opens
# none of an expression, a plural and a style.
diagnostic_values <- function(template, env) {
  expression <- "\\{[^{}.?][^{}]*\\}"
  markup <- "\\{([?]|[.][a-z]+ )[^{}]*\\}"
  rest <- gsub(expression, "", template)
  while (grepl(markup, rest)) {
    rest <- gsub(markup, "", rest)
  }
  if (grepl("[{}]", rest)) {
    return(NULL)
  }
  written <- regmatches(template, gregexpr(expression, template))[[1L]]
  values <- lapply(substring(written, 2L, nchar(written) - 1L), function(code) {
    eval(str2lang(code), env)
  })
  plain <- vapply(values, function(value) {
    inherits(value, "cli_noprint") ||
      (typeof(value) %in% c("character", "integer") && !is.object(value))
  }, logical(1))
  if (all(plain)) values
}

# The conditions a chain holds, outermost first: the condition given, then each
# `parent` that is a condition itself.
#
# The one reading of a condition another package raised, for the refusals that
# have to look past the condition they caught. tidyselect wraps a failure
# raised inside a selection helper, so what carries the refused subscript sits
# at a depth the caught condition does not say: `all_of(s)` reports it from a
# condition one level in, under a wrapper holding no `i` at all, while a bare
# `my_spec(region)` reports it at the top. A reader of the caught condition
# alone would answer the first shape as though nothing had been refused, which
# is why two modules walked this for themselves before it was named once
# (#193).
#
# What to ask of these conditions stays with the caller, because the chain is
# the only part such readers share: `share_selection_missing_names()` reads
# the names an out-of-bounds subscript lacks, and
# `is_grouping_spec_subscript()` tests a class against an argument's own label.
# This one decides nothing, which is what separates it from the rest of this
# module -- everything else here raises a Package condition or restates one a
# branch raised.
#
# The chain is the caller's, so it is read by a loop rather than one R call
# per parent (ADR 0044's amendment, #1860), and each `parent` field without
# dispatch: a condition class may define `$`.
condition_chain <- function(cnd) {
  chain <- list()
  while (inherits(cnd, "condition")) {
    chain[[length(chain) + 1L]] <- cnd
    cnd <- if (is.list(cnd)) .subset2(cnd, "parent")
  }
  chain
}

# Whether a caught condition is R's time-limit error, itself or as any parent
# in its chain: a `simpleError` whose stored `message` is exactly one of the
# four messages R raises a `setTimeLimit()` limit with, in the session's
# language. A handler that must not consume a limit asks this, because R can
# deliver one inside a suspension (`design/architecture.md`, *Exit actions and
# interrupt suspension*).
#
# The field is read without dispatch because `conditionMessage()` on a wrapper,
# such as dbplyr's around a driver error, includes its parent's text. Nothing
# beyond the condition objects is read.
is_time_limit_error <- function(cnd) {
  messages <- gettext(
    c(
      "reached elapsed time limit",
      "reached CPU time limit",
      "reached session elapsed time limit",
      "reached session CPU time limit"
    ),
    domain = "R"
  )
  any(vapply(condition_chain(cnd), function(link) {
    message <- if (is.list(link)) .subset2(link, "message")
    inherits(link, "simpleError") && is.character(message) &&
      length(message) == 1L && message %in% messages
  }, logical(1)))
}

# `value`, what a catch-all handler reads a caught `cnd` as, unless `cnd` is
# R's time limit, which is re-signalled unchanged so the caller's bound still
# holds. `value` is evaluated only when it is returned.
unless_time_limit <- function(cnd, value) {
  if (is_time_limit_error(cnd)) {
    stop(cnd)
  }
  value
}

# The `error_handling` a sent query records for `cnd` where the handler around
# it passes on R's time limit through `unless_time_limit()` and reads every
# other error as its answer.
time_limit_handling <- function(cnd) {
  if (is_time_limit_error(cnd)) "propagated" else "handled"
}

# Whether a failure is tidyselect refusing a predicate for want of column
# types. The whole chain is read for the reason `condition_chain()` above
# gives: a predicate written under a selection helper is refused one level in.
#
# The class is tidyselect's own and is the whole of the test. A backend whose
# selection proxy carries types answers a predicate rather than refusing one,
# so no reading of the backend is needed to tell the two cases apart, and a
# tidyselect that stopped raising this class leaves the caller the untyped
# diagnostic they had before this refusal existed.
is_unsupported_predicate <- function(cnd) {
  any(vapply(
    condition_chain(cnd),
    inherits,
    logical(1),
    what = "tidyselect_error_predicates_unsupported"
  ))
}

# The refusal a selection predicate gets where the proxy has no types. `label`
# is the argument as the caller spelled it, and `parent` is tidyselect's own
# condition, kept so the caller reads why tidyselect refused.
#
# The blamed call is left to `with_margin_error_call()`, which every selection
# site reaching this runs under: it names the Margin verb or
# `inspect_grouping()` call the caller wrote, which no frame here could name.
#
# The refusal stands rather than reading the types, ADR 0020 being what the
# read would cross.
abort_selection_predicate <- function(label, parent) {
  abort_marginplyr(
    c(
      "Can't select with a predicate in {.code {label}}.",
      i = paste0(
        "This input's backend doesn't report column types without a query, ",
        "and marginplyr sends none you didn't ask for."
      ),
      i = "Select the columns by name, or collect the input first.",
      i = paste0(
        "A Margin operation on collected data defaults ",
        "{.arg .check_margin_label} ",
        "from {.code FALSE} to {.code TRUE}; set it explicitly."
      )
    ),
    parent = parent
  )
}

# Select an interrupt from retained original objects (ADR 0035). The caller
# has recorded the first interrupt and any earlier error or replay failure.
margin_interrupt_outcome <- function(conditions) {
  original <- conditions$interrupt
  if (is.null(conditions$error) && is.null(conditions$replay_error)) {
    return(original)
  }
  structure(
    list(message = original$message, call = original$call,
         interrupt = original, parent = conditions$error,
         replay_error = conditions$replay_error),
    class = c("interrupt", "condition")
  )
}

# Notify handlers with the retained causes, then use native interruption if no
# exiting handler takes the notification (ADR 0035).
signal_margin_interrupt <- function(cnd) {
  signalCondition(cnd)
  rlang::interrupt()
}

# Finish a protected resource transition or diagnostic selection once. Native
# interrupts supply the resume restart; synthetic notifications can return.
# Flush cleanup-queued interruption before leaving this operation's handlers.
coalesce_margin_interrupts <- function(expr, conditions) {
  suspendInterrupts(withCallingHandlers({
    value <- expr
    # A zero sleep skips Windows event processing, leaving UserBreak queued.
    allowInterrupts(Sys.sleep(0.001))
    value
  }, interrupt = function(cnd) {
    conditions$interrupt <- conditions$interrupt %||% cnd
    tryInvokeRestart("resume")
  }))
}

# What an External condition raised while one grouping-set branch runs is
# reported with. `keys` maps each `..marginplyr_key_N` column the branch
# grouped by to the column the caller named, and `call` is the Margin verb the
# caller wrote -- `NULL` where there is no verb to name, which is how a direct
# call to an adapter leaves the blamed call as it found it.
# `error` retains the restated ordinary branch error for exit-time replay.
#
# The buffer is what makes a Repeated condition one report: a branch warning is
# withheld as it is raised and every branch's warnings are replayed together,
# which cannot be decided one branch at a time. It is an environment because
# the branches run inside `Map()`, so what they write to has to outlive each
# call. The decision is recorded in
# design/adr/0021-report-a-repeated-execution-condition-once.md, and the terms
# it is stated in -- *Condition context* and *Repeated condition* -- are
# CONTEXT.md's.
#
# `translated` lists the warnings and messages that a translation of the same
# summaries has already reported (ADR 0021's amendment for #1976).
new_branch_conditions <- function(keys, call = NULL, translated = list()) {
  stopifnot(
    is.character(keys),
    length(keys) == 0L || !is.null(names(keys))
  )
  conditions <- new.env(parent = emptyenv())
  conditions$keys <- keys
  conditions$call <- call
  conditions$warnings <- list()
  is_warning <- vapply(translated, inherits, logical(1), "warning")
  conditions$reported_warnings <- vapply(
    translated[is_warning], branch_warning_identity, character(1)
  )
  conditions$reported_messages <- vapply(
    translated[!is_warning], message_identity, character(1)
  )
  conditions$error <- NULL
  conditions$interrupt <- NULL
  conditions$replay_error <- NULL
  conditions
}

# Runs one branch, withholding the warnings it raises and restating the context
# of the error that aborts it.
#
# `restatements` is this branch's own map from the label of what it handed
# dplyr to the label of what the caller wrote. It is a map and not the vector
# of labels `new_summary_arguments()` carries -- the two are one word apart and
# hold different things -- and it sits here rather than in `conditions` because
# a branch rewrites `grouping_bit()` and `grouping_id()` to its own constants,
# so no two branches necessarily hand dplyr the same expressions.
#
# The identities this branch has raised are kept in a field of an environment
# local to the call and handed to `buffer_branch_warning()`, which counts the
# branch once. A message the translation reported is withheld the first time a
# branch raises it.
with_branch_conditions <- function(expr,
                                   conditions,
                                   restatements = character()) {
  branch_seen <- new.env(parent = emptyenv())
  branch_seen$identities <- character()
  tryCatch(
    withCallingHandlers(
      expr,
      interrupt = function(cnd) {
        conditions$interrupt <- conditions$interrupt %||% cnd
      },
      warning = function(cnd) {
        buffer_branch_warning(cnd, conditions, restatements, branch_seen)
        invokeRestart("muffleWarning")
      },
      message = function(cnd) {
        reported <- conditions$reported_messages
        if (length(reported) == 0L) {
          return()
        }
        at <- match(message_identity(cnd), reported)
        if (!is.na(at)) {
          conditions$reported_messages <- reported[-at]
          tryInvokeRestart("muffleMessage")
        }
      }
    ),
    error = function(cnd) {
      conditions$error <- restate_branch_error(cnd, conditions, restatements)
      stop(conditions$error)
    }
  )
}

# An error arrives with its context in addressable fields: `$message` holds the
# argument bullet, `$body` the grouping-value bullet, and `$call` the internal
# `dplyr::summarize()` the adapter issued. Generated validation checks add a
# temporary ownership wrapper; promote only those refusals, remove the
# interpolation wrapper around a caller-template error, or replace the layer
# quoting a deferred selection's generated argument with the failure it wraps,
# blamed as dplyr's own selection would blame it.
#
# Errors are not deduplicated, and there is nothing to deduplicate: branches
# run in sequence, so the first error aborts the operation and no second
# occurrence is ever raised.
restate_branch_error <- function(cnd, conditions, restatements) {
  deferred <- deferred_selection_mark(cnd$parent)
  if (!is.null(cnd$parent) &&
        inherits(cnd$parent$parent, "marginplyr_generated_summary_error")) {
    cnd <- cnd$parent$parent$parent
  } else if (!is.null(cnd$parent) &&
               inherits(cnd$parent$parent, "marginplyr_inner_glue_error")) {
    cnd$parent <- cnd$parent$parent$parent
  } else if (!is.null(deferred)) {
    selection <- deferred$parent
    if (isTRUE(deferred$blamed_on_verb)) {
      selection$call <- selection_helper_call(cnd$parent$call)
    }
    cnd$parent <- selection
  }
  cnd$parent <- restate_selection_layers(cnd$parent)
  cnd <- restate_condition_arguments(cnd, restatements)
  cnd$parent <- restate_result_refusal(
    cnd$parent, restatements, conditions$keys
  )
  cnd <- restate_condition_names(cnd, conditions$keys)
  if (!is.null(conditions$call)) {
    cnd$call <- conditions$call
  }
  cnd
}

# dplyr's own refusal of a summary's result, which opens by quoting the
# argument's label as the argument bullet does, restated the same way, and
# whose `$body` names groups by the `keys` the branch grouped by. Only the
# sentences dplyr's `summarise()` writes are matched, on a condition rlang
# renders with no call as it renders dplyr's; a caller's own condition is
# otherwise left as it arrived. The label is restated only where the span
# equals one the branch handed dplyr. A restated line is rendered plain, as
# ADR 0022 decides for the bullet. A size refusal also gains a bullet naming
# what works in place of the `reframe()` dplyr offers.
restate_result_refusal <- function(cnd, restatements, keys) {
  # dplyr's combine refusal blames its calling handler, a call whose head is
  # the inlined function, which rlang renders as no call.
  if (is.null(cnd) ||
        (!is.null(cnd$call) &&
           !(is.call(cnd$call) && is.function(cnd$call[[1L]]))) ||
        !is.character(cnd$message) ||
        length(cnd$message) == 0L) {
    return(cnd)
  }
  first <- cli::ansi_strip(cnd$message[[1L]])
  # cli quotes a span holding a backtick between doubled ones, padded.
  found <- regmatches(first, regexec(
    paste0(
      "^(`` (.*) ``|`(.*)`)( must (be size .*|be a vector, not .*|",
      "return compatible vectors across groups[.]))$"
    ), first,
    perl = TRUE
  ))[[1L]]
  if (length(found) == 0L) {
    return(cnd)
  }
  if (is.character(cnd$body)) {
    cnd$body <- restate_margin_keys(cnd$body, keys)
  }
  # dplyr's size refusal ends by offering `reframe()`, which has no Margin
  # counterpart, so what works here follows it.
  if (startsWith(found[[6L]], "be size ")) {
    cnd$message <- c(cnd$message, i = cli::format_inline(
      "No Margin verb reframes: wrap the summary in {.fun list} to return a ",
      "list column, or call {.fun expand_with_margins} and then ",
      "{.fun dplyr::reframe}."
    ))
  }
  span <- if (nzchar(found[[3L]])) found[[3L]] else found[[4L]]
  restored <- unname(restatements[span])
  if (is.na(restored)) {
    return(cnd)
  }
  quoted <- if (grepl("`", restored, fixed = TRUE)) {
    paste0("`` ", restored, " ``")
  } else {
    paste0("`", restored, "`")
  }
  cnd$message[[1L]] <- paste0(quoted, found[[5L]])
  cnd
}

# The mark `with_deferred_selection()` put beneath `helper`, the layer dplyr
# blames on the selection helper, or `NULL` where there is none. Every layer
# between the two quotes a generated argument or a binding
# `hoist_local_across_arguments()` allocated.
deferred_selection_mark <- function(helper) {
  cnd <- helper$parent
  while (!is.null(cnd)) {
    if (inherits(cnd, "marginplyr_deferred_selection_error")) {
      return(cnd)
    }
    cnd <- cnd$parent
  }
  NULL
}

# The selection helper a deferred selection failed under, as the call its
# header names. dplyr blames the helper's call as the rewrite spelled it, which
# for `if_any()` and `if_all()` carries an inlined `::` and for a head bound by
# position a binding, neither of which the header can name; the caller's
# spelling is read where the rewrite marked it. The header reads only the
# function, so the arguments are dropped.
selection_helper_call <- function(call) {
  head <- spelled_head(call[[1L]]) %||% call[[1L]]
  if (is.call(head)) {
    return(rlang::call2(
      as.character(head[[3L]]),
      .ns = as.character(head[[2L]])
    ))
  }
  rlang::call2(head)
}

# `cnd` and its causes, each blamed on the head the caller wrote where the
# selection rewrite marked the head of the call it blames, as dplyr blames the
# helper's own call. A layer blaming any other call is left as it arrived.
#
# The layers are read down the chain and put back up it by loops, since the
# chain is the caller's (ADR 0044's amendment, #1860).
restate_selection_layers <- function(cnd) {
  layers <- list()
  while (!is.null(cnd)) {
    layers[[length(layers) + 1L]] <- cnd
    cnd <- cnd$parent
  }
  restated <- NULL
  for (index in rev(seq_along(layers))) {
    layer <- layers[[index]]
    spelled <- if (is.call(layer$call)) spelled_head(layer$call[[1L]])
    if (!is.null(spelled)) {
      layer$call <- rlang::call2(spelled)
    }
    # Assigning `NULL` would drop a `parent` field the condition holds.
    if (!is.null(restated)) {
      layer$parent <- restated
    }
    restated <- layer
  }
  restated
}

# Mark only a generated check's own refusal while upstream context wraps it.
# Restatement consumes this wrapper before returning the Package condition.
with_generated_summary_check <- function(expr) {
  tryCatch(expr, marginplyr_error = function(cnd) {
    rlang::abort(
      "Failed to validate the generated summary.",
      class = "marginplyr_generated_summary_error",
      parent = cnd
    )
  })
}

# The grouping-value bullet is `$body` for an error and part of the rendered
# `$message` for a warning, so both are rewritten in place rather than one
# being rendered into the other: replacing a structured condition's `$message`
# with everything `conditionMessage()` rendered would print its body and its
# cause twice.
restate_condition_names <- function(cnd, keys) {
  if (is.character(cnd$message)) {
    cnd$message <- restate_margin_keys(cnd$message, keys)
  }
  # `$body` is a character vector of bullets here, but rlang also admits a
  # function that renders them, which nothing can substitute into.
  if (is.character(cnd$body)) {
    cnd$body <- restate_margin_keys(cnd$body, keys)
  }
  cnd
}

# A warning arrives as one condition per branch whose message dplyr has already
# aggregated, flattened, and rendered: `$parent` is `NULL` and there is no
# `$body`, so the text is all there is to compare.
#
# `branch_seen` is an environment whose `identities` field is the character
# vector of identities the running branch has raised, or `NULL` for a warning
# buffered outside any branch. An identity is a message and can run past the
# length R allows a variable name, so it is compared and never named.
buffer_branch_warning <- function(cnd, conditions, restatements,
                                  branch_seen = NULL) {
  # The spelling is restored before the identity is read, so the identity is
  # over the argument the caller wrote: `grouping_bit()` renders as a different
  # constant in every branch, which split one written expression into one
  # report per branch (ADR 0022). The identity reads the map's `identities`,
  # which tell apart two arguments the caller's spelling quotes alike.
  identities <- attr(restatements, "identities", exact = TRUE) %||%
    restatements
  key <- branch_warning_identity(restate_condition_names(
    restate_condition_arguments(cnd, identities), conditions$keys
  ))
  cnd <- restate_condition_arguments(cnd, restatements)
  cnd <- restate_condition_names(cnd, conditions$keys)

  # The count is of grouping sets, so a branch counts once however many times
  # it raised the identity: dplyr folds a branch's warnings into one condition,
  # an Arrow Table raises one per occurrence. A warning buffered outside any
  # branch belongs to no grouping set and counts each time (ADR 0021).
  repeated <- !is.null(branch_seen) && key %in% branch_seen$identities
  if (!is.null(branch_seen)) {
    branch_seen$identities <- c(branch_seen$identities, key)
  }

  buffered <- conditions$warnings
  seen <- buffered[[key]]
  buffered[[key]] <- if (is.null(seen)) {
    list(condition = cnd, count = 1L)
  } else if (repeated) {
    seen
  } else {
    list(condition = seen$condition, count = seen$count + 1L)
  }
  conditions$warnings <- buffered
  invisible(NULL)
}

# Two occurrences are repetitions of one condition when they agree on identity:
# the class, the diagnostic, and the argument the warning is attributed to. The
# class is read from the condition; the other two are what is left of the
# rendered message once the parts that necessarily differ between grouping sets
# are removed -- which groups raised the warning, how many of that branch's
# groups did, and dplyr's pointer at the store holding the rest.
#
# What identifies a part as dplyr's is where it sits, not what it says, because
# everything dplyr's aggregation says a caller's own diagnostic can say too: a
# diagnostic can open `There were 3 warnings in ...`, and cli renders its second
# line at column zero exactly as it renders a bullet. So the header is what
# precedes the first bullet, a grouping-value bullet is one written before the
# `Caused by` line that introduces the caller's own diagnostic, and the pointer
# at the store is the last line of a message whose header said there was more
# than one warning to point at.
#
# Each part is matched as the line it was written as -- `message_line_runs()`
# below -- so that the console width decides nothing, and removed as the lines
# it was rendered onto. Every line kept is kept as it arrived: nothing a caller
# wrote is rewritten into what another branch wrote.
#
# What is left reads a format dplyr does not promise, and is chosen for which
# way it fails: wording dplyr changes stops matching, the identities stay
# distinct, and every occurrence is reported, which is what happens today. It
# can never collapse a warning that genuinely differs.
branch_warning_identity <- function(cnd) {
  lines <- strsplit(conditionMessage(cnd), "\n", fixed = TRUE)[[1L]]
  runs <- message_line_runs(lines)
  written <- written_message_lines(lines, runs)
  # `!` opens the caller's own diagnostic, so a message dplyr attributed to no
  # argument still has a bullet where its header ends. Both spellings of the
  # informational one are matched because the symbol is cli's and follows
  # `cli.unicode`.
  first_bullet <- match(TRUE, grepl("^[i\u2139!] ", written))
  cause <- match(TRUE, grepl("^Caused by ", written))
  removed <- rep(FALSE, length(runs))

  header <- if (is.na(first_bullet) || first_bullet == 1L) {
    ""
  } else {
    paste(written[seq_len(first_bullet - 1L)], collapse = " ")
  }
  header_match <- regmatches(
    header,
    regexec("^There (were|was) ([0-9]+) warnings? in ", header)
  )[[1L]]
  aggregated <- length(header_match) > 0L
  # `regmatches()` returns the whole match ahead of the two groups, so the
  # count is the third element.
  warning_count <- if (aggregated) {
    as.integer(header_match[[3L]])
  } else {
    NA_integer_
  }
  if (aggregated) {
    removed[seq_len(first_bullet - 1L)] <- TRUE
  }
  if (!is.na(cause)) {
    removed <- removed |
      (grepl("^[i\u2139] In group ", written) & seq_along(written) < cause)
  }
  # The pointer's backticks are optional because cli writes the call as an
  # `x-r-run` hyperlink where the terminal takes one, and the backticks are what
  # the link replaces -- so removing the escapes is necessary for this line and
  # not sufficient (#217).
  last <- length(written)
  appended <- aggregated &&
    warning_count > 1L &&
    grepl(
      "^[i\u2139] Run `?dplyr::last_dplyr_warnings\\(\\)`?",
      written[[last]]
    )
  if (appended) {
    removed[[last]] <- TRUE
  }

  paste(
    c(class(cnd), lines[unlist(runs[!removed])]),
    collapse = "\n"
  )
}

# dplyr attaches no context to a message, so its class and its text are the
# whole of what tells two apart.
message_identity <- function(cnd) {
  paste(c(class(cnd), conditionMessage(cnd)), collapse = "\n")
}

# The message as the lines it was written as, each one the indices of the lines
# cli rendered it onto: a line it cannot fit is wrapped onto continuations it
# indents by two spaces. Reading a part off the rendered lines instead would
# make the console width and the length of the grouping values decide what gets
# matched -- the ticket's own reproduction wrapped its grouping-value bullet at
# 60 columns and dplyr's opening sentence at 24, and reported three and two
# conditions for a plan that raises one.
message_line_runs <- function(lines) {
  wrapped <- grepl("^  ", lines) & seq_along(lines) > 1L
  unname(split(seq_along(lines), cumsum(!wrapped)))
}

# Each run rejoined to the one line it was written as, with cli's rendering
# taken back off it. The identity and the argument restatement both read
# messages through this, which is what keeps the two readings one: a message the
# identity reads as three written lines is a message the restatement reads as
# the same three.
#
# Every pattern either reader matches is anchored at the start of a line, so
# cli's rendering has to be undone before either reads. The wrapping is undone
# by the runs above; the styling and the links are undone here. ADR 0021's *No
# rendering decision takes part in the identity* is authoritative for why all
# three are excluded. `link` is spelled although it is the default, because
# stripping the hyperlink is half of what this call is here for rather than
# incidental to it.
#
# This is a *reading*. `branch_warning_identity()` assembles its key from the
# lines as they arrived, so nothing here can make two diagnostics that differ
# only by an escape sequence into one identity. The restatement is the one
# reader that puts a line it read back into a message, and a restated line is
# therefore rendered plain -- accepted rather than worked around, and recorded
# in ADR 0022 beside the wrapping such a line already loses.
#
# cli needs no availability guard: it is an Import of this package, and every
# error path crosses it, `abort_marginplyr()` above expanding its template
# through `cli::format_inline()` (ADR 0023). `ansi_strip()` learned `link` in
# cli 3.3.0, so this reader is satisfied by anything DESCRIPTION's
# `cli (>= 3.4.0)` admits.
written_message_lines <- function(lines, runs) {
  lines <- cli::ansi_strip(lines, link = TRUE)
  vapply(
    runs,
    function(run) paste(sub("^ +", "", lines[run]), collapse = " "),
    character(1)
  )
}

# Replays what the branches withheld: one report per distinct identity, each
# saying how many further grouping sets raised it. The conditions are replayed
# in the order the branches raised them, and the reported occurrence is the
# first, so a plan that raises nothing new reads as one branch's report.
# ADR 0035 selects outcomes from caught conditions: interruption survives a
# caught replay failure; otherwise the earlier branch error takes precedence.
# With neither pending, replay errors propagate as raised.
#
# The count line is marginplyr's own sentence and is inside ADR 0023's rule,
# where everything else this module writes is outside it: the only value
# interpolated is an integer marginplyr counted. `format_error_bullets()` stays
# around it because this is appended to a rendered message rather than raised,
# so the `i` has to be rendered here.
#
# ADR 0021's contract is untouched. The warning's identity is computed when a
# branch buffers it, before this line exists. A warning whose identity the
# translation reported is not reported again.
report_branch_warnings <- function(conditions) {
  tryCatch({
    for (key in names(conditions$warnings)) {
      if (key %in% conditions$reported_warnings) next
      entry <- conditions$warnings[[key]]
      cnd <- entry$condition
      if (entry$count > 1L) {
        cnd$message <- paste0(
          cnd$message,
          "\n",
          rlang::format_error_bullets(c(i = cli::pluralize(
            "{entry$count - 1L} further grouping set{?s} raised this warning."
          )))
        )
      }
      warning(cnd)
    }
  }, error = function(cnd) {
    conditions$replay_error <- cnd
  }, interrupt = function(cnd) {
    conditions$interrupt <- conditions$interrupt %||% cnd
  })
  if (!is.null(conditions$interrupt)) {
    outcome <- coalesce_margin_interrupts(
      margin_interrupt_outcome(conditions), conditions
    )
    signal_margin_interrupt(outcome)
  }
  if (!is.null(conditions$replay_error)) {
    stop(conditions$error %||% conditions$replay_error)
  }
  invisible(NULL)
}

# The label dplyr quotes an argument by, reproduced so that the expression
# marginplyr handed it can be recognised in a context it rendered. Plain
# `rlang::as_label()`, through `expression_label()`, under dplyr's `name = `
# convention is what this uses, rather than dplyr's `expr_as_label()`. What
# this site writes is a condition label, and that is what ADR 0022 decides; a
# name a caller reads back falls the other way, under the same ADR's amendment
# for #439.
#
# Each of `dots` is a quosure, the form every summary argument keeps from its
# capture at the public verb on (ADR 0007).
summary_argument_labels <- function(dots) {
  arg_names <- names(dots)
  if (is.null(arg_names)) {
    arg_names <- rep("", length(dots))
  }
  vapply(
    seq_along(dots),
    function(i) {
      label <- expression_label(rlang::quo_get_expr(dots[[i]]))
      if (nzchar(arg_names[[i]])) {
        paste0(arg_names[[i]], " = ", label)
      } else {
        label
      }
    },
    character(1)
  )
}

# What one branch hands dplyr, mapped to what the caller wrote. `caller_labels`
# is the label half of what `new_summary_arguments()` built: the caller's label
# for each dot, kept beside the dots since planning because the rewrites do not
# preserve position (ADR 0022). The lengths agree here or stop the operation,
# as an invariant rather than a Package condition (ADR 0015): a map built from
# a misaligned pair would quote one argument's expression under another. `NULL`
# is a caller with no spelling to restore, and maps nothing.
#
# A label several dots share is kept only where the callers' own labels agree,
# since the replacement is then the same whichever dot dplyr meant; where they
# differ the entry is dropped and the quotation stays as dplyr wrote it. An
# entry no rewrite changed is dropped as well, having nothing to restate.
#
# Where two labels the branch handed dplyr would be quoted alike, an
# `identities` attribute holds the map `buffer_branch_warning()`'s identity
# reads instead, in which each such quotation also carries its dot's position,
# which every branch shares.
branch_argument_map <- function(dots, caller_labels) {
  stopifnot(length(dots) == length(caller_labels))

  labels <- summary_argument_labels(dots)
  written <- unique(labels)
  restored <- vapply(
    written,
    function(label) {
      candidates <- unique(caller_labels[labels == label])
      if (length(candidates) == 1L) candidates else NA_character_
    },
    character(1),
    USE.NAMES = FALSE
  )
  keep <- !is.na(restored) & restored != written
  map <- stats::setNames(restored[keep], written[keep])

  quoted <- ifelse(is.na(restored), written, restored)
  shared <- quoted %in% quoted[duplicated(quoted)]
  if (any(shared)) {
    identities <- ifelse(
      shared, paste0(quoted, " <dot ", match(written, labels), ">"), quoted
    )
    attr(map, "identities") <- stats::setNames(
      identities[keep | shared], written[keep | shared]
    )
  }
  map
}

# The argument bullet, restated to quote the expression the caller wrote. The
# span inside the backticks is replaced where it equals exactly one branch
# dot's label, and left where it is otherwise; nothing around it moves.
# ADR 0022 is authoritative for what the span is compared against and for how
# the restatement degrades.
#
# `rendered` says which shape the message has rather than what to do with it: a
# warning carries the text dplyr rendered before signalling, and an error's
# `$message` is the structured bullet alone. What each shape means for the
# restatement is `dplyr_message_runs()` below, in one piece.
restate_condition_arguments <- function(cnd, restatements) {
  if (length(restatements) == 0L || !is.character(cnd$message)) {
    return(cnd)
  }
  restated <- vapply(
    cnd$message,
    restate_argument_lines,
    character(1),
    restatements = restatements,
    rendered = inherits(cnd, "warning"),
    USE.NAMES = FALSE
  )
  # The names carry the bullet markers of a structured condition, so they are
  # put back rather than left to `vapply()`, which would otherwise name each
  # element after the text it was rendered from.
  cnd$message <- stats::setNames(restated, names(cnd$message))
  cnd
}

# Which written lines of a message are dplyr's to restate, which is the whole
# of the bound and is therefore in one place.
#
# A rendered warning carries the caller's own diagnostic after its `Caused by`
# line, and a diagnostic can spell anything -- including dplyr's bullet over a
# label a branch really handed dplyr -- so only what precedes that line is
# dplyr's. A rendered message with no such line is left whole: that is dplyr's
# aggregation of a caller diagnostic that rendered empty, among everything that
# is not an aggregation at all, and telling those apart would need the reading
# of dplyr's format this declines to do. An error's `$message` is dplyr's
# bullet alone, the caller's diagnostic being `$parent`, so nothing bounds it.
dplyr_message_runs <- function(written, rendered) {
  if (!rendered) {
    return(seq_along(written))
  }
  cause <- match(TRUE, grepl("^Caused by ", written))
  if (is.na(cause)) {
    return(integer())
  }
  seq_len(cause - 1L)
}

# The message is read as the lines it was written as --
# `written_message_lines()`, the same reading the identity uses, and for the
# same reason: cli wraps a bullet it cannot fit, and a span read off the line
# a bullet opens is a prefix of the label at any narrow width. Reading one
# line at a time restored the spelling at 80 columns and not at 40, which made
# the console width decide how many conditions a caller receives.
#
# A run that is restated collapses to the one line it was written as, since
# what replaces it is a line of a different length and cli is no longer there
# to wrap it. A message in which nothing is restated is returned as the object
# that arrived, not rebuilt from its lines: rebuilding dropped a trailing
# newline, which is a byte the degradation contract says this may not touch.
# The same guard restores a restated message's trailing newline, of which
# splitting keeps all but one.
restate_argument_lines <- function(text, restatements, rendered) {
  # An empty message needs no guard of its own: it splits into no lines, so
  # there is no run to restate and the unchanged path below returns it.
  lines <- strsplit(text, "\n", fixed = TRUE)[[1L]]
  runs <- message_line_runs(lines)
  written <- written_message_lines(lines, runs)
  restatable <- dplyr_message_runs(written, rendered)

  changed <- FALSE
  pieces <- vector("list", length(runs))
  for (i in seq_along(runs)) {
    restated <- if (i %in% restatable) {
      restate_argument_bullet(written[[i]], restatements)
    } else {
      written[[i]]
    }
    if (identical(restated, written[[i]])) {
      pieces[[i]] <- lines[runs[[i]]]
    } else {
      pieces[[i]] <- restated
      changed <- TRUE
    }
  }
  if (!changed) {
    return(text)
  }

  restated <- paste(unlist(pieces, use.names = FALSE), collapse = "\n")
  if (endsWith(text, "\n")) {
    restated <- paste0(restated, "\n")
  }
  restated
}

# `In argument:` opens the bullet, carrying cli's informational marker in a
# rendered warning and no marker at all in a structured error, where the `i` is
# the name of the message vector rather than part of its text. The span is read
# to the last backtick on the line, because a non-syntactic name the caller
# wrote puts backticks inside it.
#
# The trailing period is captured rather than required, and put back as it was
# found: eager dplyr ends the sentence with one and dbplyr does not, and the
# sentence around the span belongs to whichever raised the condition
# (ADR 0022).
restate_argument_bullet <- function(line, restatements) {
  found <- regmatches(
    line,
    regexec("^([i\u2139] )?In argument: `(.*)`(\\.)?$", line)
  )[[1L]]
  if (length(found) == 0L) {
    return(line)
  }
  restored <- unname(restatements[found[[3L]]])
  if (is.na(restored)) {
    return(line)
  }
  paste0(found[[2L]], "In argument: `", restored, "`", found[[4L]])
}

# Rewrites the internal grouping-column names dplyr built the context from into
# the names the caller wrote. Finding one is a search for a literal marginplyr
# planted rather than a parse of dplyr's format, which is why this half carries
# none of the fragility `branch_warning_identity()` above does.
#
# One pass over the text rather than one `gsub()` per key, so that no token can
# be found inside another: a fixed replacement of `..marginplyr_key_1` corrupts
# the `..marginplyr_key_10` a plan of ten grouping columns allocates. Longest
# token first, because a Perl-compatible alternation matches the first branch
# that fits rather than the longest.
restate_margin_keys <- function(text, keys) {
  if (length(keys) == 0L || length(text) == 0L) {
    return(text)
  }
  keys <- keys[order(nchar(names(keys)), decreasing = TRUE)]
  pattern <- paste0(
    "(?:",
    paste0(gsub("([^[:alnum:]_])", "\\\\\\1", names(keys)), collapse = "|"),
    ")"
  )
  matches <- gregexpr(pattern, text, perl = TRUE)
  regmatches(text, matches) <- lapply(
    regmatches(text, matches),
    function(found) unname(keys[found])
  )
  text
}
