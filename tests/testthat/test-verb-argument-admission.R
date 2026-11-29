# Three admission rules that keep a mistake from becoming a plausible result.
#
# `...` accepts any named expression, so an argument name the verb does not
# have becomes a constant summary column instead of an error; an input
# without dplyr methods reached `group_vars()` and reported an internal
# generic rather than the argument the caller supplied; and an Option argument
# validated with `match.arg()` accepted abbreviations nothing documents.

admission_data <- function() {
  data.frame(g = c("a", "a", "b"), v = c(1, 2, 3))
}

# The guidance the one removed option carries.
removed_groups_guidance <- "\ni Margin-summary results are always ungrouped\\."

# Two tests stood here, `a removed option is reported instead of summarized`
# and `a near miss on a removed option names what the caller wrote`. Both were
# written against `.sort`, which ADR 0018 returned as a live argument: a name
# the verb has matches its own formal and never reaches `...`, so neither test
# entered the branch it existed for any more, while both still passed.
#
# They were not repointed at `.groups`, because the test below already makes
# both assertions about the one removed option left, in the same order and more
# tightly. Repointing would have duplicated it rather than covering anything.
test_that("every removed option answers its near misses the same way", {
  # `.groups` reached the table by way of a bespoke check that matched the name
  # exactly, so its misspellings used to fall through to the generic "captured
  # as a summary" message. The guidance is a property of the option, not of how
  # the caller spelled it. Both messages also name what the caller wrote: a
  # caller who wrote `.groupss` never wrote `.groups`, and an error naming only
  # the option they were reaching for sends them looking for a word that is not
  # in their code.
  #
  # The `;` that joined the guidance to each refusal is the break between the
  # main line and its `i` bullet since #223 re-authored this file, so both
  # patterns below read across it. That is what keeps them assertions about one
  # message rather than two: the guidance is asserted where the refusal that
  # carries it is, not merely somewhere in the corpus.
  expect_error(
    summarize_with_margins(
      admission_data(),
      s = sum(v),
      .grouping = rollup(g),
      .groups = "drop"
    ),
    paste0(
      "`summarize_with_margins\\(\\)` has no `\\.groups` argument\\.",
      removed_groups_guidance
    ),
    class = "marginplyr_error"
  )

  expect_error(
    summarize_with_margins(
      admission_data(),
      s = sum(v),
      .grouping = rollup(g),
      .groupss = "drop"
    ),
    paste0(
      "`\\.groupss` is not an argument.+neither is the `\\.groups` it ",
      "resembles\\.", removed_groups_guidance
    ),
    class = "marginplyr_error"
  )
})

# The order the two checks over `...` run in, which nothing else pins. An
# option-shaped name is answered by the option guidance whether or not the
# caller left it empty, so `check_empty_summaries()` runs after
# `check_option_named_summaries()` rather than before it (#340). Moving it back
# ahead leaves every other test in the suite green and changes only the message
# below.
test_that("a removed option left empty is still answered as a removed one", {
  expect_error(
    summarize_with_margins(
      admission_data(),
      .groups = ,
      s = sum(v),
      .grouping = rollup(g)
    ),
    paste0(
      "`summarize_with_margins\\(\\)` has no `\\.groups` argument\\.",
      removed_groups_guidance
    ),
    class = "marginplyr_error"
  )
})

test_that("the synonym answers removed options identically", {
  # `summarise_with_margins()` is the same object, but the option names are read
  # from formals and the messages name one spelling, so the synonym is where a
  # divergence would show first. Comparing the messages asserts that directly;
  # a pattern per spelling would pass while the two drifted apart.
  removed_option_message <- function(verb, option) {
    spliced <- stats::setNames(list(TRUE), option)
    condition <- rlang::catch_cnd(
      verb(admission_data(), s = sum(v), .grouping = rollup(g), !!!spliced),
      classes = "marginplyr_error"
    )
    conditionMessage(condition)
  }

  for (option in c(".groups", ".groupss")) {
    expect_identical(
      removed_option_message(summarise_with_margins, option),
      removed_option_message(summarize_with_margins, option)
    )
  }
})

test_that("the first option-shaped name written is the one reported", {
  # `.groups` had its own check ahead of this loop, so it won wherever it
  # appeared in the call. It has no such standing now, and both orders are
  # asserted because either one alone would also pass under a rule that ranked
  # removed options above near misses.
  reported <- function(...) {
    spliced <- list(...)
    conditionMessage(rlang::catch_cnd(
      summarize_with_margins(
        admission_data(),
        s = sum(v),
        .grouping = rollup(g),
        !!!spliced
      ),
      classes = "marginplyr_error"
    ))
  }

  expect_match(
    reported(.margin_labels = "ALL", .groups = "drop"),
    "Did you mean `\\.margin_label`"
  )
  expect_match(
    reported(.groups = "drop", .margin_labels = "ALL"),
    "has no `\\.groups` argument"
  )
})

test_that("a misspelled option names the argument it resembles", {
  expect_error(
    summarize_with_margins(
      admission_data(),
      s = sum(v),
      .grouping = rollup(g),
      .margin_labels = "ALL"
    ),
    "Did you mean `.margin_label`"
  )
  expect_error(
    summarize_with_margins(
      admission_data(),
      s = sum(v),
      .groupings = rollup(g)
    ),
    "Did you mean `.grouping`"
  )
  expect_error(
    summarize_with_margins(
      admission_data(),
      s = sum(v),
      .grouping = rollup(g),
      .duplicate = "drop"
    ),
    "Did you mean `.duplicates`"
  )
  expect_error(
    summarize_with_margins(
      admission_data(),
      s = sum(v),
      .grouping = rollup(g),
      .ids = "set"
    ),
    "Did you mean `.id`"
  )
  expect_error(
    summarize_with_margins(
      admission_data(),
      s = sum(v),
      .grouping = rollup(g),
      .sorts = "data"
    ),
    paste0(
      "^`\\.sorts` is not an argument of `summarize_with_margins\\(\\)`, ",
      "so it was captured as a summary named `\\.sorts`\\.\n",
      "i Did you mean `\\.sort`\\?\n",
      "i Rename the summary if the column is intended\\.$"
    ),
    class = "marginplyr_error"
  )
})

test_that("a short name beside a short option is refused, unlike summarise()", {
  # `.by` and `.id` are short enough that one insertion or deletion reaches
  # names native `summarise()` would return as columns. The refusal is the
  # documented difference in *Relationship to dplyr summaries*, and a
  # dot-prefixed name further from every option is still a column.
  for (verb in list(summarize_with_margins, summarise_with_margins)) {
    for (case in list(c(".y", ".by"), c(".i", ".id"))) {
      spliced <- stats::setNames(list(quote(mean(v))), case[[1L]])
      expect_error(
        verb(admission_data(), !!!spliced, .grouping = rollup(g)),
        paste0(
          "Did you mean `\\", case[[2L]], "`\\?\n",
          "i Rename the summary if the column is intended\\."
        ),
        class = "marginplyr_error"
      )
    }
    expect_named(
      verb(admission_data(), .x = mean(v), .grouping = rollup(g)),
      c("g", ".x")
    )
  }
})

test_that("a name callers write on purpose is left alone", {
  # `.group` is one character from the removed `.groups`, so the net would read
  # it as a misspelling. It is a column callers produce deliberately, and it is
  # exempt for that reason — not because of anything about the distance, which
  # is the same one-character deletion that makes `.duplicate` worth catching.
  expect_named(
    summarize_with_margins(
      admission_data(),
      .group = max(v),
      .grouping = rollup(g)
    ),
    c("g", ".group")
  )
  # The exemption is the name, not a prefix of it: the option itself and its
  # other near misses are still answered.
  for (misspelling in c(".groups", ".groupss")) {
    spliced <- stats::setNames(list("drop"), misspelling)
    expect_error(
      summarize_with_margins(
        admission_data(),
        s = sum(v),
        .grouping = rollup(g),
        !!!spliced
      ),
      "Margin-summary results are always ungrouped",
      class = "marginplyr_error"
    )
  }
})

test_that("the check is scoped to names that resemble an option", {
  # A leading dot is ordinary in an output name, and only an exact match or a
  # one-character difference is treated as a mistake.
  expect_named(
    summarize_with_margins(
      admission_data(),
      .n = dplyr::n(),
      .grouping = rollup(g)
    ),
    c("g", ".n")
  )
  expect_named(
    summarize_with_margins(
      admission_data(),
      .total_by_region = sum(v),
      .grouping = rollup(g)
    ),
    c("g", ".total_by_region")
  )
  expect_named(
    summarize_with_margins(
      admission_data(),
      s = sum(v),
      .grouping = rollup(g),
      .id = ".set"
    ),
    c("g", ".set", "s")
  )
  # `.data` and `...` are formals but not options a caller can misspell into
  # `...`, so they are kept out of the comparison. Counting `.data` made
  # `.date` — an ordinary output name — a near miss.
  expect_named(
    summarize_with_margins(
      admission_data(),
      .date = max(v),
      .grouping = rollup(g)
    ),
    c("g", ".date")
  )
})

test_that("an exact live option in `...` is answered as one that arrived there", {
  # A name the verb has matches its own formal when written, so one in `...`
  # was spliced or computed. The near-miss answer would deny that the argument
  # exists and offer the caller's own spelling back as the correction (#1852).
  live_options <- list(
    .by = "g",
    .grouping = quote(rollup(g)),
    .margin_label = "ALL",
    .margin_label_position = "first",
    .check_margin_label = TRUE,
    .check_share_source = TRUE,
    .duplicates = "drop",
    .id = "set",
    .sort = "data"
  )
  expected <- function(name) {
    paste0(
      "`", name, "` reached `...` through a spliced or computed name, ",
      "so it was captured as a summary named `", name, "`.\n",
      "i Pass `", name, "` as a named argument of the call, wrapping the ",
      "whole call in `rlang::inject()` or `do.call()` to supply it from a ",
      "list.\n",
      "i Rename the summary if the column is intended."
    )
  }
  reported <- function(expr) {
    cnd <- rlang::catch_cnd(expr, classes = "marginplyr_error")
    expect_s3_class(cnd, "marginplyr_error")
    conditionMessage(cnd)
  }

  # Each message is read before it is compared: `expect_identical()` quotes its
  # argument with injection, which would splice the list into the call it
  # records and hand the option to its formal instead of to `...`.
  for (verb in list(summarize_with_margins, summarise_with_margins)) {
    for (name in names(live_options)) {
      spliced <- live_options[name]
      message <- reported(verb(admission_data(), s = sum(v), !!!spliced))
      expect_identical(message, expected(name))
    }
  }

  nm <- ".id"
  glued <- reported(summarize_with_margins(
    admission_data(), s = sum(v), "{nm}" := "set", .grouping = rollup(g)
  ))
  expect_identical(glued, expected(".id"))
  unquoted <- reported(summarize_with_margins(
    admission_data(), s = sum(v), !!nm := "set", .grouping = rollup(g)
  ))
  expect_identical(unquoted, expected(".id"))
})

test_that("the option check survives splicing", {
  spliced <- list(.groups = "drop")

  expect_error(
    summarize_with_margins(
      admission_data(),
      s = sum(v),
      .grouping = rollup(g),
      !!!spliced
    ),
    class = "marginplyr_error"
  )
})

# Every fixed-vocabulary option, paired with the verb that takes it and the
# values that verb accepts. The vocabularies are read from the shared constants
# rather than written out again here, so a vocabulary that grows is covered
# without an edit; test-grouping-interface.R holds each verb's formal to the
# same constants, which is what makes reading them here an assertion about the
# documented signature rather than a tautology.
option_vocabulary_cases <- function() {
  margin_verbs <- c(
    "summarize_with_margins",
    "summarise_with_margins",
    "expand_with_margins",
    "nest_with_margins",
    "nest_by_with_margins"
  )
  nesting_verbs <- c("nest_with_margins", "nest_by_with_margins")

  cases <- list()
  for (verb in margin_verbs) {
    duplicates <- if (verb %in% nesting_verbs) {
      nest_duplicates_choices
    } else {
      margin_duplicates_choices
    }
    cases <- c(cases, list(
      list(verb = verb, option = ".duplicates", values = duplicates),
      list(
        verb = verb,
        option = ".margin_label_position",
        values = margin_label_position_choices
      ),
      list(verb = verb, option = ".sort", values = margin_sort_choices)
    ))
  }
  # `inspect_grouping()` reads a plan rather than executing one, so it takes
  # `.duplicates` and its own `.format` but no Margin presentation options.
  c(cases, list(
    list(
      verb = "inspect_grouping",
      option = ".duplicates",
      values = margin_duplicates_choices
    ),
    list(
      verb = "inspect_grouping",
      option = ".format",
      values = grouping_format_choices
    )
  ))
}

# The arguments every case supplies whatever it is testing, so that a verb's
# own requirements are stated once. A summary is added only where the verb
# demands one.
option_call_args <- function(verb, grouping = quote(rollup(g))) {
  args <- list(quote(admission_data()), .grouping = grouping)
  if (verb %in% c("summarize_with_margins", "summarise_with_margins")) {
    args <- c(args, list(s = quote(sum(v))))
  }
  args
}

call_with_option <- function(verb, option, value,
                             grouping = quote(rollup(g))) {
  args <- option_call_args(verb, grouping = grouping)
  # Single-bracket assignment from a list, because `args[[option]] <- NULL`
  # removes the element instead of writing one: the call would then omit the
  # option and exercise its default, which is the very thing the `NULL` case
  # below asserts is not what happens.
  args[option] <- list(value)
  eval(rlang::call2(verb, !!!args))
}

# The same call with the option never written, which is what a forwarded
# vocabulary has to agree with.
call_without_option <- function(verb) {
  eval(rlang::call2(verb, !!!option_call_args(verb)))
}

option_case_label <- function(case, value) {
  written <- if (length(value) == 1L) {
    paste0("\"", value, "\"")
  } else {
    paste0("c(", paste0("\"", value, "\"", collapse = ", "), ")")
  }
  paste0(case$verb, "(", case$option, " = ", written, ")")
}

# The one message a rejected value may produce, built from the vocabulary the
# case says the verb accepts. Asserting the whole sentence rather than a
# pattern is what holds a verb to its own vocabulary: a message enumerating one
# value more or fewer is a different string.
#
# The `{.or}` join is written out rather than produced by cli, although the
# refusal is now authored as `{.or {.val {choices}}}` (#223, ADR 0023). What
# this asserts is the vocabulary a verb offers, and an expectation built by the
# call under test's own joiner would agree with it however it joined -- so the
# sentence has to be spelled here to be an assertion at all.
expected_vocabulary_message <- function(case) {
  offered <- paste0("\"", case$values, "\"")
  joined <- if (length(offered) < 3L) {
    paste(offered, collapse = " or ")
  } else {
    last <- length(offered)
    paste0(paste(offered[-last], collapse = ", "), ", or ", offered[[last]])
  }
  paste0("`", case$option, "` must be one of ", joined, ".")
}

option_rejection_message <- function(verb, option, value) {
  condition <- rlang::catch_cnd(
    call_with_option(verb, option, value),
    classes = "marginplyr_error"
  )
  if (is.null(condition)) {
    return(NA_character_)
  }
  conditionMessage(condition)
}

test_that("every documented option value is accepted", {
  # The other half of the vocabulary contract, and the half that makes the
  # rejection messages below assertions rather than assumptions: no verb may
  # refuse a value its own rejection message offers.
  refused <- character()

  for (case in option_vocabulary_cases()) {
    for (value in case$values) {
      accepted <- tryCatch(
        {
          call_with_option(case$verb, case$option, value)
          TRUE
        },
        marginplyr_error = function(cnd) FALSE
      )
      if (!accepted) {
        refused <- c(refused, option_case_label(case, value))
      }
    }
  }

  expect_identical(refused, character())
})

test_that("named scalar Option values behave like their unnamed equivalents", {
  for (case in option_vocabulary_cases()) {
    for (value in case$values) {
      expect_identical(
        call_with_option(case$verb, case$option, c(label = value)),
        call_with_option(case$verb, case$option, value),
        info = option_case_label(case, value)
      )
    }
  }
})

test_that("named duplicate policies refuse, drop, or keep repeated sets", {
  repeated <- grouping_sets(grouping_set(g), grouping_set(), grouping_set(g))
  unique_sets <- grouping_sets(grouping_set(g), grouping_set())

  for (case in option_vocabulary_cases()) {
    if (!identical(case$option, ".duplicates")) {
      next
    }
    expect_error(
      call_with_option(case$verb, ".duplicates", c(label = "error"), repeated),
      "Duplicate grouping sets",
      class = "marginplyr_error"
    )
    expect_identical(
      call_with_option(case$verb, ".duplicates", c(label = "drop"), repeated),
      call_with_option(case$verb, ".duplicates", "error", unique_sets),
      info = case$verb
    )
    if ("keep" %in% case$values) {
      expect_identical(
        call_with_option(case$verb, ".duplicates", c(label = "keep"), repeated),
        call_with_option(case$verb, ".duplicates", "keep", repeated),
        info = case$verb
      )
    } else {
      expect_error(
        call_with_option(case$verb, ".duplicates", c(label = "keep"), repeated),
        "`\\.duplicates` must be one of",
        class = "marginplyr_error"
      )
    }
  }
})

test_that("named Margin order and factor-label position select their values", {
  data <- data.frame(
    fixed = c("z", "a"),
    g = factor(c("b", "a"), levels = c("b", "a")),
    v = 1:2
  )

  for (case in option_vocabulary_cases()) {
    if (!identical(case$option, ".sort")) {
      next
    }
    args <- option_call_args(case$verb)
    args[[1L]] <- data
    args$.by <- quote(fixed)
    args$.margin_label_position <- c(label = "first")
    unsorted <- eval(rlang::call2(case$verb, !!!args))
    expect_identical(levels(unsorted$g), c("Total", "b", "a"))

    args$.sort <- c(label = "none")
    none <- eval(rlang::call2(case$verb, !!!args))
    expect_identical(none, unsorted, info = case$verb)

    args$.sort <- c(label = "first")
    first <- eval(rlang::call2(case$verb, !!!args))
    expect_identical(first$fixed, c("a", "a", "z", "z"))
    expect_identical(as.character(first$g), c("Total", "a", "Total", "b"))
  }
})

test_that("the nesting verbs sort by the stored Margin order", {
  displayed <- local_displayed_margin_arg()
  for (verb in c("nest_with_margins", "nest_by_with_margins")) {
    first <- call_with_option(verb, ".sort", displayed("first", "last"))
    last <- call_with_option(verb, ".sort", displayed("last", "first"))
    expect_identical(first$g, c("Total", "a", "b"), info = verb)
    expect_identical(last$g, c("a", "b", "Total"), info = verb)
  }
})

test_that("Grouping inspection uses the stored format", {
  displayed <- local_displayed_margin_arg()
  plan <- call_with_option(
    "inspect_grouping", ".format", displayed("list", "text")
  )
  expect_identical(plan$included, list("g", character()))
})

test_that("an abbreviation of an option value is rejected", {
  displayed <- local_displayed_margin_arg()
  # `match.arg()` resolved any unambiguous prefix to the value it abbreviates,
  # so `.sort = "f"` and `.duplicates = "k"` were accepted (#110). Every
  # vocabulary here is distinct in its first character, so the one-character
  # prefix is exactly the abbreviation `match.arg()` would have taken.
  for (case in option_vocabulary_cases()) {
    for (value in case$values) {
      abbreviation <- substr(value, 1L, 1L)
      for (input in list(abbreviation, displayed(abbreviation, value))) {
        expect_identical(
          option_rejection_message(case$verb, case$option, input),
          expected_vocabulary_message(case),
          info = option_case_label(case, abbreviation)
        )
      }
    }
  }
})

test_that("the case table reaches every option on every verb that takes it", {
  # Every test below iterates that table and concludes something from what it
  # found, so a table that arrived empty -- or one an option quietly dropped
  # out of -- is a table that passes all of them. What this catches is an axis
  # being dropped, and not an axis never added: each entry's vocabulary is read
  # from the shared constants, while the verbs and the options are written out
  # in `option_vocabulary_cases()` and written out again here.
  cases <- option_vocabulary_cases()

  expect_gt(length(cases), 0L)
  expect_setequal(
    unique(vapply(cases, function(case) case$option, character(1L))),
    c(".duplicates", ".margin_label_position", ".sort", ".format")
  )
  expect_setequal(
    unique(vapply(cases, function(case) case$verb, character(1L))),
    c(
      "summarize_with_margins",
      "summarise_with_margins",
      "expand_with_margins",
      "nest_with_margins",
      "nest_by_with_margins",
      "inspect_grouping"
    )
  )
  # A one-value vocabulary would make the reordering case below identical to
  # the forwarded one, so it would assert acceptance and refusal at once.
  for (case in cases) {
    expect_true(
      length(case$values) > 1L,
      info = paste(case$verb, case$option)
    )
  }
})

test_that("a forwarded vocabulary resolves to the first value", {
  # The public formals spell their vocabularies out, so an argument nobody
  # wrote arrives as the whole vector and has to stand for its first entry.
  # `match_margin_choice()` cannot tell that from a caller who typed the same
  # vector, and the two are deliberately not told apart (#210): a function of
  # the caller's own that repeats the signature forwards exactly this vector,
  # and refusing it would break that wrapper while breaking nothing else.
  #
  # Asserted where the resolution happens, because a Margin result does not
  # show it. On any one input most values of `.duplicates` and
  # `.margin_label_position` produce the same result as each other, so a verb
  # resolving a forwarded vocabulary to the wrong member would return the right
  # answer anyway; the test below pairs this with what the verbs do.
  for (case in option_vocabulary_cases()) {
    expect_identical(
      match_margin_choice(case$values, case$values, case$option),
      case$values[[1L]],
      info = option_case_label(case, case$values)
    )
  }
})

test_that("every verb accepts the vocabulary its own signature spells out", {
  # The other half: that each verb hands its formal down far enough to be
  # resolved, and answers as though the argument had never been written.
  # Equality with the option left out is all this can assert -- see above --
  # and it is what fails if a verb starts refusing the vector its own default
  # supplies.
  for (case in option_vocabulary_cases()) {
    expect_identical(
      call_with_option(case$verb, case$option, case$values),
      call_without_option(case$verb),
      info = option_case_label(case, case$values)
    )
  }
})

test_that("a classed vocabulary does not select the default", {
  displayed <- local_displayed_margin_arg()
  for (case in option_vocabulary_cases()) {
    value <- displayed(case$values, case$values[[1L]])
    expect_identical(
      option_rejection_message(case$verb, case$option, value),
      expected_vocabulary_message(case),
      info = option_case_label(case, case$values)
    )
  }
})

test_that("a reordering of the vocabulary is refused", {
  # The vocabulary is read as the default because it is the spelling the
  # signature gives, not because its members are the permitted values in some
  # order. `rlang::arg_match()` and `rlang::arg_match0()` both accept any
  # permutation and are looser here, which is recorded in
  # investigation/rlang-arg-match-for-option-arguments.md.
  for (case in option_vocabulary_cases()) {
    reordered <- rev(case$values)
    expect_identical(
      option_rejection_message(case$verb, case$option, reordered),
      expected_vocabulary_message(case),
      info = option_case_label(case, reordered)
    )
  }
})

test_that("`NULL` is rejected by every option rather than taken as a default", {
  # `match.arg(NULL, choices)` returns `choices[1]`, so every Option argument
  # used to read a `NULL` as a request for its own default. #110 stopped that
  # along with the abbreviations above, and #144 settled it as a decision: the
  # *Option arguments* section on `?margin_verbs` states that a
  # `NULL` is an error rather than a request for the default. The untouched
  # formal is what selects a default, and it arrives as the whole vocabulary
  # rather than as a `NULL`.
  for (case in option_vocabulary_cases()) {
    expect_identical(
      option_rejection_message(case$verb, case$option, NULL),
      expected_vocabulary_message(case),
      info = paste0(case$verb, "(", case$option, " = NULL)")
    )
  }
})

test_that("a wholly invalid option value names only what the verb accepts", {
  displayed <- local_displayed_margin_arg()
  for (case in option_vocabulary_cases()) {
    for (input in list("zzz", displayed("zzz", case$values[[1L]]))) {
      expect_identical(
        option_rejection_message(case$verb, case$option, input),
        expected_vocabulary_message(case),
        info = option_case_label(case, "zzz")
      )
    }
  }
})

test_that("a diagnostic offering a `.duplicates` policy offers a real one", {
  # The rejection message above is not the only place a vocabulary is spoken
  # aloud: refusing a duplicate grouping set names the policies that would have
  # accepted it. That message enumerated `"drop"` and `"keep"` from a constant,
  # so the nesting verbs told a caller to use a value they then refuse — the
  # same defect as #110, one message further in.
  duplicated_sets <- grouping_sets(grouping_set(g), grouping_set(g))

  refusal <- function(verb) {
    args <- option_call_args(verb, grouping = duplicated_sets)
    conditionMessage(rlang::catch_cnd(
      eval(rlang::call2(verb, !!!args)),
      classes = "marginplyr_error"
    ))
  }

  for (case in option_vocabulary_cases()) {
    if (!identical(case$option, ".duplicates")) {
      next
    }
    message <- refusal(case$verb)
    expect_match(
      message,
      "^Duplicate grouping sets were produced",
      info = case$verb
    )
    for (value in setdiff(margin_duplicates_choices, case$values)) {
      expect_false(
        grepl(paste0("\"", value, "\""), message, fixed = TRUE),
        info = paste(case$verb, value)
      )
    }
    for (value in setdiff(case$values, "error")) {
      expect_true(
        grepl(paste0("\"", value, "\""), message, fixed = TRUE),
        info = paste(case$verb, value)
      )
    }
  }
})

test_that("the nesting verbs answer `.duplicates = \"keep\"` in their terms", {
  displayed <- local_displayed_margin_arg()
  # The narrower formal used to be widened before validation and taken away
  # again by a second guard, so the rejection message named `"keep"` and the
  # verb then refused it (#110). One vocabulary owns the answer now, and the
  # message the caller sees is the one every other invalid value gets.
  for (verb in c("nest_with_margins", "nest_by_with_margins")) {
    for (input in list("keep", displayed("keep", "drop"))) {
      expect_identical(
        option_rejection_message(verb, ".duplicates", input),
        "`.duplicates` must be one of \"error\" or \"drop\".",
        info = verb
      )
    }
  }
})

test_that("input that dplyr cannot group is rejected in the caller's terms", {
  remedy <- paste0(
    "Convert it to a data frame or a lazy table that supports dplyr verbs ",
    "first."
  )
  inputs <- list(
    character = "x",
    numeric = 1,
    matrix = as.matrix(admission_data()),
    list = as.list(admission_data())
  )
  for (shape in names(inputs)) {
    raised <- expect_error(
      summarize_with_margins(
        inputs[[shape]],
        s = sum(v),
        .grouping = rollup(g)
      ),
      "must be a data frame or a lazy table",
      class = "marginplyr_error",
      info = shape
    )
    expect_match(conditionMessage(raised), remedy, fixed = TRUE, info = shape)
  }

  raised <- expect_error(
    summarize_with_margins(NULL, s = sum(v), .grouping = rollup(g)),
    "`NULL` was supplied"
  )
  expect_match(conditionMessage(raised), remedy, fixed = TRUE)
})

test_that("every entry point admits input the same way", {
  input <- as.matrix(admission_data())
  # The same message, not merely the same class: the nesting verbs reject a
  # matrix on their own narrower whitelist too, which would satisfy a
  # class-only assertion while answering the caller with the classes that nest.
  admission_message <- "must be a data frame or a lazy table"

  expect_error(
    expand_with_margins(input, .grouping = rollup(g)),
    admission_message,
    class = "marginplyr_error"
  )
  expect_error(
    nest_with_margins(input, .grouping = rollup(g)),
    admission_message,
    class = "marginplyr_error"
  )
  expect_error(
    nest_by_with_margins(input, .grouping = rollup(g)),
    admission_message,
    class = "marginplyr_error"
  )
  expect_error(
    inspect_grouping(input, .grouping = rollup(g)),
    admission_message,
    class = "marginplyr_error"
  )
})

# A specification in the data's position is an argument order slip, which no
# conversion answers (#1703).
test_that("a Grouping specification as `.data` is sent to `.grouping`", {
  spec <- rollup(g)
  calls <- list(
    summarize_with_margins = function() {
      summarize_with_margins(spec, s = sum(v))
    },
    expand_with_margins = function() expand_with_margins(spec),
    nest_with_margins = function() nest_with_margins(spec),
    nest_by_with_margins = function() nest_by_with_margins(spec),
    inspect_grouping = function() inspect_grouping(spec)
  )

  for (verb in names(calls)) {
    raised <- expect_error(
      calls[[verb]](),
      "must be a data frame or a lazy table",
      class = "marginplyr_error",
      info = verb
    )
    expect_match(
      conditionMessage(raised),
      "Pass the data first and the Grouping specification as `.grouping`.",
      fixed = TRUE,
      info = verb
    )
    expect_no_match(conditionMessage(raised), "Convert it", info = verb)
  }
})

test_that("non-tabular Arrow objects use the general admission refusal", {
  skip_if_suggest_absent("arrow")

  table <- arrow::Table$create(admission_data())
  dataset <- arrow::InMemoryDataset$create(table)
  inputs <- list(
    scanner = dataset$NewScan()$Finish(),
    scalar = arrow::Scalar$create(1),
    array = arrow::Array$create(1:2),
    chunked_array = arrow::ChunkedArray$create(1:2),
    schema = arrow::schema(v = arrow::int32()),
    field = arrow::field("v", arrow::int32()),
    data_type = arrow::int32()
  )
  main <- "must be a data frame or a lazy table that supports dplyr verbs"
  remedy <- paste0(
    "Convert it to a data frame or a lazy table that supports dplyr verbs ",
    "first."
  )

  for (shape in names(inputs)) {
    raised <- expect_error(
      summarize_with_margins(
        inputs[[shape]],
        n = dplyr::n(),
        .grouping = rollup(g)
      ),
      main,
      class = "marginplyr_error",
      info = shape
    )
    expect_match(conditionMessage(raised), remedy, fixed = TRUE, info = shape)
  }
})

test_that("an omitted input is answered by R and not by the verb", {
  # Every entry point opens by forcing `.data`, which is ahead of the block
  # that rewrites a marginplyr error's call, so an omitted input raises where
  # R raises it. It was never a marginplyr condition -- that block rewrites
  # only those -- and the message naming the formal is what a caller acts on
  # (#455).
  for (verb in verbs_taking(".grouping")) {
    error <- expect_error(
      eval(rlang::call2(verb, .grouping = quote(rollup(g))))
    )
    expect_s3_class(error, "missingArgError")
    expect_false(inherits(error, "marginplyr_error"))
    expect_match(
      conditionMessage(error),
      "argument \".data\" is missing",
      fixed = TRUE
    )
  }
})

test_that("admission does not widen what the nesting verbs accept", {
  skip_if_suggest_absent("arrow")

  # Admitted by the shared rule, still refused by nesting's own constraint.
  expect_error(
    nest_with_margins(
      arrow::as_arrow_table(admission_data()),
      .grouping = rollup(g)
    ),
    "which can be nested",
    class = "marginplyr_error"
  )
})

test_that("supported backends are still admitted", {
  expect_no_error(
    summarize_with_margins(
      tibble::as_tibble(admission_data()),
      s = sum(v),
      .grouping = rollup(g)
    )
  )
  expect_no_error(
    summarize_with_margins(
      dplyr::group_by(admission_data(), g),
      s = sum(v)
    )
  )

  skip_if_suggest_absent("dtplyr")
  expect_no_error(
    dplyr::collect(summarize_with_margins(
      dtplyr::lazy_dt(admission_data()),
      s = sum(v),
      .grouping = rollup(g)
    ))
  )
})

test_that("arrow input is still admitted", {
  skip_if_suggest_absent("arrow")

  expect_no_error(
    dplyr::collect(summarize_with_margins(
      arrow::as_arrow_table(admission_data()),
      s = sum(v),
      .grouping = rollup(g)
    ))
  )
})

# Arrow's direct tabular inputs are a `Table`, `RecordBatch`, and `Dataset`;
# a dplyr query can start at each. Keep admission over every source/query pair,
# because their unsupported-expression behaviour is not interchangeable.
test_that("public Arrow table classes are supported", {
  skip_if_suggest_absent("arrow")

  data <- arrow_input_data()
  sources <- list(
    table = arrow::Table$create(data),
    record_batch = arrow::record_batch(data),
    dataset = arrow::InMemoryDataset$create(arrow::Table$create(data))
  )
  inputs <- c(
    sources,
    stats::setNames(
      lapply(sources, dplyr::select, dplyr::everything()),
      paste0(names(sources), "_query")
    )
  )

  for (shape in names(inputs)) {
    input <- inputs[[shape]]
    expect_true(
      inherits(
        summarize_with_margins(input, n = sum(v), .grouping = rollup(k)),
        "arrow_dplyr_query"
      ),
      info = shape
    )
    expect_true(
      inherits(
        expand_with_margins(input, .grouping = rollup(k)),
        "arrow_dplyr_query"
      ),
      info = shape
    )
    expect_true(
      inherits(inspect_grouping(input, .grouping = rollup(k)), "tbl_df"),
      info = shape
    )
    expect_error(
      nest_with_margins(input, .grouping = rollup(k)),
      class = "marginplyr_error",
      info = shape
    )
    expect_error(
      nest_by_with_margins(input, .grouping = rollup(k)),
      class = "marginplyr_error",
      info = shape
    )
  }
})

test_that("reader inputs are refused before reusable Margin verbs", {
  skip_if_suggest_absent("arrow")

  calls <- list(
    summarize = function(input) {
      summarize_with_margins(input, n = sum(v), .grouping = rollup(k))
    },
    expand = function(input) {
      expand_with_margins(input, .grouping = rollup(k))
    }
  )
  inputs <- list(
    reader = identity,
    reader_query = function(input) {
      dplyr::select(input, dplyr::everything())
    }
  )

  for (shape in names(inputs)) {
    for (verb in names(calls)) {
      input <- inputs[[shape]](multi_batch_arrow_reader())
      info <- paste(shape, verb)
      expect_error(
        calls[[verb]](input),
        "RecordBatchReader",
        info = info
      )
      expect_identical(
        arrow::as_arrow_table(input)$num_rows,
        5L,
        info = info
      )
    }
  }

  converted <- arrow::as_arrow_table(multi_batch_arrow_reader())
  result <- summarize_with_margins(
    converted,
    n = dplyr::n(),
    total = sum(v),
    .grouping = rollup(k)
  ) |>
    dplyr::collect()
  expect_setequal(result$n, c(2L, 3L, 5L))
  expect_setequal(result$total, c(3L, 12L, 15L))
})

test_that("direct reader inspection matches reusable Arrow inputs", {
  skip_if_suggest_absent("arrow")

  reader <- multi_batch_arrow_reader()
  direct <- inspect_grouping(reader, .grouping = rollup(k))
  table <- inspect_grouping(
    arrow::Table$create(arrow_input_data()),
    .grouping = rollup(k)
  )
  query <- inspect_grouping(
    dplyr::select(multi_batch_arrow_reader(), dplyr::everything()),
    .grouping = rollup(k)
  )

  expect_identical(direct, table)
  expect_identical(direct, query)
  expect_identical(arrow::as_arrow_table(reader)$num_rows, 5L)
})

test_that("inspection Option arguments precede Arrow reader schema selection", {
  skip_if_suggest_absent("arrow")

  duplicate_batch <- function(first, second) {
    columns <- stats::setNames(list(first, second), c("a", "a"))
    do.call(arrow::record_batch, columns)
  }
  batch <- duplicate_batch(1L, 2L)
  next_batch <- duplicate_batch(3L, 4L)
  table <- arrow::Table$create(batch, next_batch)
  invalid_options <- list(.format = "json", .duplicates = "invalid")

  for (option in names(invalid_options)) {
    reader <- arrow::RecordBatchReader$create(batch, next_batch)
    arguments <- invalid_options[option]
    diagnostic <- paste0("`", option, "` must be one of")
    table_error <- expect_error(
      do.call(inspect_grouping, c(list(.data = table), arguments)),
      diagnostic, class = "marginplyr_error", fixed = TRUE
    )
    reader_error <- tryCatch(
      do.call(inspect_grouping, c(list(.data = reader), arguments)),
      error = identity
    )
    expect_s3_class(reader_error, "marginplyr_error")
    expect_identical(conditionMessage(reader_error),
                     conditionMessage(table_error))
    expect_identical(arrow::as_arrow_table(reader)$num_rows, 2L)
  }

  reader <- arrow::RecordBatchReader$create(batch, next_batch)
  native_reader <- arrow::RecordBatchReader$create(batch, next_batch)
  native_error <- expect_error(
    dplyr::select(native_reader, dplyr::everything()),
    "Field names must be unique"
  )
  reader_error <- expect_error(
    inspect_grouping(reader), "Field names must be unique"
  )
  expect_identical(class(reader_error), class(native_error))
  expect_identical(arrow::as_arrow_table(reader)$num_rows, 2L)
})

test_that("a reader anywhere in an Arrow query is refused", {
  skip_if_suggest_absent("arrow")

  table <- arrow::Table$create(data.frame(k = c("E", "W"), v = c(1L, 2L)))
  query_builders <- list(
    root = function(reader_query) reader_query,
    join_right = function(reader_query) {
      dplyr::left_join(table, reader_query, by = "k")
    },
    union_right = function(reader_query) {
      dplyr::union_all(table, reader_query)
    }
  )

  for (shape in names(query_builders)) {
    reader <- multi_batch_arrow_reader()
    reader_query <- dplyr::select(reader, dplyr::everything())
    input <- query_builders[[shape]](reader_query)
    expect_error(
      summarize_with_margins(
        input,
        n = dplyr::n(),
        .grouping = rollup(k)
      ),
      "RecordBatchReader",
      class = "marginplyr_error",
      info = shape
    )
    expect_identical(
      arrow::as_arrow_table(reader)$num_rows,
      5L,
      info = shape
    )
  }
})

test_that("a reader-backed Arrow query can be inspected without consumption", {
  skip_if_suggest_absent("arrow")

  reader <- multi_batch_arrow_reader()
  input <- dplyr::select(reader, dplyr::everything())
  plan <- inspect_grouping(input, .grouping = rollup(k))

  expect_identical(plan$included, c("(k)", "()"))
  expect_identical(arrow::as_arrow_table(reader)$num_rows, 5L)
})

test_that("nesting reader inputs directs the caller to collect", {
  skip_if_suggest_absent("arrow")

  verbs <- list(
    nest = nest_with_margins,
    nest_by = nest_by_with_margins
  )
  inputs <- list(
    reader = identity,
    reader_query = function(input) {
      dplyr::select(input, dplyr::everything())
    }
  )

  for (shape in names(inputs)) {
    for (verb in names(verbs)) {
      input <- inputs[[shape]](multi_batch_arrow_reader())
      info <- paste(shape, verb)
      raised <- expect_error(
        verbs[[verb]](input, .grouping = rollup(k)),
        class = "marginplyr_error",
        info = info
      )
      expect_match(
        conditionMessage(raised),
        "Collect it with `dplyr::collect()` first.",
        fixed = TRUE,
        info = info
      )
      local <- dplyr::collect(input)
      expect_identical(nrow(local), 5L, info = info)
      expect_no_error(verbs[[verb]](local, .grouping = rollup(k)))
    }
  }
})

test_that("Arrow nesting collection makes collision policy explicit", {
  skip_if_suggest_absent("arrow")

  source <- arrow::Table$create(data.frame(group = "Total", value = 1L))
  verbs <- list(
    nest = nest_with_margins,
    nest_by = nest_by_with_margins
  )

  for (verb in names(verbs)) {
    error <- expect_error(
      verbs[[verb]](source, .grouping = rollup(group)),
      class = "marginplyr_error",
      info = verb
    )
    expect_match(
      conditionMessage(error),
      paste0(
        "Collection changes the default of `.check_margin_label` from ",
        "`FALSE` to `TRUE`"
      ),
      fixed = TRUE,
      info = verb
    )

    local <- dplyr::collect(source)
    expect_error(
      verbs[[verb]](local, .grouping = rollup(group)),
      "already present in grouping column",
      info = verb
    )
    result <- verbs[[verb]](
      local,
      .grouping = rollup(group),
      .check_margin_label = FALSE,
      .id = "set"
    )

    expect_identical(result$group, c("Total", "Total"), info = verb)
    expect_identical(sort(result$set), c(1L, 2L), info = verb)
  }
})
