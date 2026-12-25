margin_check_capture <- new.env(parent = emptyenv())

margin_check_collect <- function(con, sql, ...) {
  margin_check_capture$sql <- as.character(sql)
  check_names <- attr(con, "check_names", exact = TRUE)
  result <- as.data.frame(rep(list(FALSE), length(check_names)))
  names(result) <- check_names
  result
}

bad_query_sql_build <- function(op, con, ...) {
  dbplyr::sql("SELECT 1")
}

backend_dialect_error <- function(con) {
  rlang::abort(
    "Backend dialect classification failed.",
    class = "marginplyr_test_backend_error",
    provenance = "backend dialect"
  )
}

test_that("backend classification preserves backend conditions", {
  registerS3method(
    "sql_dialect",
    "marginplyr_backend_error_connection",
    backend_dialect_error,
    envir = asNamespace("dbplyr")
  )
  source <- dbplyr::tbl_lazy(
    data.frame(group = "x"),
    con = dbplyr::simulate_sqlite()
  )
  class(source$con) <- c(
    "marginplyr_backend_error_connection",
    class(source$con)
  )

  error <- expect_error(
    inspect_grouping(source, .grouping = rollup(group)),
    "Backend dialect classification failed"
  )

  expect_s3_class(error, "marginplyr_test_backend_error")
  expect_identical(error$provenance, "backend dialect")
  expect_false(inherits(error, "marginplyr_error"))
})

selection_proxy_capture <- new.env(parent = emptyenv())

proxy_counter_head <- function(x, ...) {
  result <- NextMethod()
  class(result) <- unique(c("margin_selection_proxy_counter", class(result)))
  result
}

proxy_counter_collect <- function(x, ...) {
  selection_proxy_capture$n <- selection_proxy_capture$n + 1L
  NextMethod()
}

normalized_contract_data <- function() {
  data.frame(
    a = c("x", "x", "y"),
    b = c("u", "v", "u"),
    value = 1:3
  )
}

test_that("dtplyr uses the normalized grouping contract", {
  skip_if_suggest_absent("dtplyr")
  data <- normalized_contract_data()

  expect_no_message(
    dt_result <- summarize_with_margins(
      dtplyr::lazy_dt(data),
      n = dplyr::n(),
      gid = grouping_id(a, b),
      .grouping = rollup(a, b)
    ) |>
      dplyr::collect()
  )
  expect_setequal(unique(dt_result$gid), c(0L, 1L, 3L))
  expect_true(any(dt_result$a == "Total"))

  dt_rowwise <- nest_by_with_margins(
    dtplyr::lazy_dt(data),
    .grouping = rollup(a, b)
  )
  expect_s3_class(dt_rowwise, "rowwise_df")
  expect_equal(names(dt_rowwise), c("a", "b", "data"))
})

test_that("Arrow uses the normalized grouping contract", {
  skip_if_suggest_absent("arrow")
  data <- normalized_contract_data()

  arrow_result <- summarize_with_margins(
    arrow::Table$create(data),
    n = dplyr::n(),
    gid = grouping_id(a, b),
    .grouping = rollup(a, b)
  ) |>
    dplyr::collect()
  expect_setequal(unique(arrow_result$gid), c(0L, 1L, 3L))
  expect_true(any(arrow_result$a == "Total"))

  factor_result <- summarize_with_margins(
    arrow::Table$create(data.frame(a = factor(c("x", "y")))),
    n = dplyr::n(),
    .grouping = rollup(a)
  ) |>
    dplyr::collect()
  expect_type(factor_result$a, "character")
  expect_true("Total" %in% factor_result$a)
})

# CONTEXT.md's *Absorbing backend*, asserted at the seam ADR 0025 draws it at.
# An Arrow `Table`, `RecordBatch`, or query over either answers an expression
# its own engine cannot evaluate by reading the whole input into R; a `Dataset`
# and a query over one refuse instead, and that refusal is Arrow's to raise.
# Both halves are asserted, because what the decision turns on is that the two
# are told apart (#254).
#
# The three input builders come from `helper-arrow-shapes.R`.
#
# The expressions are chosen for how long they will keep being absorbed rather
# than for how the defect was found. A group collapsed to one string, a subset
# inside an aggregate, and a statistic over two columns are the shapes least
# likely to gain an Arrow kernel, and are the three the reference names;
# `first()` and `last()` are absorbed today and deliberately unused here and
# there, being the likeliest of the absorbed set to stop being so. The block
# below asserts all three are still absorbed, so an Arrow release that
# translates one fails there, naming the drift, rather than here.
test_that("Arrow refuses a summary it would otherwise absorb", {
  skip_if_suggest_absent("arrow")
  data <- arrow_input_data()

  inputs <- absorbing_arrow_inputs(data)
  for (shape in names(inputs)) {
    raised <- expect_error(summarize_with_margins(
      inputs[[shape]],
      joined = paste(s, collapse = ","),
      .grouping = rollup(k)
    ), label = shape)

    # Every expectation carries the shape, so a failure on one input class
    # does not read as a failure on the three beside it.
    expect_true(inherits(raised, "marginplyr_error"), label = shape)
    # The condition this ticket exists to remove, named so that a regression
    # to it fails as itself rather than as a missing class.
    expect_false(inherits(raised, "notSubsettableError"), label = shape)
    text <- conditionMessage(raised)
    # The argument as the caller spelled it, not the expression Arrow blamed
    # inside it and not the internal key columns the branch grouped by.
    expect_match(
      text,
      "joined = paste(s, collapse = \",\")",
      fixed = TRUE,
      info = shape
    )
    # The singular arm of this diagnostic, both inflections of it; the plural
    # one is the guard block below, which names every summary argument because
    # it has no warning to place one from.
    expect_match(
      text, "Arrow cannot evaluate this summary",
      fixed = TRUE, info = shape
    )
    expect_match(text, "to compute it:", fixed = TRUE, info = shape)
    # Both rewrites, each matched on a span the other does not carry. The
    # second bullet holds the words `collect` and `column` between them, so a
    # pair of assertions on those alone is satisfied by that bullet by itself
    # and passes with the first rewrite deleted -- which is the half a caller
    # who cannot narrow their input still needs.
    expect_match(
      text, "Collect the Arrow input first",
      fixed = TRUE, info = shape
    )
    # The second is the whole reason refusing beats absorbing: Arrow reads
    # every column, and a caller who is told can read fewer.
    expect_match(
      text, "Select the columns you need before collecting",
      fixed = TRUE, info = shape
    )
  }
})

test_that("Arrow summary collection makes collision policy explicit", {
  skip_if_suggest_absent("arrow")

  source <- arrow::Table$create(data.frame(group = "Total", s = "a"))
  error <- expect_error(
    summarize_with_margins(
      source,
      joined = paste(s, collapse = ","),
      .grouping = rollup(group)
    ),
    class = "marginplyr_error"
  )
  expect_match(
    conditionMessage(error),
    paste0(
      "Collection changes the default of `.check_margin_label` from ",
      "`FALSE` to `TRUE`"
    ),
    fixed = TRUE
  )

  local <- dplyr::collect(source)
  expect_error(
    summarize_with_margins(
      local,
      joined = paste(s, collapse = ","),
      .grouping = rollup(group)
    ),
    "already present in grouping column"
  )
  result <- summarize_with_margins(
    local,
    joined = paste(s, collapse = ","),
    .grouping = rollup(group),
    .check_margin_label = FALSE,
    .id = "set"
  )

  expect_identical(result$group, c("Total", "Total"))
  expect_setequal(result$set, c(1L, 2L))
})

# Which summaries the refusal names is a function of how the installed Arrow
# phrases its warning, and both phrasings are inside the range `DESCRIPTION`
# admits, so it is asserted at the reading rather than through a verb: a
# verb-level assertion would either hold on one half of that range only, or --
# by asserting the blamed summary appears, which it does on both halves --
# pass whatever the reading answered.
#
# Both phrasings, over synthesised warnings, because no session holds both
# Arrows at once and `verify-backend.R` fails a job for a skip naming no
# withheld backend -- so a version-gated assertion is not available and would
# leave whichever half CI does not install unasserted.
#
# From Arrow 17.0.0 the warning opens `In <expr>: `, which places the blame on
# one argument. Through 16.0.0 it names the expression inside a sentence, which
# places it on none, and the refusal then names every summary argument rather
# than guessing. Only the second is a claim about a version this package cannot
# install here; both are claims about this reading.
test_that("an absorbed summary is placed from the warning that carries it", {
  dots <- rlang::quos(total = sum(v), joined = paste(s, collapse = ","))
  labels <- c("total = sum(v)", "joined = paste(s, collapse = \",\")")
  placed <- function(message) {
    absorbed_summary_labels(
      rlang::warning_cnd(message = message),
      dots = dots,
      caller_labels = labels
    )
  }

  expect_identical(
    placed("In paste(s, collapse = \",\"): \nPulling data into R"),
    labels[[2L]]
  )
  expect_identical(
    placed("object of type 'closure'; pulling data into R"),
    labels
  )
  # An expression that matches no argument places nothing either, which is the
  # degradation ADR 0022 accepts for a span it cannot recognise.
  expect_identical(placed("In nothing_written_here(): \nx"), labels)
  # And a message holding no lines at all takes that route rather than a guard
  # of its own. The handler cannot deliver one, an empty message matching no
  # marker, so the reading answers for it by indexing rather than by branching.
  expect_identical(placed(""), labels)
})

# Arrow's convention for the label it blames, which the refusal reproduces
# rather than calling the internal that writes it (ADR 0022). What makes the
# reproduction worth asserting on its own is that it agrees with both obvious
# alternatives everywhere except one place: an expression that deparses to a
# single line is spelled identically by `deparse()`, `rlang::as_label()`, and
# Arrow. Every other expression in this file is one of those, so without the
# long case here the convention could be swapped for `as_label()` and the whole
# suite would stay green -- and the refusal would then place nothing on any
# expression long enough to be worth reading, silently naming every summary
# argument instead of the blamed one.
#
# Asserted as properties rather than against `arrow:::format_expr()`: an
# assertion on another package's internal is the coupling ADR 0022 declines,
# and it would make this reachable only where Arrow is installed, where its
# siblings above run everywhere.
test_that("an absorbed expression is labelled by Arrow's convention", {
  short <- quote(paste(s, collapse = ","))
  expect_length(deparse(short), 1L)
  expect_identical(
    absorbed_expression_label(short),
    "paste(s, collapse = \",\")"
  )

  # Past the deparse width the three spellings part company: Arrow keeps the
  # first line and marks the loss, while `as_label()` abbreviates the arguments
  # away to `stats::weighted.mean(...)`, which matches no line Arrow writes.
  long <- quote(stats::weighted.mean(
    value_column_with_a_long_name,
    weight_column_with_a_long_name,
    na.rm = TRUE
  ))
  expect_gt(length(deparse(long)), 1L)

  labelled <- absorbed_expression_label(long)
  expect_length(labelled, 1L)
  expect_true(startsWith(labelled, deparse(long)[[1L]]))
  expect_true(endsWith(labelled, "..."))
  expect_false(identical(labelled, rlang::as_label(long)))
})

# The other half of the handler's reading, asserted the same way and for the
# same reason. Which text marks an absorption is a function of the installed
# Arrow, both phrasings are inside the range `DESCRIPTION` admits, and no
# session holds both -- so the live gate below sees whichever one CI installed
# and cannot answer for the other. Left to that gate alone, capitalising the
# marker and dropping `ignore.case` stays green on every Arrow this package can
# be tested against while switching the refusal off for four versions it
# claims, which is not hypothetical: that is the state this branch found the
# handler in (#254).
#
# The inputs carry only the class attribute the predicate reads. The emitters
# run in Arrow's namespace to exercise each version's signalling route.
test_that("an absorption is recognised on every phrasing and only on Arrow", {
  skip_if_suggest_absent("arrow")
  emitters <- list(
    function(cnd) warning(cnd),
    function(cnd) rlang::warn(conditionMessage(cnd))
  )
  emitters <- lapply(emitters, function(emit) {
    environment(emit) <- asNamespace("arrow")
    emit
  })
  # Built with `structure()` for the reason `test-execution-conditions.R` gives
  # about its own foreign condition: `warning_cnd()` cannot express the case.
  # It collapses a vector `message` to one string, which is exactly the shape
  # the reading guards against, so the guard could not be reached through it.
  warned <- function(message) {
    structure(
      list(message = message, call = NULL),
      class = c("warning", "condition")
    )
  }
  # Every class the handler scopes itself by, not one of them. `Dataset` is in
  # the vector and does not absorb; what the loop asserts is the scoping
  # contract -- that the reading answers for an Arrow input and no other -- and
  # deriving it is what makes the R-side claim that the two readings share one
  # class list an assertion rather than a sentence.
  for (cls in arrow_input_classes()) {
    input <- structure(list(), class = cls)
    marked <- function(message) {
      # The vector-message fixture bypasses emitters that flatten its shape.
      if (length(message) != 1L) {
        return(is_absorbing_backend_warning(warned(message), input))
      }
      answers <- vapply(emitters, function(emit) {
        answer <- FALSE
        withCallingHandlers(
          emit(warned(message)),
          warning = function(cnd) {
            answer <<- is_absorbing_backend_warning(cnd, input)
            invokeRestart("muffleWarning")
          }
        )
        answer
      }, logical(1))
      all(answers)
    }

    # Both marker phrasings cross both emitter routes. `info` preserves the
    # expression in the failure report while naming the input class.
    expect_true(
      marked("In paste(s, collapse = \",\"): \nPulling data into R"),
      info = cls
    )
    expect_true(
      marked("object of type 'closure'; pulling data into R"),
      info = cls
    )
    expect_false(marked("Expression not supported in Arrow"), info = cls)

    # A condition class of another package's may carry a message method
    # answering with a vector, and `grepl()` over one answers for whichever
    # element matched. Hence the shape check ahead of the match.
    expect_false(marked(c("Pulling data into R", "x")), info = cls)
  }

  # `.data` decides as well as the text. A caller's own summary expression may
  # spell anything, so the same text over an input that is not Arrow's is some
  # other backend's warning, and a refusal naming Arrow would be wrong twice
  # over.
  not_arrow <- function(.data) {
    is_absorbing_backend_warning(warned("Pulling data into R"), .data)
  }
  expect_false(not_arrow(data.frame(k = 1)))
  expect_false(not_arrow(structure(list(), class = "dtplyr_step")))
})

test_that("an absorption marker without an Arrow emitter is not absorption", {
  input <- structure(list(), class = "Table")
  expect_false(is_absorbing_backend_warning(
    simpleWarning("Pulling data into R"), input
  ))
  marked <- NULL
  withCallingHandlers(
    rlang::eval_bare(quote(warning("Pulling data into R")), globalenv()),
    warning = function(cnd) {
      marked <<- is_absorbing_backend_warning(cnd, input)
      invokeRestart("muffleWarning")
    }
  )
  expect_false(marked)
})

test_that("Arrow refuses a subset inside an aggregate", {
  skip_if_suggest_absent("arrow")

  raised <- expect_error(summarize_with_margins(
    arrow::Table$create(arrow_input_data()),
    kept = sum(v[v > 1]),
    .grouping = rollup(k)
  ))

  expect_s3_class(raised, "marginplyr_error")
  expect_match(
    conditionMessage(raised),
    "kept = sum(v[v > 1])",
    fixed = TRUE
  )
})

test_that("an Arrow Dataset keeps Arrow's own refusal", {
  skip_if_suggest_absent("arrow")
  data <- arrow_input_data()

  inputs <- refusing_arrow_inputs(data)
  for (shape in names(inputs)) {
    raised <- expect_error(summarize_with_margins(
      inputs[[shape]],
      joined = paste(s, collapse = ","),
      .grouping = rollup(k)
    ), label = shape)

    # An External condition: Arrow's answer to the question put to it, and
    # marginplyr's only part in it is the context it carries. The diagnostic
    # is asserted as well as the class, since propagating one without the
    # other is what ADR 0015 forbids.
    expect_true(inherits(raised, "arrow_not_supported"), label = shape)
    expect_false(inherits(raised, "marginplyr_error"), label = shape)
    expect_match(
      conditionMessage(raised),
      "Call collect() first",
      fixed = TRUE,
      info = shape
    )
  }
})

test_that("an Arrow summary Arrow can evaluate is unchanged and stays lazy", {
  skip_if_suggest_absent("arrow")

  result <- summarize_with_margins(
    arrow::Table$create(arrow_input_data()),
    total = sum(v),
    .grouping = rollup(k)
  )

  expect_s3_class(result, "arrow_dplyr_query")
  expect_setequal(dplyr::collect(result)$total, c(3, 3, 6))
})

test_that("an Arrow summary named like .data is evaluated and stays lazy", {
  skip_if_suggest_absent("arrow")
  table <- arrow::Table$create(arrow_input_data())
  plans <- list(NULL, grouping_set(k), rollup(k))
  for (name in c(".", ".da", ".dat", ".data")) {
    dots <- stats::setNames(rlang::quos(sum(.data$v)), name)
    for (plan in plans) {
      result <- summarize_with_margins(table, !!!dots, .grouping = plan)
      expect_s3_class(result, "arrow_dplyr_query")
      collected <- dplyr::collect(result)
      expect_identical(names(collected)[[ncol(collected)]], name)
      expect_setequal(collected[[name]], if (is.null(plan)) {
        6
      } else if (identical(plan, grouping_set(k))) {
        c(3, 3)
      } else {
        c(3, 3, 6)
      })
    }
  }
})

test_that("Arrow rejects contextual shares for every accepted input shape", {
  skip_if_suggest_absent("arrow")

  data <- arrow_input_data()
  inputs <- c(absorbing_arrow_inputs(data), refusing_arrow_inputs(data))

  for (shape in names(inputs)) {
    raised <- expect_error(summarize_with_margins(
      inputs[[shape]],
      total = sum(v),
      share = share_of_parent(total),
      .grouping = rollup(k)
    ), label = shape)

    expect_s3_class(raised, "marginplyr_error")
    expect_match(conditionMessage(raised), "share_of_parent", fixed = TRUE)
  }
})

# Part one of the two-part regression. The refusal above asserts what
# marginplyr does with an absorbed expression; this asserts that Arrow still
# absorbs the two expressions it is asserted over, and that Arrow still marks
# the absorption with the text the handler keys on.
#
# Arrow's absorption marker and signalling origin are undocumented behaviour;
# this gate exercises the same reading as the handler before collection.
#
# The absorption is recognised by calling the handler's own reading rather than
# by matching the marker again here. A second match would answer for its own
# spelling and not the handler's: it would report Arrow as still marking the
# absorption while the handler had stopped recognising it, which is exactly the
# drift this block exists to catch.
test_that("Arrow still absorbs the expressions the refusal is asserted over", {
  skip_if_suggest_absent("arrow")
  table <- arrow::Table$create(arrow_input_data())
  raised <- NULL
  # One per shape the shipped pages describe, so a page that stops being true
  # fails here rather than being re-read. `first()` and `last()` are absorbed
  # too and are in none of them: they are the likeliest of the absorbed set to
  # gain an Arrow kernel, so a page naming them and a test asserting them would
  # both be claims with a short life.
  absorbed <- list(
    collapsed = quote(paste(s, collapse = ",")),
    subset = quote(sum(v[v > 1])),
    two_column = quote(stats::weighted.mean(v, v))
  )

  for (shape in names(absorbed)) {
    marked <- FALSE
    result <- withCallingHandlers(
      rlang::inject(
        dplyr::summarize(table, out = !!absorbed[[shape]], .by = k)
      ),
      warning = function(cnd) {
        if (is_absorbing_backend_warning(cnd, table)) {
          marked <<- TRUE
          raised <<- cnd
        }
        invokeRestart("muffleWarning")
      }
    )

    # Labelled, because this is the assertion an Arrow release moving the
    # boundary is meant to fail: it has to name which shape moved.
    expect_true(marked, label = paste("Arrow marks the absorbed", shape))
    # Absorbed rather than translated: a local frame is what Arrow answers
    # with once it has pulled the input into R. `expect_true()` rather than
    # `expect_s3_class()`, which takes no label, and a label is what tells a
    # reader which shape moved.
    expect_true(
      inherits(result, "data.frame"),
      label = paste("Arrow answers the absorbed", shape, "with a local frame")
    )
  }

  # And the ordinary numeric summaries the same pages call unaffected.
  translated <- suppressWarnings(
    dplyr::summarize(table, out = sum(v) / dplyr::n(), .by = k)
  )
  expect_s3_class(translated, "arrow_dplyr_query")

  # The second undocumented Arrow text the refusal reads: the `In <expr>: `
  # header the blamed summary is placed from. Asserted against the warning the
  # installed Arrow actually raised, because a rewording of it would silently
  # degrade every refusal to naming all of a call's summaries, and the suite
  # would stay green -- every other assertion here passes a single summary,
  # where naming the blamed one and naming them all are the same answer.
  #
  # Two answers are correct and a third is not. From Arrow 17.0.0 the header is
  # present and carries Arrow's own deparse of the expression; through 16.0.0
  # there is no header and `NA` is right, that being the degradation the
  # refusal is designed around. A header this reading half-recognises would
  # return some other string, and that is what fails here.
  placed <- absorbing_warning_label(raised)
  expect_true(
    is.na(placed) || identical(placed, "stats::weighted.mean(v, v)"),
    label = paste0("the label placed from Arrow's warning (", placed, ")")
  )
})

# The backstop, reached by taking the marker away -- which is what an Arrow
# release that rewords the warning would do. The handler then does not fire,
# Arrow absorbs, and the branch result is a local frame the input was not: the
# guard raises the same refusal, so the caller sees what they should have seen
# and only the CI gate below records the drift.
#
# Two summaries rather than one, because the guard names every summary
# argument where the handler names the one Arrow blamed. That is also the
# plural arm of this diagnostic; the singular arm is the refusal above.
test_that("the branch guard refuses an absorbed summary the handler missed", {
  skip_if_suggest_absent("arrow")
  testthat::local_mocked_bindings(
    absorbing_warning_marker = function() {
      "no Arrow warning is written with this text"
    }
  )

  raised <- expect_error(suppressWarnings(summarize_with_margins(
    arrow::Table$create(arrow_input_data()),
    joined = paste(s, collapse = ","),
    kept = sum(v[v > 1]),
    .grouping = rollup(k)
  )))

  expect_s3_class(raised, "marginplyr_error")
  message <- conditionMessage(raised)
  expect_match(message, "joined = paste(s, collapse = \",\")", fixed = TRUE)
  expect_match(message, "kept = sum(v[v > 1])", fixed = TRUE)
  # The plural arm, both inflections of it.
  expect_match(message, "Arrow cannot evaluate these summaries", fixed = TRUE)
  expect_match(message, "to compute them:", fixed = TRUE)
})

# A summary named by a partial of `.data` reaches Arrow through a different
# call shape from an ordinary name, so both refusals are asserted over each
# such name: the handler's, and the guard's once the marker is taken away
# (#1904). `.d` is the one partial the public verb refuses before any branch
# runs, as a near miss of `.id`.
test_that("a summary named like .data reaches both absorbed refusals", {
  skip_if_suggest_absent("arrow")
  table <- arrow::Table$create(arrow_input_data())
  # The splice sits outside `expect_error()`, whose own quasiquotation would
  # otherwise splice a `.data` summary into the verb's formal.
  summarize_named <- function(name) {
    dots <- stats::setNames(rlang::quos(sum(.data$v[.data$v > 1])), name)
    summarize_with_margins(table, !!!dots, .grouping = rollup(k))
  }
  refuse <- function(name) {
    expect_error(
      suppressWarnings(summarize_named(name)),
      class = "marginplyr_error"
    )
  }
  check_refusals <- function() {
    for (name in c(".", ".da", ".dat", ".data")) {
      message <- conditionMessage(refuse(name))
      expect_match(
        message, "Arrow cannot evaluate this summary",
        fixed = TRUE, info = name
      )
      expect_match(
        message, paste0(name, " = sum(.data$v[.data$v > 1])"),
        fixed = TRUE, info = name
      )
    }
    expect_match(
      conditionMessage(refuse(".d")),
      "`.d` is not an argument of `summarize_with_margins()`",
      fixed = TRUE
    )
  }

  check_refusals()
  testthat::local_mocked_bindings(
    absorbing_warning_marker = function() {
      "no Arrow warning is written with this text"
    }
  )
  check_refusals()
})

test_that("Arrow schema metadata supports predicates and computed queries", {
  skip_if_suggest_absent("arrow")

  data <- data.frame(
    group = c("x", "x", "y"),
    value = 1:3
  )
  table <- arrow::Table$create(data)
  sources <- list(
    table,
    arrow::InMemoryDataset$create(table),
    dplyr::mutate(table, doubled = value * 2)
  )

  for (source in sources) {
    result <- summarize_with_margins(
      source,
      total = sum(value),
      .grouping = rollup(where(is.character)),
      .margin_label = NULL
    ) |>
      dplyr::collect()

    expect_equal(names(result), c("group", "total"))
    expect_setequal(result$total, c(3L, 3L, 6L))
    expect_true(anyNA(result$group))
  }

  factor_result <- summarize_with_margins(
    arrow::Table$create(
      data.frame(group = factor(c("x", "y")), value = 1:2)
    ),
    total = sum(value),
    .grouping = rollup(group),
    .margin_label = NULL
  ) |>
    dplyr::collect()
  expect_setequal(as.character(factor_result$group), c("x", "y", NA))

  numeric_result <- summarize_with_margins(
    table,
    n = dplyr::n(),
    .grouping = rollup(where(is.numeric)),
    .margin_label = NULL
  ) |>
    dplyr::collect()
  expect_identical(names(numeric_result), c("value", "n"))
  expect_true(anyNA(numeric_result$value))
})

test_that("Arrow metadata preserves ordered dictionaries without collecting", {
  skip_if_suggest_absent("arrow")
  registerS3method(
    "head",
    "margin_selection_proxy_counter",
    proxy_counter_head,
    envir = asNamespace("utils")
  )
  registerS3method(
    "collect",
    "margin_selection_proxy_counter",
    proxy_counter_collect,
    envir = asNamespace("dplyr")
  )

  ordered_group <- factor(
    c("b", "a", "b"),
    levels = c("a", "b"),
    ordered = TRUE
  )
  source <- arrow::Table$create(
    data.frame(group = ordered_group, value = 1:3)
  ) |>
    dplyr::mutate(doubled = value * 2)
  class(source) <- c("margin_selection_proxy_counter", class(source))
  selection_proxy_capture$n <- 0L

  query <- summarize_with_margins(
    source,
    total = sum(value),
    .grouping = rollup(where(is.factor)),
    .margin_label = NULL
  )

  expect_identical(selection_proxy_capture$n, 0L)
  result <- dplyr::collect(query)
  expect_s3_class(result$group, "ordered")
  expect_identical(levels(result$group), c("a", "b"))
  expect_true(anyNA(result$group))
  expect_setequal(result$total, c(2L, 4L, 6L))
})

test_that("dtplyr constructs one typed selection proxy for predicates", {
  skip_if_suggest_absent("dtplyr")
  # Count the backend read: a correct result cannot reveal a second schema
  # acquisition hidden behind a selection (ADR 0002).
  selection_proxy_capture <- local_dtplyr_proxy_counter()

  source <- dtplyr::lazy_dt(data.frame(
    group = c("x", "y"),
    code = c(1L, 2L),
    value = c(10, 20)
  ))
  selection_proxy_capture$n <- 0L
  selection_proxy_capture$source_evaluations <- 0L

  numeric_query <- summarize_with_margins(
    source,
    n = dplyr::n(),
    .grouping = rollup(where(is.numeric)),
    .margin_label = NULL
  )

  expect_identical(selection_proxy_capture$n, 1L)
  expect_identical(selection_proxy_capture$source_evaluations, 0L)
  expect_identical(
    names(dplyr::collect(numeric_query)),
    c("code", "value", "n")
  )

  selection_proxy_capture$n <- 0L
  selection_proxy_capture$source_evaluations <- 0L
  character_query <- summarize_with_margins(
    source,
    n = dplyr::n(),
    .grouping = rollup(where(is.character)),
    .margin_label = NULL
  )
  expect_identical(selection_proxy_capture$n, 1L)
  expect_identical(selection_proxy_capture$source_evaluations, 0L)
  expect_identical(
    names(dplyr::collect(character_query)),
    c("group", "n")
  )
})

test_that("DuckDB constructs one typed selection proxy for predicates", {
  skip_if_suggest_absent("duckdb", "DBI")
  registerS3method(
    "head",
    "margin_selection_proxy_counter",
    proxy_counter_head,
    envir = asNamespace("utils")
  )
  registerS3method(
    "collect",
    "margin_selection_proxy_counter",
    proxy_counter_collect,
    envir = asNamespace("dplyr")
  )

  con <- duckdb_test_connection()
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  source <- dplyr::copy_to(
    con,
    data.frame(
      group = c("x", "y"),
      code = c(1L, 2L),
      value = c(10, 20)
    ),
    "selection_proxy_data",
    overwrite = TRUE,
    temporary = TRUE
  )
  class(source) <- c("margin_selection_proxy_counter", class(source))
  selection_proxy_capture$n <- 0L

  numeric_query <- summarize_with_margins(
    source,
    n = dplyr::n(),
    .grouping = rollup(where(is.numeric)),
    .margin_label = NULL
  )

  expect_identical(selection_proxy_capture$n, 1L)
  expect_identical(
    names(dplyr::collect(numeric_query)),
    c("code", "value", "n")
  )

  selection_proxy_capture$n <- 0L
  character_query <- summarize_with_margins(
    source,
    n = dplyr::n(),
    .grouping = rollup(where(is.character)),
    .margin_label = NULL
  )
  expect_identical(selection_proxy_capture$n, 1L)
  expect_identical(
    names(dplyr::collect(character_query)),
    c("group", "n")
  )
})

test_that("public Arrow table classes are supported", {
  skip_if_suggest_absent("arrow")

  data <- data.frame(group = c("x", "y"), value = 1:2)
  table <- arrow::Table$create(data)
  sources <- list(
    table,
    arrow::RecordBatch$create(data),
    arrow::InMemoryDataset$create(table)
  )

  for (source in sources) {
    result <- summarize_with_margins(
      source,
      n = dplyr::n(),
      .grouping = rollup(group)
    ) |>
      dplyr::collect()
    expect_setequal(result$n, c(1L, 1L, 2L))
  }

  reader <- arrow::RecordBatchReader$create(
    arrow::RecordBatch$create(data)
  )
  expect_error(
    summarize_with_margins(
      reader,
      n = dplyr::n(),
      .grouping = rollup(group)
    ),
    "RecordBatchReader"
  )
})

# These are the two premises that make reader reuse unsafe: both queries retain
# the reader as their source, and consuming that reader once exhausts it. The
# executable union reproduction in
# `investigation/arrow-r-input-shapes-and-dplyr-fallback.md` cannot run inside
# the suite: Arrow may abort the R process instead of returning an incomplete
# result when two execution plans share the reader.
test_that("Arrow reader query branches retain a one-shot source", {
  skip_if_suggest_absent("arrow")

  reader <- multi_batch_arrow_reader()
  detail <- dplyr::summarise(
    reader,
    n = dplyr::n(),
    total = sum(v),
    .by = k
  )
  grand <- dplyr::summarise(
    reader,
    n = dplyr::n(),
    total = sum(v)
  )

  expect_true(arrow_input_has_source(detail, "RecordBatchReader"))
  expect_true(arrow_input_has_source(grand, "RecordBatchReader"))

  first <- arrow::as_arrow_table(reader)
  second <- arrow::as_arrow_table(reader)
  expect_identical(first$num_rows, 5L)
  expect_identical(second$num_rows, 0L)
})

# Deciding whether a selection renames means comparing what it selected against
# the columns it selected from, and a lazy selection proxy is the table object
# itself: `names()` on it returns `con`, `src`, and `lazy_query`, so reading it
# would report a rename for a selection that renames nothing and would name the
# proxy's own fields when one does rename. Both halves are asserted here because
# the first fails only on a backend that never collects its proxy.
test_that("a lazy selection proxy resolves renames against its columns", {
  source <- dbplyr::tbl_lazy(
    data.frame(region = c("x", "y"), value = 1:2),
    con = dbplyr::simulate_sqlite()
  )

  plan <- inspect_grouping(source, .grouping = rollup(region))
  expect_identical(plan$included, c("(region)", "()"))

  error <- expect_error(
    inspect_grouping(
      source,
      .grouping = rollup(tidyselect::all_of(c(area = "region")))
    )
  )
  expect_s3_class(error, "marginplyr_error")
  expect_identical(
    conditionMessage(error),
    paste0(
      "Can't rename Margin dimension:\n",
      "i `area = region`.\n",
      "i Margin dimensions must name existing columns."
    )
  )
})

backend_by_rename_message <- function() {
  paste0(
    "Can't rename `.by` column:\n",
    "i `area = region`.\n",
    "i Fixed `.by` keys must name existing columns."
  )
}

# A `.by` selection naming columns is settled from column names alone, so a
# lazy input is never touched to resolve one. This source has no connection to
# touch: a resolution that reached past the names would fail rather than report
# what the caller has to fix.
test_that("a lazy .by selection is settled before the table is read", {
  source <- dbplyr::tbl_lazy(
    data.frame(region = c("x", "y"), area = c("p", "q"), value = 1:2),
    con = dbplyr::simulate_sqlite()
  )

  plan <- inspect_grouping(source, .by = region, .grouping = rollup(value))
  expect_identical(plan$fixed, c("(region)", "(region)"))

  error <- expect_error(
    inspect_grouping(
      source,
      .by = tidyselect::all_of(c(area = "region")),
      .grouping = rollup(value)
    )
  )
  expect_s3_class(error, "marginplyr_error")
  expect_identical(conditionMessage(error), backend_by_rename_message())
})

# A `.by` predicate is the one fixed-key selection column names cannot answer,
# so it reads the typed snapshot — for Arrow, the schema the operation already
# acquired. The schema reads are counted because a second one is what a
# resolution of its own would look like, and it would still return the right
# columns (ADR-0002).
test_that("an Arrow .by predicate resolves against the typed snapshot", {
  skip_if_suggest_absent("arrow")

  source <- arrow::Table$create(
    data.frame(region = c("x", "y"), area = c("p", "q"), value = 1:2)
  )
  schema_reads <- 0L
  infer_schema <- getFromNamespace("infer_schema", "arrow")
  testthat::local_mocked_bindings(
    infer_schema = function(x) {
      schema_reads <<- schema_reads + 1L
      infer_schema(x)
    },
    .package = "arrow"
  )

  plan <- inspect_grouping(
    source,
    .by = where(is.numeric),
    .grouping = rollup(region)
  )
  expect_identical(plan$fixed, c("(value)", "(value)"))
  expect_identical(schema_reads, 1L)

  error <- expect_error(
    inspect_grouping(
      source,
      .by = c(area = region, where(is.numeric)),
      .grouping = grouping_set()
    )
  )
  expect_s3_class(error, "marginplyr_error")
  expect_identical(conditionMessage(error), backend_by_rename_message())
})

margin_label_check_data <- function() {
  data.frame(
    first = c("Total", "x"),
    second = c("y", "Total"),
    value = 1:2
  )
}

# Every dimension has to reach the diagnostic, not just the first one that
# collides. The three tests below assert the same message against the same
# fixture, once per lazy backend that can execute the check. The call is written
# out in each rather than wrapped in a shared expectation, because a closure
# would put `first` and `second` somewhere `codetools` cannot follow them.
test_that("dtplyr checks Margin labels across all dimensions", {
  skip_if_suggest_absent("dtplyr")
  expect_error(
    summarize_with_margins(
      dtplyr::lazy_dt(margin_label_check_data()),
      n = dplyr::n(),
      .grouping = rollup(first, second),
      .check_margin_label = TRUE
    ),
    "grouping columns:\ni `first` and `second`"
  )
})

test_that("Arrow checks Margin labels across all dimensions", {
  skip_if_suggest_absent("arrow")
  expect_error(
    summarize_with_margins(
      arrow::Table$create(margin_label_check_data()),
      n = dplyr::n(),
      .grouping = rollup(first, second),
      .check_margin_label = TRUE
    ),
    "grouping columns:\ni `first` and `second`"
  )
})

test_that("DuckDB checks Margin labels across all dimensions", {
  skip_if_suggest_absent("duckdb", "DBI")
  con <- duckdb_test_connection()
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  remote <- dplyr::copy_to(
    con,
    margin_label_check_data(),
    "margin_label_checks",
    overwrite = TRUE,
    temporary = TRUE
  )
  expect_error(
    summarize_with_margins(
      remote,
      n = dplyr::n(),
      .grouping = rollup(first, second),
      .check_margin_label = TRUE
    ),
    "grouping columns:\ni `first` and `second`"
  )
})

test_that("lazy Margin label checks aggregate portable numeric values", {
  registerS3method(
    "db_collect",
    "margin_check_connection",
    margin_check_collect,
    envir = asNamespace("dbplyr")
  )
  con <- dbplyr::simulate_oracle()
  class(con) <- c(
    "Oracle",
    "TestConnection",
    "margin_check_connection",
    "DBIConnection"
  )
  attr(con, "check_names") <- c("first", "second")
  remote <- dbplyr::tbl_lazy(
    data.frame(first = "x", second = "y", value = 1),
    con = con
  )
  class(remote) <- c("tbl_Oracle", "tbl_sql", "tbl_lazy", "tbl")

  expect_no_error(
    summarize_with_margins(
      remote,
      n = dplyr::n(),
      .grouping = rollup(first, second),
      .check_margin_label = TRUE
    )
  )

  expect_match(margin_check_capture$sql, "CASE WHEN", fixed = TRUE)
  expect_match(margin_check_capture$sql, "THEN 1", fixed = TRUE)
  expect_false(grepl(
    "MAX(\"first\" = 'Total')",
    margin_check_capture$sql,
    fixed = TRUE
  ))
})

test_that("documented SQL dialects use portable Margin label checks", {
  registerS3method(
    "db_collect",
    "margin_check_connection",
    margin_check_collect,
    envir = asNamespace("dbplyr")
  )
  simulators <- available_simulators(c(
    "simulate_access",
    "simulate_dbi",
    "simulate_hana",
    "simulate_hive",
    "simulate_impala",
    "simulate_mariadb",
    "simulate_mssql",
    "simulate_mysql",
    "simulate_odbc",
    "simulate_oracle",
    "simulate_postgres",
    "simulate_redshift",
    "simulate_snowflake",
    "simulate_spark_sql",
    "simulate_sqlite",
    "simulate_teradata"
  ))

  for (simulator in simulators) {
    con <- getExportedValue("dbplyr", simulator)()
    con_classes <- class(con)
    class(con) <- append(
      con_classes,
      "margin_check_connection",
      after = 1L
    )
    attr(con, "check_names") <- "group"
    remote <- dbplyr::tbl_lazy(
      data.frame(group = "x", value = 1),
      con = con
    )
    remote_classes <- class(remote)
    if (!"tbl_sql" %in% remote_classes) {
      class(remote) <- append(remote_classes, "tbl_sql", after = 1L)
    }

    margin_check_capture$sql <- NULL
    summarize_with_margins(
      remote,
      n = dplyr::n(),
      .grouping = rollup(group),
      .check_margin_label = TRUE
    )

    expect_match(
      margin_check_capture$sql,
      "SUM(CASE WHEN",
      fixed = TRUE,
      info = simulator
    )
    expect_match(
      margin_check_capture$sql,
      "THEN 1 ELSE 0 END)",
      fixed = TRUE,
      info = simulator
    )
  }
})

# Each zero-row type anchor's projection of `column`, from SQL whose whitespace
# has been squeezed: what the first arm of a compound query gives that column.
type_anchor_projections <- function(sql, column, con) {
  quoted <- as.character(dbplyr::escape(dbplyr::ident(column), con = con))
  anchors <- regmatches(sql, gregexpr(
    "SELECT (?:(?!SELECT ).)*? WHERE \\((?:0|FALSE)\\)", sql, perl = TRUE
  ))[[1L]]
  vapply(anchors, function(anchor) {
    projection <- sub("^SELECT (.*?) FROM .*$", "\\1", anchor, perl = TRUE)
    items <- strsplit(projection, ", ", fixed = TRUE)[[1L]]
    item <- items[items == quoted | endsWith(items, paste(" AS", quoted))]
    if (length(item) == 1L) item else NA_character_
  }, character(1), USE.NAMES = FALSE)
}

# Every other arm casts a labelled dimension to text, so a server that types a
# set operation strictly -- SQL Server by precedence, Oracle, PostgreSQL's
# Redshift and Snowflake by category -- refuses an anchor carrying the source
# type (#1586). These simulators establish generation, not execution.
test_that("a type anchor gives a labelled dimension the arms' text type", {
  data <- data.frame(
    year = c(2025L, 2026L), month = c(1L, 2L), region = c("n", "s"),
    v = c(1, 2)
  )
  simulators <- c(
    "simulate_mssql", "simulate_oracle", "simulate_redshift",
    "simulate_snowflake"
  )
  for (simulator in simulators) {
    con <- getExportedValue("dbplyr", simulator)()
    remote <- dbplyr::tbl_lazy(data, con = con, name = "d")
    text_year <- paste(
      as.character(dbplyr::translate_sql(as.character(year), con = con)),
      "AS", as.character(dbplyr::escape(dbplyr::ident("year"), con = con))
    )
    month <- as.character(dbplyr::escape(dbplyr::ident("month"), con = con))
    queries <- list(
      summary = summarize_with_margins(
        remote, s = sum(v, na.rm = TRUE), .grouping = rollup(year)
      ),
      share = summarize_with_margins(
        remote, s = sum(v, na.rm = TRUE), sh = share_of_total(s),
        .by = region, .grouping = rollup(year), .sort = "last",
        .check_share_source = FALSE
      ),
      mixed = summarize_with_margins(
        remote, s = sum(v, na.rm = TRUE), sh = share_of_total(s),
        .by = region, .grouping = rollup(year, month),
        .margin_label = list(year = "Total", month = NULL),
        .check_share_source = FALSE
      )
    )
    for (plan in names(queries)) {
      sql <- as.character(dbplyr::sql_render(queries[[plan]]))
      sql <- gsub("\\s+", " ", sql)
      info <- paste(simulator, plan)
      years <- type_anchor_projections(sql, "year", con)
      expect_gt(length(years), 0L)
      # A result-boundary anchor leaves a labelled dimension untyped.
      expect_true(
        all(years %in% c(text_year, sub("^.* AS", "NULL AS", text_year))),
        info = info
      )
      expect_true(any(years == text_year), info = info)
      if (identical(plan, "mixed")) {
        # A typed-missing label keeps the source type in every arm.
        expect_true(
          all(type_anchor_projections(sql, "month", con) == month),
          info = info
        )
      }
    }
  }
})

reserved_column_data <- function() {
  data <- data.frame(
    group = c("x", "x", "y"),
    value = 1:3,
    check.names = FALSE
  )
  data[["..marginplyr_key_1"]] <- 10:12
  data
}

# The literal every adapter owes, which the local test below pins first. A
# backend test asserts against this rather than against a freshly computed local
# result so that the two cannot drift together.
reserved_column_expected <- function() {
  data.frame(
    group = c("Total", "x", "y"),
    total = c(6L, 3L, 3L)
  )
}

test_that("local summaries reserve user columns that look internal", {
  result <- summarize_with_margins(
    reserved_column_data(),
    total = sum(value),
    .grouping = rollup(group)
  )
  expect_equal(dplyr::arrange(result, group), reserved_column_expected())
})

test_that("the dtplyr union adapter reserves user columns that look internal", {
  skip_if_suggest_absent("dtplyr")
  result <- summarize_with_margins(
    dtplyr::lazy_dt(reserved_column_data()),
    total = sum(value),
    .grouping = rollup(group)
  ) |>
    dplyr::collect() |>
    dplyr::arrange(group)
  expect_equal(as.data.frame(result), reserved_column_expected())
})

test_that("the Arrow union adapter reserves user columns that look internal", {
  skip_if_suggest_absent("arrow")
  result <- summarize_with_margins(
    arrow::Table$create(reserved_column_data()),
    total = sum(value),
    .grouping = rollup(group)
  ) |>
    dplyr::collect() |>
    dplyr::arrange(group)
  expect_equal(as.data.frame(result), reserved_column_expected())
})

generated_name_data <- function() {
  data <- data.frame(
    group = c("x", "x", "y"),
    value = 1:3,
    check.names = FALSE
  )
  data[["..marginplyr_key_1"]] <- 10:12
  data[["..marginplyr_key_1_"]] <- 20:22
  data
}

generated_name_expected <- function() {
  expected <- data.frame(
    group = c("Total", "x", "y"),
    check.names = FALSE
  )
  expected[["..marginplyr_key_1__"]] <- c(6L, 3L, 3L)
  expected
}

test_that("local summaries reserve generated summary names", {
  result <- summarize_with_margins(
    generated_name_data(),
    dplyr::across(
      value,
      sum,
      .names = "..marginplyr_key_1__"
    ),
    .grouping = rollup(group)
  )
  expect_equal(dplyr::arrange(result, group), generated_name_expected())
})

test_that("the dtplyr union adapter reserves generated summary names", {
  skip_if_suggest_absent("dtplyr")
  result <- summarize_with_margins(
    dtplyr::lazy_dt(generated_name_data()),
    dplyr::across(
      value,
      sum,
      .names = "..marginplyr_key_1__"
    ),
    .grouping = rollup(group)
  ) |>
    dplyr::collect() |>
    dplyr::arrange(group)
  expect_equal(as.data.frame(result), generated_name_expected())
})

test_that("the Arrow union adapter reserves generated summary names", {
  skip_if_suggest_absent("arrow")
  result <- summarize_with_margins(
    arrow::Table$create(generated_name_data()),
    dplyr::across(
      value,
      sum,
      .names = "..marginplyr_key_1__"
    ),
    .grouping = rollup(group)
  ) |>
    dplyr::collect() |>
    dplyr::arrange(group)
  expect_equal(as.data.frame(result), generated_name_expected())
})

test_that("union adapters reserve dynamically injected summary names", {
  data <- data.frame(
    group = c("x", "x", "y"),
    value = 1:3
  )
  summary_name <- "..marginplyr_key_1"

  result <- summarize_with_margins(
    data,
    tibble::tibble(!!summary_name := sum(value)),
    .grouping = rollup(group)
  )

  expect_equal(
    dplyr::arrange(result, group),
    data.frame(
      group = c("Total", "x", "y"),
      check.names = FALSE,
      "..marginplyr_key_1" = c(6L, 3L, 3L)
    )
  )
})

test_that("union adapters diagnose opaque summary name collisions", {
  data <- data.frame(
    group = c("x", "x", "y"),
    value = 1:3
  )
  opaque_summary <- function(x) {
    stats::setNames(
      data.frame(sum(x)),
      "..marginplyr_key_1"
    )
  }

  error <- expect_error(
    summarize_with_margins(
      data,
      opaque_summary(value),
      .grouping = rollup(group)
    ),
    "summary output names conflict with internal grouping columns"
  )

  expect_s3_class(error, "marginplyr_error")
  expect_identical(
    rlang::call_name(conditionCall(error)),
    "summarize_with_margins"
  )
})

test_that("native adapters reserve generated summary names", {
  data <- data.frame(
    group = c("x", "x", "y"),
    value = 1:3,
    check.names = FALSE
  )
  data[["..marginplyr_grouping_1_"]] <- 10:12

  postgres <- dbplyr::tbl_lazy(data, con = dbplyr::simulate_postgres())
  query <- summarize_with_margins(
    postgres,
    dplyr::across(
      value,
      sum,
      .names = "..marginplyr_grouping_1"
    ),
    .grouping = rollup(group)
  )
  sql <- dbplyr::sql_render(query)
  expect_match(sql, "\"..marginplyr_grouping_1\"", fixed = TRUE)
  expect_match(sql, "\"..marginplyr_grouping_1__\"", fixed = TRUE)

  skip_if_suggest_absent("duckdb", "DBI")
  con <- duckdb_test_connection()
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  remote <- dplyr::copy_to(
    con,
    data,
    "internal_summary_names",
    overwrite = TRUE,
    temporary = TRUE
  )
  result <- summarize_with_margins(
    remote,
    dplyr::across(
      value,
      sum,
      .names = "..marginplyr_grouping_1"
    ),
    .grouping = rollup(group)
  ) |>
    dplyr::collect() |>
    dplyr::arrange(group)
  expect_equal(
    result[["..marginplyr_grouping_1"]],
    c(6, 3, 3)
  )
})

shadowed_summary_data <- function() {
  data.frame(
    group = c("x", "x", "y"),
    value = c(1, 2, 3)
  )
}

test_that("native adapters reject a summary output shadowing a dimension", {
  data <- shadowed_summary_data()
  dots <- unpredictable_summary_dots("group")

  # Local takes the union path, whose result-name check already rejects this.
  # Its condition is the contract the native path has to match, so it is read
  # here rather than restated.
  local_error <- expect_error(
    rlang::inject(summarize_with_margins(
      data,
      !!!dots,
      .grouping = rollup(group)
    )),
    class = "marginplyr_error"
  )
  expect_match(
    conditionMessage(local_error),
    "cannot overwrite grouping column.*`group`"
  )

  postgres <- dbplyr::tbl_lazy(data, con = dbplyr::simulate_postgres())
  native_error <- expect_error(
    rlang::inject(summarize_with_margins(
      postgres,
      !!!dots,
      .grouping = rollup(group)
    )),
    class = "marginplyr_error"
  )
  expect_identical(
    conditionMessage(native_error),
    conditionMessage(local_error)
  )
  expect_identical(class(native_error), class(local_error))
})

test_that("DuckDB rejects a summary output shadowing a dimension", {
  skip_if_suggest_absent("duckdb", "DBI")

  # The reported failure, kept in the shape it was reported in: two dimensions
  # where the second is named for the first, so `across(all_of("x"), fns)` with
  # `fns <- list(region = sum)` produces `x_region` under `across()`'s own
  # naming.
  data <- data.frame(
    region = c("E", "E", "W"),
    x_region = c("p", "q", "p"),
    x = c(1, 2, 3)
  )
  dots <- unpredictable_summary_dots("region", cols = "x", .names = NULL)

  local_error <- expect_error(
    rlang::inject(summarize_with_margins(
      data,
      !!!dots,
      .grouping = rollup(region, x_region)
    )),
    class = "marginplyr_error"
  )

  con <- duckdb_test_connection()
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  remote <- dplyr::copy_to(
    con,
    data,
    "shadowed_dimension",
    overwrite = TRUE,
    temporary = TRUE
  )

  duckdb_error <- expect_error(
    rlang::inject(summarize_with_margins(
      remote,
      !!!dots,
      .grouping = rollup(region, x_region)
    )),
    class = "marginplyr_error"
  )
  expect_identical(
    conditionMessage(duckdb_error),
    conditionMessage(local_error)
  )
})

test_that("DuckDB uses validated native summary names in the result", {
  skip_if_suggest_absent("duckdb", "DBI")
  con <- duckdb_test_connection()
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  remote <- dplyr::copy_to(
    con,
    data.frame(g = c("a", "b"), x = 1:2),
    "dynamic_summary_names",
    overwrite = TRUE,
    temporary = TRUE
  )

  calls <- 0L
  name_summary <- function() {
    calls <<- calls + 1L
    if (calls <= 2L) "out" else "g"
  }
  outcome <- tryCatch(
    summarize_with_margins(
      remote,
      dplyr::across(x, sum, .names = "{name_summary()}"),
      .grouping = rollup(g),
      .margin_label = NULL
    ),
    marginplyr_error = identity
  )
  if (inherits(outcome, "marginplyr_error")) {
    expect_match(
      conditionMessage(outcome),
      "cannot overwrite grouping column.*`g`"
    )
  } else {
    result <- dplyr::collect(outcome) |>
      dplyr::arrange(g)
    expect_named(result, c("g", "out"))
    expect_identical(result$g, c("a", "b", NA_character_))
    expect_equal(result$out, c(1, 2, 3))
  }
})

test_that("DuckDB preserves fixed keys and `.id` under dynamic names", {
  skip_if_suggest_absent("duckdb", "DBI")
  con <- duckdb_test_connection()
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  remote <- dplyr::copy_to(
    con,
    data.frame(fixed = "p", g = c("a", "b"), x = 1:2),
    "dynamic_protected_names",
    overwrite = TRUE,
    temporary = TRUE
  )

  for (protected in c("fixed", "g", "sid")) {
    calls <- 0L
    name_summary <- function() {
      calls <<- calls + 1L
      if (calls <= 2L) "out" else protected
    }
    outcome <- tryCatch(
      summarize_with_margins(
        remote,
        dplyr::across(x, sum, .names = "{name_summary()}"),
        .by = fixed,
        .grouping = rollup(g),
        .id = "sid",
        .margin_label = NULL
      ),
      marginplyr_error = identity
    )
    if (inherits(outcome, "marginplyr_error")) {
      diagnostic <- if (identical(protected, "sid")) {
        "`.id` \\(`sid`\\) conflicts with a summary output"
      } else {
        paste0("cannot overwrite grouping column.*`", protected, "`")
      }
      expect_match(conditionMessage(outcome), diagnostic, info = protected)
    } else {
      result <- dplyr::collect(outcome) |>
        dplyr::arrange(g)
      expect_named(result, c("fixed", "g", "sid", "out"), info = protected)
      expect_identical(result$fixed, rep("p", 3L), info = protected)
      expect_identical(result$g, c("a", "b", NA_character_), info = protected)
      expect_equal(result$out, c(1, 2, 3), info = protected)
      expect_equal(result$sid, c(1, 1, 2), info = protected)
    }
  }

  stable_name <- function() "out"
  stable <- summarize_with_margins(
    remote,
    dplyr::across(x, sum, .names = "{stable_name()}"),
    .by = fixed,
    .grouping = rollup(g),
    .id = "sid",
    .margin_label = NULL
  )
  expect_identical(
    get_col_names(stable, dplyr::everything()),
    c("fixed", "g", "sid", "out")
  )
})

test_that("native adapters reject summary outputs on their own columns", {
  data <- shadowed_summary_data()
  postgres <- dbplyr::tbl_lazy(data, con = dbplyr::simulate_postgres())

  # The native path names its Grouping bit flags `..marginplyr_grouping_*` and
  # takes the Grouping set identifier from `.id`; both are written beside the
  # summary outputs in one `summarize()`, so a collision would silently drop
  # the summary rather than the internal column.
  flag_dots <- unpredictable_summary_dots("..marginplyr_grouping_1")
  flag_error <- expect_error(
    rlang::inject(summarize_with_margins(
      postgres,
      !!!flag_dots,
      .grouping = rollup(group)
    )),
    "summary output names conflict with internal grouping columns"
  )
  expect_s3_class(flag_error, "marginplyr_error")

  id_dots <- unpredictable_summary_dots("sid")
  id_error <- expect_error(
    rlang::inject(summarize_with_margins(
      postgres,
      !!!id_dots,
      .grouping = rollup(group),
      .id = "sid"
    )),
    "`.id` \\(`sid`\\) conflicts with a summary output"
  )
  expect_s3_class(id_error, "marginplyr_error")
})

test_that("Arrow's unpacked named across is caught after the branch runs", {
  skip_if_suggest_absent("arrow")

  # `known_summary_output_names()` skips a named dot because dplyr packs a
  # data-frame result under the name (#431). Arrow does not: it returns a
  # top-level `group` here and discards `s`, so the pre-execution check sees
  # only `s` and the adapter's result-name check is the whole of what refuses
  # this. The local answer is the contract, so it is read here rather than
  # restated.
  data <- shadowed_summary_data()
  local_error <- expect_error(
    summarize_with_margins(
      data,
      dplyr::across(value, mean, .names = "group"),
      .grouping = rollup(group)
    ),
    class = "marginplyr_error"
  )
  arrow_error <- expect_error(
    summarize_with_margins(
      arrow::as_arrow_table(data),
      s = dplyr::across(value, mean, .names = "group"),
      .grouping = rollup(group)
    ),
    class = "marginplyr_error"
  )
  expect_identical(
    conditionMessage(arrow_error),
    conditionMessage(local_error)
  )
})

test_that("native adapters keep unpredictable names that collide with none", {
  data <- shadowed_summary_data()
  dots <- unpredictable_summary_dots("total", .names = NULL)
  expected <- rlang::inject(summarize_with_margins(
    data,
    !!!dots,
    .grouping = rollup(group)
  ))

  postgres <- dbplyr::tbl_lazy(data, con = dbplyr::simulate_postgres())
  query <- rlang::inject(summarize_with_margins(
    postgres,
    !!!dots,
    .grouping = rollup(group)
  ))
  expect_identical(
    get_col_names(query, dplyr::everything()),
    names(expected)
  )
  expect_match(
    dbplyr::sql_render(query),
    "GROUPING SETS",
    fixed = TRUE
  )

  skip_if_suggest_absent("duckdb", "DBI")
  con <- duckdb_test_connection()
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  remote <- dplyr::copy_to(
    con,
    data,
    "unshadowed_summary",
    overwrite = TRUE,
    temporary = TRUE
  )
  result <- rlang::inject(summarize_with_margins(
    remote,
    !!!dots,
    .grouping = rollup(group)
  )) |>
    dplyr::collect() |>
    dplyr::arrange(group)
  expect_equal(
    as.data.frame(result),
    dplyr::arrange(expected, group),
    ignore_attr = TRUE
  )
})

test_that("column-wise summaries share one lazy-backend selection", {
  data <- data.frame(
    group = c("b", "a", "b"),
    value = c(1, 2, 3)
  )

  if (suggest_available("dtplyr")) {
    dt_result <- summarize_with_margins(
      dtplyr::lazy_dt(data),
      dplyr::across(
        dplyr::everything(),
        dplyr::n_distinct,
        .names = "n_{.col}"
      ),
      .grouping = rollup(group)
    ) |>
      dplyr::collect()
    expect_equal(names(dt_result), c("group", "n_value"))
    expect_setequal(dt_result$n_value, c(2L, 1L, 3L))
  }

  if (suggest_available("arrow")) {
    arrow_result <- summarize_with_margins(
      arrow::Table$create(data),
      dplyr::across(
        dplyr::everything(),
        dplyr::n_distinct,
        .names = "n_{.col}"
      ),
      .grouping = rollup(group)
    ) |>
      dplyr::collect()
    expect_equal(names(arrow_result), c("group", "n_value"))
    expect_setequal(arrow_result$n_value, c(2L, 1L, 3L))
  }

  if (sqlite_simulation_available()) {
    sqlite <- dbplyr::tbl_lazy(data, con = dbplyr::simulate_sqlite())
    sqlite_query <- summarize_with_margins(
      sqlite,
      dplyr::across(value, mean, .names = "mean_{.col}"),
      .grouping = rollup(group)
    )
    expect_match(
      dbplyr::sql_render(sqlite_query),
      "UNION ALL",
      fixed = TRUE
    )
    expect_false(grepl(
      "mean_group",
      dbplyr::sql_render(sqlite_query),
      fixed = TRUE
    ))
  }

  postgres <- dbplyr::tbl_lazy(data, con = dbplyr::simulate_postgres())
  expect_error(
    summarize_with_margins(
      postgres,
      dplyr::across(value, mean, .names = "group"),
      .grouping = rollup(group)
    ),
    "cannot overwrite grouping column.*`group`"
  )
})

unordered_margin_data <- function() {
  data.frame(
    group = c("b", "a", "b"),
    value = 1:3
  )
}

# Set equality rather than a sequence, because the point is that no adapter
# drops or invents a margin value while none of them promises an order here.
unordered_margin_expected <- function() {
  c("Total", "a", "b")
}

test_that("local summaries preserve margin values without implicit ordering", {
  local <- summarize_with_margins(
    unordered_margin_data(),
    total = sum(value),
    .grouping = rollup(group)
  )
  expect_setequal(local$group, unordered_margin_expected())
})

test_that("dtplyr preserves margin values without implicit ordering", {
  skip_if_suggest_absent("dtplyr")
  result <- summarize_with_margins(
    dtplyr::lazy_dt(unordered_margin_data()),
    total = sum(value),
    .grouping = rollup(group)
  ) |>
    dplyr::collect()
  expect_setequal(result$group, unordered_margin_expected())
})

test_that("Arrow preserves margin values without implicit ordering", {
  skip_if_suggest_absent("arrow")
  result <- summarize_with_margins(
    arrow::Table$create(unordered_margin_data()),
    total = sum(value),
    .grouping = rollup(group)
  ) |>
    dplyr::collect()
  expect_setequal(result$group, unordered_margin_expected())
})

# ADR 0028 scopes the expansion by `is.data.frame()`, and these are the two
# input classes on either side of that carrying one summary between them. A
# `data.table` is a data frame, so what it holds is expanded; an Arrow table is
# not, and Arrow packed such a summary before an Assigned summary name existed
# to pack it under, so there is nothing there to restore.
expanded_summary_data <- function() {
  data.frame(group = c("a", "a", "b"), x = c(1, 3, 5))
}

expanded_summary_totals <- function(value, bit) {
  data.frame(sum = sum(value), margin = bit)
}

test_that("a data.table input expands a rewritten data-frame summary", {
  skip_if_suggest_absent("data.table")
  result <- summarize_with_margins(
    data.table::as.data.table(expanded_summary_data()),
    expanded_summary_totals(x, grouping_bit(group)),
    .grouping = rollup(group)
  )
  expect_equal(names(result), c("group", "sum", "margin"))
  expect_equal(result$sum, c(4, 5, 9))
  expect_equal(result$margin, c(0L, 0L, 1L))
})

test_that("Arrow packs a rewritten data-frame summary", {
  skip_if_suggest_absent("arrow")
  result <- summarize_with_margins(
    arrow::Table$create(expanded_summary_data()),
    expanded_summary_totals(x, grouping_bit(group)),
    .grouping = rollup(group)
  ) |>
    dplyr::collect()
  packed <- "expanded_summary_totals(x, grouping_bit(group))"
  expect_equal(names(result), c("group", packed))
  expect_s3_class(result[[packed]], "data.frame")
})

test_that("dtplyr nesting retains original keys and empty rowwise behavior", {
  skip_if_suggest_absent("dtplyr")
  data <- data.frame(
    group = c("a", "a", "b"),
    item = c("x", "y", "z"),
    value = 1:3
  )

  kept_lazy <- nest_with_margins(
    dtplyr::lazy_dt(data),
    .grouping = rollup(group),
    .keep = TRUE
  )
  expect_s3_class(kept_lazy, "dtplyr_step")
  kept_nested <- dplyr::collect(kept_lazy)
  total_nested <- kept_nested[kept_nested$group == "Total", ]
  expect_equal(total_nested$data[[1]]$group, c("a", "a", "b"))

  kept <- nest_by_with_margins(
    dtplyr::lazy_dt(data),
    .grouping = rollup(group),
    .keep = TRUE
  )
  total <- kept[kept$group == "Total", ]
  expect_equal(total$data[[1]]$group, c("a", "a", "b"))

  empty <- nest_by_with_margins(dtplyr::lazy_dt(data[0, ]))
  expect_s3_class(empty, "rowwise_df")
  expect_equal(nrow(empty), 1L)
  expect_equal(names(empty$data[[1]]), names(data))
})

grouped_lazy_data <- function() {
  data.frame(
    year = c(2025L, 2025L, 2026L, 2026L),
    region = c("East", "West", "East", "West"),
    value = c(1, 10, 100, 1000)
  )
}

# One value per (year, region) cell plus the two subtotals a rollup over the
# region adds, which is what "the group became a fixed key" looks like in the
# rows. Fixed here rather than recomputed locally, because a local data frame
# carries no groups for the adapter to promote.
grouped_lazy_values <- function() {
  c(1, 10, 11, 100, 1000, 1100)
}

test_that("grouped dtplyr inputs use their groups as fixed keys", {
  skip_if_suggest_absent("dtplyr")
  grouped_dt <- dtplyr::lazy_dt(grouped_lazy_data()) |>
    dplyr::group_by(year)

  dt_summary <- summarize_with_margins(
    grouped_dt,
    value = sum(value),
    .grouping = rollup(region)
  )
  expect_equal(dplyr::group_vars(dt_summary), character())
  expect_setequal(dplyr::collect(dt_summary)$value, grouped_lazy_values())

  dt_union <- expand_with_margins(
    grouped_dt,
    .grouping = rollup(region)
  )
  expect_equal(dplyr::group_vars(dt_union), character())

  dt_nest <- nest_with_margins(
    grouped_dt,
    .grouping = rollup(region)
  )
  expect_equal(dplyr::group_vars(dt_nest), character())
  expect_equal(names(dplyr::collect(dt_nest)), c("year", "region", "data"))

  dt_nest_by <- nest_by_with_margins(
    grouped_dt,
    .grouping = rollup(region)
  )
  expect_s3_class(dt_nest_by, "rowwise_df")
  expect_equal(dplyr::group_vars(dt_nest_by), c("year", "region"))
})

test_that("grouped Arrow inputs use their groups as fixed keys", {
  skip_if_suggest_absent("arrow")
  grouped_arrow <- arrow::Table$create(grouped_lazy_data()) |>
    dplyr::group_by(year)

  arrow_summary <- summarize_with_margins(
    grouped_arrow,
    value = sum(value),
    .grouping = rollup(region)
  )
  expect_equal(dplyr::group_vars(arrow_summary), character())
  expect_setequal(dplyr::collect(arrow_summary)$value, grouped_lazy_values())
})

test_that("an Arrow input that dropped a grouping column is refused", {
  skip_if_suggest_absent("arrow")
  data <- grouped_lazy_data()
  directory <- withr::local_tempdir()
  arrow::write_dataset(data, directory)
  inputs <- list(
    table = arrow::arrow_table(data),
    batch = arrow::record_batch(data),
    dataset = arrow::open_dataset(directory),
    query = dplyr::filter(arrow::arrow_table(data), value > 0)
  )
  narrowings <- list(
    select = function(x) {
      dplyr::group_by(x, year, region) |> dplyr::select(year, value)
    },
    minus = function(x) {
      dplyr::group_by(x, year, region) |> dplyr::select(-region)
    },
    alone = function(x) {
      dplyr::group_by(x, region) |> dplyr::select(year, value)
    }
  )
  calls <- list(
    function(x) summarize_with_margins(x, n = dplyr::n()),
    function(x) expand_with_margins(x),
    function(x) inspect_grouping(x)
  )
  nest_calls <- list(nest_with_margins, nest_by_with_margins)

  for (input in inputs) {
    for (narrow in narrowings) {
      narrowed <- narrow(input)
      groups <- dplyr::group_vars(narrowed)
      for (call in calls) {
        refusal <- expect_error(call(narrowed), class = "marginplyr_error")
        expect_identical(
          conditionMessage(refusal),
          paste0(
            "Grouping column of `.data` is not among its columns:\n",
            "i `region`.\n",
            "i Keep it under that name after `dplyr::group_by()`, or call ",
            "`dplyr::ungroup()` first."
          )
        )
      }
      # A nesting verb refuses every Arrow input by its class first.
      for (nest in nest_calls) {
        expect_error(
          nest(narrowed), "must be one of the following classes",
          class = "marginplyr_error"
        )
      }
      expect_identical(dplyr::group_vars(narrowed), groups)
    }
  }

  plural <- expect_error(
    inspect_grouping(
      dplyr::group_by(inputs$table, year, region) |> dplyr::select(value)
    ),
    class = "marginplyr_error"
  )
  expect_identical(
    conditionMessage(plural),
    paste0(
      "Grouping columns of `.data` are not among its columns:\n",
      "i `year` and `region`.\n",
      "i Keep them under those names after `dplyr::group_by()`, or call ",
      "`dplyr::ungroup()` first."
    )
  )
})

# `k` names no column of what each join returns: both tables have one.
group_dropping_joins <- function() {
  by_y <- function(join) function(x, y) join(x, y, by = "y")
  list(
    left = by_y(dplyr::left_join),
    right = by_y(dplyr::right_join),
    inner = by_y(dplyr::inner_join),
    full = by_y(dplyr::full_join),
    cross = function(x, y) dplyr::cross_join(x, y),
    keep = function(x, y) dplyr::left_join(x, y, by = "k", keep = TRUE)
  )
}

group_dropping_left <- function() {
  data.frame(k = c("a", "b"), y = 1:2, v = 3:4)
}

group_dropping_right <- function() {
  data.frame(k = c("p", "q"), y = 1:2)
}

non_nesting_calls <- function() {
  list(
    summarize = function(x) summarize_with_margins(x, n = dplyr::n()),
    expand = function(x) expand_with_margins(x),
    inspect = function(x) inspect_grouping(x)
  )
}

expect_dropped_group_refusals <- function(input, calls, message) {
  for (name in names(calls)) {
    refusal <- expect_error(
      calls[[!!name]](input), class = "marginplyr_error"
    )
    expect_identical(conditionMessage(refusal), message, info = name)
  }
}

dropped_group_k_message <- paste0(
  "Grouping column of `.data` is not among its columns:\n",
  "i `k`.\n",
  "i Keep it under that name after `dplyr::group_by()`, or call ",
  "`dplyr::ungroup()` first."
)

# What every database input is held to: `x` and `y` are its tables of
# `group_dropping_left()` and `group_dropping_right()`.
expect_sql_group_refusals <- function(x, y) {
  grouped <- dplyr::group_by(x, !!rlang::sym("k"))
  joins <- group_dropping_joins()
  for (name in names(joins)) {
    joined <- joins[[name]](grouped, y)
    expect_identical(dplyr::group_vars(joined), "k", info = name)
    expect_dropped_group_refusals(
      joined, non_nesting_calls(), dropped_group_k_message
    )
  }

  expect_dropped_group_refusals(
    dplyr::cross_join(dplyr::group_by(x, !!!rlang::syms(c("k", "y"))), y),
    non_nesting_calls(),
    paste0(
      "Grouping columns of `.data` are not among its columns:\n",
      "i `k` and `y`.\n",
      "i Keep them under those names after `dplyr::group_by()`, or call ",
      "`dplyr::ungroup()` first."
    )
  )

  # The refusals a database input meets first.
  joined <- dplyr::inner_join(grouped, y, by = "y")
  for (nest in list(nest_with_margins, nest_by_with_margins)) {
    expect_error(
      nest(joined), "must be one of the following classes",
      class = "marginplyr_error"
    )
  }
  expect_error(
    inspect_grouping(joined, .by = y),
    "Can't supply `.by` when `.data` is grouped.",
    fixed = TRUE, class = "marginplyr_error"
  )
}

test_that("a SQL input whose group a join renamed is refused", {
  con <- dbplyr::simulate_postgres()
  expect_sql_group_refusals(
    dbplyr::tbl_lazy(group_dropping_left(), con = con),
    dbplyr::tbl_lazy(group_dropping_right(), con = con)
  )
})

test_that("a DuckDB input whose group a join renamed is refused", {
  skip_if_suggest_absent("DBI")
  skip_if_suggest_absent("duckdb")
  con <- duckdb_test_connection()
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE))
  x <- dplyr::copy_to(con, group_dropping_left(), "x")
  y <- dplyr::copy_to(con, group_dropping_right(), "y")
  expect_sql_group_refusals(x, y)

  # Both remedies the refusal names.
  grouped <- dplyr::group_by(x, k)
  kept <- dplyr::inner_join(grouped, y, by = "y", suffix = c("", "_o"))
  kept <- dplyr::collect(summarize_with_margins(kept, total = sum(v)))
  expect_identical(kept$total[order(kept$k)], c(3, 4))
  ungrouped <- dplyr::ungroup(dplyr::inner_join(grouped, y, by = "y"))
  ungrouped <- dplyr::collect(summarize_with_margins(ungrouped, total = sum(v)))
  expect_identical(ungrouped$total, 7)
})

test_that("a SQLite input whose group a join renamed is refused", {
  skip_if_suggest_absent("DBI")
  skip_if_suggest_absent("RSQLite")
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con))
  expect_sql_group_refusals(
    dplyr::copy_to(con, group_dropping_left(), "x"),
    dplyr::copy_to(con, group_dropping_right(), "y")
  )
})

test_that("a dtplyr input whose group a join or rename dropped is refused", {
  skip_if_suggest_absent("dtplyr")
  x <- dtplyr::lazy_dt(group_dropping_left())
  y <- dtplyr::lazy_dt(group_dropping_right())
  grouped <- dplyr::group_by(x, k)
  joins <- group_dropping_joins()
  dropped <- c(
    lapply(joins[c("right", "inner", "full")], function(join) join(grouped, y)),
    list(
      grouped_right = dplyr::left_join(y, grouped, by = "y"),
      rename_with = dplyr::rename_with(grouped, toupper)
    )
  )
  calls <- c(non_nesting_calls(), list(
    nest = function(x) nest_with_margins(x),
    nest_by = function(x) nest_by_with_margins(x)
  ))
  for (name in names(dropped)) {
    expect_identical(dplyr::group_vars(dropped[[name]]), "k", info = name)
    expect_dropped_group_refusals(
      dropped[[name]], calls, dropped_group_k_message
    )
  }

  expect_dropped_group_refusals(
    dplyr::rename_with(dplyr::group_by(x, k, y), toupper),
    calls,
    paste0(
      "Grouping columns of `.data` are not among its columns:\n",
      "i `k` and `y`.\n",
      "i Keep them under those names after `dplyr::group_by()`, or call ",
      "`dplyr::ungroup()` first."
    )
  )

  # A Mutable step is refused first by the verbs that build branches from it.
  mutable <- dtplyr::lazy_dt(
    data.table::as.data.table(group_dropping_left()), immutable = FALSE
  ) |>
    dplyr::group_by(k) |>
    dplyr::rename_with(toupper)
  for (name in setdiff(names(calls), "inspect")) {
    expect_error(
      calls[[!!name]](mutable), "immutable = FALSE",
      fixed = TRUE, class = "marginplyr_error"
    )
  }
  expect_dropped_group_refusals(
    mutable, calls["inspect"], dropped_group_k_message
  )
})

test_that("a call leaves a grouped Arrow table its groups", {
  skip_if_suggest_absent("arrow")
  data <- dplyr::group_by(grouped_lazy_data(), year)
  tables <- list(arrow::arrow_table(data), arrow::record_batch(data))

  for (table in tables) {
    for (i in 1:2) {
      plan <- inspect_grouping(table, .grouping = rollup(region))
      expect_identical(plan$fixed, c("(year)", "(year)"))
      expect_identical(dplyr::group_vars(table), "year")

      summary <- summarize_with_margins(
        table, value = sum(value), .grouping = rollup(region)
      )
      expect_identical(dplyr::group_vars(table), "year")
      expect_identical(
        names(dplyr::collect(summary)), c("year", "region", "value")
      )
      expect_setequal(dplyr::collect(summary)$value, grouped_lazy_values())

      expansion <- expand_with_margins(table, .grouping = rollup(region))
      expect_identical(dplyr::group_vars(table), "year")
      expect_identical(nrow(dplyr::collect(expansion)), 8L)
    }
  }
})

test_that("a grouped Arrow table is separated with all of its metadata", {
  skip_if_suggest_absent("arrow")
  data <- grouped_lazy_data()
  attr(data$value, "label") <- "A label"
  data <- dplyr::group_by(data, year, .drop = FALSE)
  for (create in list(arrow::arrow_table, arrow::record_batch)) {
    table <- create(data)
    expect_identical(separate_arrow_groups(table)$metadata, table$metadata)
  }
})

test_that("a refused call leaves a grouped Arrow table its groups", {
  skip_if_suggest_absent("arrow")
  data <- dplyr::group_by(grouped_lazy_data(), year)
  calls <- list(
    function(x, ...) summarize_with_margins(x, n = dplyr::n(), ...),
    expand_with_margins,
    inspect_grouping
  )

  for (create in list(arrow::arrow_table, arrow::record_batch)) {
    for (call in calls) {
      # A fresh input per refusal, so that none inherits another's change. The
      # bare column fails as `.grouping` is evaluated, ahead of the groups.
      table <- create(data)
      expect_error(
        call(table, .grouping = rollup(year)), class = "marginplyr_error"
      )
      expect_identical(dplyr::group_vars(table), "year")

      table <- create(data)
      expect_error(
        call(table, .grouping = region), class = "marginplyr_error"
      )
      expect_identical(dplyr::group_vars(table), "year")

      # A grouping column the table itself no longer holds (#2108).
      table <- create(data)[c("region", "value")]
      refusal <- expect_error(call(table), class = "marginplyr_error")
      expect_match(conditionMessage(refusal), "`year`", fixed = TRUE)
      expect_identical(dplyr::group_vars(table), "year")
    }
  }
})

test_that("grouped SQL inputs use their groups as fixed keys", {
  skip_if_not_installed("dbplyr")
  grouped_sql <- dbplyr::tbl_lazy(
    grouped_lazy_data(),
    con = dbplyr::simulate_postgres()
  ) |>
    dplyr::group_by(year)

  sql_summary <- summarize_with_margins(
    grouped_sql,
    value = sum(value),
    .grouping = rollup(region)
  )
  expect_equal(dplyr::group_vars(sql_summary), character())
  expect_match(
    dbplyr::sql_render(sql_summary),
    'GROUPING SETS (("year", "region"), ("year"))',
    fixed = TRUE
  )
  expect_error(
    summarize_with_margins(
      grouped_sql,
      value = sum(value),
      .by = year,
      .grouping = rollup(region)
    ),
    "Can't supply `.by`"
  )
})

test_that("DuckDB executes grouped lazy input as fixed keys", {
  skip_if_suggest_absent("duckdb", "DBI")

  con <- duckdb_test_connection()
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  data <- data.frame(
    year = c(2025L, 2025L, 2026L, 2026L),
    region = c("East", "West", "East", "West"),
    value = c(1, 10, 100, 1000)
  )
  dplyr::copy_to(
    con,
    data,
    "grouped_lazy_data",
    overwrite = TRUE,
    temporary = TRUE
  )
  grouped <- dplyr::tbl(con, "grouped_lazy_data") |>
    dplyr::group_by(year)

  query <- summarize_with_margins(
    grouped,
    value = sum(value),
    .grouping = rollup(region)
  )
  expect_equal(dplyr::group_vars(query), character())

  result <- dplyr::collect(query)
  result <- dplyr::arrange(result, year, region)
  expect_equal(result$year, c(2025L, 2025L, 2025L, 2026L, 2026L, 2026L))
  expect_equal(
    result$region,
    c("East", "Total", "West", "East", "Total", "West")
  )
  expect_equal(result$value, c(1, 11, 10, 100, 1100, 1000))
})

test_that("PostgreSQL renders native SQL under strict translation", {
  skip_if_not_installed("dbplyr")
  data <- data.frame(a = "x", b = "u", value = 1)
  remote <- dbplyr::tbl_lazy(data, con = dbplyr::simulate_postgres())

  old <- options(dplyr.strict_sql = TRUE)
  on.exit(options(old), add = TRUE)
  expect_no_message(
    query <- summarize_with_margins(
      remote,
      n = dplyr::n(),
      ga = marginplyr::grouping_bit(a),
      gid = grouping_id(a, b),
      .grouping = grouping_sets(
        grouping_set(a, b),
        grouping_set()
      )
    )
  )
  sql <- dbplyr::sql_render(query)

  expect_match(sql, "GROUP BY GROUPING SETS", fixed = TRUE)
  expect_match(sql, "GROUPING(\"a\")", fixed = TRUE)
  expect_match(sql, "GROUPING(\"b\")", fixed = TRUE)
  expect_false(grepl("UNION ALL", sql, fixed = TRUE))
})

test_that("native SQL omits display flags when labels are disabled", {
  remote <- dbplyr::tbl_lazy(
    data.frame(a = "x", value = 1),
    con = dbplyr::simulate_postgres()
  )
  query <- summarize_with_margins(
    remote,
    n = dplyr::n(),
    bit = grouping_bit(a),
    id = grouping_id(a),
    .grouping = rollup(a),
    .margin_label = NULL
  )
  sql <- dbplyr::sql_render(query)

  expect_match(sql, "GROUPING(\"a\")", fixed = TRUE)
  expect_false(grepl("..marginplyr_grouping_", sql, fixed = TRUE))
  expect_identical(
    as.character(dplyr::tbl_vars(query)),
    c("a", "n", "bit", "id")
  )
  expect_identical(dplyr::group_vars(query), character())
})

# The bare `grouping_id()` of #366 resolves before either adapter runs, so the
# native path is asserted against the retyped spelling rather than against a
# transcription of the SQL: what the default has to produce is the same query.
test_that("a bare grouping_id() renders the native SQL of the retyped call", {
  remote <- dbplyr::tbl_lazy(
    data.frame(a = "x", b = "u", value = 1),
    con = dbplyr::simulate_postgres()
  )
  query <- function(gid) {
    summarize_with_margins(
      remote,
      n = dplyr::n(),
      gid = !!gid,
      .grouping = rollup(a, b),
      .margin_label = NULL
    )
  }

  bare <- dbplyr::sql_render(query(quote(grouping_id())))
  written <- dbplyr::sql_render(query(quote(grouping_id(a, b))))

  expect_identical(bare, written)
  expect_match(bare, "GROUPING(\"a\")", fixed = TRUE)
  expect_match(bare, "GROUPING(\"b\")", fixed = TRUE)
})

# A plan with no dimensions still reaches the native adapter -- `GROUP BY
# GROUPING SETS` over the `.by` columns alone -- where the mask has no
# `GROUPING()` term to build from and has to be written as the literal the
# local path computes.
test_that("a bare grouping_id() renders a literal for a dimensionless plan", {
  remote <- dbplyr::tbl_lazy(
    data.frame(a = "x", value = 1),
    con = dbplyr::simulate_postgres()
  )
  query <- summarize_with_margins(
    remote,
    n = dplyr::n(),
    gid = grouping_id(),
    .by = a
  )
  sql <- dbplyr::sql_render(query)

  expect_match(sql, "GROUP BY GROUPING SETS", fixed = TRUE)
  expect_false(grepl("GROUPING(\"", sql, fixed = TRUE))
  expect_match(sql, "0 AS \"gid\"", fixed = TRUE)
})

test_that("DuckDB collects the same bare grouping_id() the local path gives", {
  skip_if_suggest_absent("duckdb", "DBI")

  data <- data.frame(
    a = c("x", "x", "y"),
    b = c("u", "v", "u"),
    value = 1:3
  )
  con <- duckdb_test_connection()
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  remote <- dplyr::copy_to(
    con,
    data,
    "bare_grouping_id",
    overwrite = TRUE,
    temporary = TRUE
  )

  collected <- dplyr::collect(summarize_with_margins(
    remote,
    total = sum(value),
    gid = grouping_id(),
    .grouping = rollup(a, b)
  ))
  local <- summarize_with_margins(
    data,
    total = sum(value),
    gid = grouping_id(),
    .grouping = rollup(a, b)
  )

  expect_setequal(as.integer(collected$gid), local$gid)
  expect_identical(sort(unique(as.integer(collected$gid))), c(0L, 1L, 3L))
})

test_that("native SQL reports incompatible dbplyr query representations", {
  registerS3method(
    "sql_build",
    "lazy_marginplyr_bad_query",
    bad_query_sql_build,
    envir = asNamespace("dbplyr")
  )
  bad_query <- structure(
    list(),
    class = c("lazy_marginplyr_bad_query", "lazy_query")
  )
  grouping_query <- dbplyr::lazy_query(
    "grouping_sets",
    x = bad_query,
    grouping_sets = list(character()),
    group_vars = character()
  )

  error <- expect_error(
    dbplyr::sql_build(
      grouping_query,
      con = dbplyr::simulate_postgres()
    ),
    "dbplyr query representation has changed"
  )

  # Not a Package condition: no call rewrite avoids it. See ADR 0015.
  expect_false(inherits(error, "marginplyr_error"))
})

test_that("native grouping sets remain a subquery after downstream verbs", {
  remote <- dbplyr::tbl_lazy(
    data.frame(a = "x", b = "u", value = 1),
    con = dbplyr::simulate_postgres()
  )
  query <- summarize_with_margins(
    remote,
    n = dplyr::n(),
    gid = grouping_id(a, b),
    .grouping = rollup(a, b),
    .margin_label = NULL
  )
  downstream <- list(
    select = dplyr::select(query, a, n, gid),
    mutate = dplyr::mutate(query, n_plus_one = n + 1),
    filter = dplyr::filter(query, n > 0),
    arrange = dplyr::arrange(query, a),
    summarize = dplyr::summarize(query, total = sum(n, na.rm = TRUE))
  )

  for (verb in names(downstream)) {
    sql <- dbplyr::sql_render(downstream[[verb]])
    expect_match(sql, "FROM (", fixed = TRUE, info = verb)
    expect_match(sql, "GROUP BY GROUPING SETS", fixed = TRUE, info = verb)
  }
})

test_that("DuckDB refuses an aggregate nested inside another aggregate", {
  skip_if_suggest_absent("duckdb", "DBI")

  con <- duckdb_test_connection()
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  remote <- dplyr::copy_to(
    con,
    data.frame(
      year = c(2025L, 2025L),
      region = c("East", "West"),
      store = c("A", "B"),
      revenue = c(1, 2)
    ),
    "nested_aggregate",
    temporary = TRUE
  )

  error <- expect_error(suppressWarnings(
    remote |>
      summarize_with_margins(
        above_mean_share =
          sum(revenue[revenue > mean(revenue)]) / sum(revenue),
        .by = year,
        .grouping = rollup(region, store)
      ) |>
      dplyr::collect()
  ))

  expect_match(
    conditionMessage(error),
    "aggregate function calls cannot be nested",
    fixed = TRUE
  )
})

test_that("unconfirmed SQL dialects use UNION ALL", {
  skip_if_not_installed("dbplyr")
  data <- data.frame(a = "x", b = "u", value = 1)
  connections <- list(dbplyr::simulate_mysql())
  if (sqlite_simulation_available()) {
    connections <- c(connections, list(dbplyr::simulate_sqlite()))
  }

  for (con in connections) {
    remote <- dbplyr::tbl_lazy(data, con = con)
    query <- summarize_with_margins(
      remote,
      n = dplyr::n(),
      gid = grouping_id(a, b),
      .grouping = rollup(a, b)
    )
    sql <- dbplyr::sql_render(query)
    expect_match(sql, "UNION ALL", fixed = TRUE)
    expect_false(grepl("GROUPING SETS", sql, fixed = TRUE))
  }
})

test_that("documented fallback dialects render portable UNION ALL SQL", {
  skip_if_not_installed("dbplyr")
  data <- data.frame(a = "x", b = "u", value = 1)
  simulators <- available_simulators(c(
    "simulate_access",
    "simulate_dbi",
    "simulate_hana",
    "simulate_hive",
    "simulate_impala",
    "simulate_mariadb",
    "simulate_mssql",
    "simulate_mysql",
    "simulate_odbc",
    "simulate_oracle",
    "simulate_redshift",
    "simulate_snowflake",
    "simulate_spark_sql",
    "simulate_sqlite",
    "simulate_teradata"
  ))

  for (simulator in simulators) {
    con <- getExportedValue("dbplyr", simulator)()
    remote <- dbplyr::tbl_lazy(data, con = con)
    query <- summarize_with_margins(
      remote,
      n = dplyr::n(),
      gid = grouping_id(a, b),
      .grouping = rollup(a, b)
    )
    sql <- dbplyr::sql_render(query)
    expect_match(sql, "UNION ALL", fixed = TRUE, info = simulator)
    expect_false(
      grepl("GROUPING SETS", sql, fixed = TRUE),
      info = simulator
    )
  }
})

test_that("PostgreSQL duplicate keep falls back conservatively", {
  skip_if_not_installed("dbplyr")
  remote <- dbplyr::tbl_lazy(
    data.frame(a = "x"),
    con = dbplyr::simulate_postgres()
  )
  query <- summarize_with_margins(
    remote,
    n = dplyr::n(),
    .grouping = grouping_sets(grouping_set(a), grouping_set(a)),
    .duplicates = "keep"
  )
  expect_match(dbplyr::sql_render(query), "UNION ALL", fixed = TRUE)
})

test_that("DuckDB executes native grouping sets with unambiguous bits", {
  skip_if_suggest_absent("duckdb", "DBI")

  con <- duckdb_test_connection()
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  data <- data.frame(
    a = c("x", NA_character_, "Total"),
    b = c("u", "u", "v"),
    value = 1:3
  )
  dplyr::copy_to(con, data, "grouping_data", overwrite = TRUE, temporary = TRUE)
  remote <- dplyr::tbl(con, "grouping_data")

  result <- summarize_with_margins(
    remote,
    n = dplyr::n(),
    ga = grouping_bit(a),
    gid = grouping_id(a, b),
    .grouping = rollup(a, b),
    .check_margin_label = FALSE
  ) |>
    dplyr::collect()

  expect_true(any(is.na(result$a) & result$gid == 0))
  expect_true(any(is.na(result$a) & result$gid == 1))
  expect_true(any(result$a == "Total" & result$ga == 0))
  expect_true(any(result$a == "Total" & result$ga == 1))
  expect_setequal(unique(result$gid), c(0, 1, 3))
})

test_that("DuckDB keeps input types available to summary expressions", {
  skip_if_suggest_absent("duckdb", "DBI")

  con <- duckdb_test_connection()
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  data <- data.frame(a = c(1L, 1L, 2L), value = 1:3)
  dplyr::copy_to(
    con,
    data,
    "numeric_groups",
    overwrite = TRUE,
    temporary = TRUE
  )

  result <- summarize_with_margins(
    dplyr::tbl(con, "numeric_groups"),
    sum_a = sum(a),
    .grouping = rollup(a)
  ) |>
    dplyr::collect()

  expect_equal(result$sum_a[result$a == "Total"], 4)
})

test_that("DuckDB native and UNION adapters agree", {
  skip_if_suggest_absent("duckdb", "DBI")

  con <- duckdb_test_connection()
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  data <- data.frame(a = c("x", "x", "y"), b = c("u", "v", "u"), value = 1:3)
  dplyr::copy_to(con, data, "adapter_data", overwrite = TRUE, temporary = TRUE)
  remote <- dplyr::tbl(con, "adapter_data")
  spec <- grouping_spec(rollup(a), cube(b))

  native <- summarize_with_margins(
    remote,
    total = sum(value),
    gid = grouping_id(a, b),
    .grouping = spec
  ) |>
    dplyr::collect() |>
    dplyr::arrange(a, b, gid)

  plan <- compile_grouping_spec(
    spec,
    names(data),
    duplicates_choices = margin_duplicates_choices
  )
  dots <- rlang::quos(total = sum(value), gid = grouping_id(a, b))
  fallback <- summarize_margin_union(
    remote,
    summaries = new_summary_arguments(dots),
    plan = plan,
    margin_labels = resolve_margin_labels(
      "Total",
      dimensions = plan$dimensions
    ),
    column_info = margin_column_info(
      grouping_selection_proxy(remote),
      plan$dimensions,
      backend = grouping_backend(remote)
    ),
    reserved_names = unique(c(names(data), names(dots)))
  ) |>
    dplyr::collect() |>
    dplyr::arrange(a, b, gid)

  expect_equal(native, fallback)
})

test_that("DuckDB duplicate keep and downstream verbs remain lazy", {
  skip_if_suggest_absent("duckdb", "DBI")

  con <- duckdb_test_connection()
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  dplyr::copy_to(
    con,
    data.frame(a = c("x", "y"), value = 1:2),
    "duplicate_data",
    overwrite = TRUE,
    temporary = TRUE
  )
  remote <- dplyr::tbl(con, "duplicate_data")

  duplicated <- summarize_with_margins(
    remote,
    n = dplyr::n(),
    .grouping = grouping_sets(grouping_set(a), grouping_set(a)),
    .duplicates = "keep"
  )
  expect_match(dbplyr::sql_render(duplicated), "GROUPING SETS", fixed = TRUE)
  expect_equal(nrow(dplyr::collect(duplicated)), 4L)

  downstream <- duplicated |>
    dplyr::select(a, n) |>
    dplyr::rename(group = a) |>
    dplyr::filter(n > 0) |>
    dplyr::mutate(n_plus_one = n + 1) |>
    dplyr::arrange(group)
  expect_s3_class(downstream, "tbl_lazy")
  expect_equal(nrow(dplyr::collect(downstream)), 4L)

  resummarized <- duplicated |>
    dplyr::summarise(total = sum(n)) |>
    dplyr::collect()
  expect_equal(resummarized$total, 4)
})

test_that("DuckDB safely quotes factor identifiers and labels", {
  skip_if_suggest_absent("duckdb", "DBI")

  con <- duckdb_test_connection()
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  data <- data.frame(check.names = FALSE, "odd name" = factor(c("A", "B")))
  dplyr::copy_to(con, data, "factor_data", overwrite = TRUE, temporary = TRUE)

  result <- summarize_with_margins(
    dplyr::tbl(con, "factor_data"),
    n = dplyr::n(),
    .grouping = rollup(`odd name`),
    .margin_label = "O'Total"
  ) |>
    dplyr::collect()

  expect_true(is.factor(result[["odd name"]]))
  expect_true("O'Total" %in% levels(result[["odd name"]]))
})

# A Mutable step is a dtplyr step with any contributing root built with
# `immutable = FALSE`. Every Margin verb taking `.grouping` refuses one, while
# `inspect_grouping()` accepts one because it builds no grouping-set branch
# (#451, #513, ADR 0029).
#
# `data.table::` is called here under a dtplyr guard and takes none of its own,
# which is the one-backend-per-test rule holding rather than being bent.
# `lazy_dt()` refuses `immutable = FALSE` for anything that is not already a
# data table, so the input cannot be built without it; dtplyr declares
# `Imports: data.table`, so it is never the reason one of these could fail; and
# a guard on it would skip this whole section in the one configuration that
# executes it, `verify-suite-coverage.R` hiding every backend but the selected
# one.
mutable_step_data <- function() {
  data.table::data.table(
    year = c(2023L, 2023L, 2024L),
    region = c("East", "West", "West"),
    value = c(1, 2, 3)
  )
}

mutable_step_graph_sources <- function(mutable = c(TRUE, FALSE)) {
  sources <- list(
    data.table::data.table(region = c("East", "West"), value = c(1L, 2L)),
    data.table::data.table(region = c("East", "West"), value = c(3L, 4L))
  )
  before <- lapply(sources, data.table::copy)
  steps <- Map(
    function(source, is_mutable) {
      dtplyr::lazy_dt(source, immutable = !is_mutable)
    },
    sources,
    mutable
  )
  list(sources = sources, before = before, steps = steps)
}

expect_graph_sources_unchanged <- function(graph) {
  for (i in seq_along(graph$sources)) {
    expect_identical(graph$sources[[i]], graph$before[[i]])
  }
}

mutable_step_graph_shapes <- list(
  join = function(steps) {
    dplyr::left_join(steps[[1]], steps[[2]], by = "region")
  },
  union = function(steps) dplyr::union_all(steps[[1]], steps[[2]]),
  nested = function(steps) {
    dplyr::select(
      dplyr::left_join(
        dplyr::filter(steps[[1]], value > 0L),
        dplyr::select(steps[[2]], region, value),
        by = "region"
      ),
      region, value.x
    )
  }
)

test_that("every Margin verb refuses a mutable root in either graph input", {
  skip_if_suggest_absent("dtplyr")

  for (shape in names(mutable_step_graph_shapes)) {
    for (mutable in list(c(TRUE, FALSE), c(FALSE, TRUE), c(TRUE, TRUE))) {
      for (name in names(forwarded_margin_verbs)) {
        graph <- mutable_step_graph_sources(mutable)
        step <- mutable_step_graph_shapes[[shape]](graph$steps)
        error <- expect_error(
          forwarded_margin_verbs[[name]](step, NULL, rollup(region))
        )
        expect_s3_class(error, "marginplyr_error")
        expect_match(conditionMessage(error), "immutable = TRUE", fixed = TRUE)
        expect_graph_sources_unchanged(graph)
      }
    }
  }
})

test_that("secondary-root refusal precedes metadata acquisition", {
  skip_if_suggest_absent("dtplyr")
  graph <- mutable_step_graph_sources(c(FALSE, TRUE))
  step <- mutable_step_graph_shapes$join(graph$steps)
  testthat::local_mocked_bindings(
    get_col_names = function(...) stop("metadata was read before refusal")
  )

  error <- expect_error(
    expand_with_margins(step, .grouping = rollup(region))
  )
  expect_s3_class(error, "marginplyr_error")
  expect_graph_sources_unchanged(graph)
})

test_that("inspection isolates every mutable graph input", {
  skip_if_suggest_absent("dtplyr")

  for (shape in names(mutable_step_graph_shapes)) {
    for (mutable in list(c(TRUE, FALSE), c(FALSE, TRUE), c(TRUE, TRUE))) {
      graph <- mutable_step_graph_sources(mutable)
      step <- mutable_step_graph_shapes[[shape]](graph$steps)
      plan <- inspect_grouping(step, .grouping = rollup(region))
      expect_graph_sources_unchanged(graph)
      named <- inspect_grouping(
        step,
        .by = where(is.numeric),
        .grouping = rollup(where(is.character))
      )
      expect_graph_sources_unchanged(graph)

      expected_graph <- mutable_step_graph_sources(c(FALSE, FALSE))
      expected <- inspect_grouping(
        mutable_step_graph_shapes[[shape]](expected_graph$steps),
        .grouping = rollup(region)
      )
      expected_named <- inspect_grouping(
        mutable_step_graph_shapes[[shape]](expected_graph$steps),
        .by = where(is.numeric),
        .grouping = rollup(where(is.character))
      )
      expect_identical(plan, expected, info = shape)
      expect_identical(named, expected_named, info = shape)
      expect_graph_sources_unchanged(expected_graph)
    }
  }
})

test_that("typed inspection evaluates only zero-row dtplyr graph sources", {
  skip_if_suggest_absent("dtplyr")
  graph <- mutable_step_graph_sources(c(TRUE, TRUE))
  step <- mutable_step_graph_shapes$nested(graph$steps)
  dt_eval <- getFromNamespace("dt_eval", "dtplyr")
  dt_sources <- getFromNamespace("dt_sources", "dtplyr")
  source_counts <- integer()
  testthat::local_mocked_bindings(
    dt_eval = function(x) {
      sources <- dt_sources(x)
      source_counts <<- c(source_counts, length(sources))
      expect_true(all(vapply(sources, nrow, integer(1)) == 0L))
      dt_eval(x)
    },
    .package = "dtplyr"
  )

  inspect_grouping(step, .grouping = rollup(where(is.character)))
  expect_true(2L %in% source_counts)
  expect_graph_sources_unchanged(graph)
})

test_that("a dtplyr metadata refusal does not evaluate source rows", {
  skip_if_suggest_absent("dtplyr")
  seen <- integer()
  probe <- function(x) {
    seen <<- c(seen, length(x))
    x
  }
  step <- dtplyr::lazy_dt(data.frame(g = c("a", "b", "c"), v = 1:3)) |>
    dplyr::mutate(v = probe(v))

  error <- expect_error(
    summarize_with_margins(step, n = dplyr::n(), .grouping = rollup(g))
  )
  expect_s3_class(error, "marginplyr_error")
  expect_match(
    conditionMessage(error), "Can't safely determine column metadata",
    fixed = TRUE
  )
  expect_match(conditionMessage(error), "dplyr::collect()", fixed = TRUE)
  expect_identical(seen, integer())

  error <- expect_error(
    inspect_grouping(step, .grouping = rollup(where(is.character)))
  )
  expect_s3_class(error, "marginplyr_error")
  expect_match(
    conditionMessage(error), "Can't safely determine column metadata",
    fixed = TRUE
  )
  expect_identical(seen, integer())

  plan <- inspect_grouping(step, .grouping = rollup(g))
  expect_identical(nrow(plan), 2L)
  expect_identical(seen, integer())
})

test_that("every Margin verb refuses unsafe dtplyr metadata before execution", {
  skip_if_suggest_absent("dtplyr")
  seen <- integer()
  probe <- function(x) {
    seen <<- c(seen, length(x))
    x
  }
  step <- dtplyr::lazy_dt(data.frame(g = c("a", "b", "c"), value = 1:3)) |>
    dplyr::mutate(value = probe(value))

  for (name in names(forwarded_margin_verbs)) {
    error <- expect_error(
      forwarded_margin_verbs[[name]](step, NULL, rollup(g)),
      info = name
    )
    expect_s3_class(error, "marginplyr_error")
    expect_identical(seen, integer(), info = name)
  }
})

test_that("unsafe dtplyr transformations remain refused through later steps", {
  skip_if_suggest_absent("dtplyr")
  seen <- integer()
  probe <- function(x) {
    seen <<- c(seen, length(x))
    x
  }
  root <- dtplyr::lazy_dt(data.frame(g = c("a", "b"), value = 1:2))
  steps <- list(
    dplyr::filter(dplyr::mutate(root, value = probe(value)), value > 0),
    dplyr::mutate(
      dplyr::mutate(root, doubled = value * 2),
      next_value = probe(doubled)
    )
  )

  for (step in steps) {
    error <- expect_error(
      summarize_with_margins(step, n = dplyr::n(), .grouping = rollup(g))
    )
    expect_s3_class(error, "marginplyr_error")
    expect_identical(seen, integer())
  }
})

test_that("a shadowed arithmetic operator cannot certify dtplyr metadata", {
  skip_if_suggest_absent("dtplyr")
  seen <- integer()
  `*` <- function(a, b) {
    seen <<- c(seen, length(a))
    factor(a, levels = unique(a))
  }
  step <- dtplyr::lazy_dt(data.frame(g = c("a", "b"), value = 1:2)) |>
    dplyr::mutate(derived = value * 2)

  error <- expect_error(
    summarize_with_margins(step, n = dplyr::n(), .grouping = rollup(g))
  )
  expect_s3_class(error, "marginplyr_error")
  expect_identical(seen, integer())
})

test_that("a dtplyr filter can supply typed metadata without source rows", {
  skip_if_suggest_absent("dtplyr")
  seen <- integer()
  probe <- function(x) {
    seen <<- c(seen, length(x))
    x
  }
  step <- dtplyr::lazy_dt(data.frame(g = c("a", "b", "c"), v = 1:3)) |>
    dplyr::filter(probe(v) > 0)

  query <- summarize_with_margins(
    step, n = dplyr::n(), .grouping = rollup(g)
  )
  expect_s3_class(query, "dtplyr_step")
  expect_false(3L %in% seen)
})

test_that("a row-only filter uses parent metadata", {
  skip_if_suggest_absent("dtplyr")
  step <- dtplyr::lazy_dt(data.frame(g = c("a", "b"), v = 1:2)) |>
    dplyr::filter(v[[1L]] > 0L)
  plan <- inspect_grouping(step, .grouping = rollup(where(is.character)))
  expect_identical(plan$included[[1L]], "(g)")
  result <- summarize_with_margins(
    step, n = dplyr::n(), .grouping = rollup(g)
  )
  expect_s3_class(result, "dtplyr_step")
})

test_that("a join proxy omits upstream row-only predicates", {
  skip_if_suggest_absent("dtplyr")
  left <- dtplyr::lazy_dt(data.frame(g = c("a", "b"), v = 1:2)) |>
    dplyr::filter(v[[1L]] > 0L)
  right <- dtplyr::lazy_dt(data.frame(g = c("a", "b"), w = 3:4))
  step <- dplyr::left_join(left, right, by = "g")

  plan <- inspect_grouping(step, .grouping = rollup(where(is.character)))
  expect_identical(plan$included[[1L]], "(g)")
})

test_that("a summarise expression cannot substitute zero-row factor levels", {
  skip_if_suggest_absent("dtplyr")
  step <- dtplyr::lazy_dt(data.frame(g = c("a", "b"))) |>
    dplyr::summarise(g2 = factor("a", levels = unique(g)))

  error <- expect_error(
    summarize_with_margins(step, n = dplyr::n(), .grouping = rollup(g2))
  )
  expect_s3_class(error, "marginplyr_error")
  expect_match(conditionMessage(error), "dplyr::collect()", fixed = TRUE)
})

test_that("joins with derived factor levels refuse unsafe metadata", {
  skip_if_suggest_absent("dtplyr")
  left <- dtplyr::lazy_dt(data.frame(
    g = factor(c("a", "b"), levels = c("a", "b", "unused"))
  ))
  right <- dtplyr::lazy_dt(data.frame(
    g = factor(c("a", "c"), levels = c("a", "c", "other"))
  ))
  step <- dplyr::full_join(left, right, by = "g")
  expect_identical(
    levels(dplyr::collect(step)$g),
    c("a", "b", "unused", "c", "other")
  )

  error <- expect_error(
    summarize_with_margins(step, n = dplyr::n(), .grouping = rollup(g))
  )
  expect_s3_class(error, "marginplyr_error")
})

test_that("a join with promoted key types refuses metadata", {
  skip_if_suggest_absent("dtplyr")
  left <- dtplyr::lazy_dt(data.frame(g = 1:2))
  right <- dtplyr::lazy_dt(data.frame(g = c(1, 2.5)))
  step <- dplyr::full_join(left, right, by = "g")
  expect_type(dplyr::collect(step)$g, "double")

  error <- expect_error(
    summarize_with_margins(step, n = dplyr::n(), .grouping = rollup(g))
  )
  expect_s3_class(error, "marginplyr_error")
})

# Each Margin verb on the step returns what it returns on the collected join.
# A nested result compares its keys and its nested rows, whatever frame class
# each backend nests them in.
test_that("a join on differently named keys compares the keys it pairs", {
  skip_if_suggest_absent("dtplyr")
  x <- data.frame(a = c(1L, 2L, 3L), b = c("p", "q", "r"), k = c(7L, 8L, 9L))
  joins <- list(
    single = list(
      y = data.frame(b = c(1L, 2L, 9L), w = c("u", "v", "t")),
      by = c("a" = "b")
    ),
    multi = list(
      y = data.frame(
        c = c(1L, 2L, 9L), d = c(7L, 8L, 0L), w = c("u", "v", "t")
      ),
      by = c("a" = "c", "k" = "d")
    )
  )
  nested <- function(result) {
    result <- tibble::as_tibble(dplyr::collect(result))
    result$data <- lapply(result$data, tibble::as_tibble)
    result
  }
  grouping <- rollup(where(is.integer))
  styles <- c("inner", "left", "right", "full", "semi", "anti")
  for (keys in names(joins)) {
    for (style in styles) {
      info <- paste(keys, style)
      join <- get(paste0(style, "_join"), envir = asNamespace("dplyr"))
      step <- join(
        dtplyr::lazy_dt(x), dtplyr::lazy_dt(joins[[keys]]$y),
        by = joins[[keys]]$by
      )
      collected <- tibble::as_tibble(dplyr::collect(step))
      expect_identical(
        inspect_grouping(step, .grouping = grouping)$included,
        inspect_grouping(collected, .grouping = grouping)$included,
        info = info
      )
      expect_identical(
        tibble::as_tibble(dplyr::collect(summarize_with_margins(
          step, n = dplyr::n(), .grouping = grouping
        ))),
        summarize_with_margins(collected, n = dplyr::n(), .grouping = grouping),
        info = info
      )
      expect_identical(
        tibble::as_tibble(dplyr::collect(
          expand_with_margins(step, .grouping = grouping)
        )),
        expand_with_margins(collected, .grouping = grouping),
        info = info
      )
      for (verb in list(nest_with_margins, nest_by_with_margins)) {
        expect_identical(
          nested(verb(step, .grouping = grouping)),
          nested(verb(collected, .grouping = grouping)),
          info = info
        )
      }
    }
  }
})

test_that("a join whose paired keys differ in type refuses metadata", {
  skip_if_suggest_absent("dtplyr")
  x <- data.frame(a = c(1L, 2L, 3L), b = c("p", "q", "r"), k = c(7L, 8L, 9L))
  # Both tables hold both key names, so only the paired columns differ.
  cross <- data.frame(b = c(1, 2, 9), a = c("u", "v", "t"))
  # The second pair of a two-key join is the mismatched one.
  multi <- data.frame(c = c(1L, 2L, 9L), d = c(7, 8, 0))
  styles <- c("inner", "left", "right", "full", "semi", "anti")
  for (style in styles) {
    join <- get(paste0(style, "_join"), envir = asNamespace("dplyr"))
    crosswise <- join(
      dtplyr::lazy_dt(x), dtplyr::lazy_dt(cross), by = c("a" = "b")
    )
    two_keys <- join(
      dtplyr::lazy_dt(x), dtplyr::lazy_dt(multi), by = c("a" = "c", "k" = "d")
    )
    for (step in list(crosswise, two_keys)) {
      error <- expect_error(
        inspect_grouping(step, .grouping = rollup(where(is.integer))),
        class = "marginplyr_error",
        info = style
      )
      expect_match(
        conditionMessage(error), "dplyr::collect()", fixed = TRUE,
        info = style
      )
    }
  }
})

test_that("a join admits classed columns that are not keys", {
  skip_if_suggest_absent("dtplyr")
  sales <- data.frame(
    store = c("a", "a", "b", "d"), revenue = c(4, 1, 3, 2),
    day = as.Date("2026-01-01") + 0:3,
    lag = as.difftime(c(1, 2, 3, 4), units = "days"),
    channel = factor(c("web", "shop", "web", "web"), levels = c("shop", "web"))
  )
  stores <- data.frame(
    store = c("a", "b", "c"), region = c("east", "west", "east"),
    tier = factor(c("gold", "basic", "gold"), levels = c("basic", "gold")),
    opened = as.POSIXct("2026-01-01 09:00:00", tz = "UTC") + 0:2
  )
  styles <- c("inner", "left", "right", "full", "semi", "anti")
  for (style in styles) {
    join <- get(paste0(style, "_join"), envir = asNamespace("dplyr"))
    step <- join(dtplyr::lazy_dt(sales), dtplyr::lazy_dt(stores), by = "store")
    collected <- tibble::as_tibble(dplyr::collect(step))
    for (selection in list(
      rollup(where(is.character)), rollup(where(is.factor))
    )) {
      expect_identical(
        inspect_grouping(step, .grouping = selection)$included,
        inspect_grouping(collected, .grouping = selection)$included,
        info = style
      )
    }
    expect_identical(
      tibble::as_tibble(dplyr::collect(summarize_with_margins(
        step, revenue = sum(revenue),
        .grouping = rollup(where(is.character))
      ))),
      summarize_with_margins(
        collected, revenue = sum(revenue),
        .grouping = rollup(where(is.character))
      ),
      info = style
    )
  }
})

test_that("a join on classed keys refuses metadata", {
  skip_if_suggest_absent("dtplyr")
  left <- dtplyr::lazy_dt(data.frame(
    day = as.Date("2026-01-01") + 0:1, v = 1:2
  ))
  right <- dtplyr::lazy_dt(data.frame(
    day = as.Date("2026-01-01") + 0:1, w = c("a", "b")
  ))
  step <- dplyr::left_join(left, right, by = "day")

  expect_error(
    inspect_grouping(step, .grouping = rollup(where(is.character))),
    class = "marginplyr_error"
  )
})

test_that("unrecognized dtplyr subset forms cannot certify column metadata", {
  skip_if_suggest_absent("dtplyr")
  root <- dtplyr::lazy_dt(data.frame(region = c("a", "b"), value = 1:2))
  row_only <- dplyr::filter(root, value > 0L)

  mismatch <- row_only
  mismatch$vars <- "region"
  expect_null(dtplyr_metadata_subset_columns(mismatch))

  noncall <- row_only
  noncall$j <- "region"
  expect_null(dtplyr_metadata_subset_columns(noncall))

  removed <- dplyr::mutate(root, doubled = value * 2) |>
    dplyr::select(region)
  expect_identical(dtplyr_metadata_subset_columns(removed), "region")

  literal_drop <- removed
  literal_drop$j <- quote(`:=`(c("value", "doubled"), NULL))
  expect_identical(dtplyr_metadata_subset_columns(literal_drop), "region")

  dynamic_drop <- removed
  dynamic_drop$j <- quote(`:=`(c("value", unknown), NULL))
  expect_null(dtplyr_metadata_subset_columns(dynamic_drop))

  wrong_drop <- removed
  wrong_drop$j <- quote(`:=`("value", NULL))
  expect_null(dtplyr_metadata_subset_columns(wrong_drop))

  computed <- row_only
  computed$j <- quote(sum(value))
  expect_null(dtplyr_metadata_subset_columns(computed))

  absent <- row_only
  absent$j <- quote(.(missing_column))
  absent$vars <- "missing_column"
  expect_null(dtplyr_metadata_subset_columns(absent))

  unknown_step <- root
  class(unknown_step) <- c("dtplyr_step_future", "dtplyr_step")
  expect_false(dtplyr_metadata_safe_step(unknown_step))

  unknown_join <- dplyr::full_join(root, root, by = "region")
  unknown_join$on <- NULL
  expect_false(dtplyr_join_set_types_match(unknown_join))

  absent_key <- dplyr::full_join(root, root, by = "region")
  absent_key$on$x <- "missing_column"
  expect_false(dtplyr_join_set_types_match(absent_key))
})

test_that("set operations with derived factor levels refuse unsafe metadata", {
  skip_if_suggest_absent("dtplyr")
  left <- dtplyr::lazy_dt(data.frame(
    g = factor(c("a", "b"), levels = c("a", "b", "unused"))
  ))
  right <- dtplyr::lazy_dt(data.frame(g = c("a", "c")))
  step <- dplyr::union_all(left, right)
  expect_true("c" %in% levels(dplyr::collect(step)$g))

  error <- expect_error(
    summarize_with_margins(step, n = dplyr::n(), .grouping = rollup(g))
  )
  expect_s3_class(error, "marginplyr_error")
})

test_that("a value-dependent factor is refused until the caller collects", {
  skip_if_suggest_absent("dtplyr")
  step <- dtplyr::lazy_dt(data.frame(g = c("a", "b", "c"), v = 1:3)) |>
    dplyr::mutate(g = factor(g, levels = unique(g)))

  error <- expect_error(
    summarize_with_margins(
      step, n = dplyr::n(), .grouping = rollup(where(is.factor))
    )
  )
  expect_s3_class(error, "marginplyr_error")

  materialized <- dplyr::collect(step)
  expect_identical(levels(materialized$g), c("a", "b", "c"))
  result <- summarize_with_margins(
    materialized, n = dplyr::n(), .grouping = rollup(where(is.factor))
  )
  expect_s3_class(result$g, "factor")
  expect_identical(levels(result$g), c("a", "b", "c", "Total"))
})

test_that("a plain immutable dtplyr source retains factor metadata", {
  skip_if_suggest_absent("dtplyr")
  source <- dtplyr::lazy_dt(data.frame(
    g = factor(c("a", "b"), levels = c("a", "b", "unused")),
    value = c(1L, 2L)
  ))
  result <- summarize_with_margins(
    source,
    total = sum(value),
    .grouping = rollup(where(is.factor))
  ) |>
    dplyr::collect()

  expect_s3_class(result$g, "factor")
  expect_identical(levels(result$g), c("a", "b", "unused", "Total"))
  expect_setequal(result$total, c(1L, 2L, 3L))
})

test_that("constant and copied columns keep metadata on a dtplyr step", {
  skip_if_suggest_absent("dtplyr")
  step <- dtplyr::lazy_dt(data.frame(
    region = factor(c("a", "b"), levels = c("a", "b", "unused")),
    value = c(1L, 2L)
  )) |>
    dplyr::mutate(copy = region, flag = TRUE, tag = "fixed")

  plan <- inspect_grouping(step, .grouping = rollup(where(is.factor)))
  expect_identical(plan$included[[1L]], "(region, copy)")
  result <- summarize_with_margins(
    step, total = sum(value), .grouping = rollup(copy)
  ) |>
    dplyr::collect()
  expect_identical(levels(result$copy), c("a", "b", "unused", "Total"))
})

test_that("all-immutable graph inputs preserve uncollected calls and results", {
  skip_if_suggest_absent("dtplyr")

  for (shape in names(mutable_step_graph_shapes)) {
    graph <- mutable_step_graph_sources(c(FALSE, FALSE))
    step <- mutable_step_graph_shapes[[shape]](graph$steps)
    result <- expand_with_margins(step, .grouping = rollup(region))
    expect_graph_sources_unchanged(graph)

    local_inputs <- lapply(graph$before, as.data.frame)
    local_step <- mutable_step_graph_shapes[[shape]](local_inputs)
    expected <- expand_with_margins(local_step, .grouping = rollup(region))
    expect_equal(as.data.frame(dplyr::collect(result)), as.data.frame(expected))
  }
})

test_that("every Margin verb refuses a mutable dtplyr step", {
  skip_if_suggest_absent("dtplyr")
  margin_verbs <- setdiff(verbs_taking(".grouping"), "inspect_grouping")
  expect_setequal(names(forwarded_margin_verbs), margin_verbs)

  for (name in names(forwarded_margin_verbs)) {
    data <- mutable_step_data()
    before <- data.table::copy(data)
    step <- dtplyr::lazy_dt(data, immutable = FALSE)

    error <- expect_error(
      forwarded_margin_verbs[[name]](step, NULL, rollup(region))
    )
    expect_s3_class(error, "marginplyr_error")
    # The whole point of refusing: the table the caller still holds is the one
    # they handed over, in its names, its columns, and its rows.
    expect_identical(as.data.frame(data), as.data.frame(before), info = name)
  }
})

test_that("the refusal reads as it is written, for every verb", {
  skip_if_suggest_absent("dtplyr")

  # One snapshot per verb rather than one for the set: the three lines are the
  # same everywhere and the header is not, so the call each verb blames is the
  # part only a per-verb pin covers. The wrapper deparses identically in every
  # one of them, which is why the header is what tells them apart -- it is also
  # the only thing they differ by, and the reason they are all here.
  for (name in names(forwarded_margin_verbs)) {
    verb <- forwarded_margin_verbs[[name]]
    expect_snapshot(
      error = TRUE,
      verb(
        dtplyr::lazy_dt(mutable_step_data(), immutable = FALSE),
        NULL,
        rollup(region)
      )
    )
  }
})

test_that("inspection accepts mutable root and derived dtplyr steps", {
  skip_if_suggest_absent("dtplyr")

  shapes <- list(
    root = identity,
    derived = function(step) dplyr::select(step, region, value)
  )
  for (shape in names(shapes)) {
    data <- mutable_step_data()
    before <- data.table::copy(data)
    mutable <- shapes[[shape]](dtplyr::lazy_dt(data, immutable = FALSE))
    immutable <- shapes[[shape]](dtplyr::lazy_dt(data, immutable = TRUE))

    plan <- inspect_grouping(mutable, .grouping = rollup(region))
    expected <- inspect_grouping(immutable, .grouping = rollup(region))

    expect_identical(plan, expected, info = shape)
    expect_identical(as.data.frame(data), as.data.frame(before), info = shape)
  }
})

test_that("inspection resolves typed selections without Mutable-step writes", {
  skip_if_suggest_absent("dtplyr")
  data <- mutable_step_data()
  before <- data.table::copy(data)
  mutable <- dtplyr::lazy_dt(data, immutable = FALSE) |>
    dplyr::select(region, value)
  immutable <- dtplyr::lazy_dt(data, immutable = TRUE) |>
    dplyr::select(region, value)

  plan <- inspect_grouping(
    mutable,
    .grouping = rollup(where(is.character))
  )
  expected <- inspect_grouping(
    immutable,
    .grouping = rollup(where(is.character))
  )

  expect_identical(plan, expected)
  expect_identical(as.data.frame(data), as.data.frame(before))
})

test_that("the refusal reads the root step and not the step it was given", {
  skip_if_suggest_absent("dtplyr")

  # The pair that separates the two readings. A `filter()` over a mutable root
  # returns a correct result today and is refused anyway, because which
  # derivations survive is a property of the query dtplyr generated
  # (ADR 0029); a `mutate()` over an immutable root carries no permission to
  # write and is accepted, though the step it produces sits one level from its
  # root exactly as the refused one does.
  derived_mutable <- dtplyr::lazy_dt(mutable_step_data(), immutable = FALSE) |>
    dplyr::filter(value > 0)
  expect_error(
    expand_with_margins(derived_mutable, .grouping = rollup(region)),
    class = "marginplyr_error"
  )

  derived_immutable <- dtplyr::lazy_dt(
    mutable_step_data(),
    immutable = TRUE
  ) |>
    dplyr::mutate(doubled = value * 2)
  accepted <- dplyr::collect(
    expand_with_margins(derived_immutable, .grouping = rollup(region))
  )
  expect_setequal(accepted$region, c("East", "West", "Total"))
  expect_identical(accepted$doubled, c(2, 4, 6, 2, 4, 6))
})

test_that("an immutable dtplyr step answers as the local input does", {
  skip_if_suggest_absent("dtplyr")
  data <- mutable_step_data()
  before <- data.table::copy(data)

  # The baseline is the same call over a local frame rather than a written-out
  # expectation, which is what "returns the same result it does today" means:
  # a refusal that reached an immutable step would fail this, and so would one
  # that changed what an accepted step returns.
  local_result <- summarize_with_margins(
    as.data.frame(data),
    total = sum(value),
    .grouping = rollup(region)
  )
  step_result <- summarize_with_margins(
    dtplyr::lazy_dt(data, immutable = TRUE),
    total = sum(value),
    .grouping = rollup(region)
  )
  expect_identical(data, before)
  step_result <- dplyr::collect(step_result)
  expect_equal(as.data.frame(step_result), as.data.frame(local_result))

  # A bare `data.table` resolves to the `local` kind, where dplyr's copy
  # semantics apply, so nothing here refuses it either.
  table_result <- summarize_with_margins(
    data,
    total = sum(value),
    .grouping = rollup(region)
  )
  expect_equal(as.data.frame(table_result), as.data.frame(local_result))
})

test_that("a grouped Mutable step is refused before its groups are read", {
  skip_if_suggest_absent("dtplyr")
  data <- mutable_step_data()
  grouped <- dplyr::group_by(
    dtplyr::lazy_dt(data, immutable = FALSE),
    region
  )

  # The refusal sits above key resolution, so it displaces the fixed-key
  # rejection these groups used to earn -- `region` arriving as both a fixed
  # key and a dimension. Pinned because the displacement is a consequence of
  # where ADR 0029 puts the refusal rather than something it asked for.
  error <- expect_error(
    expand_with_margins(grouped, .grouping = rollup(region))
  )
  expect_s3_class(error, "marginplyr_error")
  expect_match(conditionMessage(error), "immutable = FALSE", fixed = TRUE)
})

test_that("the dtplyr fields the refusal reads still mean what it reads", {
  skip_if_suggest_absent("dtplyr")
  data <- mutable_step_data()

  mutable_root <- dtplyr::lazy_dt(data, immutable = FALSE)
  immutable_root <- dtplyr::lazy_dt(data, immutable = TRUE)
  expect_s3_class(mutable_root, "dtplyr_step_first")
  expect_true(mutable_root$implicit_copy)
  expect_false(immutable_root$implicit_copy)

  # The root's own `parent` is the table rather than another step, which is
  # where the walk stops.
  expect_false(inherits(mutable_root$parent, "dtplyr_step"))

  # A derived step reaches its root through `$parent`, and carries a value of
  # its own that answers a different question: this one is `TRUE` while the
  # derivation is harmless, which is why the walk exists.
  derived <- dplyr::filter(immutable_root, value > 0)
  expect_true(derived$implicit_copy)
  expect_identical(derived$parent, immutable_root)

  expect_true(mutable_dtplyr_step(mutable_root))
  expect_false(mutable_dtplyr_step(derived))
  # A step whose fields dtplyr renamed is let through rather than refused. The
  # name is spelled out in full because `[[` is exact where `$` is not: a
  # rename keeping the old name as a prefix would be read by `$` and is let
  # through here, which is the direction this has to fail in.
  expect_false(mutable_dtplyr_step(structure(
    list(implicit_copy_renamed = TRUE),
    class = c("dtplyr_step_first", "dtplyr_step")
  )))
})

# A new backend kind needs an explicit capability profile before execution.
test_that("unknown backend capabilities fail at the registry", {
  expect_error(
    backend_capabilities("missing-backend"),
    "Unknown marginplyr backend kind", fixed = TRUE
  )
})

# dbplyr can change its internal query shape without a public input to express
# that state, so the adapter is given malformed shapes directly here.
test_that("native grouping rejects incompatible dbplyr query shapes", {
  expect_error(
    attach_grouping_sets_query(list(), list()),
    "dbplyr query representation has changed", fixed = TRUE
  )
  malformed <- structure(list(lazy_query = 1L), class = "tbl_lazy")
  expect_error(
    attach_grouping_sets_query(malformed, list()),
    "dbplyr query representation has changed", fixed = TRUE
  )
  expect_error(
    validate_grouping_sets_query(list()),
    "dbplyr query representation has changed", fixed = TRUE
  )
})

# A missing SQL connection indicates a broken internal backend handoff.
test_that("SQL grouping requires a connection", {
  expect_error(
    grouping_sql_expr("x", NULL),
    "A database connection is required", fixed = TRUE
  )
})

# dbplyr can change its query representation away from a list, which no
# public input can produce, so the validator is given such a value directly.
test_that("native grouping rejects a dbplyr query that is not a list", {
  expect_error(
    validate_grouping_sets_query(1L),
    "dbplyr query representation has changed", fixed = TRUE
  )
})
