# A dtplyr dimension whose variable label exists only once rows are evaluated
# (#1890). Binary arithmetic over a zero-row operand drops every attribute, so
# the zero-row schema captures no label for `v * 2` or `v + w`, while the
# evaluated column carries the operand's.

evaluated_label_source <- function() {
  source <- data.table::data.table(
    g = c("a", "b", "a"), v = c(1, 2, 1), w = c(5, 6, 7)
  )
  attr(source$v, "label") <- "Value"
  source
}

outer_label <- function(verb, input, plan, column, sort) {
  result <- switch(verb,
    summarize = summarize_with_margins(
      input, n = dplyr::n(), .grouping = plan, .sort = sort
    ),
    expand = expand_with_margins(input, .grouping = plan, .sort = sort),
    nest = nest_with_margins(input, .grouping = plan, .sort = sort),
    nest_by = nest_by_with_margins(input, .grouping = plan, .sort = sort)
  )
  attr(dplyr::collect(result)[[column]], "label", exact = TRUE)
}

test_that("an arithmetic dimension keeps its evaluated label", {
  skip_if_suggest_absent("dtplyr")
  input <- dplyr::mutate(
    dtplyr::lazy_dt(evaluated_label_source()), v2 = v * 2, v4 = v + w
  )
  empty <- dplyr::filter(input, v > 100)
  plans <- list(v2 = rollup(v2), v4 = rollup(v4))
  for (column in names(plans)) {
    plan <- plans[[column]]
    for (sort in c("none", "last", "first")) {
      for (verb in c("summarize", "expand", "nest", "nest_by")) {
        expect_identical(outer_label(verb, input, plan, column, sort), "Value")
        expect_identical(outer_label(verb, empty, plan, column, sort), "Value")
      }
    }
  }
})

test_that("an overwritten arithmetic dimension keeps its evaluated label", {
  skip_if_suggest_absent("dtplyr")
  input <- dplyr::mutate(dtplyr::lazy_dt(evaluated_label_source()), v = v * 2)
  for (verb in c("summarize", "expand", "nest", "nest_by")) {
    expect_identical(outer_label(verb, input, rollup(v), "v", "none"), "Value")
  }
})

test_that("a label the schema captured still wins over the evaluated one", {
  skip_if_suggest_absent("dtplyr")
  source <- evaluated_label_source()
  input <- dplyr::mutate(dtplyr::lazy_dt(source), v3 = -v)
  bare <- expand_with_margins(input, .grouping = rollup(v))
  derived <- expand_with_margins(input, .grouping = rollup(v3))
  data.table::setattr(source$v, "label", "Changed value")
  expect_identical(attr(dplyr::collect(bare)$v, "label"), "Value")
  expect_identical(attr(dplyr::collect(derived)$v3, "label"), "Value")
})

test_that("a keyless empty cell carries no evaluated-only label", {
  skip_if_suggest_absent("dtplyr")
  # The accepted limit ADR 0042 states under *Empty results*: the cell comes
  # from the zero-row schema, which no source row reached.
  input <- dplyr::filter(
    dplyr::mutate(dtplyr::lazy_dt(evaluated_label_source()), v2 = v * 2),
    v > 100
  )
  cell <- nest_by_with_margins(input)$data[[1L]]
  expect_identical(attr(cell$v, "label"), "Value")
  expect_null(attr(cell$v2, "label"))
})

# `funion()` and `rbindlist()` keep the first branch's attributes, so a first
# grouping set that omits the dimension decides its label (#1906).
test_that("a dimension a first grouping set omits keeps its evaluated label", {
  skip_if_suggest_absent("dtplyr")
  input <- dplyr::mutate(dtplyr::lazy_dt(evaluated_label_source()), v2 = v * 2)
  # Without `v`, no column the step keeps has a captured label; its labelled
  # root table remains.
  inputs <- list(
    whole = input,
    without_operand = dplyr::select(input, -v),
    empty = dplyr::filter(input, v > 100)
  )
  plans <- list(grouping_sets(g, v2), grouping_sets(g, c(g, v2), v2))
  verbs <- list(
    expand = expand_with_margins,
    nest = nest_with_margins,
    nest_by = nest_by_with_margins
  )
  for (name in names(inputs)) {
    for (plan in plans) {
      for (verb in names(verbs)) {
        for (label in list("Total", NULL, NA_character_)) {
          args <- list(inputs[[name]], .grouping = plan)
          args[".margin_label"] <- list(label)
          result <- dplyr::collect(do.call(verbs[[verb]], args))
          expect_identical(
            attr(result$v2, "label", exact = TRUE), "Value",
            info = paste(name, verb, format(label))
          )
        }
      }
    }
  }
})

test_that("an input without a variable label keeps the native label fill", {
  # The generated call for such an input is the one #1879 holds unchanged.
  skip_if_suggest_absent("dtplyr")
  dt_call <- utils::getFromNamespace("dt_call", "dtplyr")
  rendered <- function(input) {
    step <- expand_with_margins(input, .grouping = grouping_sets(g, v2))
    paste(deparse(dt_call(step)), collapse = "\n")
  }
  source <- evaluated_label_source()
  labelled <- dplyr::mutate(dtplyr::lazy_dt(source), v2 = v * 2)
  attr(source$v, "label") <- NULL
  plain <- dplyr::mutate(dtplyr::lazy_dt(source), v2 = v * 2)
  expect_match(rendered(labelled), "margin_label_fill", fixed = TRUE)
  expect_no_match(rendered(plain), "margin_label_fill", fixed = TRUE)
})
