# arrow: the upstream verbs ledger held against what the family
# registers and against what a Margin verb does with each of them (#1962).
# The ledger, the
# probes and every rule below are `helper-upstream-verbs.R`'s; this file
# only runs the family through them. Every description begins `inventory:`,
# `node classes:` or `behaviour:`, which is how #1963 tells them apart.
# The behaviour runs on a `Table`; `RecordBatch` and `Dataset` inputs are not
# measured.

test_that("inventory: the registry matches the ledger", {
  skip_if_suggest_absent("arrow")
  inventory <- upstream_verb_inventory("arrow")

  # The canary comes first: an enumeration gone blind would otherwise report
  # a clean result, which reads exactly like a current ledger.
  expect_true("filter" %in% inventory$registered)
  expect_identical(upstream_verb_unlisted_message(inventory), character())
  expect_identical(upstream_verb_stale_message(inventory), character())
})

test_that("inventory: a missing name is reported with remedies", {
  skip_if_suggest_absent("arrow")
  trimmed <- setdiff(upstream_verb_generics()$arrow, "filter")
  inventory <- upstream_verb_inventory("arrow", generics = trimmed)

  message <- upstream_verb_unlisted_message(inventory)
  expect_length(message, 1L)
  expect_match(message, "`filter(", fixed = TRUE)
  expect_match(message, "{dplyr}", fixed = TRUE)
  expect_match(message, "a `table` row", fixed = TRUE)
  expect_match(message, "an `other` row", fixed = TRUE)
  expect_match(message, "installed: {arrow}", fixed = TRUE)
})

test_that("inventory: a stale name is reported with the version", {
  skip_if_suggest_absent("arrow")
  grown <- c(upstream_verb_generics()$arrow, "made_up_verb")
  inventory <- upstream_verb_inventory("arrow", generics = grown)

  message <- upstream_verb_stale_message(inventory)
  expect_length(message, 1L)
  expect_match(message, "`made_up_verb`", fixed = TRUE)
  expect_match(message, "installed: {arrow}", fixed = TRUE)
})

test_that("inventory: the arrow classes are those a verb reads", {
  skip_if_suggest_absent("arrow")

  classes <- upstream_verb_family_spec("arrow")$classes
  expect_setequal(setdiff(classes, "ArrowTabular"), arrow_input_classes())
  expect_true("ArrowTabular" %in% classes)
})

test_that("behaviour: every probe agrees or is listed", {
  skip_if_suggest_absent("arrow")
  spec <- upstream_verb_spec()
  cells <- c(
    upstream_verb_outcomes("arrow", upstream_verb_generics()$arrow, spec),
    upstream_verb_source_outcomes("arrow")
  )

  expect_gt(length(cells), 0L)
  problems <- upstream_verb_judge(cells)
  expect_identical(upstream_verb_report(problems), character())

  # Each edit of the ledger that must make this fail does: a row removed
  # from the refusals or the native failures, and one added for a call that
  # returns.
  edits <- upstream_verb_ledger_edits(cells, "arrow")
  for (edit in names(edits)) {
    if (!is.null(edits[[edit]])) {
      expect_gt(length(edits[[edit]]), 0L)
    }
  }
  expect_gt(length(edits$refusal_added), 0L)
  expect_gt(length(edits$native_added), 0L)
})
