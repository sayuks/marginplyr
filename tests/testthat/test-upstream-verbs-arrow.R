# arrow: the upstream verbs ledger held against what the family registers and
# against what a Margin verb does with each of them (#1962). The ledger, the
# probes and every rule below are `helper-upstream-verbs.R`'s; this file only
# runs the family through them. Every description begins `inventory:`,
# `node classes:` or `behaviour:`, which is how #1963 tells them apart.
# The behaviour runs on a `Table`; `RecordBatch` and `Dataset` inputs are not measured.

test_that("inventory: the registry holds exactly the generics the ledger names", {
  skip_if_suggest_absent("arrow")
  inventory <- upstream_verb_inventory("arrow")

  # The canary comes first: an enumeration gone blind would otherwise report
  # a clean result, which reads exactly like a current ledger.
  expect_true("filter" %in% inventory$registered)
  expect_identical(upstream_verb_unlisted_message(inventory), character())
  expect_identical(inventory$stale, character())
})

test_that("inventory: a name missing from the vector is reported with its remedies", {
  skip_if_suggest_absent("arrow")
  trimmed <- setdiff(upstream_verb_generics()$arrow, "filter")
  inventory <- upstream_verb_inventory("arrow", generics = trimmed)

  message <- upstream_verb_unlisted_message(inventory)
  expect_length(message, 1L)
  expect_match(message, "`filter(", fixed = TRUE)
  expect_match(message, "{dplyr}", fixed = TRUE)
  expect_match(message, "a `table` row", fixed = TRUE)
  expect_match(message, "an `other` row", fixed = TRUE)
})

test_that("inventory: the written arrow classes are those a Margin verb reads", {
  skip_if_suggest_absent("arrow")

  classes <- upstream_verb_family_spec("arrow")$classes
  expect_setequal(setdiff(classes, "ArrowTabular"), arrow_input_classes())
  expect_true("ArrowTabular" %in% classes)
})

test_that("behaviour: every probe agrees with its reference or is listed", {
  skip_if_suggest_absent("arrow")
  spec <- upstream_verb_spec()
  cells <- c(
    upstream_verb_outcomes("arrow", upstream_verb_generics()$arrow, spec),
    upstream_verb_source_outcomes("arrow")
  )

  expect_gt(length(cells), 0L)
  expect_identical(upstream_verb_report(upstream_verb_judge(cells)), character())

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
