# dbplyr on DuckDB: the upstream verbs ledger held against what the family registers and
# against what a Margin verb does with each of them (#1962). The ledger, the
# probes and every rule below are `helper-upstream-verbs.R`'s; this file only
# runs the family through them. Every description begins `inventory:`,
# `node classes:` or `behaviour:`, which is how #1963 tells them apart.
# The DuckDB family connects through `duckdb_test_connection()`, which keeps the extension cache and secrets in `tempdir()`.

test_that("inventory: the registry holds exactly the generics the ledger names", {
  skip_if_suggest_absent("duckdb")
  inventory <- upstream_verb_inventory("duckdb")

  # The canary comes first: an enumeration gone blind would otherwise report
  # a clean result, which reads exactly like a current ledger.
  expect_true("filter" %in% inventory$registered)
  expect_identical(upstream_verb_unlisted_message(inventory), character())
  expect_identical(inventory$stale, character())
})

test_that("inventory: a name missing from the vector is reported with its remedies", {
  skip_if_suggest_absent("duckdb")
  trimmed <- setdiff(upstream_verb_generics()$duckdb, "filter")
  inventory <- upstream_verb_inventory("duckdb", generics = trimmed)

  message <- upstream_verb_unlisted_message(inventory)
  expect_length(message, 1L)
  expect_match(message, "`filter(", fixed = TRUE)
  expect_match(message, "{dplyr}", fixed = TRUE)
  expect_match(message, "a `table` row", fixed = TRUE)
  expect_match(message, "an `other` row", fixed = TRUE)
})

test_that("node classes: the written set is what the probes and sources build", {
  skip_if_suggest_absent("duckdb")
  spec <- upstream_verb_spec()
  found <- upstream_verb_family_node_classes(
    "duckdb", upstream_verb_generics()$duckdb, spec
  )
  written <- upstream_verb_node_class_sets()$duckdb

  expect_identical(upstream_verb_node_class_problems(found, written), character())
  # A made-up class added to the set, and a real one removed from it, each
  # fail naming the class.
  added <- upstream_verb_node_class_problems(found, c(written, "made_up_node"))
  expect_length(added, 1L)
  expect_match(added, "made_up_node", fixed = TRUE)
  removed <- upstream_verb_node_class_problems(found, written[-1L])
  expect_length(removed, 1L)
  expect_match(removed, written[[1]], fixed = TRUE)
  expect_match(removed, "Decide it in", fixed = TRUE)
})

test_that("behaviour: every probe agrees with its reference or is listed", {
  skip_if_suggest_absent("duckdb")
  spec <- upstream_verb_spec()
  cells <- c(
    upstream_verb_outcomes("duckdb", upstream_verb_generics()$duckdb, spec),
    upstream_verb_source_outcomes("duckdb")
  )

  expect_gt(length(cells), 0L)
  expect_identical(upstream_verb_report(upstream_verb_judge(cells)), character())

  # Each edit of the ledger that must make this fail does: a row removed
  # from the refusals or the native failures, and one added for a call that
  # returns.
  edits <- upstream_verb_ledger_edits(cells, "duckdb")
  for (edit in names(edits)) {
    if (!is.null(edits[[edit]])) {
      expect_gt(length(edits[[edit]]), 0L)
    }
  }
  expect_gt(length(edits$refusal_added), 0L)
  expect_gt(length(edits$native_added), 0L)
})
