# dbplyr on DuckDB: the upstream verbs ledger held against what the family
# registers and against what a Margin verb does with each of them (#1962).
# The ledger, the
# probes and every rule below are `helper-upstream-verbs.R`'s; this file
# only runs the family through them. Every description begins `inventory:`,
# `node classes:` or `behaviour:`, which is how #1963 tells them apart.
# The DuckDB family connects through `duckdb_test_connection()`, which keeps
# the extension cache and secrets in `tempdir()`.

test_that("inventory: the registry matches the ledger", {
  skip_if_suggest_absent("duckdb")
  inventory <- upstream_verb_inventory("duckdb")

  # The canary comes first: an enumeration gone blind would otherwise report
  # a clean result, which reads exactly like a current ledger.
  expect_true("filter" %in% inventory$registered)
  expect_identical(upstream_verb_unlisted_message(inventory), character())
  expect_identical(upstream_verb_stale_message(inventory), character())
})

test_that("inventory: a missing name is reported with remedies", {
  skip_if_suggest_absent("duckdb")
  trimmed <- setdiff(upstream_verb_generics()$duckdb, "filter")
  inventory <- upstream_verb_inventory("duckdb", generics = trimmed)

  message <- upstream_verb_unlisted_message(inventory)
  expect_length(message, 1L)
  expect_match(message, "`filter(", fixed = TRUE)
  expect_match(message, "{dplyr}", fixed = TRUE)
  expect_match(message, "a `table` row", fixed = TRUE)
  expect_match(message, "an `other` row", fixed = TRUE)
  expect_match(message, "installed: {duckdb}", fixed = TRUE)
})

test_that("inventory: a stale name is reported with the version", {
  skip_if_suggest_absent("duckdb")
  grown <- c(upstream_verb_generics()$duckdb, "made_up_verb")
  inventory <- upstream_verb_inventory("duckdb", generics = grown)

  message <- upstream_verb_stale_message(inventory)
  expect_length(message, 1L)
  expect_match(message, "`made_up_verb`", fixed = TRUE)
  expect_match(message, "installed: {duckdb}", fixed = TRUE)
})

test_that("node classes: the written set is what is built", {
  skip_if_suggest_absent("duckdb")
  spec <- upstream_verb_spec()
  found <- upstream_verb_family_nodes(
    "duckdb", upstream_verb_generics()$duckdb, spec
  )
  written <- upstream_verb_node_class_sets()$duckdb

  expect_identical(upstream_verb_node_problems(found, written), character())
  # A made-up class added to the set, and a real one removed from it, each
  # fail naming the class.
  added <- upstream_verb_node_problems(found, c(written, "made_up_node"))
  expect_length(added, 1L)
  expect_match(added, "made_up_node", fixed = TRUE)
  removed <- upstream_verb_node_problems(found, written[-1L])
  expect_length(removed, 1L)
  expect_match(removed, written[[1]], fixed = TRUE)
  expect_match(removed, "Decide it in", fixed = TRUE)
})

test_that("behaviour: every probe agrees or is listed", {
  skip_if_suggest_absent("duckdb")
  spec <- upstream_verb_spec()
  cells <- c(
    upstream_verb_outcomes("duckdb", upstream_verb_generics()$duckdb, spec),
    upstream_verb_source_outcomes("duckdb")
  )

  expect_gt(length(cells), 0L)
  problems <- upstream_verb_judge(cells)
  expect_identical(upstream_verb_report(problems), character())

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
