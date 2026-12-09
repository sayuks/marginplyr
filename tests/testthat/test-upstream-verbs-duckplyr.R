# duckplyr: the upstream verbs ledger held against what the family
# registers and against what a Margin verb does with each of them (#1962).
# The ledger, the
# probes and every rule below are `helper-upstream-verbs.R`'s; this file
# only runs the family through them. Every description begins `inventory:`,
# `node classes:` or `behaviour:`, which is how #1963 tells them apart.
# duckplyr frames are made under `local_duckplyr()`, which keeps its
# connection's home and fallback log in `tempdir()`.

test_that("inventory: the registry matches the ledger", {
  skip_if_suggest_absent("duckplyr")
  inventory <- upstream_verb_inventory("duckplyr")

  # The canary comes first: an enumeration gone blind would otherwise report
  # a clean result, which reads exactly like a current ledger.
  expect_true("filter" %in% inventory$registered)
  expect_identical(upstream_verb_unlisted_message(inventory), character())
  expect_identical(upstream_verb_stale_message(inventory), character())
})

test_that("inventory: a missing name is reported with remedies", {
  skip_if_suggest_absent("duckplyr")
  trimmed <- setdiff(upstream_verb_generics()$duckplyr, "filter")
  inventory <- upstream_verb_inventory("duckplyr", generics = trimmed)

  message <- upstream_verb_unlisted_message(inventory)
  expect_length(message, 1L)
  expect_match(message, "`filter(", fixed = TRUE)
  expect_match(message, "{dplyr}", fixed = TRUE)
  expect_match(message, "a `table` row", fixed = TRUE)
  expect_match(message, "an `other` row", fixed = TRUE)
  expect_match(message, "installed: {duckplyr}", fixed = TRUE)
})

test_that("inventory: a stale name is reported with the version", {
  skip_if_suggest_absent("duckplyr")
  grown <- c(upstream_verb_generics()$duckplyr, "made_up_verb")
  inventory <- upstream_verb_inventory("duckplyr", generics = grown)

  message <- upstream_verb_stale_message(inventory)
  expect_length(message, 1L)
  expect_match(message, "`made_up_verb`", fixed = TRUE)
  expect_match(message, "installed: {duckplyr}", fixed = TRUE)
})

test_that("behaviour: plain data frame results are the written set", {
  skip_if_suggest_absent("duckplyr")
  context <- local_upstream_verb_family("duckplyr")
  data <- upstream_verb_data()
  generics <- upstream_verb_generics()$duckplyr
  plain <- Filter(function(generic) {
    if (!generic %in% names(upstream_verb_probes())) {
      return(FALSE)
    }
    result <- upstream_verb_attempt(upstream_verb_probe(generic, "duckplyr")(
      context$make(data$src, "src"), context$make(data$oth, "oth"),
      context$make(data$src[c(1L, 3L), ], "same")
    ))
    result$ok && !inherits(result$value, "duckplyr_df")
  }, generics)

  expect_setequal(plain, upstream_verb_plain_results())
})

test_that("behaviour: every probe agrees or is listed", {
  skip_if_suggest_absent("duckplyr")
  spec <- upstream_verb_spec()
  cells <- c(
    upstream_verb_outcomes("duckplyr", upstream_verb_generics()$duckplyr, spec),
    upstream_verb_source_outcomes("duckplyr")
  )

  expect_gt(length(cells), 0L)
  problems <- upstream_verb_judge(cells)
  expect_identical(upstream_verb_report(problems), character())

  # Each edit of the ledger that must make this fail does: a row removed
  # from the refusals or the native failures, and one added for a call that
  # returns.
  edits <- upstream_verb_ledger_edits(cells, "duckplyr")
  for (edit in names(edits)) {
    if (!is.null(edits[[edit]])) {
      expect_gt(length(edits[[edit]]), 0L)
    }
  }
  expect_gt(length(edits$refusal_added), 0L)
  expect_gt(length(edits$native_added), 0L)
})
