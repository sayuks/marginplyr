# The upstream verbs ledger's own consistency (#1962), which needs no backend:
# the ledger tables agree with each other, and the enumerator and the judge
# behave as `helper-upstream-verbs.R` says on made-up inputs. The family files
# run each family against its real registry and its real results; what they
# cannot show is that a check fails when it should, which is what the
# made-up inputs here are for.

test_that("ledger: the families are the six the test files are named by", {
  expect_identical(
    upstream_verb_families(),
    c("sqlite", "duckdb", "dtplyr", "arrow", "duckplyr", "sf")
  )
  expect_setequal(names(upstream_verb_generics()), upstream_verb_families())
  for (family in upstream_verb_families()) {
    file <- sprintf("test-upstream-verbs-%s.R", family)
    expect_true(file.exists(file), info = file)
  }
  # Never a `test-duckdb-*` file, which `verify-duckdb-floor.R` would run
  # against the oldest DuckDB.
  expect_length(list.files(".", pattern = "^test-duckdb-upstream"), 0L)
})

test_that("ledger: every generic a family names has a row, and every row is named", {
  spec <- upstream_verb_spec()
  named <- unique(unlist(upstream_verb_generics()))

  expect_setequal(names(spec), named)
  expect_false(anyDuplicated(names(spec)) > 0L)
  for (family in upstream_verb_families()) {
    vector <- upstream_verb_generics()[[family]]
    expect_false(anyDuplicated(vector) > 0L, info = family)
    expect_true(all(vector %in% names(spec)), info = family)
  }
})

test_that("ledger: a table row has a probe and an other row has none", {
  spec <- upstream_verb_spec()
  kinds <- vapply(spec, function(row) row$kind, character(1))

  expect_true(all(kinds %in% c("table", "other")))
  for (generic in names(spec)[kinds == "table"]) {
    expect_type(spec[[generic]]$probe, "closure")
  }
  for (generic in names(spec)[kinds == "other"]) {
    expect_null(spec[[generic]]$probe)
  }
  # The `table` rows are the verbs a probe can be written for; the ticket's
  # named ones among them.
  expect_true(all(
    c("filter", "group_by", "tally", "slice_min", "slice_max", "fill",
      "group_modify", "summarise", "nest", "cbind", "rbind", "rowwise",
      "group_nest", "group_trim", "group_keys", "nest_by", "symdiff",
      "gather", "spread", "separate_rows", "unnest", "merge", "transform") %in%
      names(spec)[kinds == "table"]
  ))
  # A probe override names a `table` row and a family that exists.
  for (generic in names(upstream_verb_probe_overrides())) {
    expect_identical(spec[[generic]]$kind, "table", info = generic)
    expect_true(
      all(names(spec[[generic]]$overrides) %in% upstream_verb_families()),
      info = generic
    )
  }
})

test_that("ledger: each family's rows are generics it registers", {
  generics <- upstream_verb_generics()
  tables <- list(
    refusals = upstream_verb_refusals(),
    native_failures = upstream_verb_native_failures(),
    names_cells = upstream_verb_names_cells(),
    omissions = upstream_verb_omissions()
  )
  spec <- upstream_verb_spec()

  for (kind in names(tables)) {
    table <- tables[[kind]]
    expect_true(all(table$family %in% upstream_verb_families()), info = kind)
    expect_true(all(table$direction %in% c("A", "B")), info = kind)
    expect_true(all(nzchar(table$reason)), info = kind)
    for (i in seq_len(nrow(table))) {
      generic <- table$generic[[i]]
      if (identical(generic, "*")) {
        next
      }
      info <- sprintf("%s: %s %s", kind, table$family[[i]], generic)
      expect_true(generic %in% generics[[table$family[[i]]]], info = info)
      expect_identical(spec[[generic]]$kind, "table", info = info)
    }
  }
  # A row is one cell, so no cell is stated twice.
  for (kind in names(tables)) {
    keys <- paste(
      tables[[kind]]$family, tables[[kind]]$generic, tables[[kind]]$direction
    )
    expect_false(anyDuplicated(keys) > 0L, info = kind)
  }
})

test_that("ledger: a names cell is for one family and one direction", {
  cells <- upstream_verb_names_cells()

  expect_true(all(cells$family %in% upstream_verb_families()))
  expect_false(any(cells$family == "*"))
  expect_true(all(cells$direction %in% c("A", "B")))
  # The rule-based cells, row order and tie-breaking, are direction B only: in
  # direction A the probe receives the source, whose `x` is unique.
  ordered <- c("head", "tail", "slice_min", "fill")
  expect_true(all(cells$direction[cells$generic %in% ordered] == "B"))
})

test_that("ledger: the enumerator reads a made-up methods table", {
  tables <- list(
    dplyr = list(
      methods = c(
        "madeverb.made_class", "print.made_class", "elsewhere.other_class",
        "pseudo.lib.made_class", "notgeneric.made_class"
      ),
      generic = function(name) name %in% c("madeverb", "print", "pseudo.lib")
    ),
    base = list(
      methods = c("dim.made_class", "dim.made_class_two"),
      generic = function(name) identical(name, "dim")
    )
  )

  registry <- upstream_verb_registry("made_class", tables)

  expect_identical(registry$generic, c("dim", "madeverb", "print", "pseudo.lib"))
  expect_identical(registry$owner, c("base", "dplyr", "dplyr", "dplyr"))
  # A name that is not a function of the owner is not a verb, however it ends.
  expect_false("notgeneric" %in% registry$generic)
  expect_false("elsewhere" %in% registry$generic)
})

test_that("ledger: a made-up method is reported as missing, and a stale name as stale", {
  registry <- upstream_verb_registry("made_class", list(
    dplyr = list(
      methods = c("madeverb.made_class", "filter.made_class"),
      generic = function(name) name %in% c("madeverb", "filter")
    )
  ))

  inventory <- upstream_verb_inventory_of(registry, c("filter", "gone"))

  expect_identical(inventory$unlisted$generic, "madeverb")
  expect_identical(inventory$unlisted$owner, "dplyr")
  expect_identical(inventory$unlisted$classes, "made_class")
  expect_identical(inventory$stale, "gone")
  # The canary a family's inventory test asserts first.
  expect_true("filter" %in% inventory$registered)
  expect_identical(
    upstream_verb_inventory_of(registry, c("filter", "madeverb"))$unlisted$generic,
    character()
  )
  expect_identical(
    upstream_verb_registry("none", list(
      dplyr = list(methods = "filter.made_class", generic = function(name) TRUE)
    ))$generic,
    character()
  )
})

test_that("ledger: the unlisted message names the generic, its formals and both remedies", {
  inventory <- list(unlisted = data.frame(
    generic = "filter", owner = "dplyr", classes = "made_class"
  ))

  message <- upstream_verb_unlisted_message(inventory)

  expect_match(message, "`filter(.data, ..., .by, .preserve)`", fixed = TRUE)
  expect_match(message, "{dplyr}", fixed = TRUE)
  expect_match(message, "a `table` row to `upstream_verb_spec()`", fixed = TRUE)
  expect_match(message, "an `other` row", fixed = TRUE)
  expect_identical(
    upstream_verb_unlisted_message(list(unlisted = data.frame(
      generic = character(), owner = character(), classes = character()
    ))),
    character()
  )
})

# One cell as the behaviour matrix reports it.
made_up_cell <- function(status, generic = "made_verb", direction = "A",
                         margin = "summarize_with_margins", ...) {
  list(
    family = "made_family", generic = generic, direction = direction,
    margin = margin, status = status, ...
  )
}

# A ledger table row, as `upstream_verb_refusals()` and the others write one.
made_up_row <- function(generic = "made_verb", direction = "A", margins = "*",
                        fragment = "made-up refusal") {
  data.frame(
    family = "made_family", generic = generic, direction = direction,
    margins = margins, fragment = fragment, reason = "made up",
    stringsAsFactors = FALSE
  )
}

no_rows <- function() made_up_row()[0L, ]

test_that("ledger: the judge accepts an agreeing cell and a listed refusal", {
  agree <- made_up_cell("agree")
  refused <- made_up_cell("refused", message = "A made-up refusal happened")

  expect_identical(upstream_verb_judge(list(agree), no_rows(), no_rows()), character())
  expect_identical(
    upstream_verb_judge(list(refused), made_up_row(fragment = "made-up refusal"),
                        no_rows()),
    character()
  )
})

test_that("ledger: the judge fails a refusal removed, and a refusal added for a call that returns", {
  agree <- made_up_cell("agree")
  refused <- made_up_cell("refused", message = "A made-up refusal happened")
  row <- made_up_row(fragment = "made-up refusal")

  expect_match(
    upstream_verb_judge(list(refused), no_rows(), no_rows()),
    "does not list it", fixed = TRUE
  )
  expect_match(
    upstream_verb_judge(list(agree), row, no_rows()),
    "no longer refuses", fixed = TRUE
  )
  # A fragment the message lacks is a refusal for another reason.
  expect_match(
    upstream_verb_judge(list(refused), made_up_row(fragment = "something else"),
                        no_rows()),
    "does not list it", fixed = TRUE
  )
  # A row that applies to no cell is a typo or is stale.
  expect_match(
    upstream_verb_judge(list(agree), made_up_row(generic = "typo"), no_rows()),
    "applies to no cell", fixed = TRUE
  )
})

test_that("ledger: the judge holds a native failure to its listing and, in direction B, its control", {
  native_a <- made_up_cell("native-fails", margin = NA_character_,
                           message = "The verb failed")
  native_b <- made_up_cell(
    "native-fails", direction = "B", message = "The verb failed",
    control = "The verb failed on the aggregation"
  )
  uncontrolled <- made_up_cell(
    "native-fails", direction = "B", message = "The verb failed",
    control = NA_character_
  )
  listed <- function(direction) {
    made_up_row(direction = direction, fragment = "verb failed")
  }

  expect_identical(
    upstream_verb_judge(list(native_a), no_rows(), listed("A")), character()
  )
  expect_identical(
    upstream_verb_judge(list(native_b), no_rows(), listed("B")), character()
  )
  expect_match(
    upstream_verb_judge(list(native_a), no_rows(), no_rows()),
    "does not list it", fixed = TRUE
  )
  expect_match(
    upstream_verb_judge(list(made_up_cell("agree", margin = NA_character_)),
                        no_rows(), listed("A")),
    "now returns", fixed = TRUE
  )
  expect_match(
    upstream_verb_judge(list(uncontrolled), no_rows(), listed("B")),
    "control", fixed = TRUE
  )
})

test_that("ledger: the judge holds a difference to a names cell that agrees on names", {
  names_cell <- data.frame(
    generic = "made_verb", family = "made_family", direction = "A",
    reason = "made up", stringsAsFactors = FALSE
  )
  differs <- made_up_cell("differs", names_agree = TRUE)
  names_differ <- made_up_cell("differs", names_agree = FALSE)

  expect_match(
    upstream_verb_judge(list(differs), no_rows(), no_rows(), names_cells = names_cell[0L, ]),
    "differs from its reference", fixed = TRUE
  )
  expect_identical(
    upstream_verb_judge(list(differs), no_rows(), no_rows(), names_cells = names_cell),
    character()
  )
  expect_match(
    upstream_verb_judge(list(names_differ), no_rows(), no_rows(), names_cells = names_cell),
    "column names", fixed = TRUE
  )
  for (status in c("margin-fails", "reference-fails", "unreadable")) {
    expect_match(
      upstream_verb_judge(list(made_up_cell(status, message = "boom")),
                          no_rows(), no_rows()),
      "could not be compared", fixed = TRUE
    )
  }
})

test_that("ledger: the node class check names a new class and a missing one", {
  found <- c("a_node", "b_node")

  expect_identical(upstream_verb_node_class_problems(found, found), character())
  expect_match(
    upstream_verb_node_class_problems(found, "a_node"), "b_node", fixed = TRUE
  )
  expect_match(
    upstream_verb_node_class_problems(found, "a_node"), "Decide it in",
    fixed = TRUE
  )
  expect_match(
    upstream_verb_node_class_problems(found, c(found, "made_up_node")),
    "made_up_node", fixed = TRUE
  )
})

test_that("ledger: the helper evaluates nothing when sourced", {
  # The helper is sourced after `helper-optional-backends.R` by a bare
  # `Rscript` in #1963, so a binding that is not a function would be work done
  # at source time.
  scratch <- new.env(parent = globalenv())
  sys.source("helper-optional-backends.R", envir = scratch)
  before <- ls(scratch, all.names = TRUE)
  sys.source("helper-upstream-verbs.R", envir = scratch)
  added <- setdiff(ls(scratch, all.names = TRUE), before)

  expect_true(length(added) > 0L)
  expect_true(all(vapply(
    added, function(name) inherits(get(name, scratch), "function"), logical(1)
  )))
  expect_true(all(
    c("upstream_verb_families", "upstream_verb_inventory") %in% added
  ))
})
