# The Arrow input shapes `test-grouping-backends.R` and `test-query-policy.R`
# both take. testthat evaluates each test file in its own environment and only
# a `helper-*.R` file is sourced into the shared one, so this is where a shape
# two suites need is built once (#313).
#
# The two suites assert different things over the same objects:
# `test-grouping-backends.R` which condition each shape raises, and
# `test-query-policy.R` how many reads each one causes. The second file's
# comments cite the first file's coverage, and that citation holds while both
# build their shapes here.

# A group column, a numeric column, and a string column: what the summary
# expressions written over this input in both suites read.
arrow_input_data <- function() {
  data.frame(
    k = c("E", "E", "W"),
    v = c(1, 2, 3),
    s = c("a", "b", "c"),
    stringsAsFactors = FALSE
  )
}

# Two batches whose group boundary is also the batch boundary. Reusing this
# reader across grouping-set branches can therefore expose both a missing group
# and a grand total computed from only one batch.
multi_batch_arrow_reader <- function() {
  arrow::RecordBatchReader$create(
    arrow::record_batch(k = c("E", "E"), v = 1:2),
    arrow::record_batch(k = c("W", "W", "W"), v = 3:5)
  )
}

# A query rather than the object itself is the third shape, because
# `arrow_dplyr_query` is the one class that appears on both sides of the
# division: over a table it absorbs, over a dataset it refuses. `select()`
# builds one without a data-masked column reference, which keeps these
# helpers readable by `object_usage_linter()`.
absorbing_arrow_inputs <- function(data) {
  table <- arrow::Table$create(data)
  batch <- arrow::record_batch(data)
  list(
    table = table,
    record_batch = batch,
    table_query = dplyr::select(table, dplyr::all_of(names(data))),
    batch_query = dplyr::select(batch, dplyr::all_of(names(data)))
  )
}

# `InMemoryDataset` reaches the `Dataset` class with no file I/O.
refusing_arrow_inputs <- function(data) {
  dataset <- arrow::InMemoryDataset$create(arrow::Table$create(data))
  list(
    dataset = dataset,
    query = dplyr::select(dataset, dplyr::all_of(names(data)))
  )
}

# Observe both entry and completion: an error after collection must not hide
# the rows Arrow already read. Tracing the generic also sees automatic collect.
observe_arrow_collection <- function(expr) {
  counter <- new.env(parent = emptyenv())
  counter$entries <- 0L
  counter$rows <- integer()
  on.exit(suppressMessages(untrace(
    "collect", where = asNamespace("dplyr")
  )), add = TRUE)
  suppressMessages(trace(
    "collect", where = asNamespace("dplyr"),
    tracer = function() {
      counter$entries <- counter$entries + 1L
    },
    exit = function() {
      frame <- parent.frame()
      counter$rows <- c(counter$rows, nrow(evalq(returnValue(), frame)))
    },
    print = FALSE
  ))
  result <- tryCatch(suppressWarnings(force(expr)), error = identity)
  list(result = result, entries = counter$entries, rows = counter$rows)
}

# Arrow evaluates every label transformation marginplyr generates, so no input
# makes one refuse. Dropping Arrow's translation of `as.character()` is the
# smallest change that leaves a generated label mutation Arrow cannot evaluate:
# a Table then evaluates it by collecting and a Dataset raises
# `arrow_not_supported`. `register_binding()` and `unregister_binding()` are
# Arrow-internal, hence the skip where either is absent. The binding returns on
# exit from `env`.
local_untranslatable_arrow_cast <- function(env = parent.frame()) {
  arrow_ns <- asNamespace("arrow")
  testthat::skip_if_not(
    exists("register_binding", arrow_ns, inherits = FALSE) &&
      exists("unregister_binding", arrow_ns, inherits = FALSE),
    "Arrow does not expose its binding registry."
  )
  register <- get("register_binding", arrow_ns)
  original <- get("unregister_binding", arrow_ns)("base::as.character")
  testthat::skip_if(is.null(original), "Arrow has no `as.character()` binding.")
  withr::defer(register("base::as.character", original), envir = env)
}
