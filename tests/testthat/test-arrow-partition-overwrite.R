# A Dataset partitioned on `yr`, written in `format`, Hive-style or by
# directory position.
arrow_overwrite_fixture <- function(format = "parquet", hive = TRUE) {
  path <- tempfile("margin-overwrite-")
  data <- data.frame(
    yr = rep(c(2020L, 2021L), each = 2), g = c("a", "b", "a", "b"),
    k = c("p", "q", "q", "p"), v = 1:4 + 0.5
  )
  arrow::write_dataset(data, path, format = format, partitioning = "yr",
                       hive_style = hive)
  partitioning <- if (hive) {
    arrow::hive_partition(yr = arrow::int32())
  } else {
    arrow::DirectoryPartitioning$create(arrow::schema(yr = arrow::int32()))
  }
  source <- arrow::open_dataset(path, format = format,
                                partitioning = partitioning)
  list(path = path, source = source)
}

# Each query names a partition field for a column of the caller's own.
arrow_overwrite_queries <- function(source) {
  mutated <- dplyr::mutate(source, yr = .data$yr + 1000L)
  list(
    mutate = mutated,
    arranged = dplyr::arrange(mutated, .data$yr),
    rename = dplyr::rename(dplyr::select(source, "g", "k", "v"), yr = "g"),
    transmute = dplyr::transmute(
      source, yr = paste0("y", .data$yr), k = .data$k, v = .data$v
    )
  )
}

arrow_overwrite_summaries <- list(
  dimension = function(x) {
    summarize_with_margins(x, s = sum(v), .grouping = rollup(yr))
  },
  fixed = function(x) {
    summarize_with_margins(x, s = sum(v), .by = yr, .grouping = rollup(k))
  },
  reads = function(x) {
    summarize_with_margins(x, m = max(yr), .grouping = rollup(k))
  }
)

arrow_overwrite_expansions <- list(
  dimension = function(x) expand_with_margins(x, .grouping = rollup(yr)),
  identified = function(x) {
    expand_with_margins(x, .grouping = rollup(yr), .id = ".id")
  },
  carried = function(x) expand_with_margins(x, .grouping = rollup(k)),
  carried_identified = function(x) {
    expand_with_margins(x, .grouping = rollup(k), .id = ".id")
  }
)

# The oracle is the same call over an in-memory Table of the collected query,
# which holds no partition guarantee.
expect_overwrite_matches_table <- function(source, calls, info) {
  queries <- arrow_overwrite_queries(source)
  for (shape in names(queries)) {
    table <- arrow::arrow_table(dplyr::collect(queries[[shape]]))
    for (role in names(calls)) {
      actual <- dplyr::collect(calls[[role]](queries[[shape]]))
      expected <- dplyr::collect(calls[[role]](table))
      expect_identical(arrow_partition_bag(actual),
                       arrow_partition_bag(expected),
                       info = paste(info, shape, role))
    }
  }
}

test_that("summaries read the column that overwrites a partition", {
  skip_if_suggest_absent("arrow")
  fixture <- arrow_overwrite_fixture()
  on.exit(unlink(fixture$path, recursive = TRUE))
  expect_overwrite_matches_table(fixture$source, arrow_overwrite_summaries,
                                 info = "parquet hive")
  summary <- summarize_with_margins(
    dplyr::mutate(fixture$source, yr = yr + 1000L),
    s = sum(v), .grouping = rollup(yr), .margin_label = "Total"
  )
  expect_identical(
    arrow_partition_bag(dplyr::collect(summary)),
    data.frame(yr = c("3020", "3021", "Total"), s = c(4, 8, 12))
  )
})

test_that("expansions carry the column that overwrites a partition", {
  skip_if_suggest_absent("arrow")
  fixture <- arrow_overwrite_fixture()
  on.exit(unlink(fixture$path, recursive = TRUE))
  expect_overwrite_matches_table(fixture$source, arrow_overwrite_expansions,
                                 info = "parquet hive")
})

test_that("an overwritten partition holds across formats and layouts", {
  skip_if_suggest_absent("arrow")
  for (format in c("parquet", "csv", "ipc")) {
    for (hive in c(TRUE, FALSE)) {
      fixture <- arrow_overwrite_fixture(format, hive)
      info <- paste(format, if (hive) "hive" else "directory")
      expect_overwrite_matches_table(
        fixture$source,
        c(arrow_overwrite_summaries, arrow_overwrite_expansions),
        info = info
      )
      unlink(fixture$path, recursive = TRUE)
    }
  }
})

test_that("an overwritten partition adds no ordering to either plan", {
  skip_if_suggest_absent("arrow")
  fixture <- arrow_overwrite_fixture()
  on.exit(unlink(fixture$path, recursive = TRUE))
  query <- dplyr::mutate(fixture$source, yr = yr + 1000L)
  orderings <- function(x) {
    sum(grepl("OrderBy", utils::capture.output(arrow::show_exec_plan(x))))
  }
  # A summary reads its source unordered; an expansion keeps its one
  # partition barrier.
  expect_identical(orderings(summarize_with_margins(
    query, s = sum(v), .grouping = grouping_set(yr)
  )), 0L)
  expect_identical(orderings(expand_with_margins(
    query, .grouping = grouping_set(yr)
  )), 1L)
})
