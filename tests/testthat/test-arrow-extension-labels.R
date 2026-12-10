# An Arrow extension type is classified by its storage type, so a dimension
# stored as a struct or a list refuses a non-missing Margin label as a plain
# Arrow struct or list does (#1944). The columns are built from base R and
# vctrs; arrow only stores them.
extension_label_fixture <- function() {
  times <- as.POSIXct("2024-01-01", tz = "UTC") + c(0, 60, 0, 60)
  df <- data.frame(o = c("a", "a", "b", "b"), v = 1:4)
  df$k <- as.POSIXlt(times)
  df$r <- vctrs::new_rcrd(list(x = c(1, 2, 1, 2), y = c(1, 1, 2, 2)))
  df$l <- vctrs::new_vctr(
    list(1, c(1, 2), 1, c(1, 2)), class = "extension_label_list"
  )
  df$s <- vctrs::new_vctr(
    c("p", "q", "p", "q"), class = "extension_label_string"
  )
  df$i <- vctrs::new_vctr(1:4, class = "extension_label_int")
  df$d <- vctrs::new_vctr(c(1.5, 2.5, 1.5, 2.5), class = "extension_label_dbl")
  df$ct <- times
  df
}

extension_label_sources <- function(df, directory) {
  table <- arrow::arrow_table(df)
  path <- file.path(directory, "ds")
  arrow::write_dataset(
    arrow::arrow_table(df[c("o", "v", "k")]), path, format = "parquet"
  )
  list(
    table = table,
    batch = arrow::as_record_batch(table),
    dataset = arrow::InMemoryDataset$create(table),
    filtered = dplyr::filter(table, .data$v > 0L),
    parquet = arrow::open_dataset(path)
  )
}

expect_extension_refused <- function(code, dimension, fragment) {
  condition <- expect_error(code, class = "marginplyr_error")
  expect_match(
    conditionMessage(condition), paste0("`", dimension, "`"), fixed = TRUE
  )
  expect_match(conditionMessage(condition), fragment, fixed = TRUE)
  expect_false(grepl("Unsupported cast", conditionMessage(condition)))
}

test_that("an extension type with struct storage refuses a non-missing label", {
  skip_if_suggest_absent("arrow")
  df <- extension_label_fixture()
  directory <- withr::local_tempdir()
  for (source in extension_label_sources(df, directory)) {
    schema <- arrow::schema(source)
    expect_s3_class(schema$GetFieldByName("k")$type, "ExtensionType")
    expect_extension_refused(
      expand_with_margins(source, .grouping = rollup(k)), "k", "packed"
    )
    for (label in c("Total", "All")) {
      expect_extension_refused(
        expand_with_margins(
          source, .grouping = rollup(k), .margin_label = label
        ),
        "k", "packed"
      )
    }
    expect_extension_refused(
      summarize_with_margins(
        source, n = dplyr::n(), .grouping = rollup(k)
      ),
      "k", "packed"
    )
  }
  table <- arrow::arrow_table(df)
  expect_extension_refused(
    expand_with_margins(table, .grouping = rollup(r)), "r", "packed"
  )
})

test_that("an extension type with list storage takes the list-column refusal", {
  skip_if_suggest_absent("arrow")
  table <- arrow::arrow_table(extension_label_fixture())
  storage <- arrow::schema(table)$GetFieldByName("l")$type$storage_type()
  expect_s3_class(storage, "ListType")
  expect_extension_refused(
    expand_with_margins(table, .grouping = rollup(l)), "l", "list"
  )
  expect_extension_refused(
    summarize_with_margins(table, n = dplyr::n(), .grouping = rollup(l)),
    "l", "list"
  )
})

test_that("the refusal follows the extension dimension in a mixed label", {
  skip_if_suggest_absent("arrow")
  table <- arrow::arrow_table(extension_label_fixture())
  condition <- expect_error(
    expand_with_margins(
      table, .grouping = cube(k, o),
      .margin_label = list(k = "Total", o = NULL)
    ),
    class = "marginplyr_error"
  )
  expect_match(conditionMessage(condition), "`k`", fixed = TRUE)
  expect_false(grepl("[`'\"]o[`'\"]", conditionMessage(condition)))
  for (label in list(
    list(k = NULL, o = "Total"), NULL, NA_character_
  )) {
    result <- dplyr::collect(expand_with_margins(
      table, .grouping = cube(k, o), .margin_label = label
    ))
    expect_identical(nrow(result), 16L)
  }
})

test_that("typed-missing labels and scalar-storage extensions are unchanged", {
  skip_if_suggest_absent("arrow")
  table <- arrow::arrow_table(extension_label_fixture())
  for (label in list(NULL, NA_character_)) {
    result <- dplyr::collect(
      expand_with_margins(table, .grouping = rollup(k), .margin_label = label)
    )
    expect_identical(nrow(result), 8L)
    expect_s3_class(result$k, "POSIXlt")
  }
  for (dimension in c("s", "i", "d", "ct")) {
    result <- dplyr::collect(expand_with_margins(
      table, .grouping = do.call(rollup, list(as.name(dimension)))
    ))
    expect_identical(nrow(result), 8L)
    expect_true(
      "Total" %in% as.character(unclass(result[[dimension]]))
    )
  }
})
