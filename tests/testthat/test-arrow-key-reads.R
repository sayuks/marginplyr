arrow_key_read_data <- function() {
  data.frame(
    k = c(1L, 2L, 1L, 2L, 3L), g = c("a", "b", "a", "b", "b"),
    v = c(1L, 2L, 4L, 8L, 16L)
  )
}

# The outcome a summary reaches on one Arrow input: the class of its error, or
# its collected rows.
arrow_key_read_outcome <- function(input, ...) {
  tryCatch(
    as.data.frame(dplyr::collect(summarize_with_margins(input, ...))),
    error = function(cnd) class(cnd)[[1L]]
  )
}

test_that("an Arrow pronoun index of a held key gets the bare key's outcome", {
  skip_if_suggest_absent("arrow")
  data <- arrow_key_read_data()
  inputs <- c(absorbing_arrow_inputs(data), refusing_arrow_inputs(data))
  name <- "k"
  groupings <- list(
    list(.by = quote(k)),
    list(.by = quote(k), .grouping = quote(rollup(g))),
    list(.grouping = quote(rollup(k, g)), .margin_label = NULL)
  )
  reads <- list(
    literal = quote(.data[["k"]] - 1L),
    variable = quote(.data[[name]] - 1L),
    cast = quote(as.numeric(.data[["k"]])),
    ifelse = quote(ifelse(.data[["k"]] > 1L, 1L, 0L))
  )
  for (input_name in names(inputs)) {
    for (grouping in groupings) {
      bare <- rlang::inject(arrow_key_read_outcome(
        inputs[[input_name]], s = sum(v), x = k - 1L, !!!grouping
      ))
      expect_type(bare, "character")
      for (read_name in names(reads)) {
        read <- reads[[read_name]]
        observed <- rlang::inject(arrow_key_read_outcome(
          inputs[[input_name]], s = sum(v), x = !!read, !!!grouping
        ))
        expect_identical(observed, bare, info = paste(input_name, read_name))
      }
    }
  }
})

test_that("an Arrow refusal of a pronoun key read names the caller's spelling", {
  skip_if_suggest_absent("arrow")
  input <- arrow::arrow_table(arrow_key_read_data())
  expect_snapshot(
    summarize_with_margins(input, s = sum(v), x = .data[["k"]] - 1L, .by = k),
    error = TRUE
  )
})
