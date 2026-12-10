arrow_key_read_data <- function() {
  data.frame(
    k = c(1L, 2L, 1L, 2L, 3L), g = c("a", "b", "a", "b", "b"),
    v = c(1L, 2L, 4L, 8L, 16L)
  )
}

# The outcome a summary reaches on one Arrow input: the class of its error, or
# its collected rows sorted.
arrow_key_read_outcome <- function(input, ...) {
  tryCatch(
    {
      rows <- as.data.frame(dplyr::collect(summarize_with_margins(input, ...)))
      # Arrow returns groups in no fixed order.
      rows <- rows[do.call(order, unname(as.list(rows))), , drop = FALSE]
      rownames(rows) <- NULL
      rows
    },
    error = function(cnd) class(cnd)[[1L]]
  )
}

# The outcome of `x = !!read` beside `s = sum(v)`. The read is spliced where
# summarize_with_margins() captures it, which leaves a pronoun index unresolved
# there, as rlang::inject() would not; the caller's frame is its environment.
arrow_spliced_outcome <- function(input, read, grouping) {
  call <- rlang::call2(
    quote(arrow_key_read_outcome), quote(input), s = quote(sum(v)),
    x = quote(!!read), !!!grouping
  )
  eval(call, list(input = input, read = read), parent.frame())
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
    exact = quote(.data[["k", exact = TRUE]] - 1L),
    dollar_string = quote(.data$"k" - 1L),
    paren_index = quote((.data)[["k"]] - 1L),
    paren_dollar = quote((.data)$"k" - 1L),
    exact_first = quote(.data[[exact = TRUE, "k"]] - 1L),
    variable = quote(.data[[name]] - 1L),
    paren_variable = quote((.data)[[name]] - 1L),
    exact_first_variable = quote(.data[[exact = TRUE, name]] - 1L),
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
        observed <- arrow_spliced_outcome(inputs[[input_name]], read, grouping)
        expect_identical(observed, bare, info = paste(input_name, read_name))
      }
    }
  }
})

test_that("an Arrow pronoun key read refusal names the caller's spelling", {
  skip_if_suggest_absent("arrow")
  input <- arrow::arrow_table(arrow_key_read_data())
  expect_snapshot(
    summarize_with_margins(input, s = sum(v), x = .data[["k"]] - 1L, .by = k),
    error = TRUE
  )
})

test_that("an Arrow pronoun index of a key inside an aggregate reads as bare", {
  skip_if_suggest_absent("arrow")
  data <- arrow_key_read_data()
  inputs <- c(absorbing_arrow_inputs(data), refusing_arrow_inputs(data))
  name <- "k"
  for (input_name in names(inputs)) {
    for (grouping in list(
      list(.by = quote(k)),
      list(.grouping = quote(rollup(k, g)), .margin_label = NULL),
      list(.grouping = quote(cube(k, g)), .margin_label = NULL)
    )) {
      bare <- rlang::inject(arrow_key_read_outcome(
        inputs[[input_name]], s = sum(v), x = max(k), !!!grouping
      ))
      expect_s3_class(bare, "data.frame")
      for (read in list(
        quote(max(.data[["k"]])), quote(max(.data[[name]])),
        quote(max((.data)[[name]])), quote(max(.data[[exact = TRUE, name]]))
      )) {
        observed <- arrow_spliced_outcome(inputs[[input_name]], read, grouping)
        expect_identical(observed, bare, info = input_name)
      }
    }
  }
})
