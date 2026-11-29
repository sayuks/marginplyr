# A column name carries no encoding mark when it is read from a symbol, as
# `data.frame(<name> = ...)`, `read.csv()` and `data.table::fread()` read it,
# while a `\u` escape or a string literal is marked UTF-8 (#1859). Each name
# here is unmarked on purpose; in a session whose native encoding is not UTF-8
# its bytes would be read as another text, which is not what these tests are
# about.
unmarked <- function(name) {
  Encoding(name) <- "unknown"
  name
}
region <- intToUtf8(c(0x5730, 0x57df))
unmarked_region <- unmarked(region)

region_data <- function(name) {
  data <- data.frame(x = c("x", "x", "y"), v = c(1, 2, 4))
  names(data)[[1L]] <- name
  data
}

test_that("drop over grouping_sets() reads a column name with no mark", {
  skip_if_not(l10n_info()[["UTF-8"]], "The session is not UTF-8.")
  data <- region_data(unmarked_region)
  expect_identical(Encoding(names(data))[[1L]], "unknown")
  result <- summarize_with_margins(
    data, t = sum(v),
    .grouping = grouping_sets(
      dplyr::all_of(unmarked_region), dplyr::all_of(unmarked_region)
    ),
    .duplicates = "drop"
  )
  expect_identical(result[[region]], c("x", "y"))
  expect_identical(result$t, c(3, 4))
})

# Each union holds a repeated or an empty membership, and "drop" keeps the
# first of each; the marked name is the control the unmarked one must match.
unions <- function(name) {
  g <- rlang::expr(dplyr::all_of(!!name))
  list(
    repeated = rlang::expr(grouping_sets(!!g, !!g)),
    empty = rlang::expr(grouping_sets(!!g, c())),
    nested = rlang::expr(grouping_sets(rollup(!!g), !!g))
  )
}
verbs <- list(
  summarize = function(data, grouping) {
    summarize_with_margins(
      data, t = sum(v), .grouping = !!grouping, .duplicates = "drop"
    )
  },
  expand = function(data, grouping) {
    expand_with_margins(data, .grouping = !!grouping, .duplicates = "drop")
  },
  nest = function(data, grouping) {
    nest_with_margins(data, .grouping = !!grouping, .duplicates = "drop")
  },
  nest_by = function(data, grouping) {
    nest_by_with_margins(data, .grouping = !!grouping, .duplicates = "drop")
  },
  inspect = function(data, grouping) {
    inspect_grouping(data, .grouping = !!grouping, .duplicates = "drop")
  }
)

test_that("each verb reads an unmarked name as it reads the marked one", {
  skip_if_not(l10n_info()[["UTF-8"]], "The session is not UTF-8.")
  marked <- unions(region)
  for (union in names(marked)) {
    for (verb in names(verbs)) {
      info <- paste(verb, union)
      expected <- verbs[[verb]](region_data(region), marked[[union]])
      actual <- verbs[[verb]](
        region_data(unmarked_region), unions(unmarked_region)[[union]]
      )
      expect_equal(actual, expected, info = info)
    }
  }
})

test_that("each union returns what dplyr returns per grain", {
  skip_if_not(l10n_info()[["UTF-8"]], "The session is not UTF-8.")
  data <- region_data(unmarked_region)
  grains <- list(repeated = "x", empty = c("x", "total"),
                 nested = c("x", "total"))
  by_region <- dplyr::summarise(
    dplyr::group_by(data, dplyr::across(dplyr::all_of(unmarked_region))),
    t = sum(v)
  )
  total <- dplyr::summarise(data, t = sum(v))
  for (union in names(grains)) {
    result <- verbs$summarize(data, unions(unmarked_region)[[union]])
    expected <- c(by_region$t, if ("total" %in% grains[[union]]) total$t)
    expect_identical(result$t, expected, info = union)
    expect_identical(
      result[[region]][seq_len(nrow(by_region))], by_region[[region]],
      info = union
    )
  }
})

test_that("dtplyr reads an unmarked name as it reads the marked one", {
  skip_if_not(l10n_info()[["UTF-8"]], "The session is not UTF-8.")
  skip_if_suggest_absent("dtplyr")
  marked <- unions(region)
  for (union in names(marked)) {
    for (verb in names(verbs)) {
      info <- paste(verb, union)
      expected <- verbs[[verb]](
        dtplyr::lazy_dt(region_data(region)), marked[[union]]
      )
      actual <- verbs[[verb]](
        dtplyr::lazy_dt(region_data(unmarked_region)),
        unions(unmarked_region)[[union]]
      )
      expect_equal(dplyr::collect(actual), dplyr::collect(expected),
                   info = info)
    }
  }
})

test_that("a repeated membership is still dropped whatever the names' marks", {
  skip_if_not(l10n_info()[["UTF-8"]], "The session is not UTF-8.")
  area <- intToUtf8(c(0x533a, 0x57df))
  for (names in list(c("g", "h"), c(region, area),
                     unmarked(c(region, area)))) {
    data <- data.frame(a = c("p", "q"), b = c("r", "s"), v = 1:2)
    names(data)[1:2] <- names
    g <- rlang::sym(names[[1L]])
    h <- rlang::sym(names[[2L]])
    plan <- inspect_grouping(
      data, .grouping = grouping_sets(c(!!g, !!h), c(!!h, !!g), !!g),
      .duplicates = "drop"
    )
    info <- paste(Encoding(names), collapse = " ")
    expect_identical(plan$set_id, 1:2, info = info)
    expect_identical(
      plan$included, c(paste0("(", names[[1L]], ", ", names[[2L]], ")"),
                       paste0("(", names[[1L]], ")")),
      info = info
    )
  }
})
