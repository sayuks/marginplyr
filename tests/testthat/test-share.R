# The parent occurrence identifiers distinguish retained duplicates that produce
# the same Parent-share values, so this test observes the planner directly.
test_that("Parent occurrence discovery follows a pure rollup sequence", {
  plan <- function(sets) {
    list(sets = sets, by = character())
  }

  expect_identical(
    parent_set_ids(plan(list(c("group"), character()))),
    c(2L, NA_integer_)
  )
  expect_identical(
    parent_set_ids(plan(list(character()))),
    NA_integer_
  )
  expect_identical(
    parent_set_ids(plan(list(c("group"), c("group"), character()))),
    c(3L, 3L, NA_integer_)
  )
  expect_identical(
    parent_set_ids(plan(list(
      c("region", "store", "product"),
      c("region", "store"),
      c("region", "store"),
      c("region"),
      character()
    ))),
    c(2L, 4L, 4L, 5L, NA_integer_)
  )
  expect_identical(
    parent_set_ids(plan(list(
      c("region", "store", "product"),
      c("region", "store"),
      character()
    ))),
    c(2L, 3L, NA_integer_)
  )
})

test_that("direct Parent shares use the immediate rollup parent", {
  data <- data.frame(
    region = c("East", "East", "West"),
    store = c("A", "B", "C"),
    revenue = c(10, 30, 60)
  )

  result <- summarize_with_margins(
    data,
    level = grouping_id(region, store),
    total = sum(revenue),
    share = share_of_parent(total),
    .grouping = rollup(region, store),
    .margin_label = NULL
  ) |>
    dplyr::arrange(level, region, store)

  expect_identical(
    names(result),
    c("region", "store", "level", "total", "share")
  )
  expect_equal(result$total, c(10, 30, 60, 40, 60, 100))
  expect_equal(result$share, c(0.25, 0.75, 1, 0.4, 0.6, 1))
  expect_type(result$share, "double")
})

test_that("default Margin labels preserve typed grouping identity", {
  dimensions <- list(
    integer = c(1L, 2L),
    double = c(1.5, 2.5),
    logical = c(TRUE, FALSE),
    Date = as.Date(c("2026-01-01", "2026-01-02")),
    factor = factor(c("x", "y")),
    character = c("x", "y")
  )

  for (dimension_type in names(dimensions)) {
    data <- data.frame(
      dimension = dimensions[[dimension_type]],
      value = c(1, 3)
    )
    result <- summarize_with_margins(
      data,
      level = grouping_bit(dimension),
      total = sum(value),
      share = share_of_parent(total),
      .grouping = rollup(dimension)
    )

    expect_identical(nrow(result), 3L, info = dimension_type)
    expect_setequal(result$total, c(1, 3, 4))
    expect_setequal(result$share, c(0.25, 0.75, 1))
    expect_type(result$share, "double")
    expect_identical(dplyr::group_vars(result), character())
  }
})

test_that(paste0(
  "Parent shares match original numeric keys ",
  "after display conversion"
), {
  data <- data.frame(
    region = c(1e15, 1e15 + 1),
    store = c("same", "same"),
    value = c(1, 2)
  )
  summarize <- function(label) {
    summarize_with_margins(
      data,
      level = grouping_id(region, store),
      total = sum(value),
      share = share_of_parent(total),
      .grouping = rollup(region, store),
      .margin_label = label
    )
  }

  displayed <- summarize("Total")
  missing <- summarize(NULL)
  for (result in list(displayed, missing)) {
    expect_identical(nrow(result), 5L)
    expect_equal(result$share[result$level == 0L], c(1, 1))
    expect_equal(result$share[result$level == 1L], c(1 / 3, 2 / 3))
    expect_identical(result$share[result$level == 3L], 1)
  }
  expect_equal(displayed$share, missing$share)
  expect_equal(displayed$total, missing$total)
})

test_that(paste0(
  "typed Parent keys retain partitions, ",
  "missing values, and duplicates"
), {
  data <- data.frame(
    fixed = c(NA_character_, NA_character_, "A", "A"),
    region = c(1e15, 1e15 + 1, NA_real_, 1e15),
    store = "same",
    child = "c",
    value = 1:4,
    units = c(2L, 4L, 6L, 8L)
  )
  summarize <- function(label) {
    summarize_with_margins(
      data,
      level = grouping_id(region, store, child),
      total = sum(value),
      unit_total = sum(units),
      share = share_of_parent(total),
      unit_share = share_of_parent(unit_total),
      .by = fixed,
      .grouping = rollup(grouping_set(region, store), child, child),
      .duplicates = "keep",
      .id = "set",
      .margin_label = label
    ) |>
      dplyr::arrange(set, fixed, total)
  }

  for (result in list(summarize("Total"), summarize(NULL))) {
    expect_identical(nrow(result), 14L)
    expect_equal(result$set, rep(1:4, c(4, 4, 4, 2)))
    expect_equal(result$total, c(rep(c(3, 4, 1, 2), 3), 7, 3))
    expect_equal(result$unit_total, 2 * result$total)
    expect_equal(
      result$share,
      c(rep(1, 8), 3 / 7, 4 / 7, 1 / 3, 2 / 3, 1, 1)
    )
    expect_equal(result$unit_share, result$share)
    expect_identical(result$level, rep(c(0L, 1L, 7L), c(8, 4, 2)))
    missing_region <- which(
      result$set == 3L & result$fixed == "A" & is.na(result$region)
    )
    expect_identical(result$total[missing_region], 3L)
  }
})

test_that("Parent identity separates missing keys from displayed margins", {
  data <- data.frame(
    fixed = c(NA_character_, NA_character_, "A", "A"),
    group = c(NA_character_, "Total", NA_character_, "Total"),
    ..marginplyr_parent_n_1 = c(1, 3, 2, 2),
    check.names = FALSE
  )
  summarize <- function(margin_label) {
    summarize_with_margins(
      data,
      level = grouping_bit(group),
      total = sum(.data[["..marginplyr_parent_n_1"]]),
      share = share_of_parent(total),
      .by = fixed,
      .grouping = rollup(group),
      .margin_label = margin_label,
      .check_margin_label = FALSE
    )
  }

  displayed <- summarize("Total")
  missing <- summarize(NULL)

  expect_identical(nrow(displayed), 6L)
  expect_identical(names(displayed), names(missing))
  expect_identical(dplyr::group_vars(displayed), character())
  expect_setequal(
    displayed$share[displayed$level == 0L],
    c(0.25, 0.75, 0.5, 0.5)
  )
  expect_identical(displayed$share[displayed$level == 1L], c(1, 1))
  expect_equal(displayed$share, missing$share)
  expect_identical(displayed$total, missing$total)
})

test_that("three-dimension Parent shares advance one rollup level", {
  data <- expand.grid(
    first = c("a", "b"),
    second = c("x", "y"),
    third = c("i", "j"),
    KEEP.OUT.ATTRS = FALSE,
    stringsAsFactors = FALSE
  )
  data$value <- 1

  result <- summarize_with_margins(
    data,
    level = grouping_id(first, second, third),
    total = sum(value),
    share = share_of_parent(total),
    .grouping = rollup(first, second, third),
    .margin_label = NULL
  )

  expect_true(all(result$share[result$level %in% c(0L, 1L, 3L)] == 0.5))
  expect_identical(result$share[result$level == 7L], 1)
})

test_that("across creates Parent shares for preceding ordinary summaries", {
  data <- data.frame(
    region = c("East", "East", "West"),
    store = c("A", "B", "C"),
    revenue = c(10, 30, 60),
    units = c(1L, 3L, 6L)
  )

  result <- summarize_with_margins(
    data,
    dplyr::across(c(revenue, units), sum),
    dplyr::across(
      c(revenue, units),
      share_of_parent,
      .names = "{.col}_share"
    ),
    .grouping = rollup(region, store),
    .margin_label = NULL
  ) |>
    dplyr::arrange(region, store)

  expect_identical(
    names(result),
    c(
      "region", "store", "revenue", "units",
      "revenue_share", "units_share"
    )
  )
  expect_equal(result$revenue_share, result$units_share)
  expect_setequal(result$revenue_share, c(0.25, 0.75, 1, 0.4, 0.6, 1))
})

test_that("Parent shares use statically named across function-list outputs", {
  data <- data.frame(group = c("x", "x", "y"), value = c(1, 3, 6))

  result <- summarize_with_margins(
    data,
    dplyr::across(
      value,
      list(total = sum, average = mean)
    ),
    dplyr::across(
      c(value_total, value_average),
      share_of_parent,
      .names = "{.col}_share"
    ),
    .grouping = rollup(group),
    .margin_label = NULL
  )

  expect_true(all(c(
    "value_total_share",
    "value_average_share"
  ) %in% names(result)))
  expect_type(result$value_total_share, "double")
  expect_type(result$value_average_share, "double")
})

test_that("a named across() source is one packed column, not many summaries", {
  data <- data.frame(
    group = c("a", "a", "b"),
    v = c(1, 2, 3),
    u = c(4, 5, 6),
    w = c(7, 8, 9)
  )
  # One selected column, several, and a `.names` template: the refusal is the
  # caller's one packed name in every case, never the multiplicity the earlier
  # analysis inferred by zipping that name against the selected columns (#105).
  packing_sources <- list(
    quote(dplyr::across(v, sum)),
    quote(dplyr::across(c(v, u), sum)),
    quote(dplyr::across(c(v, u, w), sum)),
    quote(dplyr::across(c(v, u), sum, .names = "{.col}_total"))
  )

  for (source in packing_sources) {
    condition <- expect_error(
      rlang::inject(summarize_with_margins(
        data,
        tot = !!source,
        sh = share_of_parent(tot),
        .grouping = rollup(group)
      )),
      "a named `across\\(\\)` packs its outputs"
    )
    expect_s3_class(condition, "marginplyr_error")
    expect_match(conditionMessage(condition), "Drop the `tot =` name")
    expect_false(grepl(
      "defined exactly once",
      conditionMessage(condition),
      fixed = TRUE
    ))
  }

  # The true positive the analysis must keep: two `across()` calls really do
  # define `v` twice.
  expect_error(
    summarize_with_margins(
      data,
      dplyr::across(v, sum),
      dplyr::across(v, mean),
      sh = share_of_parent(v),
      .grouping = rollup(group)
    ),
    "defined exactly once"
  )
})

test_that("lazy share planning recognizes expanded frame outputs", {
  remote <- dbplyr::tbl_lazy(
    data.frame(group = c("a", "b"), value = 1:2),
    con = dbplyr::simulate_dbi()
  )
  error <- expect_error(summarize_with_margins(
    remote,
    tibble::tibble(n = sum(value)),
    share = share_of_total(n),
    .grouping = rollup(group),
    .check_share_source = FALSE
  ))
  expect_s3_class(error, "marginplyr_error")
  expect_match(
    conditionMessage(error),
    "expanded from a data-frame-valued summary"
  )
})

test_that("share collisions use expanded frame output names", {
  data <- tibble::tibble(g = "a", x = 1L)
  error <- expect_error(summarize_with_margins(
    data,
    total = sum(x),
    data.frame(foo = data.frame(s = 99L)),
    s = share_of_total(total),
    .grouping = rollup(g)
  ), "Total-share output name `s` conflicts with an ordinary summary")
  expect_s3_class(error, "marginplyr_error")

  calls <- 0L
  frame <- function() {
    calls <<- calls + 1L
    tibble::tibble(s = 99L)
  }
  function_error <- expect_error(summarize_with_margins(
    data, total = sum(x), frame(),
    s = share_of_total(total), .grouping = rollup(g)
  ), "Total-share output name `s` conflicts with an ordinary summary")
  expect_s3_class(function_error, "marginplyr_error")
  # The first branch to bind the share's name refuses the frame's.
  expect_identical(calls, 1L)

  across_error <- expect_error(summarize_with_margins(
    data, total = sum(x),
    dplyr::across(x, ~ tibble::tibble(s = 99L), .unpack = "{inner}"),
    s = share_of_total(total), .grouping = rollup(g)
  ), "Total-share output name `s` conflicts with an ordinary summary")
  expect_s3_class(across_error, "marginplyr_error")

  later_across_error <- expect_error(summarize_with_margins(
    data, total = sum(x), s = share_of_total(total),
    dplyr::across(x, ~ tibble::tibble(s = 99L), .unpack = "{inner}"),
    .grouping = rollup(g)
  ), "Total-share output name `s` conflicts with an ordinary summary")
  expect_s3_class(later_across_error, "marginplyr_error")
})

test_that("omitted frame candidates do not block share outputs or sources", {
  data <- tibble::tibble(g = "a", x = 1L)
  expected <- dplyr::summarise(
    data, total = sum(x), tibble::tibble(s = NULL), s = 1,
    .by = g
  )
  actual <- summarize_with_margins(
    data, total = sum(x), tibble::tibble(s = NULL),
    s = share_of_total(total), .grouping = rollup(g)
  )
  expect_identical(names(actual), c("g", "total", "s"))
  expect_identical(actual[1L, names(expected)], expected)
  expect_identical(actual$s, c(1, 1))

  source <- summarize_with_margins(
    data, tibble::tibble(s = NULL), s = sum(x),
    ratio = share_of_total(s), .grouping = rollup(g)
  )
  expect_identical(source$s, c(1L, 1L))
  expect_identical(source$ratio, c(1, 1))

  source_data <- tibble::tibble(g = "a", x = 1L, s = 2L)
  source_expected <- dplyr::summarise(
    source_data, tibble::tibble(s = NULL), z = sum(s), .by = g
  )
  source_actual <- summarize_with_margins(
    source_data, tibble::tibble(s = NULL), z = sum(s),
    p = share_of_total(z), .grouping = rollup(g)
  )
  expect_identical(names(source_actual), c("g", "z", "p"))
  expect_identical(source_actual[1L, names(source_expected)], source_expected)
  expect_identical(source_actual$p, c(1, 1))

  expected_across <- dplyr::summarise(
    data, total = sum(x),
    dplyr::across(x, ~ tibble::tibble(kept = sum(.x)),
                  .names = "s", .unpack = TRUE),
    s = 1, .by = g
  )
  actual_across <- summarize_with_margins(
    data, total = sum(x),
    dplyr::across(x, ~ tibble::tibble(kept = sum(.x)),
                  .names = "s", .unpack = TRUE),
    s = share_of_total(total), .grouping = rollup(g)
  )
  expect_identical(actual_across[1L, names(expected_across)], expected_across)
})

test_that("internal share marker collisions reject dynamic outputs", {
  data <- tibble::tibble(g = "a", x = 1L)
  frame <- function() {
    stats::setNames(data.frame(99L), "..marginplyr_share_1")
  }
  before <- expect_error(summarize_with_margins(
    data, total = sum(x), frame(), s = share_of_total(total),
    .grouping = rollup(g)
  ), "conflicts with an internal share column")
  expect_s3_class(before, "marginplyr_error")

  after <- expect_error(summarize_with_margins(
    data, total = sum(x), s = share_of_total(total), frame(),
    .grouping = rollup(g)
  ), "conflicts with an internal share column")
  expect_s3_class(after, "marginplyr_error")

  across <- expect_error(summarize_with_margins(
    data, total = sum(x), s = share_of_total(total),
    dplyr::across(
      x, ~ tibble::tibble(..marginplyr_share_1 = 99L),
      .unpack = "{inner}"
    ),
    .grouping = rollup(g)
  ), "conflicts with an internal share column")
  expect_s3_class(across, "marginplyr_error")

  empty <- data[FALSE, ]
  expect_error(summarize_with_margins(
    empty, total = sum(x), frame(), s = share_of_total(total),
    .grouping = rollup(g)
  ), "conflicts with an internal share column")
  expect_error(summarize_with_margins(
    empty, total = sum(x), s = share_of_total(total), frame(),
    .grouping = rollup(g)
  ), "conflicts with an internal share column")
})

test_that("local share markers preserve order with reused input names", {
  data <- tibble::tibble(g = "a", x = 1L)
  frame_calls <- 0L
  frame <- function() {
    frame_calls <<- frame_calls + 1L
    data.frame(x = 99L)
  }
  before <- summarize_with_margins(
    data, total = sum(x), frame(), s = share_of_total(total),
    .grouping = rollup(g)
  )
  expect_identical(names(before), c("g", "total", "x", "s"))
  expect_identical(before$x, c(99L, 99L))
  expect_identical(before$s, c(1, 1))

  after <- summarize_with_margins(
    data, total = sum(x), s = share_of_total(total), frame(),
    .grouping = rollup(g)
  )
  expect_identical(names(after), c("g", "total", "s", "x"))
  expect_identical(after$x, c(99L, 99L))
  expect_identical(after$s, c(1, 1))
  expect_identical(frame_calls, 4L)

  multiple <- summarize_with_margins(
    data, total = sum(x), s = share_of_total(total), frame(),
    p = share_of_total(total), .grouping = rollup(g)
  )
  expect_identical(names(multiple), c("g", "total", "s", "x", "p"))
  expect_identical(multiple$x, c(99L, 99L))
  expect_identical(multiple$s, c(1, 1))
  expect_identical(multiple$p, c(1, 1))
  expect_identical(frame_calls, 6L)

  reused <- summarize_with_margins(
    data, total = sum(x), s = share_of_total(total),
    dplyr::across(x, identity), .grouping = rollup(g)
  )
  expect_identical(names(reused), c("g", "total", "s", "x"))
  expect_identical(reused$x, c(1L, 1L))
  expect_identical(reused$s, c(1, 1))
})

test_that("staged share markers become numeric placeholders before execution", {
  token <- new.env(parent = emptyenv())
  alias <- "..marginplyr_share_1"
  aliases <- stats::setNames(alias, "s")
  tokens <- stats::setNames(list(token), alias)
  staged <- new_margin_summary_stage(
    tibble::tibble(total = 1L, ..marginplyr_share_1 = list(token)),
    set_id_name = NULL
  )
  restored <- restore_local_share_names(staged, aliases, tokens)
  expect_identical(names(restored$result), c("total", "s"))
  expect_identical(restored$result$s, NA_real_)

  staged$result[[alias]] <- list(new.env(parent = emptyenv()))
  expect_error(
    restore_local_share_names(staged, aliases, tokens),
    "conflicts with an internal share column"
  )
})

test_that(paste0(
  "Parent shares support composite dimensions, fixed keys, ",
  "and duplicates"
), {
  data <- data.frame(
    year = c(2025L, 2025L, 2025L, 2026L),
    region = c("East", "East", "West", "East"),
    store = c("A", "B", "C", "A"),
    product = c("P1", "P2", "P1", "P1"),
    value = c(10, 30, 60, 5)
  )

  composite <- summarize_with_margins(
    data,
    total = sum(value),
    share = share_of_parent(total),
    .by = year,
    .grouping = rollup(grouping_set(region, store), product),
    .margin_label = NULL
  )

  expect_setequal(
    composite$share[composite$year == 2025L],
    c(1, 1, 1, 0.1, 0.3, 0.6, 1)
  )
  expect_true(all(composite$share[composite$year == 2026L] == 1))

  duplicated <- summarize_with_margins(
    data[data$year == 2025L, ],
    total = sum(value),
    share = share_of_parent(total),
    .grouping = rollup(region, region),
    .duplicates = "keep",
    .id = "set",
    .margin_label = NULL
  )

  expect_setequal(unique(duplicated$set), 1:3)
  expect_equal(
    duplicated$share[duplicated$set %in% c(1L, 2L)],
    c(0.4, 0.6, 0.4, 0.6)
  )
  expect_identical(duplicated$share[duplicated$set == 3L], 1)
})

test_that(paste0(
  "Parent-share values handle missing, zero, negative, ",
  "and empty summaries"
), {
  data <- data.frame(
    group = c("missing", "positive", "negative"),
    value = c(NA_real_, 2, -2)
  )

  result <- summarize_with_margins(
    data,
    total = if (all(is.na(value))) NA_real_ else sum(value, na.rm = TRUE),
    share = share_of_parent(total),
    .grouping = rollup(group),
    .margin_label = NULL
  )

  detail <- !is.na(result$group)
  expect_true(is.na(result$share[detail & result$group == "missing"]))
  expect_true(is.na(result$share[detail & result$group == "positive"]))
  expect_true(is.na(result$share[detail & result$group == "negative"]))
  expect_identical(result$share[is.na(result$group)], 1)

  unclamped <- summarize_with_margins(
    data.frame(group = c("large", "negative"), value = c(3, -1)),
    total = sum(value),
    share = share_of_parent(total),
    .grouping = rollup(group),
    .margin_label = NULL
  )
  detail <- !is.na(unclamped$group)
  expect_identical(unclamped$share[detail & unclamped$group == "large"], 1.5)
  expect_identical(
    unclamped$share[detail & unclamped$group == "negative"],
    -0.5
  )

  empty <- data.frame(group = character(), value = double())
  root <- summarize_with_margins(
    empty,
    total = sum(value),
    share = share_of_parent(total),
    .grouping = rollup(group),
    .margin_label = NULL
  )
  partitioned <- summarize_with_margins(
    empty,
    total = sum(value),
    share = share_of_parent(total),
    .by = group,
    .grouping = rollup(value),
    .margin_label = NULL
  )

  expect_identical(root$share, 1)
  expect_identical(partitioned$share, double())
})

test_that("local NaN Parent-share numerators normalize to NA_real_", {
  result <- summarize_with_margins(
    data.frame(group = c("a", "b")),
    total = if (dplyr::n() == 1L) NaN else 2,
    share = share_of_parent(total),
    .grouping = rollup(group),
    .margin_label = NULL
  )

  detail <- result$share[!is.na(result$group)]
  expect_identical(detail, c(NA_real_, NA_real_))
})

test_that(paste0(
  "Parent matching ignores display labels and preserves ",
  "expression order"
), {
  data <- data.frame(
    fixed = c(NA_character_, NA_character_),
    group = c("Total", "x"),
    value = c(1, 3)
  )

  result <- summarize_with_margins(
    data,
    total = sum(value),
    share = share_of_parent(total),
    n = dplyr::n(),
    .by = fixed,
    .grouping = rollup(group),
    .check_margin_label = FALSE
  )

  expect_identical(
    names(result),
    c("fixed", "group", "total", "share", "n")
  )
  expect_setequal(result$share[result$group == "Total"], c(0.25, 1))
})

test_that("share_of_parent reports its required context", {
  data <- data.frame(group = "x", value = 1)

  context_error <- expect_error(
    share_of_parent(value),
    "only be used inside `summarize_with_margins\\(\\)`"
  )
  expect_s3_class(context_error, "marginplyr_error")
  expect_identical(
    rlang::call_name(conditionCall(context_error)),
    "share_of_parent"
  )
  expect_error(
    dplyr::summarise(data, share = share_of_parent(value)),
    "following `dplyr::mutate\\(\\)`"
  )
  expect_error(
    dplyr::mutate(data, share = share_of_parent(value)),
    "following `dplyr::mutate\\(\\)`"
  )
})

test_that("Parent shares require one pure rollup", {
  data <- data.frame(a = "x", b = "y", value = 1)
  unsupported <- list(
    grouping_set(a),
    grouping_sets(grouping_set(a), grouping_set()),
    cube(a),
    grouping_spec(rollup(a), rollup(b))
  )

  for (spec in unsupported) {
    error <- expect_error(
      summarize_with_margins(
        data,
        total = sum(value),
        share = share_of_parent(total),
        .grouping = spec
      ),
      "requires `.grouping` to be one pure `rollup\\(\\)`"
    )
    expect_s3_class(error, "marginplyr_error")
  }
})

# A kind is one name, and what the value carrying it was labelled with is no
# part of that name. Such a specification compiled as a rollup and was refused
# by the Parent share as though it were not one (#317), which is why the
# accepted half compares against the plain `rollup()` result rather than
# asserting that the call returns: a Parent share that compiled against the
# wrong sets would return too.
#
# Both shapes reach the kind field. A name always did; a class reaches it
# because #289 stopped a class on a kind being a reason to refuse the
# specification. The refused half is over the same two shapes, because a
# comparison that stopped discriminating passes the accepted half alone.
#
# Asserted through `share_of_parent()` rather than through `plan$kind`, because
# the field is internal and the refusal is what a caller sees.
test_that("a rollup kind is one whatever attribute it carries", {
  data <- data.frame(a = c("x", "x", "y"), b = c("p", "q", "p"), value = 1:3)
  decorated <- function(kind) {
    list(
      named = c(nm = kind),
      classed = structure(kind, class = "decorated_grouping_kind")
    )
  }
  share <- function(spec) {
    summarize_with_margins(
      data,
      total = sum(value),
      share = share_of_parent(total),
      .grouping = spec
    )
  }
  spec <- function(kind) {
    new_grouping_spec(kind, list(rlang::quo(a), rlang::quo(b)))
  }

  expected <- share(rollup(a, b))
  for (kind in decorated("rollup")) {
    expect_equal(share(spec(kind)), expected)
  }

  for (kind in decorated("cube")) {
    error <- expect_error(
      share(spec(kind)),
      "requires `.grouping` to be one pure `rollup\\(\\)`"
    )
    expect_s3_class(error, "marginplyr_error")
  }
})

test_that("direct Parent-share syntax and dependency errors are targeted", {
  data <- data.frame(group = c("x", "y"), value = 1:2)

  expect_error(
    summarize_with_margins(
      data,
      sum(value),
      share_of_parent(`sum(value)`),
      .grouping = rollup(group)
    ),
    "must have an explicit output name"
  )
  syntax_error <- expect_error(
    summarize_with_margins(
      data,
      total = sum(value),
      share = share_of_parent(sum(value)),
      .grouping = rollup(group)
    ),
    "requires exactly one bare name"
  )
  expect_s3_class(syntax_error, "marginplyr_error")
  expect_identical(
    rlang::call_name(conditionCall(syntax_error)),
    "summarize_with_margins"
  )
  invalid_arguments <- list(
    quote(share_of_parent("total")),
    quote(share_of_parent(total, value))
  )
  for (argument in invalid_arguments) {
    expect_error(
      rlang::inject(summarize_with_margins(
        data,
        total = sum(value),
        share = !!argument,
        .grouping = rollup(group)
      )),
      "requires exactly one bare name"
    )
  }
  expect_error(
    summarize_with_margins(
      data,
      share = share_of_parent(total),
      total = sum(value),
      .grouping = rollup(group)
    ),
    "forward reference"
  )
  # jarl-ignore duplicated_arguments: The collision is the failure under test.
  expect_error(
    summarize_with_margins(
      data,
      total = sum(value),
      total = mean(value),
      share = share_of_parent(total),
      .grouping = rollup(group)
    ),
    "defined exactly once"
  )
  expect_error(
    summarize_with_margins(
      data,
      first = sum(value),
      total = first + 1,
      share = share_of_parent(total),
      .grouping = rollup(group)
    ),
    "depends on earlier summary alias `first`"
  )
  expect_error(
    summarize_with_margins(
      data,
      base::data.frame(total = sum(value)),
      share = share_of_parent(total),
      .grouping = rollup(group)
    ),
    "data-frame-valued summary"
  )
  expect_error(
    summarize_with_margins(
      data,
      total = sum(value),
      share = share_of_parent(total),
      derived = share * 100,
      .grouping = rollup(group)
    ),
    "Ordinary summaries cannot use an earlier Parent share"
  )
  expect_error(
    summarize_with_margins(
      data,
      total = sum(value),
      share = 100 * share_of_parent(total),
      .grouping = rollup(group)
    ),
    "complete right-hand side"
  )
  expect_error(
    summarize_with_margins(
      data,
      total = sum(value),
      first_share = share_of_parent(total),
      second_share = share_of_parent(first_share),
      .grouping = rollup(group)
    ),
    "cannot use Parent share `first_share`"
  )
})

test_that("Parent-share outputs reject every static collision", {
  data <- data.frame(group = c("x", "y"), value = 1:2)
  # jarl-ignore duplicated_arguments: The list holds collision fixtures.
  calls <- list(
    quote(summarize_with_margins(
      data,
      total = sum(value),
      group = share_of_parent(total),
      .grouping = rollup(group)
    )),
    quote(summarize_with_margins(
      data,
      total = sum(value),
      total = share_of_parent(total),
      .grouping = rollup(group)
    )),
    quote(summarize_with_margins(
      data,
      total = sum(value),
      set = share_of_parent(total),
      .grouping = rollup(group),
      .id = "set"
    )),
    quote(summarize_with_margins(
      data,
      total = sum(value),
      share = share_of_parent(total),
      share = share_of_parent(total),
      .grouping = rollup(group)
    ))
  )

  for (call in calls) {
    expect_error(eval(call), "Parent-share output name .* conflicts")
  }
})

test_that("Parent-share across accepts name-based tidyselect", {
  data <- data.frame(
    group = c("x", "y"),
    x = c(1, 3),
    y = c(2, 2),
    z = c(4, 4)
  )
  selections <- list(
    quote(c(alpha, beta)),
    quote(alpha:gamma),
    quote(alpha | gamma),
    quote(-beta),
    quote(all_of(c("alpha", "gamma"))),
    quote(any_of(c("alpha", "unknown"))),
    quote(everything()),
    quote(starts_with("g"))
  )
  expected <- list(
    c("alpha_share", "beta_share"),
    c("alpha_share", "beta_share", "gamma_share"),
    c("alpha_share", "gamma_share"),
    c("alpha_share", "gamma_share"),
    c("alpha_share", "gamma_share"),
    "alpha_share",
    c("alpha_share", "beta_share", "gamma_share"),
    "gamma_share"
  )

  for (i in seq_along(selections)) {
    result <- rlang::inject(summarize_with_margins(
      data,
      alpha = sum(x),
      beta = sum(y),
      gamma = sum(z),
      dplyr::across(
        !!selections[[i]],
        share_of_parent,
        .names = "{.col}_share"
      ),
      .grouping = rollup(group)
    ))
    expect_true(all(expected[[i]] %in% names(result)))
  }

  qualified <- summarize_with_margins(
    data,
    alpha = sum(x),
    dplyr::across(
      alpha,
      marginplyr::share_of_parent,
      .names = "{.col}_share"
    ),
    .grouping = rollup(group)
  )
  expect_true("alpha_share" %in% names(qualified))

  empty_selection <- summarize_with_margins(
    data,
    alpha = sum(x),
    dplyr::across(
      any_of("unknown"),
      share_of_parent,
      .names = "{.col}_share"
    ),
    .grouping = rollup(group)
  )
  expect_identical(names(empty_selection), c("group", "alpha"))
})

test_that("Parent-share across rejects non-name contracts", {
  data <- data.frame(group = c("x", "y"), value = 1:2)
  base_call <- function(expr) {
    rlang::inject(summarize_with_margins(
      data,
      total = sum(value),
      !!expr,
      .grouping = rollup(group)
    ))
  }

  expect_error(
    base_call(quote(dplyr::across(
      total,
      share_of_parent
    ))),
    "requires an explicit `.names`"
  )
  expect_error(
    base_call(quote(dplyr::across(
      where(is.numeric),
      share_of_parent,
      .names = "{.col}_share"
    ))),
    "only supports name-based tidyselect"
  )
  expect_error(
    base_call(quote(dplyr::across(
      value,
      share_of_parent,
      .names = "{.col}_share"
    ))),
    "Select only eligible preceding ordinary summaries"
  )
  invalid_fns <- list(
    quote(\(x) share_of_parent(x)),
    quote(~share_of_parent(.x)),
    quote(list(share_of_parent))
  )
  for (fn in invalid_fns) {
    expect_error(
      base_call(rlang::expr(dplyr::across(
        total,
        !!fn,
        .names = "{.col}_share"
      ))),
      "`.fns` must be `share_of_parent`"
    )
  }
  expect_error(
    base_call(quote(dplyr::across(
      total,
      share_of_parent,
      na.rm = TRUE,
      .names = "{.col}_share"
    ))),
    "does not accept additional function arguments"
  )
  expect_error(
    base_call(quote(dplyr::across(
      total,
      share_of_parent,
      .names = "{.col}_share",
      .unpack = TRUE
    ))),
    "requires `.unpack = FALSE`"
  )
})

test_that("Parent-share sources are numeric scalar summaries", {
  data <- data.frame(group = c("x", "y"), value = 1:2)

  cardinality_error <- expect_error(
    summarize_with_margins(
      data,
      total = c(min(value), max(value)),
      share = share_of_parent(total),
      .grouping = rollup(group)
    ),
    "exactly one value per grouping row"
  )
  expect_s3_class(
    cardinality_error,
    "marginplyr_share_cardinality_error"
  )
  expect_s3_class(cardinality_error, "marginplyr_error")
  expect_identical(cardinality_error$share_output, "share")
  expect_identical(cardinality_error$source_summary, "total")
  expect_identical(
    rlang::call_name(conditionCall(cardinality_error)),
    "summarize_with_margins"
  )
  expect_match(conditionMessage(cardinality_error), "Parent share `share`")
  expect_match(conditionMessage(cardinality_error), "source summary `total`")
  # Targeted snapshot: guards this diagnostic against silent rewording. The
  # assertions above carry the contract; the snapshot carries neither the
  # punctuation nor the wrapping as a promise, and is regenerated whenever the
  # wording is deliberately improved.
  expect_snapshot(conditionMessage(cardinality_error))
  expect_error(
    suppressWarnings(summarize_with_margins(
      data,
      total = numeric(),
      share = share_of_parent(total),
      .grouping = rollup(group)
    )),
    "exactly one value per grouping row"
  )
  type_error <- expect_error(
    summarize_with_margins(
      data,
      total = any(value > 0),
      share = share_of_parent(total),
      .grouping = rollup(group)
    ),
    "plain integer or double scalar"
  )
  expect_s3_class(type_error, "marginplyr_error")
  expect_identical(
    rlang::call_name(conditionCall(type_error)),
    "summarize_with_margins"
  )
  expect_identical(type_error$share_output, "share")
  expect_identical(type_error$source_summary, "total")
  expect_match(conditionMessage(type_error), "Parent share `share`")
  expect_match(conditionMessage(type_error), "source summary `total`")
  expect_error(
    summarize_with_margins(
      data,
      total = paste(value, collapse = ""),
      share = share_of_parent(total),
      .grouping = rollup(group)
    ),
    "plain integer or double scalar"
  )
})

test_that("the sampled eligible-type check raises the shared diagnostic", {
  data <- data.frame(group = c("x", "y"), value = 1:2)
  requests <- list(list(
    outputs = "share",
    sources = "total",
    kind = "parent"
  ))

  wrapped_error <- expect_error(
    summarize_with_margins(
      data,
      total = any(value > 0),
      share = share_of_parent(total),
      .grouping = rollup(group)
    ),
    "plain integer or double scalar"
  )

  # Every backend checks its sampled source types, so the same diagnostic has a
  # second raising site. It is called directly here because the wrapped summary
  # check reaches every ineligible type first from a public call, and a second
  # copy of the message is exactly what drifted before.
  sampled_error <- expect_error(
    check_share_source_types(
      data.frame(group = "x", total = TRUE),
      requests = requests,
      call = rlang::call2("summarize_with_margins")
    ),
    "plain integer or double scalar"
  )

  expect_identical(
    conditionMessage(sampled_error),
    conditionMessage(wrapped_error)
  )
  expect_s3_class(sampled_error, "marginplyr_error")
  expect_identical(sampled_error$share_output, "share")
  expect_identical(sampled_error$source_summary, "total")
  expect_identical(
    rlang::call_name(conditionCall(sampled_error)),
    "summarize_with_margins"
  )

  # A source the backend could not sample is not a source it disproved.
  expect_null(check_share_source_types(
    list(other = "x"),
    requests = requests,
    call = rlang::call2("summarize_with_margins")
  ))
})

test_that("cardinality errors identify the affected Parent-share request", {
  data <- data.frame(group = c("x", "y"), value = 1:2)

  error <- expect_error(
    summarize_with_margins(
      data,
      good = sum(value),
      bad = c(min(value), max(value)),
      good_share = share_of_parent(good),
      bad_share = share_of_parent(bad),
      .grouping = rollup(group)
    ),
    "exactly one value per grouping row"
  )

  expect_match(conditionMessage(error), "Parent share `bad_share`")
  expect_match(conditionMessage(error), "source summary `bad`")
  expect_s3_class(error, "marginplyr_share_cardinality_error")
  expect_identical(error$share_output, "bad_share")
  expect_identical(error$source_summary, "bad")

  across_error <- expect_error(
    summarize_with_margins(
      data,
      dplyr::across(
        value,
        ~c(min(.x), max(.x)),
        .names = "total"
      ),
      share = share_of_parent(total),
      .grouping = rollup(group)
    ),
    "exactly one value per grouping row"
  )
  expect_s3_class(
    across_error,
    "marginplyr_share_cardinality_error"
  )
  expect_identical(across_error$share_output, "share")
  expect_identical(across_error$source_summary, "total")

  shifted_error <- expect_error(
    summarize_with_margins(
      data,
      first = sum(value),
      second = mean(value),
      dplyr::across(
        c(first, second),
        share_of_parent,
        .names = "{.col}_share"
      ),
      bad = c(min(value), max(value)),
      bad_share = share_of_parent(bad),
      .grouping = rollup(group)
    ),
    "exactly one value per grouping row"
  )
  expect_s3_class(
    shifted_error,
    "marginplyr_share_cardinality_error"
  )
  expect_identical(shifted_error$share_output, "bad_share")
  expect_identical(shifted_error$source_summary, "bad")
})

test_that("Parent-share execution preserves user-expression conditions", {
  data <- data.frame(group = c("x", "y"), value = 1:2)
  user_summary <- function(x) {
    rlang::abort(
      "Can't recycle this user-defined result.",
      class = "marginplyr_test_user_error",
      provenance = "user summary"
    )
  }

  baseline <- expect_error(
    dplyr::summarise(data, total = user_summary(value))
  )
  error <- expect_error(
    summarize_with_margins(
      data,
      total = user_summary(value),
      share = share_of_parent(total),
      .grouping = rollup(group)
    )
  )

  expect_identical(class(error), class(baseline))
  expect_identical(class(error$parent), class(baseline$parent))
  expect_identical(error$parent$provenance, "user summary")
  expect_identical(
    rlang::call_name(conditionCall(error$parent)),
    "user_summary"
  )
  expect_false(inherits(error, "marginplyr_error"))

  callless_summary <- function(x) {
    stop("Can't recycle this base error.", call. = FALSE)
  }
  callless_baseline <- expect_error(
    dplyr::summarise(data, total = callless_summary(value))
  )
  callless_error <- expect_error(
    summarize_with_margins(
      data,
      total = callless_summary(value),
      share = share_of_parent(total),
      .grouping = rollup(group)
    )
  )
  expect_identical(class(callless_error), class(callless_baseline))
  expect_identical(
    class(callless_error$parent),
    class(callless_baseline$parent)
  )
  expect_identical(
    conditionCall(callless_error$parent),
    conditionCall(callless_baseline$parent)
  )

  callless_grouping <- function() {
    stop("User grouping failed.", call. = FALSE)
  }
  grouping_error <- expect_error(
    summarize_with_margins(
      data,
      total = sum(value),
      share = share_of_parent(total),
      .grouping = callless_grouping()
    )
  )
  expect_null(conditionCall(grouping_error))
  expect_false(inherits(grouping_error, "marginplyr_error"))
})

test_that(paste0(
  "Parent matching handles missing variable keys and ",
  "same-name summaries"
), {
  data <- data.frame(
    region = c(NA_character_, NA_character_, "East"),
    store = c("A", "B", "C"),
    value = c(1, 3, 6)
  )

  result <- summarize_with_margins(
    data,
    value = sum(value),
    share = share_of_parent(value),
    .grouping = rollup(region, store),
    .margin_label = NULL
  )
  missing_region_detail <- !is.na(result$store) & is.na(result$region)

  expect_setequal(result$share[missing_region_detail], c(0.25, 0.75))
  expect_false(any(vapply(result, is.list, logical(1))))

  alias_result <- summarise_with_margins(
    data,
    value = sum(value),
    share = marginplyr::share_of_parent(value),
    .grouping = rollup(region),
    .margin_label = NULL
  )
  expect_type(alias_result$share, "double")
})

test_that(paste0(
  "Parent-share root and denominator missing values follow ",
  "the contract"
), {
  all_missing <- data.frame(group = c("x", "y"), value = c(NA_real_, NA_real_))
  result <- summarize_with_margins(
    all_missing,
    total = mean(value),
    share = share_of_parent(total),
    .grouping = rollup(group),
    .margin_label = NULL
  )

  expect_true(all(is.na(result$share[!is.na(result$group)])))
  expect_identical(result$share[is.na(result$group)], 1)
})

test_that("Parent-share across validates generated names and unpacking", {
  data <- data.frame(group = c("x", "y"), x = 1:2, y = 3:4)

  allowed <- summarize_with_margins(
    data,
    x_total = sum(x),
    dplyr::across(
      x_total,
      share_of_parent,
      .names = "{.col}_share",
      .unpack = FALSE
    ),
    .grouping = rollup(group)
  )
  expect_true("x_total_share" %in% names(allowed))

  collision_calls <- list(
    quote(summarize_with_margins(
      data,
      x_total = sum(x),
      y_total = sum(y),
      dplyr::across(
        c(x_total, y_total),
        share_of_parent,
        .names = "share"
      ),
      .grouping = rollup(group)
    )),
    quote(summarize_with_margins(
      data,
      x_total = sum(x),
      dplyr::across(
        x_total,
        share_of_parent,
        .names = "{.col}"
      ),
      .grouping = rollup(group)
    )),
    quote(summarize_with_margins(
      data,
      x_total = sum(x),
      dplyr::across(
        x_total,
        share_of_parent,
        .names = "group"
      ),
      .grouping = rollup(group)
    )),
    quote(summarize_with_margins(
      data,
      x_total = sum(x),
      dplyr::across(
        x_total,
        share_of_parent,
        .names = "set"
      ),
      .grouping = rollup(group),
      .id = "set"
    ))
  )
  messages <- c(
    "output names must be unique",
    "output name .* conflicts",
    "output name .* conflicts",
    "output name .* conflicts"
  )

  for (i in seq_along(collision_calls)) {
    expect_error(eval(collision_calls[[i]]), messages[[i]])
  }
  expect_error(
    summarize_with_margins(
      data,
      x_total = sum(x),
      dplyr::across(
        x_total,
        share_of_parent,
        .names = ""
      ),
      .grouping = rollup(group)
    ),
    "output names must not be empty"
  )
})

test_that("Parent-share across cannot select keys or earlier Parent shares", {
  data <- data.frame(group = c("x", "y"), value = 1:2)

  expect_error(
    summarize_with_margins(
      data,
      total = sum(value),
      dplyr::across(
        group,
        share_of_parent,
        .names = "{.col}_share"
      ),
      .grouping = rollup(group)
    ),
    "Select only eligible preceding ordinary summaries"
  )
  expect_error(
    summarize_with_margins(
      data,
      total = sum(value),
      direct_share = share_of_parent(total),
      dplyr::across(
        direct_share,
        share_of_parent,
        .names = "{.col}_copy"
      ),
      .grouping = rollup(group)
    ),
    "Select only eligible preceding ordinary summaries"
  )
})

test_that("semantic and nonnumeric classes are not Parent-share sources", {
  data <- data.frame(group = c("x", "y"))
  sources <- list(
    Date = as.Date("2026-01-01"),
    POSIXct = as.POSIXct("2026-01-01", tz = "UTC"),
    difftime = as.difftime(1, units = "days"),
    factor = factor("x"),
    list = list(1)
  )

  for (source_type in names(sources)) {
    source <- sources[[source_type]]
    error <- expect_error(summarize_with_margins(
      data,
      total = .env$source,
      share = share_of_parent(total),
      .grouping = rollup(group)
    ))
    expect_s3_class(error, "marginplyr_error")
    expect_match(
      conditionMessage(error),
      paste0("Detected type ", source_type)
    )
  }
})

test_that("Parent dependencies distinguish data-mask and environment lookups", {
  data <- data.frame(group = c("x", "y"), value = 1:2)

  expect_error(
    summarize_with_margins(
      data,
      first = sum(value),
      total = .data[["first"]] + 1,
      share = share_of_parent(total),
      .grouping = rollup(group)
    ),
    "depends on earlier summary alias `first`"
  )
  expect_error(
    summarize_with_margins(
      data,
      total = sum(value),
      share = share_of_parent(total),
      derived = .data[["share"]] * 100,
      .grouping = rollup(group)
    ),
    "Ordinary summaries cannot use an earlier Parent share"
  )

  first <- 10
  allowed <- summarize_with_margins(
    data,
    first = sum(value),
    total = sum(value) + .env$first,
    share = share_of_parent(total),
    .grouping = rollup(group)
  )
  expect_type(allowed$share, "double")

  lookup_env <- rlang::env(first = 10)
  external <- summarize_with_margins(
    data,
    first = sum(value),
    total = sum(value) + base::get("first", envir = lookup_env),
    share = share_of_parent(total),
    .grouping = rollup(group)
  )
  expect_type(external$share, "double")
})

test_that("a dtplyr source that names an earlier summary is refused", {
  skip_if_suggest_absent("dtplyr")
  step <- dtplyr::lazy_dt(data.frame(g = c("a", "a", "b"), v = c(1, 2, 4)))
  # dtplyr reads this one and not the earlier summary (#2181).
  w <- 5
  plain <- dplyr::collect(summarize_with_margins(
    step, w = sum(v), dplyr::across(v, \(x) sum(x) + w), .by = g
  ))
  expect_identical(plain$v, c(8, 9))
  expect_error(
    summarize_with_margins(
      step, w = sum(v), dplyr::across(v, \(x) sum(x) + w),
      p = share_of_total(v), .by = g
    ),
    "depends on earlier summary alias `w`", class = "marginplyr_error"
  )
})

test_that("Parent dependencies detect get indirection through the data mask", {
  data <- data.frame(group = c("x", "y"), value = 1:2)

  expect_error(
    summarize_with_margins(
      data,
      first = sum(value),
      total = get("first") + 1,
      share = share_of_parent(total),
      .grouping = rollup(group)
    ),
    "depends on earlier summary alias `first`"
  )
  expect_error(
    summarize_with_margins(
      data,
      total = sum(value),
      share = share_of_parent(total),
      derived = get("share") * 100,
      .grouping = rollup(group)
    ),
    "Ordinary summaries cannot use an earlier Parent share"
  )
})

test_that("Parent-share everything selects only eligible summaries", {
  data <- data.frame(group = c("x", "y"), value = 1:2)

  result <- summarize_with_margins(
    data,
    base::data.frame(hidden = sum(value)),
    total = sum(value),
    dplyr::across(
      everything(),
      share_of_parent,
      .names = "{.col}_share"
    ),
    .grouping = rollup(group)
  )

  expect_true("total_share" %in% names(result))
  expect_false("hidden_share" %in% names(result))
  expect_error(
    summarize_with_margins(
      data,
      base::data.frame(hidden = sum(value)),
      dplyr::across(
        hidden,
        share_of_parent,
        .names = "{.col}_share"
      ),
      .grouping = rollup(group)
    ),
    "Select only eligible preceding ordinary summaries"
  )
})

test_that("Parent-share across does not infer bare predicate symbols", {
  data <- data.frame(group = c("x", "y"), value = 1:2)

  error <- expect_error(
    summarize_with_margins(
      data,
      total = sum(value),
      dplyr::across(
        is.numeric,
        share_of_parent,
        .names = "{.col}_share"
      ),
      .grouping = rollup(group)
    ),
    "unknown summary `is.numeric`"
  )
  expect_false(grepl("predicate", conditionMessage(error), fixed = TRUE))
})

test_that("Parent-share across classifies source-name failures", {
  data <- data.frame(group = c("x", "y"), value = 1:2)

  # jarl-ignore duplicated_arguments: The collision is the failure under test.
  duplicate_error <- expect_error(
    summarize_with_margins(
      data,
      total = sum(value),
      total = mean(value),
      dplyr::across(
        total,
        share_of_parent,
        .names = "{.col}_share"
      ),
      .grouping = rollup(group)
    ),
    "summary `total` was defined more than once"
  )
  expect_s3_class(duplicate_error, "marginplyr_error")

  unavailable_error <- expect_error(
    summarize_with_margins(
      data,
      base::data.frame(hidden = sum(value)),
      dplyr::across(
        hidden,
        share_of_parent,
        .names = "{.col}_share"
      ),
      .grouping = rollup(group)
    ),
    "summary `hidden` is not available"
  )
  expect_s3_class(unavailable_error, "marginplyr_error")

  unknown_error <- expect_error(
    summarize_with_margins(
      data,
      total = sum(value),
      dplyr::across(
        missing,
        share_of_parent,
        .names = "{.col}_share"
      ),
      .grouping = rollup(group)
    ),
    "unknown summary `missing`"
  )
  expect_s3_class(unknown_error, "marginplyr_error")

  predicate_error <- expect_error(
    summarize_with_margins(
      data,
      total = sum(value),
      dplyr::across(
        dplyr::where(is.numeric),
        share_of_parent,
        .names = "{.col}_share"
      ),
      .grouping = rollup(group)
    ),
    "only supports name-based tidyselect"
  )
  expect_s3_class(predicate_error, "marginplyr_error")

  # See the note on the cardinality snapshot: targeted regression protection,
  # not a byte-for-byte public contract.
  expect_snapshot(conditionMessage(duplicate_error))
  expect_snapshot(conditionMessage(unavailable_error))
  expect_snapshot(conditionMessage(unknown_error))
  expect_snapshot(conditionMessage(predicate_error))
})

test_that("caller function symbols are not inferred to be predicates", {
  data <- data.frame(group = c("x", "y"), value = 1:2)
  caller_selection <- function(x) is.numeric(x)

  error <- expect_error(
    summarize_with_margins(
      data,
      total = sum(value),
      dplyr::across(
        caller_selection,
        share_of_parent,
        .names = "{.col}_share"
      ),
      .grouping = rollup(group)
    ),
    "unknown summary `caller_selection`"
  )

  expect_s3_class(error, "marginplyr_error")
  expect_false(grepl("predicate", conditionMessage(error), fixed = TRUE))
})

test_that("share sources do not inherit sibling selected-column dependencies", {
  data <- data.frame(g = c("a", "b"), x = c(1, 3))

  for (helper in c("share_of_parent", "share_of_total")) {
    result <- summarize_with_margins(
      data,
      prior = sum(x),
      dplyr::across(c(x, prior), sum, .names = "tot_{.col}"),
      direct = !!rlang::call2(helper, quote(tot_x)),
      dplyr::across(tot_x, !!rlang::sym(helper), .names = "{.col}_share"),
      .grouping = rollup(g)
    ) |>
      dplyr::arrange(tot_x)

    expect_identical(result$tot_x, c(1, 3, 4))
    expect_identical(result$direct, c(0.25, 0.75, 1))
    expect_identical(result$tot_x_share, c(0.25, 0.75, 1))
  }
})

test_that("share sources do not inherit sibling function dependencies", {
  data <- data.frame(g = c("a", "b"), x = c(1, 3))

  for (helper in c("share_of_parent", "share_of_total")) {
    result <- summarize_with_margins(
      data,
      prior = sum(x),
      dplyr::across(
        x,
        list(alias = ~sum(.x) + prior, plain = sum),
        .names = "{.col}_{.fn}"
      ),
      direct = !!rlang::call2(helper, quote(x_plain)),
      dplyr::across(x_plain, !!rlang::sym(helper), .names = "{.col}_share"),
      .grouping = rollup(g)
    ) |>
      dplyr::arrange(x_plain)

    expect_identical(result$x_plain, c(1, 3, 4))
    expect_identical(result$direct, c(0.25, 0.75, 1))
    expect_identical(result$x_plain_share, c(0.25, 0.75, 1))
  }
})

test_that("runtime alias checks follow each across function output", {
  data <- data.frame(g = c("a", "b"), x = c(1, 3))

  for (helper in c("share_of_parent", "share_of_total")) {
    summarize <- function(source) {
      summarize_with_margins(
        data,
        tibble::tibble(prior = sum(x)),
        dplyr::across(
          x,
          list(alias = ~sum(.x) + prior, plain = sum),
          .names = "{.col}_{.fn}"
        ),
        fraction = !!rlang::call2(helper, rlang::sym(source)),
        .grouping = rollup(g)
      )
    }
    result <- summarize("x_plain") |>
      dplyr::arrange(x_plain)
    expect_identical(result$x_plain, c(1, 3, 4))
    expect_identical(result$fraction, c(0.25, 0.75, 1))
    error <- expect_error(
      summarize("x_alias"), "depends on earlier summary alias `prior`"
    )
    expect_s3_class(error, "marginplyr_error")
  }
})

# A column an earlier unnamed frame summary produces is an earlier alias, so a
# source reading it is refused as the named twin is (#1774). The produced names
# decide, not the constructor's argument names.
for (input_kind in c("data.frame", "tibble", "data.table")) {
  label <- "a source reading a frame summary column is refused on"
  test_that(paste(label, input_kind), {
    if (input_kind == "data.table") skip_if_suggest_absent("data.table")
    data <- data.frame(g = c("a", "a", "b"), x = c(1, 2, 5), y = c(10, 20, 30))
    data <- switch(input_kind,
      tibble = tibble::as_tibble(data),
      data.table = data.table::as.data.table(data), data
    )
    frame_prior <- function(v) data.frame(prior = sum(v))
    flag <- TRUE
    spelling <- function(frame, read, dependency) {
      list(frame = frame, read = read, dependency = dependency)
    }
    spellings <- list(
      spelling(quote(tibble::tibble(prior = sum(y))), quote(sum(x) + prior),
               "prior"),
      spelling(quote(data.frame(prior = sum(y))), quote(sum(x) + prior),
               "prior"),
      spelling(quote(frame_prior(y)), quote(sum(x) + prior), "prior"),
      spelling(quote(tibble::tibble(prior = sum(y))),
               quote(sum(x) + .data$prior), "prior"),
      spelling(quote(dplyr::across(y, frame_prior, .unpack = TRUE)),
               quote(sum(x) + y_prior), "y_prior"),
      spelling(quote(dplyr::across(y, frame_prior, .unpack = flag)),
               quote(sum(x) + y_prior), "y_prior"),
      spelling(quote(tibble::tibble(y = max(y))), quote(sum(x) + sum(y)), "y")
    )
    for (helper in c("share_of_parent", "share_of_total")) {
      for (case in spellings) {
        error <- rlang::catch_cnd(
          summarize_with_margins(
            data, !!case$frame, value = !!case$read,
            fraction = !!rlang::call2(helper, quote(value)),
            .grouping = rollup(g)
          ),
          classes = "marginplyr_error"
        )
        expect_s3_class(error, "marginplyr_error")
        expected <- paste0(
          "depends on earlier summary alias `", case$dependency, "`"
        )
        expect_match(conditionMessage(error), expected, fixed = TRUE)
        expect_identical(
          rlang::call_name(conditionCall(error)), "summarize_with_margins"
        )
      }
    }

    # A frame written after the source, one no share source reads, and one
    # read only by a summary that is no source are unchanged.
    after <- summarize_with_margins(
      data, value = sum(x), tibble::tibble(prior = sum(y)),
      fraction = share_of_total(value), .grouping = rollup(g)
    )
    expect_identical(after$fraction, c(3, 5, 8) / 8)
    unread <- summarize_with_margins(
      data, tibble::tibble(prior = sum(y)), value = sum(x),
      fraction = share_of_total(value), .grouping = rollup(g)
    )
    expect_identical(unread$prior, c(30, 30, 60))
    expect_identical(unread$fraction, c(3, 5, 8) / 8)
    other <- summarize_with_margins(
      data, tibble::tibble(prior = sum(y)), value = sum(x),
      shifted = sum(x) + prior, fraction = share_of_total(value),
      .grouping = rollup(g)
    )
    expect_identical(other$shifted, c(33, 35, 68))
  })
}

test_that("dependent across siblings remain ineligible for shares", {
  data <- data.frame(g = c("a", "b"), x = c(1, 3))
  sources <- list(
    quote(dplyr::across(c(x, prior), sum, .names = "tot_{.col}")),
    quote(dplyr::across(
      x,
      list(alias = ~sum(.x) + prior, plain = sum),
      .names = "{.col}_{.fn}"
    ))
  )
  dependent <- c("tot_prior", "x_alias")

  for (helper in c("share_of_parent", "share_of_total")) {
    for (i in seq_along(sources)) {
      requests <- list(
        direct = list(fraction = rlang::call2(
          helper, rlang::sym(dependent[[i]])
        )),
        across = list(rlang::expr(dplyr::across(
          !!rlang::sym(dependent[[i]]), !!rlang::sym(helper),
          .names = "{.col}_share"
        )))
      )
      for (request_kind in names(requests)) {
        message <- if (request_kind == "direct") {
          "depends on earlier summary alias `prior`"
        } else {
          "not available as a unique, preceding, self-contained"
        }
        error <- expect_error(
          summarize_with_margins(
            data, prior = sum(x), !!sources[[i]],
            !!!requests[[request_kind]],
            .grouping = rollup(g)
          ),
          message
        )
        expect_s3_class(error, "marginplyr_error")
      }
    }
  }
})

test_that("across sources cannot hide earlier summary-alias dependencies", {
  data <- data.frame(group = c("x", "y"), value = 1:2)

  expect_error(
    summarize_with_margins(
      data,
      value = sum(value),
      dplyr::across(
        all_of("value"),
        sum,
        .names = "{.col}_again"
      ),
      share = share_of_parent(value_again),
      .grouping = rollup(group)
    ),
    "depends on earlier summary alias `value`"
  )
})

test_that("repeated across name placeholders are planned like dplyr", {
  data <- data.frame(group = c("x", "y"), value = 1:2)

  result <- summarize_with_margins(
    data,
    dplyr::across(
      value,
      sum,
      .names = "{.col}_{.col}"
    ),
    share = share_of_parent(value_value),
    dplyr::across(
      value_value,
      share_of_parent,
      .names = "{.col}_{.col}_share"
    ),
    .grouping = rollup(group)
  )

  expect_true("value_value" %in% names(result))
  expect_true("value_value_value_value_share" %in% names(result))
})

test_that("across name templates support static glue expressions", {
  data <- data.frame(group = c("x", "y"), value = 1:2)

  result <- summarize_with_margins(
    data,
    dplyr::across(
      value,
      sum,
      .names = "{toupper(.col)}"
    ),
    share = share_of_parent(VALUE),
    dplyr::across(
      VALUE,
      share_of_parent,
      .names = "{tolower(.col)}_{toupper('share')}"
    ),
    .grouping = rollup(group)
  )

  expect_true(all(c("VALUE", "share", "value_SHARE") %in% names(result)))
  expect_equal(result$share, result$value_SHARE)
})

test_that("Parent planning preserves every public-call environment", {
  data <- data.frame(
    fixed = c("a", "a", "b"),
    group = c("x", "y", "x"),
    value = c(1, 3, 6)
  )

  summarize_from_local_scope <- function(data) {
    fixed_cols <- "fixed"
    dimension_cols <- "group"
    summary_cols <- "value"
    total <- function(x) sum(x)

    summarize_with_margins(
      data,
      dplyr::across(
        .fns = total,
        .cols = dplyr::all_of(summary_cols),
        .names = "total"
      ),
      dplyr::across(
        .fns = share_of_parent,
        .cols = total,
        .names = "share"
      ),
      .by = dplyr::all_of(fixed_cols),
      .grouping = rollup(dplyr::all_of(dimension_cols)),
      .margin_label = NULL
    )
  }

  result <- summarize_from_local_scope(data)

  expect_identical(names(result), c("fixed", "group", "total", "share"))
  expect_setequal(result$total, c(1, 3, 4, 6, 6))
  expect_setequal(result$share, c(0.25, 0.75, 1, 1, 1))
})

test_that("Parent planning keeps selectors per grain and naming once", {
  data <- data.frame(group = c("x", "y"), value = 1:2)
  ordinary_cols_n <- 0L
  ordinary_names_n <- 0L
  parent_cols_n <- 0L
  parent_names_n <- 0L
  ordinary_cols <- function() {
    ordinary_cols_n <<- ordinary_cols_n + 1L
    dplyr::all_of("value")
  }
  ordinary_names <- function() {
    ordinary_names_n <<- ordinary_names_n + 1L
    "{.col}"
  }
  parent_cols <- function() {
    parent_cols_n <<- parent_cols_n + 1L
    dplyr::all_of("value")
  }
  parent_names <- function() {
    parent_names_n <<- parent_names_n + 1L
    "{.col}_share"
  }

  result <- summarize_with_margins(
    data,
    dplyr::across(
      ordinary_cols(),
      sum,
      .names = ordinary_names()
    ),
    dplyr::across(
      parent_cols(),
      share_of_parent,
      .names = parent_names()
    ),
    .grouping = rollup(group),
    .sort = "last"
  )

  expect_identical(names(result), c("group", "value", "value_share"))
  expect_identical(result$value, c(1L, 2L, 3L))
  expect_identical(result$value_share, c(1 / 3, 2 / 3, 1))
  expect_identical(ordinary_cols_n, 2L)
  expect_identical(ordinary_names_n, 1L)
  expect_identical(parent_cols_n, 1L)
  expect_identical(parent_names_n, 1L)
})

test_that("Parent planning evaluates the Grouping specification once", {
  data <- data.frame(group = c("x", "y"), value = 1:2)
  evaluations <- 0L
  grouping <- function() {
    evaluations <<- evaluations + 1L
    rollup(group)
  }

  summarize_with_margins(
    data,
    total = sum(value),
    share = share_of_parent(total),
    .grouping = grouping()
  )

  expect_identical(evaluations, 1L)
})

test_that("Parent syntax and local execution errors precede typed metadata", {
  skip_if_suggest_absent("dtplyr")
  # Count backend acquisitions: shares cannot expose premature or repeated
  # typed snapshot reads in their result (ADR 0002).
  parent_preflight_capture <- local_dtplyr_proxy_counter()
  source <- dtplyr::lazy_dt(data.frame(group = "x", value = 1))

  parent_preflight_capture$n <- 0L
  parent_preflight_capture$source_evaluations <- 0L
  expect_error(
    summarize_with_margins(
      source,
      total = sum(value),
      share = 100 * share_of_parent(total),
      .grouping = rollup(group)
    ),
    "complete right-hand side"
  )
  expect_identical(parent_preflight_capture$n, 0L)
  expect_identical(parent_preflight_capture$source_evaluations, 0L)

  expect_error(
    summarize_with_margins(
      source,
      total = sum(value),
      share = share_of_parent(total),
      .grouping = cube(group)
    ),
    "requires `.grouping` to be one pure `rollup\\(\\)`"
  )
  expect_identical(parent_preflight_capture$n, 0L)
  expect_identical(parent_preflight_capture$source_evaluations, 0L)

  query <- summarize_with_margins(
    source,
    total = sum(value),
    share = share_of_parent(total),
    .grouping = rollup(group),
    .margin_label = NULL
  )
  expect_s3_class(query, "dtplyr_step")
  expect_identical(parent_preflight_capture$n, 1L)
  expect_identical(parent_preflight_capture$source_evaluations, 0L)
  result <- dplyr::collect(query)
  expect_setequal(result$share, c(1, 1))

  parent_preflight_capture$n <- 0L
  parent_preflight_capture$source_evaluations <- 0L
  invalid <- summarize_with_margins(
    source,
    total = range(value),
    share = share_of_parent(total),
    .grouping = rollup(group),
    .margin_label = NULL
  )
  expect_s3_class(invalid, "dtplyr_step")
  expect_identical(parent_preflight_capture$n, 1L)
  expect_identical(parent_preflight_capture$source_evaluations, 0L)
  error <- expect_error(
    dplyr::collect(invalid),
    "exactly one value per grouping row"
  )
  expect_s3_class(error, "marginplyr_share_cardinality_error")
  expect_identical(parent_preflight_capture$n, 1L)
  expect_identical(parent_preflight_capture$source_evaluations, 1L)
})

# US42 is structural, not a timing budget: the local Parent-share stage reads
# the summarized result, never the input, so no pass over the input may be
# proportional to the grouping-set count. Each generic registered below counts
# one such pass when applied to an object still carrying this class, and drops
# the class from whatever it returns, so a derived frame is not counted and
# only the input itself is. The list is the assertion's reach: a rescan routed
# through a verb it does not name goes uncounted, so extend it when the
# summarization path grows one. `ungroup()` is deliberately left out — it
# neither scans nor reshapes, and counting it would drop the marker before the
# Margin operation stores the input, hiding exactly the rescans asserted
# against here.
parent_scan_capture <- new.env(parent = emptyenv())

parent_scan_drop_marker <- function(x) {
  if (is.data.frame(x)) {
    class(x) <- setdiff(class(x), "parent_scan_counter")
  }
  x
}

parent_scan_dot_data_method <- function(.data, ...) {
  parent_scan_capture$n <- parent_scan_capture$n + 1L
  parent_scan_drop_marker(NextMethod())
}

parent_scan_x_method <- function(x, ...) {
  parent_scan_capture$n <- parent_scan_capture$n + 1L
  parent_scan_drop_marker(NextMethod())
}

register_parent_scan_methods <- function() {
  dot_data_generics <- c(
    "arrange", "distinct", "filter", "group_by", "mutate", "pull",
    "reframe", "rename", "select", "slice", "summarise", "transmute"
  )
  x_generics <- c(
    "anti_join", "collect", "count", "full_join", "inner_join",
    "left_join", "right_join", "semi_join", "tally"
  )
  for (generic in dot_data_generics) {
    registerS3method(
      generic,
      "parent_scan_counter",
      parent_scan_dot_data_method,
      envir = asNamespace("dplyr")
    )
  }
  for (generic in x_generics) {
    registerS3method(
      generic,
      "parent_scan_counter",
      parent_scan_x_method,
      envir = asNamespace("dplyr")
    )
  }
}

count_parent_input_passes <- function(data, ...) {
  class(data) <- c("parent_scan_counter", class(data))
  parent_scan_capture$n <- 0L
  result <- summarize_with_margins(data, ...)
  list(passes = parent_scan_capture$n, result = result)
}

test_that("Parent shares add no input pass per grouping set", {
  register_parent_scan_methods()
  data <- data.frame(
    a = c("x", "y", "x", "y"),
    b = c("p", "p", "q", "q"),
    c = c("m", "m", "n", "n"),
    d = c("u", "v", "u", "v"),
    value = 1:4
  )

  three_sets_plain <- count_parent_input_passes(
    data,
    total = sum(value),
    .grouping = rollup(a, b)
  )
  three_sets_share <- count_parent_input_passes(
    data,
    total = sum(value),
    share = share_of_parent(total),
    .grouping = rollup(a, b)
  )
  five_sets_share <- count_parent_input_passes(
    data,
    total = sum(value),
    share = share_of_parent(total),
    .grouping = rollup(a, b, c, d)
  )

  # The counter is wired to something: a summarization does read the input.
  expect_gt(three_sets_plain$passes, 0L)
  # Adding two grouping sets adds no pass over the input, so no pass is
  # proportional to the grouping-set count.
  expect_identical(five_sets_share$passes, three_sets_share$passes)
  # And Parent shares add no pass of their own at either size: they are
  # calculated from the summarized result, not from a second look at the input.
  expect_identical(three_sets_share$passes, three_sets_plain$passes)

  # Guard against a vacuous pass: the runs above produced Parent shares.
  expect_true("share" %in% names(three_sets_share$result))
  expect_true("share" %in% names(five_sets_share$result))
  expect_identical(
    five_sets_share$result$share[[nrow(five_sets_share$result)]],
    1
  )
})

# Total shares. Everything except the denominator is the machinery the tests
# above already cover, so these state what is genuinely their own: which plans
# they accept, which occurrence answers for every other, and that the terms
# they are refused in are the ones the caller wrote.

test_that("direct Total shares divide by the Grand total set", {
  data <- data.frame(
    region = c("East", "East", "West"),
    store = c("A", "B", "C"),
    revenue = c(10, 30, 60)
  )

  result <- summarize_with_margins(
    data,
    level = grouping_id(region, store),
    total = sum(revenue),
    parent = share_of_parent(total),
    whole = share_of_total(total),
    .grouping = rollup(region, store),
    .margin_label = NULL
  ) |>
    dplyr::arrange(level, region, store)

  # Both kinds in one call keep the caller's written column order, so neither
  # denominator pass is visible in the result.
  expect_identical(
    names(result),
    c("region", "store", "level", "total", "parent", "whole")
  )
  expect_equal(result$total, c(10, 30, 60, 40, 60, 100))
  expect_equal(result$parent, c(0.25, 0.75, 1, 0.4, 0.6, 1))
  expect_equal(result$whole, c(0.1, 0.3, 0.6, 0.4, 0.6, 1))
  expect_type(result$whole, "double")
})

test_that("Total shares divide within each fixed partition", {
  data <- data.frame(
    partition = c(NA_character_, NA_character_, "B", "B"),
    group = c("x", NA_character_, "x", NA_character_),
    value = c(3, 1, 6, 2)
  )

  result <- summarize_with_margins(
    data,
    level = grouping_bit(group),
    total = sum(value),
    whole = share_of_total(total),
    .by = partition,
    .grouping = rollup(group),
    .margin_label = NULL
  )
  detail <- result[result$level == 0L, ]
  grand_total <- result[result$level == 1L, ]

  # A missing fixed key is its own partition, matched with missing-safe
  # identity rather than pooled into the other one.
  expect_equal(sort(grand_total$total), c(4, 8))
  expect_equal(
    detail$whole[is.na(detail$partition)],
    c(0.75, 0.25)
  )
  expect_equal(
    detail$whole[!is.na(detail$partition)],
    c(0.75, 0.25)
  )
  expect_identical(grand_total$whole, c(1, 1))
})

test_that("Total shares accept every plan containing a Grand total set", {
  data <- data.frame(
    a = c("x", "x", "y", "y"),
    b = c("p", "q", "p", "q"),
    value = c(1, 3, 2, 4)
  )
  specifications <- list(
    rollup = rollup(a, b),
    cube = cube(a, b),
    grouping_sets = grouping_sets(
      grouping_set(a, b),
      grouping_set(b),
      grouping_set()
    ),
    grouping_spec = grouping_spec(rollup(a), grouping_set()),
    composite = rollup(grouping_set(a, b))
  )

  for (name in names(specifications)) {
    result <- summarize_with_margins(
      data,
      total = sum(value),
      whole = share_of_total(total),
      .grouping = specifications[[name]],
      .margin_label = NULL
    )

    grand_total <- result$total[result$whole == 1]
    expect_identical(unique(grand_total), 10, info = name)
    expect_equal(result$whole, result$total / 10, info = name)
  }
})

test_that("Total shares require a plan containing a Grand total set", {
  data <- data.frame(a = "x", b = "y", value = 1)
  unsupported <- list(
    grouping_set(a),
    grouping_sets(grouping_set(a), grouping_set(b)),
    grouping_spec(rollup(a), grouping_set(b))
  )

  for (spec in unsupported) {
    error <- expect_error(
      summarize_with_margins(
        data,
        total = sum(value),
        whole = share_of_total(total),
        .grouping = spec
      ),
      "requires `.grouping` to produce the Grand total set"
    )
    expect_s3_class(error, "marginplyr_error")
    expect_identical(
      rlang::call_name(conditionCall(error)),
      "summarize_with_margins"
    )
    expect_match(
      conditionMessage(error),
      "`rollup()` and `cube()` always produce it.",
      fixed = TRUE
    )
  }

  # A Parent share's restriction is the other way round: it refuses two of the
  # specifications a Total share accepts, and the two are checked separately
  # when one call requests both.
  expect_error(
    summarize_with_margins(
      data,
      total = sum(value),
      parent = share_of_parent(total),
      whole = share_of_total(total),
      .grouping = cube(a)
    ),
    "requires `.grouping` to be one pure `rollup\\(\\)`"
  )
})

test_that("a refused Total share advises a change the written spec can take", {
  data <- data.frame(
    a = c("x", "x", "y"),
    b = c("p", "q", "q"),
    g = c("m", "n", "n"),
    value = 1:3
  )
  share_with <- function(spec) {
    summarize_with_margins(
      data,
      total = sum(value),
      whole = share_of_total(total),
      .grouping = spec,
      .margin_label = NULL
    )
  }
  # Each case pairs a refused specification with the advice line it gets and
  # every specification that follows that advice literally.
  cases <- list(
    list(
      refused = grouping_sets(grouping_set(a), grouping_set(b)),
      advice = paste(
        "Add an empty `grouping_set()` to the `grouping_sets()`",
        "specification, or omit the Total share."
      ),
      followed = list(
        grouping_sets(grouping_set(a), grouping_set(b), grouping_set())
      )
    ),
    list(
      refused = grouping_set(a),
      advice = paste(
        "Place the `grouping_set()` in `grouping_sets()` beside an empty",
        "`grouping_set()`, replace it with `rollup()`, or omit the Total",
        "share."
      ),
      followed = list(
        grouping_sets(grouping_set(a), grouping_set()),
        rollup(a)
      )
    ),
    list(
      refused = grouping_spec(grouping_set(a), rollup(g)),
      advice = paste(
        "Give every factor of the `grouping_spec()` an empty set: replace a",
        "`grouping_set()` factor with `rollup()`, add an empty",
        "`grouping_set()` to a `grouping_sets()` factor, or omit the Total",
        "share."
      ),
      followed = list(
        grouping_spec(rollup(a), rollup(g)),
        grouping_spec(grouping_sets(grouping_set(a), grouping_set()), rollup(g))
      )
    ),
    list(
      refused = grouping_spec(
        grouping_sets(grouping_set(a), grouping_set(b)),
        grouping_set(g)
      ),
      advice = paste(
        "Give every factor of the `grouping_spec()` an empty set: replace a",
        "`grouping_set()` factor with `rollup()`, add an empty",
        "`grouping_set()` to a `grouping_sets()` factor, or omit the Total",
        "share."
      ),
      followed = list(
        grouping_spec(
          grouping_sets(grouping_set(a), grouping_set(b), grouping_set()),
          rollup(g)
        )
      )
    )
  )

  for (case in cases) {
    error <- expect_error(share_with(case$refused), class = "marginplyr_error")
    message <- gsub("\\s+", " ", cli::ansi_strip(conditionMessage(error)))
    expect_match(message, case$advice, fixed = TRUE)
    for (spec in case$followed) {
      result <- share_with(spec)
      expect_identical(unique(result$total[result$whole == 1]), 6L)
    }
  }
})

test_that("duplicate Grand totals keep one denominator per detail row", {
  data <- data.frame(group = c("x", "y"), value = c(1, 3))

  result <- summarize_with_margins(
    data,
    total = sum(value),
    whole = share_of_total(total),
    .grouping = grouping_sets(
      grouping_set(group),
      grouping_set(),
      grouping_set()
    ),
    .duplicates = "keep",
    .id = "set",
    .margin_label = NULL
  ) |>
    dplyr::arrange(set, group)

  expect_identical(result$set, c(1L, 1L, 2L, 3L))
  # Every occurrence of the Grand total set is itself one, and the duplicate
  # supplies no second denominator row that would fan the detail rows out.
  expect_equal(result$whole, c(0.25, 0.75, 1, 1))
  expect_identical(nrow(result), 4L)
})

test_that("Total shares reuse the Parent-share value rules", {
  data <- data.frame(
    group = c("x", "y"),
    signed = c(5, -5),
    unclamped = c(-1, 3)
  )

  zero_denominator <- summarize_with_margins(
    data,
    total = sum(signed),
    whole = share_of_total(total),
    .grouping = rollup(group),
    .margin_label = NULL
  )
  # A zero denominator is missing, and the row of the Grand total set is
  # still one.
  expect_identical(zero_denominator$whole, c(NA_real_, NA_real_, 1))

  unclamped <- summarize_with_margins(
    data,
    total = sum(unclamped),
    missing = dplyr::if_else(dplyr::n() > 1L, NA_real_, sum(unclamped)),
    whole = share_of_total(total),
    missing_whole = share_of_total(missing),
    .grouping = rollup(group),
    .margin_label = NULL
  )
  expect_equal(unclamped$whole, c(-0.5, 1.5, 1))
  # A missing denominator is missing wherever it is read, and the row that is
  # its own denominator is one even then.
  expect_identical(unclamped$missing_whole, c(NA_real_, NA_real_, 1))
})

test_that("Total shares expand through across and integer sources", {
  data <- data.frame(
    group = c("x", "y"),
    units = c(1L, 3L),
    revenue = c(10, 30)
  )

  result <- summarize_with_margins(
    data,
    dplyr::across(c(units, revenue), sum),
    dplyr::across(
      c(units, revenue),
      share_of_total,
      .names = "{.col}_of_total"
    ),
    dplyr::across(
      c(units, revenue),
      share_of_parent,
      .names = "{.col}_of_parent"
    ),
    .grouping = rollup(group),
    .margin_label = NULL
  )

  expect_identical(
    names(result),
    c(
      "group",
      "units",
      "revenue",
      "units_of_total",
      "revenue_of_total",
      "units_of_parent",
      "revenue_of_parent"
    )
  )
  expect_equal(result$units_of_total, c(0.25, 0.75, 1))
  expect_equal(result$revenue_of_total, c(0.25, 0.75, 1))
  expect_equal(result$units_of_parent, result$units_of_total)
  expect_type(result$units_of_total, "double")
})

# A wrapper forwarding a selection or a source into a share is the ordinary
# tidy-eval idiom, and the three spellings below are the ones it is written in.
# What lost them is stated where it was answered, in `wrap_share_sources()`'s
# header (#357). These two are over the summaries, because a summary is what
# the caller was denied; the call a share's condition reports is the test after
# them.
test_that("an injected share `across()` selection computes what it names", {
  data <- data.frame(group = c("x", "y"), units = c(1, 3), revenue = c(10, 30))

  written <- summarize_with_margins(
    data,
    dplyr::across(c(units, revenue), sum),
    dplyr::across(
      c(units, revenue),
      share_of_total,
      .names = "{.col}_share"
    ),
    .grouping = rollup(group),
    .margin_label = NULL
  )

  curly <- function(data, selection) {
    summarize_with_margins(
      data,
      dplyr::across(c(units, revenue), sum),
      dplyr::across({{ selection }}, share_of_total, .names = "{.col}_share"),
      .grouping = rollup(group),
      .margin_label = NULL
    )
  }
  quosure <- function(data, selection) {
    summarize_with_margins(
      data,
      dplyr::across(c(units, revenue), sum),
      dplyr::across(
        !!rlang::enquo(selection),
        share_of_total,
        .names = "{.col}_share"
      ),
      .grouping = rollup(group),
      .margin_label = NULL
    )
  }

  expect_identical(curly(data, c(units, revenue)), written)
  expect_identical(quosure(data, c(units, revenue)), written)

  # `rlang::ensym()` carries a bare symbol and no quosure, so it selects one
  # column and is compared against the written spelling of that selection.
  one_written <- summarize_with_margins(
    data,
    dplyr::across(c(units, revenue), sum),
    dplyr::across(units, share_of_total, .names = "{.col}_share"),
    .grouping = rollup(group),
    .margin_label = NULL
  )
  symbol <- function(data, selection) {
    summarize_with_margins(
      data,
      dplyr::across(c(units, revenue), sum),
      dplyr::across(
        !!rlang::ensym(selection),
        share_of_total,
        .names = "{.col}_share"
      ),
      .grouping = rollup(group),
      .margin_label = NULL
    )
  }

  expect_identical(symbol(data, units), one_written)
})

test_that("an injected direct share source computes what it names", {
  data <- data.frame(group = c("x", "y"), value = c(1, 3))

  written <- summarize_with_margins(
    data,
    total = sum(value),
    whole = share_of_total(total),
    .grouping = rollup(group),
    .margin_label = NULL
  )

  curly <- function(data, source) {
    summarize_with_margins(
      data,
      total = sum(value),
      whole = share_of_total({{ source }}),
      .grouping = rollup(group),
      .margin_label = NULL
    )
  }
  quosure <- function(data, source) {
    summarize_with_margins(
      data,
      total = sum(value),
      whole = share_of_total(!!rlang::enquo(source)),
      .grouping = rollup(group),
      .margin_label = NULL
    )
  }
  symbol <- function(data, source) {
    summarize_with_margins(
      data,
      total = sum(value),
      whole = share_of_total(!!rlang::ensym(source)),
      .grouping = rollup(group),
      .margin_label = NULL
    )
  }

  expect_identical(curly(data, total), written)
  expect_identical(quosure(data, total), written)
  expect_identical(symbol(data, total), written)
})

# What the staging stopped carrying, `with_margin_error_call()` supplies: a
# Package condition raised inside the verb call takes its call from the
# operation rather than from the expression handed to dplyr. This is the whole
# reason the staged call could be removed, so it is asserted as the call itself
# and not as its name -- including for a caller whose call holds an injection,
# where the spelling quoted back is the one they wrote (ADR 0024).
test_that("a share condition reports the caller's own call, injected or not", {
  data <- data.frame(group = c("x", "y"), value = c(1, 3))

  written <- function(data) {
    summarize_with_margins(
      data,
      total = c(min(value), max(value)),
      whole = share_of_total(total),
      .grouping = rollup(group)
    )
  }
  written_error <- expect_error(
    written(data),
    class = "marginplyr_share_cardinality_error"
  )
  # Bound before the comparison rather than written into it: `expect_*()`
  # defuses its arguments, which is the second defusal this test is about.
  written_call <- quote(summarize_with_margins(
    data,
    total = c(min(value), max(value)),
    whole = share_of_total(total),
    .grouping = rollup(group)
  ))
  expect_identical(conditionCall(written_error), written_call)

  injected <- function(data, selection) {
    summarize_with_margins(
      data,
      total = c(min(value), max(value)),
      dplyr::across({{ selection }}, share_of_total, .names = "{.col}_share"),
      .grouping = rollup(group)
    )
  }
  injected_error <- expect_error(
    injected(data, total),
    class = "marginplyr_share_cardinality_error"
  )
  injected_call <- quote(summarize_with_margins(
    data,
    total = c(min(value), max(value)),
    dplyr::across({{ selection }}, share_of_total, .names = "{.col}_share"),
    .grouping = rollup(group)
  ))
  expect_identical(conditionCall(injected_error), injected_call)
})

test_that("Total-share staging avoids adversarial user-name collisions", {
  # The fixed-key stand-in a Total share joins on when `.by` is empty is the
  # one internal name Parent shares never allocate.
  partition_name <- "..marginplyr_total_key_1"
  # The name the join reserves for `total`'s denominator, written here as a
  # summary output of the caller's own so that it is already in the result when
  # the allocator asks for it.
  denominator_name <- "..marginplyr_denominator_of_total_1"
  data <- data.frame(
    c("x", "y"),
    c(1, 3),
    c(2, 2),
    check.names = FALSE
  )
  names(data) <- c("group", partition_name, "shadow")

  result <- rlang::inject(summarize_with_margins(
    data,
    total = sum(.data[[partition_name]]),
    !!denominator_name := sum(shadow),
    whole = share_of_total(total),
    .grouping = rollup(group),
    .margin_label = NULL
  ))

  expect_identical(
    names(result),
    c("group", "total", denominator_name, "whole")
  )
  expect_equal(result$whole, c(0.25, 0.75, 1))
  expect_equal(result[[denominator_name]], c(2, 2, 4))
})

# The denominator column is the one internal name a database quotes back at the
# caller: a dialect that refuses an ineligible source refuses it while casting
# this column, and #106's DuckDB half was that diagnostic naming
# `..marginplyr_share_value_1`. Naming the summary is what makes it actionable,
# so the names are asserted here rather than only through a backend that
# happens to quote one.
test_that("a share denominator is named after the summary it comes from", {
  expect_identical(
    share_denominator_names(
      c("revenue", "units"),
      used_names = c("region", "revenue", "units")
    ),
    c(
      revenue = "..marginplyr_denominator_of_revenue_1",
      units = "..marginplyr_denominator_of_units_1"
    )
  )
  # A caller who already wrote the name gets the collision rule, not the name.
  expect_identical(
    share_denominator_names(
      "revenue",
      used_names = c("revenue", "..marginplyr_denominator_of_revenue_1")
    ),
    c(revenue = "..marginplyr_denominator_of_revenue_1_")
  )
})

test_that("`.check_share_source` admits only a logical scalar", {
  data <- data.frame(group = c("x", "y"), value = c(1, 3))
  summarize <- function(check) {
    summarize_with_margins(
      data,
      total = sum(value),
      whole = share_of_total(total),
      .grouping = rollup(group),
      .check_share_source = check
    )
  }

  expect_error(summarize("yes"), class = "marginplyr_error")
  expect_error(summarize(NA), "`.check_share_source` must be a logical scalar")
  # A local data frame holds its summaries' own types, so the eligible-type
  # rule is applied there whichever way this is set.
  expect_identical(summarize(TRUE), summarize(FALSE))
})

test_that("share_of_total reports its required context", {
  data <- data.frame(group = "x", value = 1)

  context_error <- expect_error(
    share_of_total(value),
    "only be used inside `summarize_with_margins\\(\\)`"
  )
  expect_s3_class(context_error, "marginplyr_error")
  expect_identical(
    rlang::call_name(conditionCall(context_error)),
    "share_of_total"
  )
  expect_match(conditionMessage(context_error), "Grand total set", fixed = TRUE)
  expect_error(
    dplyr::summarise(data, share = share_of_total(value)),
    "following `dplyr::mutate\\(\\)`"
  )
  expect_error(
    dplyr::mutate(data, share = share_of_total(value)),
    "following `dplyr::mutate\\(\\)`"
  )
})

test_that("Total-share diagnostics name the helper the caller wrote", {
  data <- data.frame(group = c("x", "y"), value = 1:2)
  summarize <- function(...) {
    summarize_with_margins(
      data,
      ...,
      .grouping = rollup(group)
    )
  }

  cardinality_error <- expect_error(
    summarize(
      total = c(min(value), max(value)),
      whole = share_of_total(total)
    ),
    "exactly one value per grouping row"
  )
  expect_s3_class(cardinality_error, "marginplyr_share_cardinality_error")
  expect_snapshot(conditionMessage(cardinality_error))

  type_error <- expect_error(
    summarize(
      total = any(value > 0),
      whole = share_of_total(total)
    ),
    "plain integer or double scalar"
  )
  expect_match(conditionMessage(type_error), "Total share `whole`")

  predicate_error <- expect_error(
    summarize(
      total = sum(value),
      dplyr::across(
        dplyr::where(is.numeric),
        share_of_total,
        .names = "{.col}_share"
      )
    ),
    "name-based tidyselect"
  )
  expect_snapshot(conditionMessage(predicate_error))

  unknown_error <- expect_error(
    summarize(
      total = sum(value),
      dplyr::across(
        dplyr::all_of("missing"),
        share_of_total,
        .names = "{.col}_share"
      )
    ),
    "unknown summary"
  )
  expect_s3_class(unknown_error, "marginplyr_share_source_unknown_error")
  expect_snapshot(conditionMessage(unknown_error))

  # A share of either kind can be named as another one's rejected source, and
  # each is named for what it is.
  mixed_error <- expect_error(
    summarize(
      total = sum(value),
      parent = share_of_parent(total),
      whole = share_of_total(parent)
    ),
    "cannot use Parent share `parent`"
  )
  expect_match(conditionMessage(mixed_error), "Total share `whole`")

  expect_error(
    summarize(
      total = sum(value),
      whole = 100 * share_of_total(total)
    ),
    "`share_of_total\\(\\)` must be the complete right-hand side"
  )
  expect_error(
    summarize(
      total = sum(value),
      whole = share_of_total(total),
      derived = whole * 100
    ),
    "Ordinary summaries cannot use an earlier Total share"
  )
  expect_error(
    summarize(
      total = sum(value),
      whole = share_of_total(sum(value))
    ),
    "`whole = share_of_total\\(...\\)` requires exactly one bare name"
  )
  expect_error(
    summarize(
      total = sum(value),
      dplyr::across(
        total,
        share_of_total
      )
    ),
    "Total-share `across\\(\\)` requires an explicit `.names` argument"
  )
  expect_error(
    summarize(
      total = sum(value),
      dplyr::across(
        total,
        ~share_of_total(.x),
        .names = "{.col}_share"
      )
    ),
    "For Total shares, `across\\(\\)` `.fns` must be `share_of_total`"
  )
  expect_error(
    summarize(
      total = sum(value),
      group = share_of_total(total)
    ),
    "Total-share output name `group` conflicts"
  )
})

test_that("Total shares need no join when every occurrence is the whole", {
  data <- data.frame(
    partition = c("p", "p", "q"),
    value = c(1, 3, 6)
  )
  # A plan whose only occurrences are Grand total sets has no row whose
  # denominator lives elsewhere, so no denominator is joined at all. Only a
  # Total share reaches this: a Parent share refuses each of these
  # specifications.
  specifications <- list(
    absent = NULL,
    empty_set = grouping_set(),
    duplicate_empty_sets = grouping_sets(grouping_set(), grouping_set())
  )

  for (name in names(specifications)) {
    result <- summarize_with_margins(
      data,
      total = sum(value),
      whole = share_of_total(total),
      .by = partition,
      .grouping = specifications[[name]],
      .duplicates = "keep"
    )

    expect_setequal(result$total, c(4, 6))
    expect_true(all(result$whole == 1), info = name)
    expect_type(result$whole, "double")
  }

  # Its source is never read for the ratio, so an ineligible one is still
  # refused and a zero one is still one.
  expect_identical(
    summarize_with_margins(
      data.frame(value = 0),
      total = sum(value),
      whole = share_of_total(total)
    )$whole,
    1
  )
  expect_error(
    summarize_with_margins(
      data,
      total = any(value > 0),
      whole = share_of_total(total),
      .by = partition
    ),
    "plain integer or double scalar"
  )
})

test_that("Total shares preserve empty-input whole and partition behavior", {
  empty <- data.frame(
    partition = character(),
    group = character(),
    value = double()
  )

  grand_total <- summarize_with_margins(
    empty,
    total = sum(value),
    whole = share_of_total(total),
    .grouping = rollup(group)
  )
  partitioned <- summarize_with_margins(
    empty,
    total = sum(value),
    whole = share_of_total(total),
    .by = partition,
    .grouping = rollup(group)
  )

  # Without fixed keys there is one row, the Grand total set's, and its share
  # is one even though its source is empty. With fixed keys there are no
  # partitions, so the denominator join has nothing on either side.
  expect_identical(nrow(grand_total), 1L)
  expect_identical(grand_total$whole, 1)
  expect_identical(nrow(partitioned), 0L)
  expect_type(partitioned$whole, "double")
})

test_that("across arguments are validated after evaluation, not as literals", {
  data <- data.frame(group = c("x", "y"), value = 1:2)
  unpack_flag <- TRUE
  template <- 1L

  # The admission pass can only read a literal, so `.unpack` and `.names`
  # written as names reach a second check after evaluation. Both name the
  # helper the caller wrote, like every other diagnostic.
  expect_error(
    summarize_with_margins(
      data,
      total = sum(value),
      dplyr::across(
        total,
        share_of_parent,
        .names = "{.col}_share",
        .unpack = unpack_flag
      ),
      .grouping = rollup(group)
    ),
    "Parent-share `across\\(\\)` requires `.unpack = FALSE`"
  )
  expect_error(
    summarize_with_margins(
      data,
      total = sum(value),
      dplyr::across(total, share_of_total, .names = template),
      .grouping = rollup(group)
    ),
    "Total-share `across\\(\\)` `.names` must be one non-missing character"
  )
})

test_that("column-wise shares refuse explicitly supplied NULL unpacking", {
  data <- data.frame(group = c("x", "y"), value = c(1, 3))
  unpack <- NULL

  for (helper in rlang::syms(c("share_of_parent", "share_of_total"))) {
    for (argument in rlang::exprs(NULL, unpack)) {
      expect_error(
        summarize_with_margins(
          data, total = sum(value),
          dplyr::across(
            total, !!helper, .names = "{.col}_share", .unpack = !!argument
          ),
          .grouping = rollup(group)
        ),
        "requires `.unpack = FALSE`", class = "marginplyr_error"
      )
    }
  }
})

test_that("column-wise shares accept omitted and FALSE unpacking", {
  data <- data.frame(group = c("x", "y"), value = c(1, 3))

  for (helper in rlang::syms(c("share_of_parent", "share_of_total"))) {
    requests <- rlang::exprs(
      dplyr::across(total, !!helper, .names = "{.col}_share"),
      dplyr::across(total, !!helper, .names = "{.col}_share", .unpack = ),
      dplyr::across(total, !!helper, .names = "{.col}_share", .unpack = FALSE)
    )
    for (request in requests) {
      result <- summarize_with_margins(
        data, total = sum(value), !!request, .grouping = rollup(group),
        .sort = "last"
      )
      expect_identical(names(result), c("group", "total", "total_share"))
      expect_identical(result$total_share, c(0.25, 0.75, 1))
    }
  }
})

test_that("a failed share selection keeps the original condition", {
  data <- data.frame(group = c("x", "y"), value = 1:2)
  boom <- function() rlang::abort("boom", class = "my_user_error")

  share_error <- expect_error(
    summarize_with_margins(
      data,
      total = sum(value),
      dplyr::across(
        dplyr::all_of(boom()),
        share_of_total,
        .names = "{.col}_share"
      ),
      .grouping = rollup(group)
    ),
    class = "marginplyr_error"
  )
  expect_match(
    conditionMessage(share_error),
    "Total-share `across\\(\\)` selection"
  )

  # The ordinary selection runs in dplyr's local data mask, which adds its own
  # context around the caller's condition. The share reader still retains the
  # same original cause under its own context.
  ordinary_error <- expect_error(
    summarize_with_margins(
      data,
      total = sum(value),
      dplyr::across(dplyr::all_of(boom()), sum),
      .grouping = rollup(group)
    )
  )
  expect_s3_class(share_error$parent, class(ordinary_error))
  expect_s3_class(share_error$parent$parent, "my_user_error")
  # dplyr's own `across()` layer, as native `summarise()` raises it, with no
  # layer quoting a generated argument between it and the cause (#1573).
  expect_s3_class(ordinary_error$parent$parent, "my_user_error")
})

test_that("the share-selection reader answers a chain naming nothing", {
  # Two empty answers, and they are not reached the same way. A chain holding
  # no out-of-bounds subscript over the proxy is the case above -- a selection
  # expression that raised on its own -- and arrives here from the verb. A
  # chain holding no condition at all cannot: `abort_share_selection_error()`
  # is handed the argument of a `tryCatch()` handler. The second is asserted
  # anyway, because the branch keeping the answer a character vector rather
  # than `NULL` is otherwise a branch nothing runs.
  expect_identical(
    share_selection_missing_names(rlang::error_cnd(message = "boom"), "total"),
    character()
  )
  expect_identical(share_selection_missing_names(NULL, "total"), character())
})

test_that("an ineligible share selection raises a parentless condition", {
  data <- data.frame(group = c("x", "y"), value = 1:2)

  # A selection that evaluates cleanly and names something ineligible is
  # marginplyr's own report, so it has no External condition to preserve.
  ineligible <- expect_error(
    summarize_with_margins(
      data,
      total = sum(value),
      dplyr::across(
        dplyr::all_of("missing"),
        share_of_total,
        .names = "{.col}_share"
      ),
      .grouping = rollup(group)
    ),
    class = "marginplyr_error"
  )
  expect_null(ineligible$parent)
})

test_that("a share selection by character vector names the missing summary", {
  sales <- data.frame(
    region = c("E", "E", "W"),
    revenue = c(1, 2, 5),
    units = c(3, 4, 6)
  )
  refused <- function(selection, helper) {
    expect_error(
      rlang::inject(summarize_with_margins(
        sales,
        revenue = sum(revenue),
        units = sum(units),
        dplyr::across(!!selection, !!helper, .names = "{.col}_share"),
        .grouping = rollup(region)
      )),
      class = "marginplyr_error"
    )
  }
  cols <- c("revenue", "nope")

  # For a character subscript the condition tidyselect raises carries the whole
  # subscript, not only the names it lacks; a bare-name selection is the
  # reference, because there each name is looked up on its own.
  for (helper in rlang::syms(c("share_of_parent", "share_of_total"))) {
    reference <- refused(quote(c(revenue, nope)), helper)
    expect_identical(reference$source_summary, "nope")
    selections <- rlang::exprs(
      dplyr::all_of(c("revenue", "nope")),
      !dplyr::all_of(c("revenue", "nope")),
      c(units, dplyr::all_of(c("revenue", "nope"))),
      dplyr::all_of(cols)
    )
    for (selection in selections) {
      label <- paste(rlang::as_label(helper), rlang::expr_deparse(selection))
      error <- refused(selection, helper)
      expect_identical(class(error), class(reference), info = label)
      expect_identical(error$source_summary, "nope", info = label)
      expect_null(error$parent, info = label)
    }
  }

  expect_identical(
    refused(
      quote(dplyr::all_of(c("revenue", "region"))),
      quote(share_of_parent)
    )$source_summary,
    "region"
  )

  # jarl-ignore duplicated_arguments: The collision is the failure under test.
  duplicate <- expect_error(
    summarize_with_margins(
      sales,
      revenue = sum(revenue),
      revenue = mean(revenue),
      units = sum(units),
      dplyr::across(
        dplyr::all_of(c("units", "revenue")),
        share_of_parent,
        .names = "{.col}_share"
      ),
      .grouping = rollup(region)
    ),
    class = "marginplyr_share_source_duplicate_error"
  )
  expect_identical(duplicate$source_summary, "revenue")

  # The empty string names nothing a summary could answer, so the vector
  # holding it is refused as `all_of("")` alone is.
  empty <- refused(
    quote(dplyr::all_of(c("revenue", ""))),
    quote(share_of_parent)
  )
  expect_match(conditionMessage(empty), "Parent-share `across\\(\\)` selection")
  expect_false(is.null(empty$parent))
})

test_that("a share selection helper's own subscript failure stays its own", {
  sales <- data.frame(
    region = c("E", "E", "W"),
    revenue = c(1, 2, 5),
    units = c(3, 4, 6)
  )
  # The helper fails selecting from another frame. What it reports is about
  # that frame, not about the summaries the share can select.
  config <- data.frame(revenue = 1)
  share_cols <- function() {
    names(dplyr::select(config, dplyr::all_of(c("revenue", "units"))))
  }
  own <- expect_error(share_cols())
  innermost <- function(cnd) {
    chain <- condition_chain(cnd)
    chain[[length(chain)]]
  }

  error <- expect_error(
    summarize_with_margins(
      sales,
      revenue = sum(revenue),
      units = sum(units),
      dplyr::across(
        dplyr::all_of(share_cols()),
        share_of_parent,
        .names = "{.col}_share"
      ),
      .grouping = rollup(region)
    ),
    class = "marginplyr_error"
  )
  expect_match(conditionMessage(error), "Parent-share `across\\(\\)` selection")
  expect_null(error$source_summary)
  expect_identical(class(innermost(error)), class(innermost(own)))
  expect_identical(
    conditionMessage(innermost(error)),
    conditionMessage(innermost(own))
  )
})

test_that("a share selection tidyselect rejects keeps tidyselect's condition", {
  data <- data.frame(group = c("x", "y"), value = 1:2)

  # A rename is refused by tidyselect rather than by marginplyr, so the
  # condition to preserve is tidyselect's own. Its class comes from asking
  # tidyselect the same question directly, rather than from naming an internal
  # class of another package here.
  rejected <- expect_error(tidyselect::eval_select(
    rlang::quo(c(copy = total)),
    data = list(total = 1L),
    allow_rename = FALSE
  ))
  renamed <- expect_error(
    summarize_with_margins(
      data,
      total = sum(value),
      dplyr::across(
        c(copy = total),
        share_of_total,
        .names = "{.col}_share"
      ),
      .grouping = rollup(group)
    ),
    class = "marginplyr_error"
  )
  expect_s3_class(renamed$parent, class(rejected))
})

# The five refusals in `R/share.R` that nothing executed. #223's phase 3 is what
# made them visible rather than what left them unrun: re-authoring split each
# into its own lines, so a branch that had always been dead started being
# counted as one. Three are reachable from the verb and were simply never
# written down. Two are second lines of defence, and are asserted by calling the
# function that holds them, the way `share_selection_missing_names()`'s empty
# answer is above -- the objection is the one this repository makes everywhere,
# that a branch nothing runs is a branch nothing has ever checked.
test_that("an `across()` share is named by `.names`, not by the caller", {
  data <- data.frame(group = c("x", "y"), value = 1:2)

  named <- expect_error(
    summarize_with_margins(
      data,
      total = sum(value),
      out = dplyr::across(
        total,
        share_of_parent,
        .names = "{.col}_share"
      ),
      .grouping = rollup(group)
    ),
    class = "marginplyr_error"
  )
  expect_match(
    conditionMessage(named),
    "An `across()` Parent-share expression must be unnamed.",
    fixed = TRUE
  )
  expect_match(
    conditionMessage(named),
    "Use its required `.names` argument",
    fixed = TRUE
  )
})

test_that("a direct share names a source no summary in the call defines", {
  data <- data.frame(group = c("x", "y"), value = 1:2)

  # Neither a forward reference nor an ineligible source: `absent` is defined
  # nowhere in the call, which is the branch under both of those.
  unknown <- expect_error(
    summarize_with_margins(
      data,
      total = sum(value),
      share = share_of_parent(absent),
      .grouping = rollup(group)
    ),
    class = "marginplyr_error"
  )
  expect_match(
    conditionMessage(unknown),
    paste0(
      "Parent share `share` refers to unknown preceding ordinary ",
      "summary `absent`."
    ),
    fixed = TRUE
  )
})

# A share reads a summary, so a source naming an input column is the caller
# passing the column the summary was made from (#1703).
test_that("a direct share naming an input column is sent to its summary", {
  data <- data.frame(group = c("x", "y"), value = 1:2)

  column <- expect_error(
    summarize_with_margins(
      data,
      total = sum(value),
      share = share_of_parent(value),
      .grouping = rollup(group)
    ),
    class = "marginplyr_error"
  )
  expect_match(
    conditionMessage(column),
    paste0(
      "`value` is a column of the input, not a summary defined earlier in ",
      "the call.\n",
      "i Pass the name of an ordinary summary defined before it, such as ",
      "`total`."
    ),
    fixed = TRUE
  )

  first <- expect_error(
    summarize_with_margins(
      data,
      share = share_of_parent(value),
      .grouping = rollup(group)
    ),
    class = "marginplyr_error"
  )
  expect_match(
    conditionMessage(first),
    "`value` is a column of the input, not a summary defined earlier",
    fixed = TRUE
  )
  expect_match(
    conditionMessage(first),
    "Define an ordinary summary of it first and pass that summary's name.",
    fixed = TRUE
  )

  # The unknown name keeps the refusal it had: nothing says it is a column.
  absent <- expect_error(
    summarize_with_margins(
      data,
      total = sum(value),
      share = share_of_parent(absent),
      .grouping = rollup(group)
    ),
    class = "marginplyr_error"
  )
  expect_no_match(conditionMessage(absent), "column of the input")
})

test_that("an unknown selection with nothing to offer names no example", {
  data <- data.frame(group = c("x", "y"), value = 1:2)

  # The sibling branch names a summary the caller could have selected instead.
  # This one cannot, the call defining no ordinary summary before the
  # `across()`, and the difference is the whole reason there are two.
  bare <- expect_error(
    summarize_with_margins(
      data,
      dplyr::across(
        missing,
        share_of_parent,
        .names = "{.col}_share"
      ),
      .grouping = rollup(group)
    ),
    class = "marginplyr_share_source_unknown_error"
  )
  expect_match(
    conditionMessage(bare),
    "refers to unknown summary `missing`",
    fixed = TRUE
  )
  expect_false(grepl("such as", conditionMessage(bare), fixed = TRUE))
  expect_identical(bare$source_summary, "missing")
})

test_that("the two share refusals a verb reaches only as a second line", {
  # `summarize_with_margins()` runs `preflight_shares()` before it plans, and
  # that raises the complete form of this refusal for the same expression. The
  # incomplete form is what would answer a caller who reached planning without
  # it, and it differs by withholding the rewrite -- there being nothing to
  # rewrite when the share is not the whole right-hand side.
  incomplete <- expect_error(
    abort_share_helper_position("parent", complete = FALSE),
    class = "marginplyr_error"
  )
  expect_match(
    conditionMessage(incomplete),
    "must be the complete right-hand side",
    fixed = TRUE
  )
  expect_false(grepl(
    "as its own named summary",
    conditionMessage(incomplete),
    fixed = TRUE
  ))

  # A Parent share installs `check_parent_grouping_spec()` as the Grouping
  # specification's validator, which refuses anything but a pure `rollup()`
  # before a plan is compiled. So this refuses a plan no accepted
  # specification could have produced.
  plan_kind <- expect_error(
    check_parent_grouping_kind(list(kind = "cube")),
    class = "marginplyr_error"
  )
  expect_match(
    conditionMessage(plan_kind),
    "do not define one unambiguous parent",
    fixed = TRUE
  )
})

test_that("a call deparse can write whole is carried through unchanged", {
  call <- quote(summarize_with_margins(data, units = sum(units)))
  expect_identical(
    share_call_text(call),
    paste(deparse(call, width.cutoff = 500L), collapse = "\n")
  )
})

test_that("a call text replaces only the part deparse cannot write", {
  call <- quote(summarize_with_margins(data, units = sum(units)))
  call[[2L]] <- new.env()

  expect_identical(
    str2lang(share_call_text(call)),
    quote(summarize_with_margins(`<environment>`, units = sum(units)))
  )
})

test_that("a call text replaces the smallest part it can", {
  call <- quote(summarize_with_margins(data, .grouping = rollup(region)))
  call[[3L]][[2L]] <- new.env()

  expect_identical(
    str2lang(share_call_text(call)),
    quote(summarize_with_margins(data, .grouping = rollup(`<environment>`)))
  )
})

test_that("a call text names a replaced part by the class it stood for", {
  call <- quote(summarize_with_margins(data))
  call[[2L]] <- structure(new.env(), class = c("lazy_thing", "environment"))

  expect_identical(
    str2lang(share_call_text(call)),
    quote(summarize_with_margins(`<lazy_thing>`))
  )
})

# jarl-ignore missing_argument: The empty call part is the behavior under test.
test_that("a call text carries an empty argument past the walk", {
  call <- quote(summarize_with_margins(data, , units = sum(units)))
  call[[2L]] <- new.env()

  expect_identical(
    str2lang(share_call_text(call)),
    quote(summarize_with_margins(`<environment>`, , units = sum(units)))
  )
})

test_that("a call text keeps a non-syntactic name the caller wrote", {
  call <- quote(summarize_with_margins(data, units = sum(x)))
  call[[2L]] <- new.env()
  call[[3L]][[2L]] <- as.name("unit count")

  expect_identical(
    str2lang(share_call_text(call)),
    quote(summarize_with_margins(`<environment>`, units = sum(`unit count`)))
  )
})

test_that("a dtplyr share reports no call rather than a parse error", {
  error <- expect_error(
    check_dtplyr_share_source(
      c(1, 2),
      share_output = "share",
      source_summary = "source",
      share_kind = "total",
      call_text = "summarize_with_margins(<environment>)"
    ),
    class = "marginplyr_share_cardinality_error"
  )
  expect_null(conditionCall(error))
})

test_that("a call text keeps a `NULL` the caller wrote", {
  # `NULL` is what an unreadable text and the text `"NULL"` both parse to, so
  # a walk that reads the parse for its answer replaces an argument
  # `deparse()` writes perfectly well -- and `.margin_label = NULL` is this
  # package's own idiom.
  call <- quote(summarize_with_margins(data, .margin_label = NULL))
  call[[2L]] <- new.env()

  expect_identical(
    str2lang(share_call_text(call)),
    quote(summarize_with_margins(`<environment>`, .margin_label = NULL))
  )
})

# Registry lookups guard against a caller inside this package introducing a
# share kind or adapter kind without supplying its executor.
test_that("unknown share registries fail at the lookup", {
  expect_error(
    share_adapter("missing-backend"),
    "Unknown contextual-share backend kind", fixed = TRUE
  )
  expect_error(
    share_kind_rule("missing-kind"),
    "Unknown contextual-share kind", fixed = TRUE
  )
})

# A public Total share requires a Grand total, while this internal reader can
# also answer a plan without one for callers checking the plan itself.
test_that("a plan without a Grand total has no Total denominator", {
  expect_identical(
    total_set_ids(list(
      sets = list("x"), by = character(), set_ids = 1L
    )),
    NA_integer_
  )
})

# A reflective lookup with no argument cannot name a share or data column.
test_that("a missing reflective lookup argument names no dependency", {
  expect_identical(
    reflective_lookup_symbols(quote(get()), character()), character()
  )
})

# Static name prediction must withhold input/function pairing when a template
# could not name all outputs. The mismatch is passed directly to the reader.
test_that("unknown across provenance stays unknown", {
  expect_identical(
    across_output_provenance(
      quote(dplyr::across(x, sum)), environment(), data.frame(x = 1L),
      output_names = c("other", "another"), expands_own_names = TRUE
    ),
    list(
      inputs = c(NA_character_, NA_character_),
      functions = c(NA_integer_, NA_integer_)
    )
  )
})

# The verb runs preflight first; this direct call protects the planner if an
# internal caller ever omits that step.
test_that("share planning still refuses a nested helper", {
  plan <- compile_grouping_spec(
    rollup(g), c("g", "v"), duplicates_choices = margin_duplicates_choices
  )
  expect_error(
    plan_share_expressions(
      list(invalid = rlang::quo(share_of_parent(v) + 1L)),
      data.frame(g = "a", v = 1L), plan, "set_id"
    ),
    "must be the complete right-hand side", fixed = TRUE
  )
})

# If analysis cannot uniquely identify a source, it cannot attach a
# cardinality check to an arbitrary record.
test_that("cardinality mapping skips an unanalyzed source", {
  requests <- list(list(
    kind = "parent", outputs = "part", sources = "total"
  ))
  expect_identical(share_cardinality_records(list(), requests), list())
})

# An absent `.grouping` is no rollup, so the Grouping specification's
# validator refuses it before any plan exists, `.by` or not.
test_that("a Parent share without a Grouping specification is refused", {
  data <- data.frame(a = "x", value = 1)
  calls <- list(
    rlang::expr(summarize_with_margins(
      data, total = sum(value), share = share_of_parent(total)
    )),
    rlang::expr(summarize_with_margins(
      data, total = sum(value), share = share_of_parent(total), .by = a
    ))
  )

  for (call in calls) {
    error <- expect_error(
      rlang::eval_tidy(call),
      "requires `.grouping` to be one pure `rollup\\(\\)`",
      info = rlang::expr_deparse(call)
    )
    expect_s3_class(error, "marginplyr_error")
  }
})

# Only a local input defers its selections to dplyr's execution, so a named
# `across()` over a lazy one is classified where selections are resolved first,
# and is refused in the same terms as a local one.
test_that("a named across() source over a lazy input is one packed column", {
  source <- dbplyr::lazy_frame(
    group = "a", v = 1, con = dbplyr::simulate_postgres()
  )
  condition <- expect_error(
    summarize_with_margins(
      source,
      tot = dplyr::across(v, sum),
      sh = share_of_parent(tot),
      .grouping = rollup(group)
    ),
    "a named `across\\(\\)` packs its outputs"
  )
  expect_s3_class(condition, "marginplyr_error")
  expect_match(conditionMessage(condition), "Drop the `tot =` name")
})
