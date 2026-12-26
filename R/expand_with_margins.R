#' Expand rows with SQL-style grouping margins
#'
#' [expand_with_margins()] returns one copy of each input row for every
#' grouping set, with the dimensions that set omits replaced by
#' `.margin_label`. It is what you would get by applying [dplyr::mutate()] to
#' set each omitted dimension to the label, once per grouping set, and
#' combining the copies with [dplyr::union_all()]. Use it when a later step
#' needs the rows behind each margin rather than one summary row per group:
#' a window function over every copy, or long data whose grouping columns
#' carry a `"Total"` category, for a plot or for a function that takes a
#' grouping column. [nest_with_margins()] holds the same rows as one nested
#' data frame per group.
#'
#' @section Differences from mutate() and union_all():
#' - The result is always ungrouped, whatever groups the input had, because
#'   a result combining several grouping sets has no single grouping to
#'   retain.
#' - Row order is unspecified. Use `.sort` for margins next to the rows they
#'   cover, or [dplyr::arrange()] for any other order.
#' - A character `.margin_label` changes a non-factor Margin dimension to
#'   character in every copy, detail rows included; see Value. Use
#'   `.margin_label = NULL` or `NA_character_` to keep its type.
#' - The result has `nrow(.data)` times the number of grouping sets rows.
#'
#' @section Calculations one summary pass cannot express:
#' A summary that needs both a group-level value and the rows behind it works
#' directly in [summarize_with_margins()] on a local data frame, because dplyr
#' hands the expression the whole group; against a database the same expression
#' has to compile to SQL aggregates, and a nested aggregate is rejected.
#' Expanding first gives ordinary window functions over the copies and stays
#' lazy, at the cost of one copy of the input per grouping set. *Fix a
#' nested-aggregate error on a database* in [Recipes for common reporting
#' tasks][recipes] works the case through. On a local data frame, the reason to
#' expand is the shape of the rows instead; see Description.
#'
#' [recipes]: https://sayuks.github.io/marginplyr/vignettes/recipes.html#fix-a-nested-aggregate-error-on-a-database
#'
#' @inheritParams summarize_with_margins
#' @section Behavior shared with the other Margin verbs:
#' These rules are stated once, in [margin_verbs], for every Margin verb:
#'
#' - [Fixed columns and Margin dimensions][margin_verbs]
#' - [Grouped and row-wise inputs][margin_verbs]
#' - [Grouping plan size][margin_verbs]
#' - [Option arguments][margin_verbs]
#' - [Result metadata][margin_verbs]
#' - [Grouping set identifiers][margin_verbs]
#' - [Margin order][margin_verbs]
#' - [Display labels and grouping identity][margin_verbs]
#' - [Arrow inputs][margin_verbs]
#' - [Database backend coverage][margin_verbs]
#' - [When marginplyr queries your data][margin_verbs]
#'
#' @return An ungrouped data frame, or a lazy table when `.data` is lazy,
#'   with one row per input row per grouping set. Its columns are the fixed
#'   `.by` keys, then the Margin dimensions, then `.id` when supplied, then
#'   the remaining input columns in input order. Its class follows
#'   [dplyr::mutate()] combined with [dplyr::union_all()], except for the
#'   leading class described in
#'   *[SQLite materialization][summarize_with_margins]* in
#'   [summarize_with_margins()]; see *[Result metadata][margin_verbs]* in
#'   [margin_verbs].
#'
#'   With a character `.margin_label`, the default, a Margin dimension that is
#'   not a factor becomes character so that it can hold the label. On a lazy
#'   input the text is the backend's own cast, which can differ from a local
#'   result's; *Converted dimension text* in [Database and lazy backends][db]
#'   tabulates it. When the text matters, give the column the type you want with
#'   [dplyr::mutate()] first. A factor dimension instead gains the label as a
#'   new level. `.margin_label = NULL` or `NA_character_` keeps every
#'   dimension's type and marks margin copies with a missing value.
#'
#'   [db]: https://sayuks.github.io/marginplyr/vignettes/database_backends.html#converted-dimension-text
#' @family summarize and expand data with margins
#' @export
#' @examples
#' # Expand a single month's source rows into store, region, and company
#' # branches. Summarizing the expanded rows later reproduces the margins.
#' january_sales <- dplyr::filter(
#'   retail_sales,
#'   year == 2026L,
#'   month == "Jan"
#' )
#' expanded <- expand_with_margins(
#'   .data = january_sales,
#'   .grouping = rollup(region, store),
#'   .id = "set"
#' )
#' expanded
#'
#' # A window function over every copy: each source row's share of its
#' # store's, its region's, and the company's revenue. Grouping by `set` keeps
#' # each grouping set's copies apart.
#' expanded |>
#'   dplyr::mutate(
#'     share = revenue / sum(revenue),
#'     .by = c(set, region, store)
#'   ) |>
#'   dplyr::select(set, region, store, product, revenue, share)
#'
#' # Long data with an "All regions" category, ready for a plot or a function
#' # that takes a grouping column.
#' january_sales |>
#'   expand_with_margins(
#'     .grouping = rollup(region),
#'     .margin_label = "All regions"
#'   ) |>
#'   dplyr::count(region, channel, wt = revenue, name = "revenue")
#'
#' # Persistent groups become fixed keys for this operation, then the expanded
#' # result is returned ungrouped.
#' grouped_expansion <- january_sales |>
#'   dplyr::group_by(channel) |>
#'   expand_with_margins(
#'     .grouping = rollup(region, store)
#'   )
#' dplyr::group_vars(grouped_expansion)
#'
#' # A simulated SQLite table shows the portable UNION ALL translation: one
#' # branch per grouping set, after two `WHERE (0)` branches that only fix the
#' # column types. Runs only when RSQLite is installed, which renders SQLite
#' # SQL.
#' source(system.file("suggests", "guard.R", package = "marginplyr"))
#' if (marginplyr_suggest_available("RSQLite")) {
#'   sqlite_sales <- dbplyr::tbl_lazy(
#'     dplyr::select(january_sales, region, revenue),
#'     con = dbplyr::simulate_sqlite()
#'   )
#'   sqlite_sales |>
#'     expand_with_margins(.grouping = rollup(region)) |>
#'     dplyr::show_query()
#' }
expand_with_margins <- function(.data,
                                .by = NULL,
                                .grouping = NULL,
                                .margin_label = "Total",
                                .margin_label_position = c("last", "first"),
                                .check_margin_label = is.data.frame(.data),
                                .duplicates = c("error", "drop", "keep"),
                                .id = NULL,
                                .sort = c("none", "last", "first")) {
  force(.data)
  suspendInterrupts({
    # The scope is read from this live frame by active_sent_query_scope().
    sent_query_scope <- reset_sent_queries() # nolint: object_usage_linter.
  })
  call <- rlang::current_call()
  with_dplyr_methods({
    with_margin_error_call(
      {
        assert_margin_input(.data)
        assert_reusable_margin_input(.data)
      },
      call = call
    )
    grouping_quo <- capture_public_grouping(
      rlang::enquo0(.grouping), substitute(.grouping)
    )
    by_quo <- rlang::enquo(.by)

    operation <- with_duckplyr_prudence(.data, call, prepare_margin_operation(
      .data,
      by_quo = by_quo,
      grouping_quo = grouping_quo,
      .margin_label = .margin_label,
      .margin_label_position = .margin_label_position,
      .check_margin_label = .check_margin_label,
      .duplicates = .duplicates,
      .sort = .sort,
      duplicates_choices = margin_duplicates_choices,
      # An expansion branch is the input's own rows, so every column of the
      # input reaches the result and none of them is summarised away.
      carried_columns = function(data_vars, plan) data_vars,
      .id = .id,
      strip_duckplyr = TRUE,
      call = call
    ))
    execution <- with_duckplyr_prudence(
      .data, call, execute_margin_expand(operation)
    )
    type_anchor_columns <- if (live_sqlite_margin_result(operation)) {
      operation$data_vars
    } else {
      character()
    }
    result <- with_duckplyr_prudence(.data, call, finalize_margin_operation(
      operation, execution, type_anchor_columns = type_anchor_columns,
      sql_env_column = operation$backend$is_sql &&
        ".env" %in% c(operation$data_vars, operation$set_id_name)
    ))
    as_duckplyr_result(result, .data, expansion = TRUE, call = call)
  })
}

execute_margin_expand <- function(operation) {
  check_margin_operation(operation)
  validate_margin_operation(
    operation,
    on_observed_collision = abort_observed_label_collision
  )
  # Expansion always uses the portable adapter, so a Margin order always reads
  # its Grouping bits from a per-branch identifier literal.
  sort_id <- margin_sort_identifier(
    operation,
    set_id_name = operation$set_id_name,
    used_names = operation$data_vars
  )
  set_id_name <- if (is.null(sort_id)) operation$set_id_name else sort_id

  result <- with_margin_error_call(
    expand_margin_union(
      prepare_packed_union_input(operation),
      plan = operation$plan,
      margin_labels = operation$margin_labels,
      column_info = operation$column_info,
      backend = operation$backend,
      set_id_name = set_id_name
    ),
    call = operation$call
  )
  new_margin_execution(
    result,
    sort_id = sort_id,
    declared_types = if (sqlite_declared_type_result(operation) &&
                           !is.null(operation$set_id_name)) {
      stats::setNames("integer", operation$set_id_name)
    } else {
      character()
    }
  )
}
