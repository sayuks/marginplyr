#' Nest data with SQL-style grouping margins
#'
#' @description
#' [nest_with_margins()] creates one nested data frame for every group in every
#' grouping set. It is a margin-aware counterpart of [tidyr::nest()] with
#' `.by`, and works with local data frames and `dtplyr` steps.
#'
#' Use it to keep the source rows behind each detail, subtotal, and total
#' row, for example to feed each to its own report section, or to keep a
#' `dtplyr` result lazy. Use [nest_by_with_margins()] instead when the next
#' step computes one value per nested table with ordinary [dplyr::mutate()]
#' calls; *Choosing a nesting verb* compares the two. With the default
#' `.keep = FALSE`, `tidyr::unnest(result, data)` on a local result gives the
#' rows [expand_with_margins()] returns for the same other arguments, in some
#' order.
#'
#' @section Differences from nest():
#' - The result is always ungrouped, whatever groups the input had, because
#'   a result combining several grouping sets has no single grouping to
#'   retain.
#' - Row order is unspecified. Use `.sort` for margins next to the rows they
#'   cover, or [dplyr::arrange()] for any other order.
#' - A character `.margin_label` changes a non-factor Margin dimension to
#'   character in the outer columns; see Value. Use `.margin_label = NULL` or
#'   `NA_character_` to keep its type.
#' - Every non-key column goes into one list column. The full `...` column
#'   specification, several list columns, and `.names_sep` are not
#'   implemented.
#' - `.keep = TRUE` also puts the original keys in each nested data frame,
#'   which [tidyr::nest()] does when the keys are selected, as in
#'   `nest(data = everything(), .by = region)`. It is a logical argument
#'   because the Margin dimensions must stay outside to identify detail,
#'   subtotal, and total rows. The kept keys come first in each nested data
#'   frame, in the order of the outer columns, followed by the other columns
#'   in input order; [tidyr::nest()] keeps input order. Because the kept
#'   keys share their names with the outer columns, [tidyr::unnest()] needs
#'   `names_sep` for such a result.
#' - An empty input returns zero outer rows, as [tidyr::nest()] does.
#'
#' @section Choosing a nesting verb:
#' | | `nest_with_margins()` | `nest_by_with_margins()` |
#' |---|---|---|
#' | Result | Ungrouped | Row-wise by every outer column |
#' | `mutate(n = nrow(data))` | Adds nothing, no error | One value per row |
#' | `dtplyr` input | Stays lazy until collected | Collected when called |
#' | `.key = NULL` | Uses `"data"` | Error |
#' | Empty input, no key in the call | Zero rows | One row |
#' | Outer key named `.rows` | Allowed | Refused |
#'
#' On an ungrouped result, `data` in [dplyr::mutate()] is the whole list
#' column and [nrow()] of a list is `NULL`, so compute over its elements
#' with [lapply()], [vapply()], or `purrr::map()`, as the examples do.
#' *Nest locally or with dtplyr* in [Get started][started] shows both verbs
#' side by side.
#'
#' [started]: https://sayuks.github.io/marginplyr/vignettes/get_started.html#nest-locally-or-with-dtplyr
#'
#' @section Nested data frames:
#' The list column is a regular list of data frames holding the input's
#' non-key columns; a `vctrs::list_of` subclass is not promised. Nor is the
#' class of its elements, which is a tibble for a local input
#' and a data table under `dtplyr`. Call `lapply(result$data,
#' tibble::as_tibble)` when one element class is needed across backends.
#'
#' Each nested data frame has one row per source row it stands for, even when
#' every input column is a key and `.keep` does not put them back; such a
#' cell is a zero-column tibble on both backends. A `dtplyr` input cannot
#' carry rows without columns at all: `dtplyr::lazy_dt(data.frame(row.names =
#' 1:3))` is already empty, so nest such an input locally.
#'
#' Columns inside the nested data frames keep their original values,
#' variable labels, and classes, `.keep = TRUE` keys included. `.id` is an
#' outer key and is not included inside the nested data.
#'
#' No input column name is reserved for internal bookkeeping. Temporary
#' grouping-set and `.keep` columns are generated collision-free and removed
#' before the result is returned.
#'
#' @section dtplyr inputs:
#' On a `dtplyr` step, [nest_with_margins()] builds a lazy step and returns
#' it unexecuted; no row is processed until you collect it. To recover the
#' types and factor levels of the step's columns, marginplyr may evaluate a
#' zero-row version of its sources. A derived step whose types cannot be found
#' that way is refused; call [dplyr::collect()] on it explicitly and pass the
#' data frame.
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
#'
#' @param .data A local data frame or a `dtplyr` step. Other lazy tables are
#'   not supported because nesting creates list columns.
#' @param .key A string naming the list column. As in [tidyr::nest()],
#'   `NULL` uses `"data"`.
#' @param .keep Should fixed `.by` columns and Margin dimensions also be kept
#'   inside each nested data frame? If `TRUE`, the nested columns contain their
#'   original, pre-margin values rather than `.margin_label`.
#' @param .duplicates `"error"` or `"drop"`, and nothing else; see
#'   *[Option arguments][margin_verbs]* in [margin_verbs]. A duplicate is a
#'   grouping set whose columns are the same as an earlier set's once the
#'   Grouping specification is expanded, as in
#'   `grouping_sets(region, store, region)`. `"error"` (the default) refuses
#'   the call and names the positions; `"drop"` keeps the first occurrence of
#'   each set and removes the rest. Nesting does not support the `"keep"`
#'   policy available in [summarize_with_margins()] and
#'   [expand_with_margins()].
#'
#' @return For a local input, an ungrouped data frame with one row per group
#'   per grouping set. Its columns are the fixed `.by` keys, then the Margin
#'   dimensions, then `.id` when supplied, then the list column named by
#'   `.key`. Its outer class follows [tidyr::nest()], so a plain data frame
#'   nests to a tibble; see *[Result metadata][margin_verbs]* in
#'   [margin_verbs]. A `dtplyr` input returns a lazy `dtplyr` step until
#'   collected.
#'
#'   With a character `.margin_label`, the default, an outer Margin
#'   dimension that is not a factor becomes character so that it can hold the
#'   label, while the nested columns keep their original types. A factor
#'   dimension instead gains the label as a new level.
#' @family summarize and expand data with margins
#' @export
#' @examples
#' # Keep the source rows behind each store, region subtotal, and company
#' # total so they can feed separate report sections.
#' january_sales <- dplyr::filter(
#'   retail_sales,
#'   year == 2026L,
#'   month == "Jan"
#' )
#' nested <- nest_with_margins(
#'   .data = january_sales,
#'   .grouping = rollup(region, store)
#' )
#' # The result is a tibble, which prints each nested table as its dimensions.
#' head(nested)
#' nested$data[[1]]
#'
#' # Compute over the list column element by element. `.id` records each
#' # row's grouping set and `.sort` puts each subtotal after its stores.
#' january_sales |>
#'   nest_with_margins(
#'     .grouping = rollup(region, store),
#'     .id = "set",
#'     .sort = "last"
#'   ) |>
#'   dplyr::mutate(
#'     records = vapply(data, nrow, integer(1)),
#'     revenue = vapply(data, function(d) sum(d$revenue), numeric(1))
#'   )
#'
#' # Keep original region and store values inside each nested table as well.
#' # The outer columns still identify the margin level.
#' nested_with_keys <- nest_with_margins(
#'   .data = january_sales,
#'   .grouping = rollup(region, store),
#'   .keep = TRUE
#' )
#' names(nested_with_keys$data[[1]])
#' total <- dplyr::filter(
#'   nested_with_keys,
#'   region == "Total",
#'   store == "Total"
#' )
#' unique(total$data[[1]][c("region", "store")])
#'
#' # NULL uses the same default list-column name as tidyr::nest().
#' names(nest_with_margins(
#'   .data = january_sales,
#'   .by = region,
#'   .key = NULL
#' ))
#'
#' # Existing groups become fixed outer keys, while the result itself is
#' # ungrouped.
#' grouped_nested <- retail_sales |>
#'   dplyr::group_by(year) |>
#'   nest_with_margins(
#'     .grouping = rollup(region, store)
#'   )
#' dplyr::group_vars(grouped_nested)
#'
#' # The same operation stays lazy for a dtplyr input until collect().
#' # Runs only when a recent enough dtplyr is installed.
#' source(system.file("suggests", "guard.R", package = "marginplyr"))
#' if (marginplyr_suggest_available("dtplyr")) {
#'   nested_dt <- january_sales |>
#'     dtplyr::lazy_dt() |>
#'     nest_with_margins(
#'       .grouping = rollup(region, store)
#'     )
#'   print(class(nested_dt))
#'   dplyr::collect(nested_dt)
#' }
nest_with_margins <- function(.data,
                              .by = NULL,
                              .grouping = NULL,
                              .margin_label = "Total",
                              .margin_label_position = c("last", "first"),
                              .check_margin_label = is.data.frame(.data),
                              .duplicates = c("error", "drop"),
                              .id = NULL,
                              .sort = c("none", "last", "first"),
                              .key = "data",
                              .keep = FALSE) {
  force(.data)
  suspendInterrupts({
    # The scope is read from this live frame by active_sent_query_scope().
    sent_query_scope <- reset_sent_queries() # nolint: object_usage_linter.
  })
  call <- rlang::current_call()
  with_dplyr_methods({
    if (is.null(.key)) {
      .key <- "data"
    }
    grouping_quo <- capture_public_grouping(
      rlang::enquo0(.grouping), substitute(.grouping)
    )
    by_quo <- rlang::enquo(.by)

    nest_margin_pipeline(
      .data = .data,
      by_quo = by_quo,
      grouping_quo = grouping_quo,
      .margin_label = .margin_label,
      .margin_label_position = .margin_label_position,
      .check_margin_label = .check_margin_label,
      .duplicates = .duplicates,
      .sort = .sort,
      .id = .id,
      .key = .key,
      .keep = .keep,
      call = call,
      rowwise = FALSE
    )
  })
}

# The nesting verbs narrow the Margin `.duplicates` vocabulary and do not offer
# `"keep"`. See the note in R/margin-operation.R on why the formals still spell
# it out.
nest_duplicates_choices <- c("error", "drop")

# Prepare and fold either nesting verb. The ordinary result stays lazy for a
# lazy input. A row-wise request requires representable outer keys and returns
# a row-wise local table, with one schema-shaped empty cell for a keyless
# empty input.
nest_margin_pipeline <- function(.data,
                                 by_quo,
                                 grouping_quo,
                                 .margin_label,
                                 .margin_label_position,
                                 .check_margin_label,
                                 .duplicates,
                                 .sort,
                                 .id,
                                 .key,
                                 .keep,
                                 call,
                                 rowwise) {
  stopifnot(rlang::is_quosure(by_quo), rlang::is_quosure(grouping_quo))

  with_margin_error_call(
    {
      # General admission first, then the narrower constraint: an input dplyr
      # cannot group is not a nesting problem, and reporting it as one would
      # answer a caller who supplied a matrix with the classes that nest.
      assert_margin_input(.data)
      assert_nest_possible(.data)
      assert_logical_scalar(.keep)
      # Use the stored string before name interpolation can dispatch methods.
      if (is.character(.key)) {
        attributes(.key) <- NULL
      }
      assert_string_scalar(.key)
      if (is.na(.key)) {
        abort_marginplyr("{.arg .key} must not be missing.")
      }
      if (!nzchar(.key)) {
        abort_marginplyr("{.arg .key} must not be empty.")
      }
      options <- normalize_margin_options(
        .margin_label = .margin_label,
        .margin_label_position = .margin_label_position,
        .check_margin_label = .check_margin_label,
        .duplicates = .duplicates,
        .sort = .sort,
        duplicates_choices = nest_duplicates_choices,
        .id = .id
      )
      set_id_name <- options$set_id_name
      .margin_label <- options$margin_label
      .margin_label_position <- options$margin_label_position
      .check_margin_label <- options$check_margin_label
      .duplicates <- options$duplicates
      .sort <- options$sort
      check_margin_id_collision(set_id_name, .key, "nesting `.key`")
    },
    call = call
  )

  operation <- prepare_margin_operation(
    .data,
    by_quo = by_quo,
    grouping_quo = grouping_quo,
    .margin_label = .margin_label,
    .margin_label_position = .margin_label_position,
    .check_margin_label = .check_margin_label,
    .duplicates = .duplicates,
    .sort = .sort,
    duplicates_choices = nest_duplicates_choices,
    # Every input column remains an outer key or enters a cell; both roles
    # need source metadata (#421).
    carried_columns = function(data_vars, plan) data_vars,
    .id = set_id_name,
    validate_plan_names = function(fixed, dimensions, data_vars, complete) {
      check_nest_output_names(
        c(fixed$columns, dimensions), set_id_name, .key, rowwise
      )
    },
    call = call
  )
  # data.table cannot group a raw or list-based key or dimension, which this
  # verb's reference groups after collecting the step (ADR 0044). Such a step
  # is collected here, after admission; every other keeps the deferred fold
  # (ADR 0042). The read is the verb's documented collection (ADR 0020).
  collected_dtplyr <- rowwise && dtplyr_ungroupable_keys(operation)
  if (collected_dtplyr) {
    # A refusal the step's schema decides is raised before the step is
    # collected (#1943, #2007). The observed-collision check reads rows and
    # waits for the local validation after the collect.
    schema_only <- operation
    schema_only$check_margin_label <- FALSE
    validate_margin_operation(
      schema_only,
      on_observed_collision = abort_observed_label_collision
    )
    operation <- collect_dtplyr_operation(operation)
  }
  execution <- execute_margin_nest(
    operation,
    .key = .key,
    .keep = .keep,
    rowwise = rowwise
  )
  result <- finalize_margin_operation(operation, execution)
  if (!rowwise) {
    return(result)
  }

  # dtplyr's collect() does not forward name repair to its tibble conversion.
  is_dtplyr <- identical(operation$backend$kind, "dtplyr")
  result <- if (is_dtplyr) {
    dplyr::as_tibble(result, .name_repair = "minimal")
  } else {
    dplyr::collect(result)
  }
  if (
    nrow(result) == 0L &&
      length(c(operation$plan$by, operation$plan$dimensions)) == 0L
  ) {
    # The prepared proxy already holds the payload schema. Recollecting the
    # input would execute its upstream dtplyr operations again (ADR 0020).
    columns <- proxy_columns(operation$data_proxy, operation$data_vars)
    columns <- lapply(columns, vctrs::vec_slice, integer())
    cell <- if (is_dtplyr && length(columns) > 0L) {
      # The stock data.frame converter admits `.SD` without dispatching the
      # generated payload through caller-registered frame methods (ADR 0016).
      converter <- utils::getFromNamespace(
        "as.data.table.data.frame", "data.table"
      )
      converter(tibble::new_tibble(columns, nrow = 0L))
    } else {
      tibble::new_tibble(columns, nrow = 0L)
    }
    cell <- restore_margin_frame_metadata(
      cell, margin_nest_frame_metadata(
        operation$data_proxy, operation$data_vars, operation$plan,
        operation$backend$kind, rowwise, .keep
      )[[1L]]
    )
    id <- operation$set_id_name
    result <- tibble::new_tibble(
      stats::setNames(c(if (!is.null(id)) list(1L), list(list(cell))),
                      c(id, .key)),
      nrow = 1L
    )
  }
  if (collected_dtplyr) {
    result[[.key]] <- lapply(result[[.key]], dtplyr_nest_cell)
  }
  group_cols <- setdiff(colnames(result), .key)
  with_margin_column_aliases(result, names(result), function(data, safe_name) {
    columns <- vapply(group_cols, safe_name, character(1), USE.NAMES = FALSE)
    dplyr::rowwise(data, dplyr::all_of(columns))
  })
}

# Whether a prepared dtplyr operation has a fixed key or Margin dimension
# whose type data.table cannot group.
dtplyr_ungroupable_keys <- function(operation) {
  if (!identical(operation$backend$kind, "dtplyr")) {
    return(FALSE)
  }
  keys <- c(operation$plan$by, operation$plan$dimensions)
  types <- vapply(
    keys, function(col) typeof(operation$data_proxy[[col]]), character(1)
  )
  any(types %in% c("raw", "list"))
}

# The same prepared operation over the collected rows of its dtplyr step, so
# that label validation and nesting run on the local path. The plan and labels
# were resolved from the step's schema, which the collected frame shares; the
# column information is backend-specific, so it is read again locally. Every
# input column is carried, as `nest_margin_pipeline()` prepares it.
collect_dtplyr_operation <- function(operation) {
  # dtplyr's collect() does not forward name repair to its tibble conversion.
  data <- tibble::as_tibble(operation$data, .name_repair = "minimal")
  operation$data <- data
  operation$data_proxy <- data
  operation$backend <- grouping_backend(data)
  operation$column_info <- margin_column_info(
    data, operation$plan$dimensions,
    backend = operation$backend, carried = operation$data_vars
  )
  operation
}

# A cell nested on the local path as the deferred dtplyr fold builds one: a
# data.table, or a zero-column tibble for an empty payload.
dtplyr_nest_cell <- function(cell) {
  if (length(cell) == 0L) {
    return(cell)
  }
  # The stock data.frame converter keeps generated conversion out of caller S3
  # lookup (ADR 0016).
  converter <- utils::getFromNamespace("as.data.table.data.frame", "data.table")
  restore_margin_frame_metadata(converter(cell), margin_frame_metadata(cell))
}

# Check known outer names before typed metadata, then again after selections
# resolve. A row-wise result requires identifiers dplyr can represent.
check_nest_output_names <- function(group_cols, set_id_name, .key, rowwise) {
  if (rowwise && ".rows" %in% c(group_cols, set_id_name)) {
    abort_marginplyr(c(
      "{.var .rows} cannot be a row-wise identifier.",
      i = "Rename that outer key or use {.fun nest_with_margins}."
    ))
  }
  if (.key %in% group_cols) {
    # cli reads an expression opening with a dot as one of its own styles.
    abort_marginplyr(paste0(
      "{.arg .key} ({.var {(.key)}}) must not be a ",
      "grouping column."
    ))
  }
  invisible(NULL)
}

# Fold a prepared Margin operation into cells after nesting-specific admission.
execute_margin_nest <- function(operation, .key, .keep, rowwise = FALSE) {
  check_margin_operation(operation)
  with_margin_error_call(
    {
      plan <- operation$plan
      group_cols <- c(plan$by, plan$dimensions)
      if (identical(operation$backend$kind, "local")) {
        validate_margin_operation(
          operation,
          on_observed_collision = abort_observed_label_collision
        )
        sorting <- margin_sorting(operation)
        set_col <- operation$set_id_name %||% new_margin_internal_names(
          1L, c(operation$data_vars, .key), prefix = "..marginplyr_nest_"
        )
        metadata <- margin_nest_frame_metadata(
          operation$data_proxy, operation$data_vars, plan,
          operation$backend$kind, rowwise, .keep
        )
        # `names()`, not `data_vars`: sf's `select()`, which `data_vars` is
        # read through, puts a data-frame-backed sf's geometry columns last.
        payload <- setdiff(names(operation$data), group_cols)
        if (.keep) {
          payload <- c(group_cols, payload)
        }
        branches <- Map(function(set, id) {
          keys <- unique(c(plan$by, set))
          branch <- nest_margin_local_columns(
            operation$data, keys, payload, .key, metadata[[id]],
            operation$column_info$labels,
            rowwise && length(group_cols) == 0L
          )
          branch <- label_margin_branch(
            branch, plan, set, operation$margin_labels,
            operation$column_info$prototypes, operation$column_info$factors
          )
          add_grouping_set_id(branch, set_col, id, FALSE)
        }, plan$sets, plan$set_ids)
        result <- combine_margin_branches(branches)
        if (is.null(operation$set_id_name) && !sorting) {
          result <- drop_margin_columns(result, set_col)
        }
        result <- restore_native_nest_frame(
          result, identical(class(operation$data_proxy),
                            c("data.table", "data.frame"))
        )
        return(new_margin_execution(
          result, sort_id = if (sorting) set_col else NULL,
          factor_info = Filter(function(info) info$col %in% group_cols,
                               operation$column_info$factors)
        ))
      }

      internal_names <- new_margin_internal_names(
        as.integer(is.null(operation$set_id_name)) +
          (if (.keep) length(group_cols) else 0L) +
          length(plan$dimensions),
        used_names = unique(c(
          operation$data_vars,
          operation$set_id_name,
          .key
        )),
        prefix = "..marginplyr_nest_",
        backend = operation$backend
      )
      set_col <- if (is.null(operation$set_id_name)) {
        internal_names[[1L]]
      } else {
        operation$set_id_name
      }
      available_names <- if (is.null(operation$set_id_name)) {
        internal_names[-1L]
      } else {
        internal_names
      }
      keep_cols <- if (.keep && length(group_cols) > 0L) {
        stats::setNames(
          utils::head(available_names, length(group_cols)),
          group_cols
        )
      } else {
        character()
      }
      identity_cols <- stats::setNames(
        utils::tail(available_names, length(plan$dimensions)),
        plan$dimensions
      )
      data <- prepare_packed_union_input(operation)
      column_info <- operation$column_info
      if (length(keep_cols) > 0L) {
        data <- margin_safe_column_reads(
          data, group_cols,
          function(source, safe_name) {
            keep_exprs <- lapply(group_cols, function(col) {
              margin_column_pronoun(safe_name(col))
            })
            names(keep_exprs) <- unname(keep_cols)
            dplyr::mutate(source, !!!keep_exprs)
          }
        )
        # A `.keep` copy is made here, after `prepare_margin_operation()` read
        # the input's schema, so no `factor_info` entry names it and the encode
        # arm would not see it. The copy holds the source column's values, so
        # the source column's entry describes it under the internal name. It
        # carries no Margin label, which is what puts it on the same route as a
        # payload column: rebuilt on its declared levels with none appended.
        column_info$factors <- c(
          column_info$factors,
          lapply(
            Filter(
              function(info) info$col %in% names(keep_cols),
              column_info$factors
            ),
            function(info) {
              info$col <- unname(keep_cols[[info$col]])
              info
            }
          )
        )
      }

      # The outer keys are display values after expansion. Copies of the
      # original dimensions keep distinct source groups separate while each
      # branch is nested, including values with the same character rendering.
      factors_by_col <- stats::setNames(
        column_info$factors,
        vapply(column_info$factors, function(info) info$col, character(1))
      )
      identity_encoded <- vapply(
        plan$dimensions,
        function(col) {
          info <- factors_by_col[[col]]
          !is.null(info) && isTRUE(info$has_na_in_level) &&
            isTRUE(info$preserve_missing_value)
        },
        logical(1)
      )
      if (length(identity_cols) > 0L) {
        data <- margin_safe_column_reads(
          data, plan$dimensions,
          function(source, safe_name) {
            identity_exprs <- lapply(
              plan$dimensions,
              function(col) {
                value <- margin_column_pronoun(safe_name(col))
                if (!identity_encoded[[col]]) {
                  return(value)
                }
                # data.table groups factors by their stored codes.
                deferred_export_call(
                  "base", "as.integer",
                  deferred_export_call("base", "unclass", value)
                )
              }
            )
            names(identity_exprs) <- unname(identity_cols)
            dplyr::mutate(source, !!!identity_exprs)
          }
        )
      }
      identity_missing <- lapply(
        plan$dimensions,
        function(col) {
          if (identity_encoded[[col]]) {
            NA_integer_
          } else {
            column_info$prototypes[[col]]
          }
        }
      )
      names(identity_missing) <- plan$dimensions

      validate_margin_operation(
        operation,
        on_observed_collision = abort_observed_label_collision
      )

      expanded <- expand_margin_union(
        data,
        plan = plan,
        margin_labels = operation$margin_labels,
        column_info = column_info,
        backend = operation$backend,
        set_id_name = set_col,
        identity_cols = identity_cols,
        identity_missing = identity_missing,
        # Rows that will be folded into cells may carry a type data.table's
        # `funion()` refuses (#1879); any other input keeps the native union.
        rbind_branches = any(vapply(
          operation$data_proxy, typeof, character(1)
        ) %in% c("raw", "complex"))
      )

      # Nesting always expands through the portable adapter and already carries
      # a Grouping set identifier, so a Margin order costs it no column of its
      # own; the identifier is retained past the nest and dropped once the
      # finalizer has ordered by it.
      sorting <- margin_sorting(operation)
      # One split, read by both halves: what is folded into a cell is rebuilt
      # here, and what stays a column of its own is what the finalizer is left.
      # Deriving the two separately would let them drift into a finalizer that
      # rebuilds a column the fold has taken away, or skips one it kept.
      folded <- vapply(
        column_info$factors,
        function(info) !(info$col %in% group_cols),
        logical(1)
      )
      # Before the fold, because that is the last point a payload column is a
      # column. The union has already turned the values on a declared NA level
      # into missing, so rebuilding inside the cell would restore the level
      # with nothing left on it (#421).
      expanded <- restore_margin_factors(
        expanded,
        factor_info = column_info$factors[folded],
        margin_labels = operation$margin_labels,
        position = operation$margin_label_position
      )
      labels <- column_info$labels
      if (length(keep_cols) > 0L) {
        kept <- labels[intersect(names(labels), names(keep_cols))]
        names(kept) <- unname(keep_cols[names(kept)])
        labels <- c(labels, kept)
      }
      expanded <- restore_margin_variable_labels(expanded, labels)
      new_margin_execution(
        nest_expanded_margins(
          expanded,
          group_cols = group_cols,
          set_col = set_col,
          identity_cols = identity_cols,
          keep_cols = keep_cols,
          .key = .key,
          frame_metadata = margin_nest_frame_metadata(
            operation$data_proxy, operation$data_vars, plan,
            operation$backend$kind, rowwise, .keep
          ),
          drop_set_col = is.null(operation$set_id_name) && !sorting
        ),
        sort_id = if (sorting) set_col else NULL,
        factor_info = column_info$factors[!folded]
      )
    },
    call = operation$call
  )
}

# Restore the standard direct data.table outer representation from its own
# generated empty template, without importing source structural metadata.
restore_native_nest_frame <- function(result, data_table) {
  if (!data_table) {
    return(result)
  }
  constructor <- utils::getFromNamespace("data.table", "data.table")
  dplyr::dplyr_reconstruct(result, constructor())
}

# Build one deferred dtplyr cell from named source columns. An empty payload
# retains its native group row count in a zero-column frame.
nest_cell_expr <- function(cell_cols) {
  if (length(cell_cols) == 0L) {
    # A columnless data.table cannot represent source rows; a tibble can.
    return(deferred_export_call("dplyr", "tibble", .rows = quote(dplyr::n())))
  }
  # Pronouns prevent dtplyr from reading source columns T and F as constants.
  columns <- rlang::set_names(
    lapply(unname(cell_cols), margin_column_pronoun), names(cell_cols)
  )
  # The native list converter refuses .SD as a column name.
  special <- intersect(names(columns), ".SD")
  aliases <- new_margin_internal_names(
    length(special), used_names = names(columns), prefix = "..marginplyr_cell_"
  )
  names(columns)[match(special, names(columns))] <- aliases
  # The stock list method keeps generated conversion out of caller S3 lookup.
  cell <- deferred_private_call(
    "data.table", "as.data.table.list",
    deferred_export_call("base", "list", !!!columns)
  )
  if (length(special) > 0L) {
    cell <- deferred_export_call(
      "data.table", "setnames", cell, aliases, special
    )
  }
  cell
}

# Fold expanded rows into cells by fixed keys, set identifier, and original
# typed dimension keys. Displayed dimensions take one representative per cell.
# dtplyr uses safe aliases during the fold, then restores public names;
# private identity columns are removed from the result.
nest_expanded_margins <- function(.data,
                                  group_cols,
                                  set_col,
                                  identity_cols,
                                  keep_cols,
                                  .key,
                                  frame_metadata = list(),
                                  drop_set_col = TRUE) {
  outer_cols <- c(group_cols, set_col, unname(identity_cols))
  with_margin_column_aliases(.data, outer_cols, function(.data, alias_name) {
    set_col <- alias_name(set_col)
    outer_cols <- vapply(
      outer_cols, alias_name, character(1), USE.NAMES = FALSE
    )
    cell_cols <- rlang::set_names(
      setdiff(margin_col_names(.data), outer_cols)
    )
    if (length(keep_cols) > 0L) {
      # `.keep = TRUE` nests a copy of each grouping column, made upstream under
      # an internal name so that the outer key and the copy can disagree. The
      # cell gives each copy back the name the caller wrote, and the grouping
      # columns lead it. `order()` is stable, so the rest keep the order the
      # input gave them.
      restored <- match(unname(cell_cols), unname(keep_cols))
      named <- !is.na(restored)
      names(cell_cols)[named] <- names(keep_cols)[restored[named]]
      leading <- match(
        names(cell_cols),
        group_cols,
        nomatch = length(cell_cols) + 1L
      )
      cell_cols <- cell_cols[order(leading)]
    }

    margin_safe_column_reads(
      .data, margin_col_names(.data),
      function(source, safe_name) {
        safe_cells <- stats::setNames(
          vapply(unname(cell_cols), safe_name, character(1), USE.NAMES = FALSE),
          names(cell_cols)
        )
        safe_outer <- vapply(
          outer_cols, safe_name, character(1), USE.NAMES = FALSE
        )
        display_cols <- vapply(
          names(identity_cols),
          function(col) safe_name(alias_name(col)),
          character(1), USE.NAMES = FALSE
        )
        display_exprs <- rlang::set_names(lapply(display_cols, function(col) {
          value <- margin_column_pronoun(col)
          size <- deferred_export_call("vctrs", "vec_size", value)
          index <- deferred_export_call(
            "base", "seq_len", deferred_export_call("base", "min", size, 1L)
          )
          deferred_export_call("vctrs", "vec_slice", value, index)
        }), display_cols)
        cell <- nest_cell_expr(safe_cells)
        if (length(frame_metadata) > 0L) {
          cell <- rlang::call2(
            marginplyr_private_call("restore_margin_cell_metadata"),
            cell, margin_metadata_literal(frame_metadata),
            margin_column_pronoun(safe_name(set_col))
          )
        }
        wrapper <- deferred_export_call("base", "list", cell)
        result <- dplyr::summarize(
          source,
          "{.key}" := !!wrapper,
          !!!display_exprs,
          .by = dplyr::all_of(setdiff(safe_outer, display_cols))
        )

        if (drop_set_col) {
          result <- drop_margin_columns(result, safe_name(set_col))
        }
        if (length(identity_cols) > 0L) {
          result <- drop_margin_columns(result, unname(identity_cols))
        }
        result
      },
      reserved = .key
    )
  }, reserved = .key, unsafe = ".rows")
}

utils::globalVariables(":=")

# Partition original local vectors before any grouping-set common-type binding.
# Cells carry native slices, source labels and selected frame metadata.
nest_margin_local_columns <- function(data, keys, payload, key, metadata,
                                      labels, rowwise) {
  columns <- proxy_columns(data, unique(c(keys, payload)))
  frame <- tibble::new_tibble(columns, nrow = nrow(data))
  groups <- vctrs::vec_group_loc(frame[keys])
  if (rowwise && length(keys) == 0L && nrow(frame) == 0L) {
    groups <- list(key = tibble::new_tibble(list(), nrow = 1L),
                   loc = list(integer()))
  }
  cells <- vctrs::vec_chop(frame[payload], groups$loc)
  cells <- lapply(cells, restore_margin_variable_labels, labels = labels)
  cells <- lapply(cells, restore_margin_frame_metadata, metadata = metadata)
  result <- groups$key
  result[[key]] <- cells
  result
}
