new_margin_operation <- function(data,
                                 backend,
                                 data_vars,
                                 data_proxy,
                                 plan,
                                 column_info,
                                 set_id_name,
                                 margin_label,
                                 margin_labels,
                                 margin_label_position,
                                 check_margin_label,
                                 sort,
                                 call,
                                 window_frame = NULL,
                                 duckplyr_scope_guard = NULL) {
  structure(
    list(
      data = data,
      backend = backend,
      data_vars = data_vars,
      data_proxy = data_proxy,
      plan = plan,
      column_info = column_info,
      set_id_name = set_id_name,
      margin_label = margin_label,
      margin_labels = margin_labels,
      margin_label_position = margin_label_position,
      check_margin_label = check_margin_label,
      sort = sort,
      call = call,
      window_frame = window_frame,
      duckplyr_scope_guard = duckplyr_scope_guard
    ),
    class = "marginplyr_margin_operation"
  )
}

# What an executor leaves the finalizer to work with. A Margin order is a
# property of the Grouping plan, so the key itself is built by the finalizer;
# all an executor reports is `sort_id`, the Grouping set identifier column its
# query left behind for the key's Grouping bits to be read from. The finalizer
# drops that column again unless the caller asked for it with `.id`.
#
# One identifier serves every adapter because it is the only form of the key
# that stays resolvable in the `FROM` clause of the query carrying the
# `ORDER BY`. A Grouping bit is nameable in SQL only as `GROUPING(d)`, which
# resolves in the aggregate query alone, and dbplyr discards the ordering of
# any query it goes on to wrap in a subquery — which labelling the omitted
# dimensions and placing the grouping columns both do.
#
# `factor_info` is the columns the finalizer can still reach, and `NULL` says
# every column the operation named. Only an executor that puts a column
# somewhere the finalizer cannot `mutate()` reports one: nesting folds its
# payload into a cell and rebuilds it there (#421).
# `declared_types` names package-created result columns and their promised R
# types, independent of what an empty SQL result lets its driver infer.
# `output_order` carries summary expression order through subclass methods.
# `cast_dimensions` names the dimensions whose label projection cast the column
# in the `SELECT` that carries the `ORDER BY`, so a missingness term over the
# bare name would read the column before the cast (ADR 0018).
new_margin_execution <- function(result, sort_id = NULL, factor_info = NULL,
                                 declared_types = character(),
                                 output_order = character(),
                                 cast_dimensions = character()) {
  structure(
    list(result = result, sort_id = sort_id, factor_info = factor_info,
         declared_types = declared_types, output_order = output_order,
         cast_dimensions = cast_dimensions),
    class = "marginplyr_margin_execution"
  )
}

margin_sorting <- function(operation) {
  !identical(operation$sort, "none")
}

# The Grouping set identifier a Margin order reads its Grouping bits from: the
# caller's `.id` when there is one, and otherwise an internal column the
# finalizer drops again. Every executor allocates it only after it has chosen
# an adapter, so that asking for an order never changes which one runs.
margin_sort_identifier <- function(operation, set_id_name, used_names) {
  if (!margin_sorting(operation)) {
    return(NULL)
  }
  if (!is.null(set_id_name)) {
    return(set_id_name)
  }
  new_margin_internal_names(
    1L,
    used_names = used_names,
    prefix = "..marginplyr_sort_",
    backend = operation$backend
  )
}

check_margin_operation <- function(operation) {
  stopifnot(inherits(operation, "marginplyr_margin_operation"))
  invisible(operation)
}

# Package conditions report the Margin verb the caller wrote rather than the
# internal frame that raised them. An External condition passes through with
# its own class, diagnostic, and cause. Its Condition context is restated where
# a grouping-set branch raises one, by `with_branch_conditions()`, rather than
# here: the grouping values in that context are reported under internal column
# names, and the branch is the only frame that knows what they stand for.
#
# `call` is also bound in this frame for `margin_selection_call()`, so that a
# selection marginplyr itself hands tidyselect is blamed on the same call.
with_margin_error_call <- function(expr, call) {
  # Read from this frame by `margin_selection_call()`, which codetools cannot
  # see.
  margin_error_call <- call # nolint: object_usage_linter.
  tryCatch(
    expr,
    error = function(cnd) {
      # A condition already marked was blamed by an inner Margin verb the
      # caller wrote inside this one's arguments; its call is that verb's.
      # Nested sites within one verb all receive the same `call`.
      if (inherits(cnd, "marginplyr_error") && !isTRUE(cnd$marginplyr_blamed)) {
        cnd$call <- call
        cnd$marginplyr_blamed <- TRUE
      }
      stop(cnd)
    }
  )
}

# The call a selection marginplyr hands `tidyselect::eval_select()` is blamed
# on: the innermost `with_margin_error_call()` running, and `NULL` outside one.
# tidyselect otherwise blames the frame that called it, which is marginplyr's
# own and a call the caller never wrote (CONTEXT.md, *Condition context*).
margin_selection_call <- function() {
  for (index in rev(seq_len(sys.nframe()))) {
    if (identical(sys.function(index), with_margin_error_call)) {
      return(get("margin_error_call", envir = sys.frame(index)))
    }
  }
  NULL
}

# One vocabulary per shared option, so a choice list and the guards that
# re-check it cannot drift apart. The public verbs still spell their defaults
# out literally because those formals are the documented signature; a test in
# test-grouping-interface.R holds each formal to the constant it mirrors.
# Verb-specific vocabularies live with the verb that owns them, and a verb that
# narrows one hands its own list down rather than being re-checked against the
# wider one: see `duplicates_choices` below.
margin_duplicates_choices <- c("error", "drop", "keep")

margin_label_position_choices <- c("last", "first")

margin_sort_choices <- c("none", "last", "first")

# An option argument admits its documented spellings and nothing else.
# `match.arg()` also resolved any unambiguous prefix of one, so `.sort = "f"`
# and `.duplicates = "k"` were accepted (#110). Nothing documents a prefix, so
# every one of them was API by accident: a later value sharing a prefix would
# have redefined what an accepted abbreviation resolves to. The one
# `match.arg()` behaviour the signatures rely on is kept: an untouched formal
# default arrives as the whole vocabulary and stands for its first entry.
#
# `match.arg(NULL, choices)` returned that first entry too, so a `NULL` written
# by a caller used to select the default silently. Refusing it is a documented
# contract (#144): `CONTEXT.md`'s *Option argument*
# entry holds the refusal and why an Option argument is the one kind with no
# absent case for a `NULL` to name, and the *Option arguments* section on
# `?margin_verbs` states the contract to the caller.
#
# `rlang::arg_match()` and `rlang::arg_match0()` both accept a permutation of
# the vocabulary and return the first supplied entry. The `identical()` guard
# requires the original order (#210). The measurements, the diagnostics, and
# what a migration would have to carry are in
# investigation/rlang-arg-match-for-option-arguments.md.
match_margin_choice <- function(value, choices, arg_name) {
  call <- rlang::caller_call()
  if (identical(value, choices)) {
    return(choices[[1L]])
  }
  if (rlang::is_string(value)) {
    # match() can coerce a character subclass through its display method.
    attributes(value) <- NULL
    index <- match(value, choices)
    if (!is.na(index)) {
      return(choices[[index]])
    }
  }
  # The vocabulary is a list of alternatives, which is the case ADR 0023 gives
  # `{.or}`: the bare comma this used to join with was one of the three
  # spellings that ADR converged, and `"error", "drop", or "keep"` is what the
  # defaults answer for three entries and `"error" or "drop"` for two. It stays
  # in the line that offers it, the vocabulary being the verb's own and not
  # something the caller decides the length of.
  abort_marginplyr(
    "{.arg {arg_name}} must be one of {.or {.val {choices}}}.",
    call = call
  )
}

# `duplicates_choices` has no default because it is the one vocabulary a verb
# may narrow, and a default here is what let the nesting verbs be validated
# against a list their own formals exclude. Every caller states the list its
# own signature documents.
normalize_margin_options <- function(.margin_label,
                                     .margin_label_position,
                                     .check_margin_label,
                                     .duplicates,
                                     .sort,
                                     duplicates_choices,
                                     .id = NULL) {
  assert_logical_scalar(.check_margin_label)
  # The admitted choice is its stored value, independent of logical methods.
  attributes(.check_margin_label) <- NULL
  .id <- normalize_margin_id(.id)

  list(
    set_id_name = .id,
    margin_label = normalize_margin_label(.margin_label),
    margin_label_position = match_margin_choice(
      .margin_label_position,
      choices = margin_label_position_choices,
      arg_name = ".margin_label_position"
    ),
    check_margin_label = .check_margin_label,
    duplicates = match_margin_choice(
      .duplicates,
      choices = duplicates_choices,
      arg_name = ".duplicates"
    ),
    sort = match_margin_choice(
      .sort,
      choices = margin_sort_choices,
      arg_name = ".sort"
    )
  )
}

# Return the optional identifier as a plain string for collision checks and
# output naming, both of which use the stored name.
normalize_margin_id <- function(.id) {
  if (is.null(.id)) {
    return(NULL)
  }
  if (is.character(.id)) {
    attributes(.id) <- NULL
    if (length(.id) == 1L && !is.na(.id) && nzchar(.id)) {
      return(.id)
    }
  }
  abort_marginplyr(paste0(
    "{.arg .id} must be {.code NULL} or one non-missing, non-empty ",
    "character string."
  ))
}

# `where` names what the identifier collided with, and it arrives interpolated
# as a value: each caller writes its own phrase, so a template built from it
# would be a template bound elsewhere, which the structural gate refuses.
#
# Three of the four phrases name no subject -- `a summary output` twice and
# `a source column` -- and lose no markup by arriving that way. The nesting one
# does name one, and spells it in backticks it typed itself:
# ``nesting `.key` ``. cli does not interpret a value, so those bytes are what
# a reader sees, which are the bytes `{.arg .key}` would have rendered. What is
# lost is that the style table stops deciding it -- a later cli styling
# `{.arg}` differently would style the three subjects in this sentence's own
# template and not that one. Recorded rather than fixed: what a caller passes
# has to stay a value.
check_margin_id_collision <- function(.id, names, where) {
  if (!is.null(.id) && .id %in% names) {
    abort_marginplyr("{.arg .id} ({.var {(.id)}}) conflicts with {where}.")
  }
  invisible(NULL)
}

# `carried_columns` answers which of the input's columns the verb's result
# holds beside the Margin dimensions, given the input's column names and the
# compiled plan. Each verb hands in its own answer rather than a word naming
# its kind, the shape `abort_margin_label_collision()` takes, because the
# answer is a property of the verb: only a column the result holds can have
# its factor levels rebuilt after the branch union (#415).
#
# `keeps_input_order = FALSE` declares that the verb's rows do not depend on
# an unlimited input ordering, so that ordering is cleared before
# `sqlite_margin_input()` can seal it into the input relation (#1596, #1598).
#
# `strip_duckplyr = TRUE` declares that the verb computes a duckplyr frame on
# the plain data frame it holds and restores the class itself, through
# `as_duckplyr_result()`.
prepare_margin_operation <- function(.data,
                                     by_quo,
                                     grouping_quo,
                                     .margin_label,
                                     .margin_label_position,
                                     .check_margin_label,
                                     .duplicates,
                                     .sort,
                                     duplicates_choices,
                                     carried_columns,
                                     keeps_input_order = TRUE,
                                     .id = NULL,
                                     validate_grouping = NULL,
                                     validate_plan_names = NULL,
                                     strip_duckplyr = FALSE,
                                     call = rlang::caller_call()) {
  stopifnot(rlang::is_quosure(by_quo), rlang::is_quosure(grouping_quo))
  stopifnot(is.null(validate_grouping) || is.function(validate_grouping))
  stopifnot(is.null(validate_plan_names) || is.function(validate_plan_names))
  stopifnot(is.function(carried_columns))
  stopifnot(rlang::is_bool(keeps_input_order))

  with_margin_error_call(
    {
      options <- normalize_margin_options(
        .margin_label = .margin_label,
        .margin_label_position = .margin_label_position,
        .check_margin_label = .check_margin_label,
        .duplicates = .duplicates,
        .sort = .sort,
        duplicates_choices = duplicates_choices,
        .id = .id
      )
      set_id_name <- options$set_id_name
      .margin_label <- options$margin_label
      .margin_label_position <- options$margin_label_position
      .check_margin_label <- options$check_margin_label
      .duplicates <- options$duplicates
      .sort <- options$sort

      grouping <- prepare_grouping_plan(
        .data,
        by_quo = by_quo,
        grouping_quo = grouping_quo,
        .duplicates = .duplicates,
        duplicates_choices = duplicates_choices,
        builds_margin_branches = TRUE,
        validate_grouping = validate_grouping,
        strip_duckplyr = strip_duckplyr,
        validate_plan_names = function(fixed, dimensions, data_vars, complete) {
          if (!is.null(validate_plan_names)) {
            validate_plan_names(fixed, dimensions, data_vars, complete)
          }
          if (complete) {
            validate_margin_label_names(.margin_label, dimensions, fixed)
          }
        },
        validate_names = function(data_vars) {
          check_margin_id_collision(
            set_id_name,
            data_vars,
            "a source column"
          )
        },
        call = call
      )
      data <- grouping$data
      backend <- grouping$backend
      data_vars <- grouping$data_vars
      data_proxy <- grouping$data_proxy
      plan <- grouping$plan
      # Before the verb projects either: dbplyr's `select()` cannot rename them.
      data <- drop_columnless_window_order(data)
      data_proxy <- drop_columnless_window_order(data_proxy)
      check_margin_sql_public_names(
        unique(c(plan$by, plan$dimensions,
                 carried_columns(data_vars, plan), set_id_name)),
        backend
      )
      column_info <- margin_column_info(
        data_proxy,
        plan$dimensions,
        backend = backend,
        carried = carried_columns(data_vars, plan)
      )
      margin_labels <- resolve_margin_labels(
        .margin_label,
        dimensions = plan$dimensions
      )

      data <- dtplyr_margin_input(data, backend)
      data <- validate_margin_factor_input(
        data, column_info$factors, backend, plan, margin_labels
      )
      if (!keeps_input_order) {
        data <- drop_unlimited_sql_order(data)
      }
      new_margin_operation(
        data = sqlite_margin_input(data, backend, data_vars),
        backend = backend,
        data_vars = data_vars,
        data_proxy = data_proxy,
        plan = plan,
        column_info = column_info,
        set_id_name = set_id_name,
        margin_label = .margin_label,
        margin_labels = margin_labels,
        margin_label_position = .margin_label_position,
        check_margin_label = .check_margin_label,
        sort = .sort,
        call = call,
        # Read before `sqlite_margin_input()` can seal it into a relation.
        window_frame = if (backend$records_window_order) {
          dbplyr::op_frame(data)
        },
        duckplyr_scope_guard = attr(.data, "duckplyr_scope_guard", exact = TRUE)
      )
    },
    call = call
  )
}

# Clear an Arrow query's own ordering. Arrow's `head()` and `tail()` collapse
# the query they limit, so an ordering that decides which rows are read sits
# in a nested query and is untouched; one beside a limit stays.
drop_unlimited_arrow_order <- function(data) {
  if (inherits(data, "arrow_dplyr_query") &&
        is.null(data$head) && is.null(data$tail)) {
    data$arrange_vars <- list()
    data$arrange_desc <- logical()
  }
  data
}

# Clear a SQL input's top-level ORDER BY when no LIMIT sits beside it, for a
# query whose rows that ordering cannot change. A limited ordering decides
# which rows are read, so it stays. The window ordering `dbplyr::op_sort()`
# reports is held separately and is untouched.
drop_unlimited_sql_order <- function(data) {
  if (inherits(data, "tbl_sql") &&
        inherits(data$lazy_query, "lazy_select_query") &&
        is.null(data$lazy_query$limit)) {
    data$lazy_query$order_by <- NULL
  }
  data
}

# Drop the window-order terms of a SQL input that name no column: a raw
# `sql()` string or a constant. dbplyr's `select()` cannot rename such a term
# and fails in `rename_order()` (#1622), while a Margin result names no
# column for it either. The ORDER BY clause is untouched. A join query holds
# its x side's window order as a select query does, so the top node's class
# does not decide (#1640).
drop_columnless_window_order <- function(data) {
  if (!inherits(data, "tbl_lazy") ||
        is.null(data$lazy_query$order_vars)) {
    return(data)
  }
  data$lazy_query$order_vars <- Filter(
    function(term) length(all.vars(term)) > 0L,
    data$lazy_query$order_vars
  )
  data
}

# `on_observed_collision` is the verb's own refusal of a Margin label found in
# its grouping columns, since what can keep source and Margin rows apart is a
# property of the verb.
validate_margin_operation <- function(operation, on_observed_collision) {
  check_margin_operation(operation)
  with_margin_error_call(
    validate_margin_label(
      operation$data,
      dimensions = operation$plan$dimensions,
      omitted = operation$plan$dimensions[
        colSums(operation$plan$grouping_masks) > 0L
      ],
      backend = operation$backend,
      fixed = fixed_keys(
        operation$plan$by, operation$plan$by_from_groups
      ),
      .margin_label = operation$margin_label,
      margin_labels = operation$margin_labels,
      .check_margin_label = operation$check_margin_label,
      column_info = operation$column_info,
      on_observed_collision = on_observed_collision
    ),
    call = operation$call
  )
}

# Finish the prepared operation. `type_anchor_columns` are input columns whose
# SQL types the caller needs carried into the final projection.
# `anchor_query = FALSE` declares that the query already returns those types,
# so they reach only a typed SQLite result's companion anchors and no zero-row
# anchor is added to the unsorted query.
# `sql_env_column` routes a public `.env` column through identifier quoting.
finalize_margin_operation <- function(operation, execution,
                                      type_anchor_columns = character(),
                                      anchor_query = TRUE,
                                      sql_env_column = FALSE) {
  check_margin_operation(operation)
  stopifnot(inherits(execution, "marginplyr_margin_execution"))
  stopifnot(rlang::is_bool(anchor_query))
  sqlite_env_column <- sql_env_column && live_sqlite_margin_result(operation)
  result <- sql_ungroup(execution$result)
  factor_info <- execution$factor_info
  if (is.null(factor_info)) {
    factor_info <- operation$column_info$factors
  }
  result <- restore_margin_factors(
    result,
    factor_info = factor_info,
    margin_labels = operation$margin_labels,
    position = operation$margin_label_position
  )
  margin_cols <- c(
    operation$plan$by,
    operation$plan$dimensions,
    operation$set_id_name,
    execution$output_order
  )
  result <- if (operation$backend$is_sql) {
    sql_lead_columns(result, margin_cols)
  } else {
    lead_margin_columns(result, margin_cols)
  }

  unsorted <- result
  final_anchor <- length(type_anchor_columns) > 0L &&
    !live_sqlite_margin_result(operation)
  if (final_anchor) {
    # Share staging wraps the SQL union's typed first SELECT. Put a zero-row
    # source projection at the final result boundary, after all projections.
    # It joins before the ordering: an ORDER BY trailing the compound reads
    # only its select list, which holds no staged set identifier (#1768).
    anchor <- sql_margin_type_anchor(
      operation$data, result, source_columns = type_anchor_columns
    )
    result <- combine_margin_branches(list(anchor, result))
  }
  if (inherits(result, "sf") && margin_sorting(operation)) {
    # sf's `arrange()` rebuilds through `st_as_sf()`, which resets its
    # relations (ADR 0044, #1955).
    result <- margin_sf_column_step(result, function(frame) {
      order_margin_result(operation, frame, execution)
    })
  } else {
    result <- order_margin_result(operation, result, execution)
  }
  if (is.data.frame(result) && margin_sorting(operation)) {
    # A subclass arrange method can move columns while ordering rows.
    result <- lead_margin_columns(result, margin_cols)
  }
  needs_unsorted_anchor <- anchor_query &&
    live_sqlite_margin_result(operation) &&
    !margin_sorting(operation) &&
    length(type_anchor_columns) > 0L &&
    (length(execution$declared_types) == 0L ||
       any(operation$plan$dimensions %in% type_anchor_columns) ||
       any(vapply(operation$margin_labels, is_missing_margin_label,
                  logical(1))))
  declared_types <- execution$declared_types
  if (live_sqlite_margin_result(operation)) {
    # A non-missing display label needs a character declaration even when the
    # source dimension is among the type-anchor columns.
    labelled_dimensions <- if (sqlite_declared_type_result(operation)) {
      names(operation$margin_labels)[!vapply(
        operation$margin_labels, is_missing_margin_label, logical(1)
      )]
    } else {
      character()
    }
    text_dimensions <- union(
      labelled_dimensions,
      if (length(declared_types) > 0L) {
        setdiff(operation$plan$dimensions, type_anchor_columns)
      } else {
        character()
      }
    )
    declared_types <- c(
      stats::setNames(rep("character", length(text_dimensions)),
                      text_dimensions),
      declared_types
    )
  }
  if (needs_unsorted_anchor) {
    # A source DATE declaration makes RSQLite parse even text Margin labels
    # as dates. Project the character display for text-labelled dimensions.
    anchor <- sql_margin_type_anchor(
      operation$data, result, source_columns = type_anchor_columns,
      source_displays = labelled_dimensions
    )
    result <- combine_margin_branches(list(anchor, result))
    unsorted <- result
  }
  result <- carry_margin_window_frame(result, operation)
  sqlite_boolean_column <- live_sqlite_margin_result(operation) &&
    length(sqlite_boolean_columns(dplyr::tbl_vars(result))) > 0L
  if (sqlite_typed_result_needed(
    operation, type_anchor_columns, declared_types
  ) || sqlite_env_column || sqlite_boolean_column) {
    result <- sqlite_typed_result(
      operation, unsorted, result, execution, type_anchor_columns,
      declared_types
    )
  }
  if (operation$backend$is_sql &&
        (sql_env_column ||
           any(sql_name_needs_quoting(margin_col_names(result)))) &&
        !inherits(result, "marginplyr_sqlite_typed_result")) {
    result <- sql_quote_generated_columns(result)
  }
  # A typed SQLite result seals its public graph beside its companions.
  if (!inherits(result, "marginplyr_sqlite_typed_result")) {
    result <- seal_margin_compound(result)
    if (operation$backend$is_sql) {
      result <- sql_mark_layers(result)
    }
  }
  if (sql_env_column &&
        inherits(dbplyr::remote_con(operation$data), "duckdb_connection")) {
    class(result) <- c("marginplyr_duckdb_env", class(result))
  }
  result <- restore_margin_variable_labels(result, operation$column_info$labels)
  # duckplyr's as_tbl() drops the view it bound once this guard is collected,
  # which would leave the lazy result reading a missing view.
  if (!is.null(operation$duckplyr_scope_guard)) {
    attr(result, "duckplyr_scope_guard") <- operation$duckplyr_scope_guard
  }
  # The one recorded query nobody inside the package sends: the caller runs
  # it, so it is recorded here, before it is returned to them.
  record_sent_query("result", result)
  result
}

# Ordering comes last so that the `ORDER BY` is the outermost one, and after
# factor restoration so that a factor dimension sorts by its restored levels
# rather than by the character values the branches carried.
order_margin_result <- function(operation, result, execution) {
  if (!margin_sorting(operation)) {
    return(result)
  }

  sort_id <- execution$sort_id
  # An invariant, not a Package condition (ADR-0015): an executor that reports
  # no identifier to derive the Grouping bits from would return the rows in an
  # order that only looks sorted.
  stopifnot(
    length(operation$plan$dimensions) == 0L || !is.null(sort_id)
  )

  # The identifier the key reads, and `NULL` where it reads none (ADR 0018).
  # Both the terms and the position of the projection below derive from this
  # one variable, so no term can name a column the projection has taken away.
  key_id <- if (length(operation$plan$set_ids) > 1L) sort_id else NULL
  staged_id <- margin_staged_sort_identifier(operation, sort_id)

  # A staged identifier the key does not read is dropped before the ordering
  # rather than after it (ADR 0018).
  if (!is.null(staged_id) && is.null(key_id)) {
    result <- drop_margin_staged_identifier(result, staged_id,
                                            operation$backend)
  }

  rowwise <- margin_local_sort_columns(
    result, operation$plan, function(column) {
      is.list(column) || is.array(column)
    }
  )
  nan_columns <- margin_local_sort_columns(
    result, operation$plan, function(column) {
      is.double(column) && !is.array(column)
    }
  )
  complex_columns <- margin_local_sort_columns(
    result, operation$plan, function(column) {
      is.complex(column) && !is.array(column)
    }
  )
  # dbplyr's `arrange()` appends a recorded window ordering to the terms it
  # is given, and a native summary can still hold the input's, over a column
  # the result lacks (#1641). Cleared here, the `ORDER BY` holds the key alone.
  result <- forget_margin_window_order(result, backend = operation$backend)
  result <- margin_safe_column_reads(
    result, c(key_id, operation$plan$by, operation$plan$dimensions),
    function(data, safe_name) {
      terms <- margin_order_terms(
        plan = operation$plan,
        sort = operation$sort,
        sort_id = if (is.null(key_id)) NULL else safe_name(key_id),
        value_types = margin_dictionary_sort_types(data, operation$backend),
        rowwise = rowwise,
        nan_columns = nan_columns,
        complex_columns = complex_columns,
        cast_columns = execution$cast_dimensions,
        safe_name = safe_name,
        helper_namespace = if (operation$backend$kind == "dtplyr") "base"
      )
      if (length(terms) == 0L) {
        data
      } else if (operation$backend$kind == "arrow") {
        arrange_arrow_margin_terms(data, terms, operation$backend)
      } else if (is.data.frame(data)) {
        # An explicit locale keeps `options(dplyr.legacy_locale = TRUE)` from
        # redirecting the order to the session's collation, and is what stops
        # `arrange()` reading that option and warning about it.
        dplyr::arrange(data, !!!terms, .locale = "C")
      } else if (operation$backend$is_sql) {
        sql_arrange_columns(data, terms)
      } else {
        dplyr::arrange(data, !!!terms)
      }
    }
  )
  if (!is.null(staged_id) && !is.null(key_id)) {
    result <- drop_margin_staged_identifier(result, staged_id,
                                            operation$backend)
  }
  forget_margin_window_order(result, backend = operation$backend)
}

# Arrow names each arranged expression by its first deparsed line, the label
# `absorbed_expression_label()` reproduces, and refuses two sort keys under one
# name. Distinct terms whose deparse wraps can share that line, so each such
# term is computed into an internal column, arranged by name, and dropped
# again; the order survives the drop and the query stays lazy. A term that
# deparses to one line is named by the whole expression, and
# `margin_order_terms()` emits no expression twice.
arrange_arrow_margin_terms <- function(data, terms, backend) {
  descending <- vapply(
    terms, rlang::is_call, logical(1), name = "desc", ns = "dplyr"
  )
  values <- Map(
    function(term, desc) if (desc) term[[2L]] else term, terms, descending
  )
  wrapped <- vapply(values, function(value) length(deparse(value)) > 1L,
                    logical(1))
  if (!any(wrapped)) {
    return(dplyr::arrange(data, !!!terms))
  }
  helpers <- new_margin_internal_names(
    sum(wrapped),
    used_names = margin_col_names(data),
    prefix = "..marginplyr_order_",
    backend = backend
  )
  data <- dplyr::mutate(data, !!!rlang::set_names(values[wrapped], helpers))
  terms[wrapped] <- Map(
    function(helper, desc) {
      column <- margin_column_pronoun(helper)
      if (desc) rlang::expr(dplyr::desc(!!column)) else column
    },
    helpers, descending[wrapped]
  )
  data <- dplyr::arrange(data, !!!unname(terms))
  dplyr::mutate(
    data, !!!rlang::set_names(rep(list(NULL), length(helpers)), helpers)
  )
}

# The Grouping set identifier the finalizer drops again: the one an executor
# staged for the order alone. An identifier the caller asked for with `.id` is
# the result's own column and is never dropped.
margin_staged_sort_identifier <- function(operation, sort_id) {
  if (identical(sort_id, operation$set_id_name)) NULL else sort_id
}

# Drop only the staged identifier, leaving every public column's name intact.
# Local and Arrow selection reject dot-dot output names. dtplyr translates
# select() to a data.table projection that interprets names such as `.BY` and
# `.I` specially; mutate(NULL) uses `:=` instead.
drop_margin_staged_identifier <- function(result, staged_id, backend) {
  if (is.data.frame(result) || backend$kind %in% c("dtplyr", "arrow")) {
    return(dplyr::mutate(result, !!staged_id := NULL))
  }
  if (!backend$is_sql) {
    return(dplyr::select(result, -dplyr::all_of(staged_id)))
  }
  sql_select_columns(result, setdiff(dbplyr::op_vars(result), staged_id))
}

# `reorder_margin_columns()` of a finished local, dtplyr or Arrow `result`.
lead_margin_columns <- function(result, leading) {
  columns <- if (is.data.frame(result)) {
    frame_columns(result, unique(c(leading, names(result))))
  }
  columns %||% reorder_margin_columns(result, leading)
}

# Dictionary value types keyed by the result columns the sort key must cast.
# The caller holds the result and its backend. Empty unless the
# backend holds `refuses_dictionary_sort`, which is where why it does is
# recorded.
#
# `arrow::schema()` answers from the query's own type metadata, so this adds no
# query (ADR 0020); it is the read `grouping_selection_proxy()` performs for
# the same reason. The result is read rather than the input, because what the
# key names is the result's columns: a labelled dimension crossed the union as
# character and is not a dictionary by now, whatever the input held.
#
# The field's own type is asked rather than `as.data.frame()`'s factor, which
# would answer the same question through R's conversion. That spelling is what
# `grouping_selection_proxy()` needs, having to hand the proxy back as a data
# frame; here nothing needs the conversion, and writing `as.data.frame()`
# without needing it would put this function in `test-query-policy.R`'s
# reaching set -- the static scan matches that entry point by name, its subject
# test being available only to the tracer.
margin_dictionary_sort_types <- function(result, backend) {
  if (!backend$refuses_dictionary_sort) {
    return(list())
  }
  fields <- arrow::schema(result)$fields
  is_dictionary <- vapply(
    fields,
    function(field) inherits(field$type, "DictionaryType"),
    logical(1)
  )
  fields <- fields[is_dictionary]
  stats::setNames(
    lapply(fields, function(field) field$type$value_type),
    vapply(fields, function(field) field$name, character(1))
  )
}

# Names the fixed keys and dimensions of a local result whose column satisfies
# `predicate`, and none for a lazy result. The caller holds a result containing
# every fixed key and dimension named by that plan.
margin_local_sort_columns <- function(result, plan, predicate) {
  if (!is.data.frame(result)) {
    return(character())
  }
  columns <- c(plan$by, plan$dimensions)
  columns[vapply(
    columns, function(name) predicate(result[[name]]), logical(1)
  )]
}

# Where a backend records a window ordering, `arrange()` has written the key
# into two places and only one of them is a Margin order, so the second is
# cleared. ADR 0018's *a lazy result carries the order and records no window
# ordering* is authoritative for which is which, for why clearing it takes
# nothing away, and for the `ORDER BY` it leaves alone.
forget_margin_window_order <- function(result, backend) {
  if (!backend$records_window_order) {
    return(result)
  }
  dbplyr::window_order(result)
}

# Gives the result the input's window frame exactly when it holds a window
# ordering (ADR 0018's `.sort = "none"` amendment, #1815). Executors rebuild
# relations from SQL text and share denominators clear the frame, so it is set
# here once, before a typed SQLite companion records the query it wraps.
carry_margin_window_frame <- function(result, operation) {
  if (!operation$backend$records_window_order) {
    return(result)
  }
  result$lazy_query$frame <- if (length(dbplyr::op_sort(result)) > 0L) {
    operation$window_frame
  }
  result
}

# The key of ADR 0018, built from the Grouping plan alone:
#
#   is.na(by1), by1, …, bit(d1), is.na(d1), d1, …, [set_id]
#
# Fixed-key priority and the Grouping set identifier tiebreak are consequences
# of following the result's own leading grouping columns, not separate rules,
# and a composite dimension needs no special case because its columns share a
# Grouping bit.
#
# Every column in the key carries a missingness term, fixed keys included, so
# that missing values come last wherever they appear rather than wherever the
# dialect puts them. A fixed key takes no Grouping bit, because it is in every
# grouping set and never holds a Margin label.
#
# `"first"` reverses the Grouping bits alone. Missingness and values stay
# ascending, because first and last position margins and not missing values.
#
# `value_types` maps dictionary columns to the types their value terms use.
# Only the value term takes it. The cast reaches the key alone, so the result's
# own column keeps whatever the executor left in it.
# `rowwise` and `nan_columns` name the local columns whose missingness term
# `margin_missing_last_expr()` specializes; `complex_columns` those whose value
# term `margin_sort_value_terms()` splits into parts.
# `cast_columns` names the dimensions whose missingness term reads the
# character cast their label projection applied. A name inside an expression
# resolves to the `FROM` column where the `SELECT` that projects the cast
# carries the `ORDER BY`, and the cast can change missingness (a PostgreSQL row
# value of all-`NULL` fields is `NULL` before the cast and text after it).
# `helper_namespace` supplies generated dtplyr helpers without resolving the
# namespace operator in the caller's lazy root; other translators retain the
# unqualified calls they recognize.
margin_order_terms <- function(plan,
                               sort,
                               sort_id,
                               value_types = list(),
                               rowwise = character(),
                               nan_columns = character(),
                               complex_columns = character(),
                               cast_columns = character(),
                               safe_name = identity,
                               helper_namespace = NULL) {
  cast_columns <- vapply(
    cast_columns, safe_name, character(1), USE.NAMES = FALSE
  )
  rowwise <- vapply(rowwise, safe_name, character(1), USE.NAMES = FALSE)
  nan_columns <- vapply(
    nan_columns, safe_name, character(1), USE.NAMES = FALSE
  )
  complex_columns <- vapply(
    complex_columns, safe_name, character(1), USE.NAMES = FALSE
  )
  terms <- unlist(
    lapply(plan$by, function(key) {
      key <- safe_name(key)
      c(
        list(margin_missing_last_expr(
          key, rowwise, nan_columns, helper_namespace
        )),
        margin_sort_value_terms(key, value_types, complex_columns)
      )
    }),
    recursive = FALSE
  )

  seen_margin_ids <- list()
  for (dimension in plan$dimensions) {
    margin_ids <- margin_grouping_bit_ids(plan, dimension)
    if (
      !is.null(sort_id) &&
        !is.null(margin_ids) &&
        !any(vapply(seen_margin_ids, identical, logical(1), margin_ids))
    ) {
      bit <- margin_grouping_bit_expr(sort_id, margin_ids, helper_namespace)
      terms <- c(terms, list(
        if (identical(sort, "first")) {
          rlang::expr(dplyr::desc(!!bit))
        } else {
          bit
        }
      ))
      seen_margin_ids <- c(seen_margin_ids, list(margin_ids))
    }
    terms <- c(
      terms,
      list(margin_missing_last_expr(
        safe_name(dimension), rowwise, nan_columns, helper_namespace,
        cast = safe_name(dimension) %in% cast_columns
      )),
      margin_sort_value_terms(safe_name(dimension), value_types,
                              complex_columns)
    )
  }

  if (!is.null(sort_id)) {
    terms <- c(terms, list(margin_column_pronoun(sort_id)))
  }
  terms
}

# One column's value terms. A local complex column in `complex_columns` takes
# its real part and then its imaginary part, each with the rank and value a
# local double key takes (ADR 0018). Every other column takes the one term
# below.
margin_sort_value_terms <- function(column, value_types, complex_columns) {
  if (!(column %in% complex_columns)) {
    return(list(margin_sort_value_expr(column, value_types)))
  }
  value <- margin_column_pronoun(column)
  unlist(
    lapply(c("Re", "Im"), function(part) {
      part <- rlang::call2(part, value, .ns = "base")
      list(
        rlang::expr(dplyr::if_else(
          is.na(!!part), dplyr::if_else(is.nan(!!part), 1L, 2L), 0L
        )),
        part
      )
    }),
    recursive = FALSE
  )
}

# One column's value term. Dictionary columns are cast to their value type;
# all others are named directly. The caller supplies dictionary value types
# from the result schema, so the cast changes no result column (ADR 0018).
margin_sort_value_expr <- function(column, value_types) {
  pronoun <- margin_column_pronoun(column)
  if (!(column %in% names(value_types))) {
    return(pronoun)
  }
  # `cast` is an Arrow query-mask binding, not an exported R function.
  rlang::call2("cast", pronoun, value_types[[column]], .ns = "arrow")
}

# One column's missingness term, using row-vector semantics for local list
# and array columns, and ranking `NaN` before `NA` for the local double
# columns in `nan_columns` (ADR 0018).
# `cast` reads the value through `as.character()`, which `margin_order_terms()`
# documents.
# `if_else()` produces an integer because not every dialect sorts booleans.
margin_missing_last_expr <- function(column,
                                     rowwise,
                                     nan_columns,
                                     helper_namespace,
                                     cast = FALSE) {
  value <- margin_column_pronoun(column)
  missing_value <- if (cast) rlang::expr(as.character(!!value)) else value
  missing <- if (column %in% rowwise) {
    rlang::expr(vctrs::vec_detect_missing(!!value))
  } else {
    margin_order_helper_call(
      "is.na", missing_value, helper_namespace = helper_namespace
    )
  }
  # `is.na()` and the value term both tie `NaN` with `NA`, while `summarise()`
  # keeps them apart, so only this rank keeps each group contiguous.
  missing_rank <- if (column %in% nan_columns) {
    rlang::expr(dplyr::if_else(is.nan(!!value), 1L, 2L))
  } else {
    1L
  }
  rlang::expr(dplyr::if_else(
    !!missing,
    !!missing_rank,
    0L
  ))
}

# The Grouping-set occurrences where one dimension is absent. `NULL` when the
# plan makes its Grouping bit constant, so a key term would order nothing.
margin_grouping_bit_ids <- function(plan, dimension) {
  margin_ids <- as.integer(
    plan$set_ids[plan$grouping_masks[, dimension] == 1L]
  )
  if (
    length(margin_ids) == 0L ||
      length(margin_ids) == length(plan$set_ids)
  ) {
    return(NULL)
  }
  margin_ids
}

# One Grouping bit read from the identifier the adapter left in the result.
# `margin_order_terms()` emits this only once for equal occurrence ids: the
# repeated term is redundant by ADR 0018 and Arrow cannot materialize two
# expressions under the same internal field name.
margin_grouping_bit_expr <- function(sort_id, margin_ids, helper_namespace) {
  membership <- margin_order_helper_call(
    "%in%", margin_column_pronoun(sort_id), margin_ids,
    helper_namespace = helper_namespace
  )
  rlang::expr(dplyr::if_else(
    !!membership,
    1L,
    0L
  ))
}

# A namespace-qualified call is still dispatched through `::` when dtplyr
# evaluates it in the lazy root environment. Embed the base namespace accessor
# in the inner function position so neither it nor the selected helper is
# looked up through caller bindings. The lookup remains deferred until
# collection; other translators retain the unqualified calls they recognize.
margin_order_helper_call <- function(name, ..., helper_namespace = NULL) {
  if (is.null(helper_namespace)) {
    return(rlang::call2(name, ...))
  }
  deferred_export_call(helper_namespace, name, ...)
}
