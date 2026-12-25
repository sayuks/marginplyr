validate_grouping_spec_early <- function(grouping_spec) {
  if (is.null(grouping_spec)) {
    return(invisible(NULL))
  }
  if (!inherits(grouping_spec, "margin_grouping_spec")) {
    if (is.character(grouping_spec) && length(grouping_spec) > 0L &&
          !anyNA(grouping_spec)) {
      abort_grouping_strings(grouping_spec)
    }
    abort_marginplyr(paste0(
      "{.arg .grouping} must be created with ",
      "{.or {.fun {grouping_constructor_names()}}}."
    ))
  }

  # Classified where it is read, so that what this guard holds from here on is
  # a name and not the value it was read off (#280).
  kind <- grouping_kind_name(grouping_spec_kind(grouping_spec))
  # A catch of its own, because the two fields are not read together: an object
  # can refuse one while answering the other.
  args <- tryCatch(grouping_spec$args, error = function(cnd) NULL)
  if (is.null(kind) || !is.list(args)) {
    abort_invalid_grouping_spec()
  }

  rule <- find_grouping_kind_rule(kind)
  if (is.null(rule)) {
    abort_invalid_grouping_spec()
  }
  rule$validate_empty(grouping_spec)

  invisible(NULL)
}

# The value of a nonempty `.grouping`. A failed evaluation of a column written
# where a specification belongs -- `region`, or `c(region, store)` -- is
# answered with the constructor remedy, which carries no cause: the failed
# lookup of the column is what it explains. Every other failure, including one
# raised inside a caller's own specification builder, propagates untouched,
# which is why the handler is a calling one. It runs only after evaluation has
# failed, so a specification bound to a name that is also a column still
# reaches the caller's value.
#
# A failure, or a value that is not a specification, from a constructor name
# another package's function answers to is answered with the qualified
# spelling instead (#1700).
eval_grouping_argument <- function(grouping_quo, .data) {
  value <- withCallingHandlers(
    rlang::eval_tidy(grouping_quo),
    error = function(cnd) {
      check_masked_constructor(grouping_quo)
      columns <- written_grouping_columns(grouping_quo, .data)
      if (!is.null(columns)) {
        abort_grouping_columns(columns)
      }
    }
  )
  if (!inherits(value, "margin_grouping_spec")) {
    check_masked_constructor(grouping_quo)
  }
  value
}

# The package whose function a constructor-spelled call names, by the ordinary
# lookup R gives a call head from `env` (ADR 0019): `"marginplyr"` for a
# qualified spelling or marginplyr's own function, the namespace's name for a
# function a package namespace encloses, and `NULL` for anything else -- a call
# that is not a constructor spelling, a caller's own function, or a name
# nothing binds to a function.
grouping_constructor_owner <- function(expr, env) {
  name <- static_spelling_name(expr, "grouping_constructor")
  if (is.null(name)) {
    return(NULL)
  }
  if (!is.null(static_call_ns(expr))) {
    return("marginplyr")
  }
  fn <- get0(name, envir = env, mode = "function")
  if (identical(fn, get(name, envir = asNamespace("marginplyr")))) {
    return("marginplyr")
  }
  if (!is.function(fn) || is.primitive(fn)) {
    return(NULL)
  }
  owner <- topenv(environment(fn))
  if (!isNamespace(owner)) {
    return(NULL)
  }
  # Read by name, because testthat evaluates a test in a clone of this
  # namespace, and any other function enclosed there is a caller's.
  package <- unname(getNamespaceName(owner))
  if (identical(package, "marginplyr")) {
    return(NULL)
  }
  package
}

# Refuses a constructor-spelled call another package's function answers to.
# `quo` is the caller's quosure, read through any quosure it wraps, so the name
# is looked up where it is evaluated; the caller holds a failure or a value
# that is not a specification. The refusal carries no cause, because the
# masking function's failure explains nothing the qualified spelling does not.
check_masked_constructor <- function(quo) {
  expr <- quo
  while (rlang::is_quosure(expr)) {
    env <- rlang::quo_get_env(expr)
    expr <- rlang::quo_get_expr(expr)
  }
  owner <- grouping_constructor_owner(expr, env)
  if (is.null(owner) || identical(owner, "marginplyr")) {
    return(invisible(NULL))
  }
  name <- static_call_name(expr)
  # Read only from the cli template below, which codetools cannot see.
  # nolint start: object_usage_linter.
  masked <- paste0(owner, "::", name)
  qualified <- paste0("marginplyr::", name)
  # nolint end
  abort_marginplyr(
    c(
      paste0(
        "{.fun {name}} in {.arg .grouping} resolves to {.fun {masked}}, ",
        "not to marginplyr's constructor."
      ),
      i = "Write {.fun {qualified}} to build a Grouping specification."
    )
  )
}

# The columns a `.grouping` expression names when it is a bare name or a `c()`
# of bare names that are all columns of `.data`, at least one of them unbound
# where the expression is evaluated, as the caller wrote them, and `NULL`
# otherwise. Only an unbound name is a failed lookup; a bound one raised its
# own failure. `exists()` neither forces a promise nor calls an active binding.
# The names are read as the plan reads them below, from the input's metadata,
# so this sends no query (ADR 0020); an input they cannot be read from is left
# to the refusal that already owns it.
written_grouping_columns <- function(grouping_quo, .data) {
  env <- rlang::quo_get_env(grouping_quo)
  expr <- rlang::quo_get_expr(grouping_quo)
  while (rlang::is_quosure(expr)) {
    env <- rlang::quo_get_env(expr)
    expr <- rlang::quo_get_expr(expr)
  }
  symbols <- if (rlang::is_symbol(expr)) {
    list(expr)
  } else if (rlang::is_call(expr, "c") && length(expr) > 1L &&
               !any(nzchar(rlang::names2(expr[-1L])))) {
    as.list(expr[-1L])
  }
  if (length(symbols) == 0L ||
        !all(vapply(symbols, rlang::is_symbol, logical(1)))) {
    return(NULL)
  }
  columns <- vapply(symbols, rlang::as_string, character(1))
  if (all(vapply(columns, exists, logical(1), envir = env))) {
    return(NULL)
  }
  data_vars <- tryCatch(
    get_col_names(.data, dplyr::everything()),
    error = function(cnd) NULL
  )
  if (is.null(data_vars) || !all(columns %in% data_vars)) {
    return(NULL)
  }
  columns
}

# Column names given as strings where a specification belongs. The rewrite is
# the constructor call that selects them, deparsed from the values rather than
# from the caller's expression, which may be a variable.
abort_grouping_strings <- function(values) {
  attributes(values) <- NULL
  # Read only from the cli template below, which codetools cannot see.
  # nolint start: object_usage_linter.
  rewrite <- deparse1(call("rollup", call("all_of", values)))
  # nolint end
  abort_marginplyr(c(
    paste0(
      "{.arg .grouping} must be created with ",
      "{.or {.fun {grouping_constructor_names()}}}."
    ),
    i = "A character vector was supplied: {.val {values}}.",
    i = paste0(
      "Select the columns it names inside a constructor, for example ",
      "{.code {rewrite}}."
    )
  ))
}

abort_grouping_columns <- function(columns) {
  # Read only from the cli template below, which codetools cannot see.
  written <- paste( # nolint: object_usage_linter.
    vapply(lapply(columns, as.name), rlang::as_label, character(1)),
    collapse = ", "
  )
  abort_marginplyr(
    c(
      paste0(
        "{.arg .grouping} must be created with ",
        "{.or {.fun {grouping_constructor_names()}}}."
      ),
      "i" = paste0(
        "{cli::qty(length(columns))}Column{?s} {.var {columns}} must be ",
        "wrapped in a constructor, for example {.code rollup({written})} or ",
        "{.code grouping_sets({written})}."
      )
    )
  )
}

abort_invalid_grouping_spec <- function() {
  abort_marginplyr("Invalid Grouping specification.")
}

# The kind an object carrying the specification class says it is, or `NULL`
# where it cannot be asked for one at all. Reading a field is a question not
# every object a class can sit on answers: `$` is invalid for an atomic vector,
# a closure is not subsettable, and an S4 class that defines no method for it
# refuses it. Asking before establishing that much is what answered a forged
# `.grouping` with base R's own untyped error, in place of the refusal the
# guard above is written for (#262).
#
# The read is `$` itself and the catch is the whole of what is new, so nothing
# here decides what a specification may be stored as. Two narrower readings
# look equivalent and are not: `is.list()` refuses an environment whose fields
# read, and `[[` with `exact = FALSE` bypasses a `$` method the object defines.
#
# Every reader that can be handed an object nothing has validated shares this
# one, because they ask the same question of the same field, and the colliding
# and the non-colliding spelling answering that question differently is the
# asymmetry #262 was found through. Every other reader of a kind in this file
# sits behind the guard above, which is what establishes there is one to read.
# The third sharer is `format.margin_grouping_spec()`, in `R/grouping-spec.R`,
# which the print method reads through and which sits behind no guard because a
# printer has none to sit behind.
#
# The catch is narrow in what it decides and not in what it swallows, exactly
# as the evaluation catch in `check_ambiguous_nested_name()` is: an object that
# cannot produce a kind is not a specification of a readable one, whatever
# stopped it producing one but R's time limit, which is re-signalled. Deciding
# that is not deciding what the object is, which is where ADR 0015 puts the
# line -- the guard above says what it is, in marginplyr's words.
grouping_spec_kind <- function(spec) {
  tryCatch(spec$type, error = function(cnd) unless_time_limit(cnd, NULL))
}

normalize_grouping_input <- function(.data, by_quo) {
  stopifnot(rlang::is_quosure(by_quo))

  if (inherits(.data, "rowwise_df")) {
    abort_marginplyr(c(
      "{.fun rowwise} input is not supported.",
      i = "Calling {.fun dplyr::ungroup} discards row-wise grouping."
    ))
  }

  if (!dplyr::group_by_drop_default(.data)) {
    abort_marginplyr(c(
      "Grouped input created with {.code .drop = FALSE} is not supported.",
      i = "marginplyr cannot preserve empty groups.",
      i = "Call {.fun dplyr::ungroup} to discard empty groups.",
      i = paste0(
        "To retain empty keys, complete the input before the ",
        "Margin operation."
      )
    ))
  }

  input_groups <- dplyr::group_vars(.data)
  if (length(input_groups) > 0L && !rlang::quo_is_null(by_quo)) {
    abort_marginplyr(c(
      "Can't supply {.arg .by} when {.arg .data} is grouped.",
      i = paste0(
        "Call {.fun dplyr::ungroup} first to replace the existing ",
        "groups with {.arg .by}."
      )
    ))
  }

  .data <- sql_ungroup(.data)

  list(data = .data, groups = input_groups)
}

# A lazy input can keep in `group_vars()` a name its columns no longer hold, as
# after an Arrow `select()` that leaves it out (#2108) or a join that renames it
# (#2131). `data_vars` is the ungrouped input's column names,
# because `names()` of a `tbl_lazy` or a dtplyr step returns its fields.
check_dropped_groups <- function(groups, data_vars) {
  dropped <- setdiff(groups, data_vars)
  if (length(dropped) > 0L) {
    abort_marginplyr(c(
      paste0(
        "{cli::qty(length(dropped))}Grouping column{?s} of {.arg .data} ",
        "{?is/are} not among its columns:"
      ),
      # Alone in an `i` bullet, per ADR 0023's condition 2.
      i = "{.var {dropped}}.",
      i = paste0(
        "Keep {cli::qty(length(dropped))}{?it under that name/them under ",
        "those names} after {.fun dplyr::group_by}, or call ",
        "{.fun dplyr::ungroup} first."
      )
    ))
  }
  invisible(NULL)
}

# The fixed keys resolved without backend metadata: existing groups, an absent
# `.by`, or an early selection. `name_proxy` preserves local receiver dispatch.
# `NULL` defers a selection needing column data to the typed snapshot, as it
# does for a Grouping dimension.
resolve_fixed_keys <- function(by_quo, group_vars, data_vars,
                               name_proxy = grouping_name_proxy(data_vars),
                               allow_data_peek = NULL) {
  if (length(group_vars) > 0L) {
    # Grouping columns are names dplyr resolved, so they cannot rename a
    # column, and `check_dropped_groups()` has refused an input that lacks one.
    return(group_vars)
  }
  # An empty `.by` selects no columns, which is dplyr's answer to it. Asked
  # before `is_name_only_selection()` below, which reads the expression rather
  # than binding it: the empty argument is a symbol whose name is `""`, and
  # `rlang::env_has()` raises for a zero-length variable name (#340).
  #
  # `normalize_grouping_input()` has already refused a grouped input carrying
  # any `.by`, which keeps dplyr's other reading of an empty one: supplied
  # there, no columns here.
  if (rlang::quo_is_null(by_quo) || is_empty_argument(by_quo)) {
    return(character())
  }
  if (!is_name_only_selection(
    by_quo, data_vars, allow_data_peek = allow_data_peek
  )) {
    return(NULL)
  }
  resolve_by_selection(by_quo, name_proxy)
}

# A fixed key is a column of the input, exactly as a grouping dimension is, so
# the rule #103 established for `.grouping` holds here too. `.by` was resolved
# by selecting it and reading the names back with `get_col_names()`, which are
# the names the caller wrote, so `.by = c(area = region)` was accepted two ways:
# as a plan rejected for `area`, a column the caller never wrote, and — where
# `area` is another column — as a plan silently fixed on that other column,
# partitioning every verb's result by a column the selection did not name
# (#134). Resolving through the selection is what keeps both names in hand;
# `get_col_names()`'s other callers read back names dplyr assigned on purpose,
# so the check belongs on this resolution rather than in that helper.
resolve_by_selection <- function(by_quo, data_proxy) {
  # A predicate reaches here only from the resolution against the input's own
  # proxy: the name-only reader withholds one from the names-only proxy, which
  # answers no predicate whatever the backend is.
  selected <- tryCatch(
    eval_column_selection(by_quo, data_proxy),
    error = function(cnd) {
      if (is_unsupported_predicate(cnd)) {
        abort_selection_predicate(
          rlang::as_label(rlang::quo_get_expr(by_quo)),
          cnd
        )
      }
      computed <- computed_selection_failure(computed_selection_leaves(
        rlang::quo_get_expr(by_quo), selection_proxy_names(data_proxy)
      ), cnd, rlang::quo_get_env(by_quo))
      if (!is.null(computed)) {
        abort_computed_by(computed)
      }
      stop(cnd)
    }
  )
  selected_column_names(selected, data_proxy, on_rename = abort_by_rename)
}

# The fixed keys a plan is built over, with their source: a grouped input's
# existing grouping when `from_groups`, otherwise `.by`. The source decides
# only how a refusal names the keys (ADR 0024).
fixed_keys <- function(columns = character(), from_groups = FALSE) {
  list(columns = columns, from_groups = from_groups)
}

# `validate_plan_names` receives `fixed_keys()`, a settled dimension prefix,
# and source names before metadata, then canonical names after compilation.
# `complete` means both keys and dimensions are fully resolved; NULL columns
# are unresolved, while character() means a selection settled on no columns.
# `strip_duckplyr = TRUE` strips a duckplyr frame's classes once it has
# materialized, through `plain_duckplyr_frame()`.
prepare_grouping_plan <- function(.data,
                                  by_quo,
                                  grouping_quo,
                                  .duplicates,
                                  duplicates_choices,
                                  builds_margin_branches,
                                  validate_grouping = NULL,
                                  validate_names = NULL,
                                  validate_plan_names = NULL,
                                  strip_duckplyr = FALSE,
                                  call = rlang::caller_call()) {
  stopifnot(rlang::is_quosure(by_quo), rlang::is_quosure(grouping_quo))
  stopifnot(rlang::is_bool(builds_margin_branches))
  stopifnot(rlang::is_bool(strip_duckplyr))
  stopifnot(is.null(validate_grouping) || is.function(validate_grouping))
  stopifnot(is.null(validate_names) || is.function(validate_names))
  stopifnot(is.null(validate_plan_names) || is.function(validate_plan_names))
  # Already matched against the calling verb's own vocabulary, which may be
  # narrower than the Margin one. Re-matching here against the wider list is
  # what made the nesting verbs' rejection message offer a value they refuse
  # (#110), so this asserts the precondition instead of re-deciding it. The
  # vocabulary travels on because the duplicate-set diagnostic names the
  # policies the caller could have asked for instead.
  stopifnot(
    rlang::is_string(.duplicates),
    .duplicates %in% duplicates_choices
  )

  with_margin_error_call(
    {
      # Ahead of `.grouping`, whose refusal can select the input's columns.
      .data <- separate_arrow_groups(.data)
      # An empty `.grouping` is the argument left absent, which is what
      # `.grouping = ` already means: R matches a named formal's empty argument
      # to that formal's default. Only injection carries the missing marker
      # this far, and `rlang::eval_tidy()` evaluates it -- `object '' not
      # found`, naming nothing the caller wrote (#340).
      grouping_spec <- if (is_empty_argument(grouping_quo)) {
        NULL
      } else {
        eval_grouping_argument(grouping_quo, .data)
      }
      validate_grouping_spec_early(grouping_spec)
      if (!is.null(validate_grouping)) {
        validate_grouping(grouping_spec)
      }

      input <- normalize_grouping_input(.data, by_quo)
      data <- input$data
      if (strip_duckplyr) {
        data <- plain_duckplyr_frame(data)
      }
      backend <- grouping_backend(data)
      mutable_step <- mutable_dtplyr_step(data)
      # A Mutable step is unsafe only for a caller that builds grouping-set
      # branches from it. After `grouping_backend()` rather than before, because
      # `check_backend_version()` runs inside it: a dtplyr below the floor is
      # then answered by the floor rather than by a field that version may
      # spell differently. ADR 0029 is authoritative for the placement.
      if (builds_margin_branches && mutable_step) {
        abort_mutable_dtplyr_step()
      }
      remember_sent_query_backend(backend)
      data_vars <- all_col_names(data)
      check_dropped_groups(input$groups, data_vars)
      # Recognized captures and fixed keys can use the local receiver once.
      # Discarded validation uses only names and leaves dispatched context
      # data reads to the canonical pass.
      local_proxy <- if (identical(backend$kind, "local")) {
        data
      }
      allow_data_peek <- if (identical(backend$kind, "dtplyr")) {
        dtplyr_data_peek_name_only
      } else if (!is.null(local_proxy)) {
        function(..., from_peek_data = TRUE) !from_peek_data
      } else if (identical(backend$kind, "duckdb")) {
        duckdb_data_peek_name_only
      } else if (backend$is_sql || identical(backend$kind, "arrow")) {
        tibble_data_peek_name_only
      } else {
        frame_data_peek_name_only
      }
      # `normalize_grouping_input()` refuses a grouped input carrying `.by`, so
      # existing groups are the only source of the fixed keys when present.
      fixed <- fixed_keys(
        resolve_fixed_keys(
          by_quo, input$groups, data_vars,
          local_proxy %||% grouping_name_proxy(data_vars), allow_data_peek
        ),
        from_groups = length(input$groups) > 0L
      )
      if (!is.null(validate_names)) {
        validate_names(data_vars)
      }
      # Preflighted once and handed to every compilation pass -- both of them
      # where the plan is settled by names alone, and the one below otherwise.
      # This is the call's only reading of a nested argument, so a recognized
      # one is evaluated once whichever passes run (ADR-0008).
      preflight <- preflight_grouping_spec(
        grouping_spec, data_vars, local_proxy = local_proxy,
        allow_data_peek = allow_data_peek
      )
      local_dimensions <- character()
      if (preflight$name_only) {
        # Reject name-only plan errors before acquiring typed metadata. The
        # canonical plan is compiled from the typed snapshot below. Unresolved
        # fixed keys stand in as none: a `.by` carrying a predicate is not known
        # until that snapshot, and the two checks that read the keys — an
        # unknown fixed key and one overlapping a dimension — are made again
        # against the resolved keys below. Withholding the pass instead would
        # make a `.grouping` error determinable from names alone wait for a
        # backend read, which ADR-0005 forbids.
        preflight_warnings <- with_discarded_selections({
          local_plan <- compile_grouping_spec(
            grouping_spec,
            data_vars = data_vars,
            data_proxy = grouping_name_proxy(data_vars),
            fixed = fixed_keys(
              fixed$columns %||% character(), fixed$from_groups
            ),
            .duplicates = .duplicates,
            duplicates_choices = duplicates_choices,
            preflight = preflight
          )
          local_dimensions <- local_plan$dimensions
        })
      } else {
        preflight_warnings <- with_discarded_selections({
          local_dimensions <- validate_leading_selections(
            preflight, data_vars, fixed, .duplicates, duplicates_choices,
            allow_data_peek = allow_data_peek
          )
        })
      }
      if (!is.null(validate_plan_names)) {
        validate_plan_names(
          fixed, local_dimensions, data_vars,
          complete = preflight$name_only && !is.null(fixed$columns)
        )
      }
      # Inspection needs no typed snapshot when names settle both selections.
      # Its canonical pass uses the name proxy too, preserving the two-pass
      # validation and warning behavior without requesting backend metadata.
      if (
        !builds_margin_branches &&
          backend$kind %in% c("dtplyr", "duckdb") &&
          preflight$name_only &&
          !is.null(fixed$columns)
      ) {
        data_proxy <- grouping_name_proxy(data_vars)
        plan <- with_preflight_warning_filter(compile_grouping_spec(
          grouping_spec,
          data_vars = data_vars,
          data_proxy = data_proxy,
          fixed = fixed,
          .duplicates = .duplicates,
          duplicates_choices = duplicates_choices,
          preflight = preflight
        ), preflight_warnings)
      } else {
        data_proxy <- if (identical(backend$kind, "dtplyr")) {
          dtplyr_selection_proxy(data)
        } else {
          grouping_selection_proxy(data, backend = backend)
        }
        preflight <- complete_grouping_preflight(
          preflight, data_vars, data_proxy
        )
        if (is.null(fixed$columns)) {
          fixed$columns <- resolve_by_selection(by_quo, data_proxy)
        }
        plan <- with_preflight_warning_filter(compile_grouping_spec(
          grouping_spec,
          data_vars = data_vars,
          data_proxy = data_proxy,
          fixed = fixed,
          .duplicates = .duplicates,
          duplicates_choices = duplicates_choices,
          preflight = preflight
        ), preflight_warnings)
      }
      if (!is.null(validate_plan_names)) {
        validate_plan_names(
          fixed_keys(plan$by, fixed$from_groups), plan$dimensions, data_vars,
          complete = TRUE
        )
      }

      list(
        data = data,
        backend = backend,
        data_vars = data_vars,
        data_proxy = data_proxy,
        plan = plan
      )
    },
    call = call
  )
}

abort_empty_grouping_units <- function(kind) {
  abort_marginplyr("{.fun {kind}} requires at least one dimension.")
}

# The refusal of an argument the caller left empty. `position` is the
# argument's index in the specification's `args`, which is the position the
# caller wrote it at: every constructor takes `...` alone, so
# `rlang::enquos(...)` captures one element per written argument. The index is
# what the diagnostic points with because the argument has no spelling for
# ADR 0024's rule to quote (#261).
abort_empty_grouping_arg <- function(constructor, position) {
  abort_marginplyr(c(
    "Argument {position} of {.fun {constructor}} is empty.",
    i = "Remove the comma, or write the columns that position selects."
  ))
}

# The refusal of a name R bound to a constructor's own argument. Such a name is
# not a selection renaming a dimension -- `abort_grouping_rename()` answers
# that one level in -- and nothing reads it: expansion takes the argument's
# value and the name reaches no position. A Margin verb's own argument written
# one pair of parentheses in arrives here, which is the spelling that made the
# position silent (#365).
abort_named_grouping_arg <- function(constructor, pairs) {
  abort_marginplyr(c(
    "{.fun {constructor}} takes no named arguments:",
    i = "{.code {pairs}}.",
    i = paste0(
      "Remove the {cli::qty(length(pairs))}name{?s}, or move a Margin verb's ",
      "argument to the verb call."
    )
  ))
}

abort_empty_composite <- function() {
  abort_marginplyr(
    "An empty {.fun grouping_set} cannot be a composite dimension."
  )
}

allow_empty_grouping <- function(spec) {
  invisible(NULL)
}

validate_empty_grouping_sets <- function(spec) {
  if (length(spec$args) == 0L) {
    abort_marginplyr(c(
      "{.fun grouping_sets} requires at least one set.",
      i = "Use {.fun grouping_set} for the empty grouping set."
    ))
  }
  invisible(NULL)
}

validate_empty_grouping_units <- function(spec) {
  if (length(spec$args) == 0L) {
    abort_empty_grouping_units(spec$type)
  }
  invisible(NULL)
}

reject_nested_in_set <- function(parent, nested) {
  abort_marginplyr(
    "A {.fun grouping_set} can contain columns, not another grouping family."
  )
}

allow_nested_grouping <- function(parent, nested) {
  invisible(NULL)
}

validate_nested_grouping_units <- function(parent, nested) {
  # Classified rather than compared as read (#324, ADR 0008): what this reader
  # holds is a nested specification the caller wrote and not a plan. The
  # diagnostic below keeps the parent's field as read, which the same amendment
  # decides.
  if (!identical(grouping_kind_name(nested$type), "set")) {
    abort_marginplyr(paste0(
      "{.fun {parent$type}} only accepts columns or {.fun grouping_set} ",
      "composite dimensions."
    ))
  }
  if (length(nested$args) == 0L) {
    abort_empty_composite()
  }

  invisible(NULL)
}

# The operators tidyselect's walk combines a selection from. `/` is one:
# tidyselect reads it as a set difference in `eval_slash()`, which its
# `language.Rd` does not record. `(` is walked too but combines nothing, so it
# is not here.
selection_walk_operators <- function() {
  c("c", ":", "!", "-", "|", "&", "/")
}

# Whether tidyselect walks the operands as selectors. Other heads and
# non-unary minus calls evaluate in the caller context.
is_selection_walk_call <- function(expr) {
  name <- static_call_name(expr)
  !is.null(name) && name %in% c(selection_walk_operators(), "(") &&
    rlang::is_symbol(static_call_head(expr), name) &&
    (name != "-" || length(static_call_args(expr)) == 1L)
}

# The spellings tidyselect refuses in place of one of those. It refuses them on
# sight, before anything under them is walked.
selection_refused_operators <- function() {
  c("&&", "||", "*", "^")
}

# Helpers whose results depend only on their arguments and column names.
selection_leaf_helpers <- function() {
  c(
    "all_of", "any_of", "starts_with", "ends_with", "contains",
    "matches", "num_range", "everything", "last_col", "one_of"
  )
}

# Arguments left to classify in a selection walk or a base c() call. The
# caller holds the call's lexical environment. Empty dots and literal column
# names need no further classification; opaque dots give NULL.
selection_c_args <- function(args, env) {
  dots <- vapply(args, identical, logical(1), quote(...))
  if (!any(dots)) {
    return(args)
  }
  # substitute() reads the promises only from the binding's own environment.
  env <- selection_binding_env(env, "...")
  if (identical(env, emptyenv())) {
    return(args)
  }
  if (selection_binding_deferred(
    env, "...", allow_namespace_promises = FALSE
  )) {
    return(NULL)
  }
  # Embed the primitive so substitution cannot read a caller's list binding.
  # An ordinary binding named ... need not be an R dots binding.
  probe <- as.call(list(base::list, quote(...)))
  # A time limit is accepted as the fallback: only `substitute()` runs here
  # (`design/architecture.md`, *Exit actions and interrupt suspension*).
  captured <- tryCatch(
    do.call(base::substitute, list(probe, env)),
    error = function(cnd) NULL
  )
  if (!is.null(captured) && all(vapply(
    static_call_args(captured),
    function(arg) is.character(arg) && !is.object(arg),
    logical(1)
  ))) {
    return(args[!dots])
  }
  NULL
}

# Whether tidyselect settles this expression from the column names alone --
# its selection where it has one, its failure where it has none. `TRUE` is what
# lets a failure the names decide be raised before typed metadata is acquired
# (ADR 0005); a shape this cannot answer for is `FALSE`, which resolves it
# against the typed snapshot and is correct however that shape reads. Callers
# hold `env` as the expression's own environment and `data_vars` as the input's
# column names, which is the pair the symbol branch decides from.
# `allow_caller_code = FALSE` also withholds caller functions and assignments,
# so a discarded mixed-selection pass cannot change their evaluation order.
# `allow_data_peek`, when supplied, checks whether selection-context names
# can be read from the names-only proxy in the selection's lexical scope.
is_name_only_expr <- function(expr, env, data_vars, allow_caller_code = TRUE,
                              allow_data_peek = NULL) {
  # An injected selector is walked in the environment it carries.
  if (rlang::is_quosure(expr)) {
    return(is_name_only_selection(
      expr, data_vars, allow_caller_code, allow_data_peek
    ))
  }
  # `is_name_part()` rather than `rlang::is_symbol()`, for the reason its
  # header gives: a part read by subscript may be R's empty argument.
  if (is_name_part(expr)) {
    # Compared with the input's names, so read as `expr_var_names()` says.
    name <- rlang::as_string(expr)
    if (name %in% data_vars || !rlang::env_has(env, name, inherit = TRUE)) {
      return(TRUE)
    }
    # A bound non-column name is settled by its value in a discarded pass,
    # where the value is read rather than forced; elsewhere the typed pass
    # resolves it (ADR 0008, #873 amendment).
    return(
      !allow_caller_code &&
        is_name_only_binding_value(name, env, allow_null = FALSE)
    )
  }
  # The empty argument the branch above declined. tidyselect settles one from
  # the names too, which is what `TRUE` claims here;
  # `investigation/an-empty-argument-under-a-selection-walk.md` measures what
  # it settles it as, per operator. A selection written at a Grouping
  # specification argument reaches this reader as well, and `CONTEXT.md`'s
  # *Nested specification position* holds why that is not the empty argument
  # `preflight_grouping_spec()` refuses (#351).
  if (rlang::is_missing(expr)) {
    return(TRUE)
  }
  if (!is.language(expr)) {
    return(is.null(expr) || (is.atomic(expr) && !is.object(expr)))
  }

  # A bare pair is walked by tidyselect. A qualified pair evaluates its
  # argument in the context mask, where even c() is a lexical function call.
  ordinary <- unparenthesized_value(expr, ns = "")
  if (is_redundant_parens(ordinary) &&
        !is_redundant_parens(ordinary, ns = "")) {
    return(is_name_only_helper_arg(
      ordinary, env, allow_caller_code = allow_caller_code,
      allow_env_pronoun = TRUE, allow_data_peek = allow_data_peek
    ))
  }

  # tidyselect refuses a bare formula by spelling and a public base formula
  # by its value. A proven stock or absent namespace operator settles the
  # qualified call from names alone. `is_nameable_call()` declines `~` (#163).
  if (rlang::is_call(expr, "~", ns = "") || (
    rlang::is_call(expr, "~", ns = "base") &&
      rlang::is_call(static_call_head(expr), "::", ns = "") &&
      identical(ordinary_function_binding("::", env, absent = base::`::`),
                base::`::`)
  )) {
    return(TRUE)
  }

  # A language object that is no call -- an expression vector, a pairlist --
  # answers `NULL` here, which the next line already turns into the `FALSE` a
  # guard would have returned.
  call_name <- static_call_name(expr)
  if (is.null(call_name)) {
    return(FALSE)
  }
  # A helper argument can read column data even when the helper selects names.
  # Bare helpers resolve in tidyselect's context mask; qualified helpers
  # need base namespace lookup into a package that supplies them.
  call_ns <- static_call_ns(expr)
  if (call_name %in% selection_leaf_helpers() &&
        (is.null(call_ns) || call_ns %in% c("tidyselect", "dplyr")) &&
        selection_call_parens_safe(unparenthesized_call(expr), env) &&
        is_name_only_namespace(expr, env)) {
    args <- static_call_args(expr)
    if (identical(call_name, "matches") &&
          !pattern_methods_stable(args, env)) {
      return(FALSE)
    }
    return(all(vapply(
      args,
      is_name_only_helper_arg,
      logical(1),
      env = env,
      allow_caller_code = allow_caller_code,
      allow_stringr_pattern = identical(call_name, "matches"),
      allow_env_pronoun = TRUE,
      allow_data_peek = allow_data_peek
    )))
  }
  # tidyselect refuses only a bare operator head. Qualified or parenthesized
  # heads are ordinary calls whose operands can depend on column types.
  if (call_name %in% selection_refused_operators()) {
    return(rlang::is_symbol(static_call_head(expr), call_name))
  }
  if (is_selection_data_pronoun(expr)) {
    return(TRUE)
  }
  if (!is_selection_walk_call(expr)) {
    return(is_selection_name_lookup(
      expr, env, allow_data_peek = allow_data_peek
    ))
  }
  args <- static_call_args(expr)
  if (identical(call_name, "c")) {
    args <- selection_c_args(args, env)
  }
  !is.null(args) && all(vapply(
    args,
    is_name_only_expr,
    logical(1),
    env = env,
    data_vars = data_vars,
    allow_caller_code = allow_caller_code,
    allow_data_peek = allow_data_peek
  ))
}

# Whether a call reads selection-context names or uses a literal .env subscript.
# The caller supplies the selection's lexical environment. Indexing a name
# lookup requires subscripts independent of the typed proxy and caller code.
is_selection_name_lookup <- function(expr, env, allow_env_pronoun = TRUE,
                                     allow_data_peek = NULL) {
  if (!rlang::is_call(expr) || !selection_call_parens_safe(expr, env)) {
    return(FALSE)
  }
  fn <- selection_argument_function(expr, env, character(), context = TRUE)
  args <- static_call_args(expr)
  if (allow_env_pronoun && is_selection_env_pronoun(fn, args)) {
    return(is_name_only_env_value(fn, args[[2L]], env))
  }
  if (identical(fn, tidyselect::peek_vars)) {
    return(
      length(args) == 0L &&
        (is.null(allow_data_peek) ||
           allow_data_peek(env, character(), from_peek_data = FALSE))
    )
  }
  if (identical(fn, base::names)) {
    return(
      length(args) == 1L &&
        is_selection_data_peek(args[[1L]], env, character(), context = TRUE) &&
        (is.null(allow_data_peek) || allow_data_peek(env, character()))
    )
  }
  (identical(fn, base::`[`) || identical(fn, base::`[[`)) &&
    length(args) > 0L &&
    is_selection_name_lookup(
      args[[1L]], env, allow_env_pronoun = FALSE,
      allow_data_peek = allow_data_peek
    ) &&
    all(vapply(
      args[-1L], is_name_only_helper_arg, logical(1),
      env = env, allow_caller_code = FALSE, allow_env_pronoun = TRUE,
      allow_data_peek = allow_data_peek
    ))
}

# Whether a call reads the current selection data without arguments. The
# caller only takes names from that data. It supplies the lexical
# environment, the enclosing closure's formals in `bound`, and whether
# the call can see tidyselect's helper mask in `context`.
is_selection_data_peek <- function(expr, env, bound, context) {
  rlang::is_call(expr) &&
    selection_call_parens_safe(expr, env, bound) &&
    identical(
      selection_argument_function(expr, env, bound, context),
      tidyselect::peek_data
    ) &&
    length(static_call_args(expr)) == 0L
}

# Whether a helper argument is independent of column types. The caller holds
# its lexical environment; `bound` names a closure's formals, whose actual
# arguments were checked before its body. Unknown calls and bindings defer to
# typed selection rather than running caller code to classify it.
# A discarded mixed-selection pass sets `allow_caller_code = FALSE` to exclude
# caller closures and assignments even when their result needs no column types.
# Only direct matches() arguments can carry stringr pattern objects.
# `allow_env_pronoun` permits literal reads in the selection context. Neither
# permission carries into a caller closure's body or defaults.
# `rebound` names assignments in the current expression scope; their callees
# cannot be resolved from an older lexical binding. Only `outer_rebound`, the
# superassignment targets, carries across another caller closure.
is_name_only_helper_arg <- function(expr,
                                    env,
                                    bound = character(),
                                    seen = list(),
                                    allow_caller_code = TRUE,
                                    allow_stringr_pattern = FALSE,
                                    allow_env_pronoun = FALSE,
                                    rebound = selection_rebound_names(
                                      list(expr)
                                    ),
                                    outer_rebound = selection_rebound_names(
                                      list(expr), assignments = "<<-",
                                      env = env, bound = bound, seen = seen
                                    ),
                                    allow_data_peek = NULL) {
  if (rlang::is_quosure(expr)) {
    # Captured syntax keeps ordinary argument evaluation in its own scope.
    # Enclosing closure formals do not bind names inside that scope.
    return(is_name_only_helper_arg(
      rlang::quo_get_expr(expr), rlang::quo_get_env(expr), seen = seen,
      allow_caller_code = allow_caller_code,
      allow_stringr_pattern = allow_stringr_pattern,
      allow_env_pronoun = allow_env_pronoun,
      allow_data_peek = allow_data_peek,
      outer_rebound = union(outer_rebound, selection_rebound_names(
        list(rlang::quo_get_expr(expr)), assignments = "<<-",
        env = rlang::quo_get_env(expr), seen = seen
      ))
    ))
  }
  if (is_name_part(expr)) {
    name <- as.character(expr)
    if (name %in% bound) {
      return(TRUE)
    }
    # Dots hold promises rather than an ordinary value; an empty dots binding
    # reads as R's missing marker. Leave them to selection evaluation.
    if (name == "..." || is_numbered_dot_reference(expr) ||
          selection_binding_deferred(env, name)) {
      return(FALSE)
    }
    value <- rlang::env_get(env, name, default = NULL, inherit = TRUE)
    # An absent lexical binding can resolve to a selection-context helper.
    return(is_name_only_helper_value(value, allow_stringr_pattern, env))
  }
  if (!rlang::is_call(expr)) {
    return(
      rlang::is_missing(expr) ||
        is_name_only_helper_value(
          expr, allow_stringr_pattern, env, allow_null = TRUE
        )
    )
  }
  callee_bound <- union(bound, union(rebound, outer_rebound))
  if (!selection_call_parens_safe(expr, env, callee_bound)) {
    return(FALSE)
  }
  if (is_redundant_parens(expr)) {
    return(is_name_only_helper_arg(
      expr[[2L]], env, bound, seen, allow_caller_code, allow_stringr_pattern,
      allow_env_pronoun, rebound, outer_rebound, allow_data_peek
    ))
  }
  context <- length(seen) == 0L
  fn <- selection_argument_function(expr, env, callee_bound, context)
  pattern_call <- allow_stringr_pattern && is_stringr_pattern_call(
    expr, env, callee_bound, fn
  )
  if ((!pattern_call && is.null(fn)) || identical(fn, tidyselect::peek_data)) {
    return(FALSE)
  }
  args <- static_call_args(expr)
  if (allow_env_pronoun && is_selection_env_pronoun(fn, args)) {
    return(is_name_only_env_value(fn, args[[2L]], env, allow_stringr_pattern))
  }
  if (
    identical(fn, base::names) && length(args) == 1L &&
      is_selection_data_peek(args[[1L]], env, callee_bound, context)
  ) {
    return(is.null(allow_data_peek) || allow_data_peek(env, callee_bound))
  }
  if (identical(fn, base::c) && !"..." %in% bound) {
    args <- selection_c_args(args, env)
  }
  name <- static_call_name(expr)
  leaf_helper <- context && name %in% selection_leaf_helpers() &&
    identical(fn, tidyselect::vars_select_helpers[[name]])
  if (leaf_helper && identical(name, "matches") &&
        !pattern_methods_stable(args, env, bound, seen)) {
    return(FALSE)
  }
  if (is.null(args) || !all(vapply(
    args, is_name_only_helper_arg, logical(1),
    env = env, bound = bound, seen = seen,
    allow_caller_code = allow_caller_code,
    allow_stringr_pattern = leaf_helper && identical(name, "matches"),
    allow_env_pronoun = allow_env_pronoun,
    rebound = rebound, outer_rebound = outer_rebound,
    allow_data_peek = allow_data_peek
  ))) {
    return(FALSE)
  }
  if (pattern_call) {
    modifier <- static_call_name(expr)
    if (is.null(static_call_ns(expr))) {
      modifiers <- c("regex", "fixed", "coll", "boundary")
      modifier <- modifiers[vapply(modifiers, function(name) {
        identical(fn, getExportedValue("stringr", name))
      }, logical(1))]
    }
    return(pattern_consumption_name_only(
      c(paste0("stringr_", modifier), "stringr_pattern", "character"), env
    ))
  }
  if (leaf_helper) {
    return(TRUE)
  }
  if (identical(fn, tidyselect::peek_vars)) {
    return(
      is.null(allow_data_peek) ||
        allow_data_peek(env, callee_bound, from_peek_data = FALSE)
    )
  }
  # Ordinary S3 generics can dispatch on implicit classes even when every
  # argument is unclassed. They, and set operations that call them, need the
  # typed snapshot; internal generics below dispatch only on explicit classes.
  name_operations <- mget(c(
    "{", "(", "<-", "<<-", "=", "+", "-", "*", "/", ":", "!", "&", "|",
    "c", "list", "names", "length", "[", "[[", "$", "return",
    "setequal", "unname", "order", "rep", "rep.int", "rep_len",
    "as.character", "as.integer", "as.numeric", "as.vector", "which", "match",
    "is.na", "is.null", "is.character", "is.numeric", "is.logical",
    "is.integer",
    "seq.int", "seq_along", "seq_len", "tolower", "toupper", "trimws",
    "paste", "paste0", "sprintf", "substr", "substring", "gsub", "sub",
    "grep", "grepl", "strsplit", "nchar", "nzchar", "unlist"
  ), envir = baseenv(), inherits = FALSE)
  if (!allow_caller_code) {
    name_operations[c("<-", "<<-", "=")] <- NULL
  }
  if (any(vapply(name_operations, identical, logical(1), fn))) {
    return(TRUE)
  }
  if (
    !allow_caller_code || is.primitive(fn) || isNamespace(environment(fn)) ||
      identical(environment(fn), baseenv()) ||
      any(vapply(seen, identical, logical(1), fn))
  ) {
    return(FALSE)
  }
  parts <- c(as.list(formals(fn)), list(body(fn)))
  all(vapply(
    parts,
    is_name_only_helper_arg,
    logical(1),
    env = environment(fn),
    bound = names(formals(fn)),
    seen = c(seen, list(fn)),
    allow_data_peek = allow_data_peek,
    rebound = selection_rebound_names(parts),
    outer_rebound = union(outer_rebound, selection_rebound_names(
      parts, assignments = "<<-", env = environment(fn),
      bound = names(formals(fn)), seen = c(seen, list(fn))
    ))
  ))
}

# Names expressions may assign before a later callee lookup. The proof does not
# execute assignments or establish their resulting callable values. When
# supplied, `env` also follows resolved caller closures for nonlocal effects.
selection_rebound_names <- function(parts, assignments = c("<-", "<<-", "="),
                                    env = NULL, bound = character(),
                                    seen = list()) {
  if (!is.null(env)) {
    bound <- union(bound, selection_rebound_names(parts))
  }
  unique(unlist(lapply(parts, function(expr) {
    if (!rlang::is_call(expr)) {
      return(character())
    }
    args <- static_call_args(expr)
    name <- static_call_name(expr)
    assigned <- if (!is.null(name) && name %in% assignments &&
                      length(args) > 0L &&
                      (is_name_part(args[[1L]]) ||
                         rlang::is_string(args[[1L]]))) {
      rlang::as_name(args[[1L]])
    } else {
      character()
    }
    fn <- if (!is.null(env)) {
      selection_argument_function(expr, env, bound)
    } else {
      NULL
    }
    called <- if (is.function(fn) && !is.primitive(fn) &&
                    !isNamespace(environment(fn)) &&
                    !identical(environment(fn), baseenv()) &&
                    !any(vapply(seen, identical, logical(1), fn))) {
      selection_rebound_names(
        c(as.list(formals(fn)), list(body(fn))), assignments = assignments,
        env = environment(fn), bound = names(formals(fn)),
        seen = c(seen, list(fn))
      )
    } else {
      character()
    }
    c(assigned, called, selection_rebound_names(
      c(list(static_call_head(expr)), args), assignments = assignments,
      env = env, bound = bound, seen = seen
    ))
  }), use.names = FALSE))
}

# Whether helper operands leave implicit pattern method lookup unchanged.
# The caller supplies all operands together because any one can install a
# method before matches() consumes its pattern. No operand is evaluated.
pattern_methods_stable <- function(parts, env, bound = character(),
                                   seen = list()) {
  rebound <- selection_rebound_names(
    parts, env = env, bound = bound, seen = seen
  )
  !any(grepl(paste0(
    "^(length|vec_proxy)[.]",
    "(stringr_(regex|fixed|coll|boundary|pattern)|character)$",
    "|^length[.]default$"
  ), rebound))
}

# Whether a call with a resolved callee indexes tidyselect's lexical pronoun.
is_selection_env_pronoun <- function(fn, args) {
  (identical(fn, base::`$`) || identical(fn, base::`[[`)) &&
    length(args) == 2L && identical(args[[1L]], quote(.env))
}

# Whether a literal subscript of .env can be settled without column types
# or forcing a caller binding. The caller has resolved the subscript operator
# and supplies the selection's lexical environment.
is_name_only_env_value <- function(fn, subscript, env,
                                   allow_stringr_pattern = FALSE) {
  name <- NULL
  if (identical(fn, base::`$`) && is_name_part(subscript)) {
    name <- as.character(subscript)
  } else if (rlang::is_string(subscript)) {
    name <- rlang::as_string(subscript)
  }
  is_name_only_binding_value(
    name, env, allow_stringr_pattern, allow_null = TRUE
  )
}

# Whether the lexical binding of `name` from `env` can be read as a value
# without column types or forcing caller code: an absent binding (tidyselect
# raises the missing-binding error from names), or an ordinary one holding a
# helper value. An active binding, an unforced promise and the dots are not
# read. `name` is `NULL` where the caller could not name a binding.
is_name_only_binding_value <- function(name, env, allow_stringr_pattern = FALSE,
                                       allow_null = FALSE) {
  # A numbered dot can force a promise without an ordinary binding.
  if (is.null(name) || !nzchar(name) || name == "..." ||
        is_numbered_dot_reference(rlang::sym(name))) {
    return(FALSE)
  }
  binding_env <- selection_binding_env(env, name)
  if (identical(binding_env, emptyenv())) {
    # Tidyselect raises the missing-binding error during selection.
    return(TRUE)
  }
  if (selection_binding_deferred(
    binding_env, name, allow_namespace_promises = FALSE
  )) {
    return(FALSE)
  }
  value <- rlang::env_get(binding_env, name)
  is_name_only_helper_value(
    value, allow_stringr_pattern, env, allow_null = allow_null
  )
}

# Whether the parentheses around a call or its callee use base `(`. The
# caller supplies the lexical environment and any enclosing closure formals.
selection_call_parens_safe <- function(expr, env, bound = character()) {
  selection_parens_use_base(expr, env, bound) &&
    selection_parens_use_base(static_call_head(expr), env, bound)
}

# Check each written pair before the static readers strip it.
selection_parens_use_base <- function(expr, env, bound) {
  while (is_redundant_parens(expr)) {
    # Resolve the written head without the argument that makes it redundant.
    fn <- selection_argument_function(
      rlang::call2(expr[[1L]]), env, bound
    )
    if (!identical(fn, base::`(`)) {
      return(FALSE)
    }
    if (rlang::is_missing(expr[[2L]])) {
      break
    }
    expr <- expr[[2L]]
  }
  TRUE
}

# A helper value with no caller-defined dispatch. Only matches() consumes
# stringr patterns. NULL counts for a literal or an explicit .env binding.
is_name_only_helper_value <- function(value, allow_stringr_pattern, env,
                                      allow_null = FALSE) {
  if (rlang::is_missing(value)) {
    return(FALSE)
  }
  if (is.null(value)) {
    return(allow_null)
  }
  if (allow_stringr_pattern && is.character(value)) {
    classes <- class(value)
    if (classes[[1L]] %in% c(
      "stringr_regex", "stringr_fixed", "stringr_coll", "stringr_boundary"
    ) && identical(classes[-1L], c("stringr_pattern", "character"))) {
      return(pattern_consumption_name_only(classes, env))
    }
  }
  is.atomic(value) && !is.object(value)
}

# Whether consuming a standard pattern can use the names-only proxy. Pattern
# length and vctrs proxy methods can read selection types during matching.
# Inspect method bindings without forcing them or invoking caller methods.
pattern_consumption_name_only <- function(classes, env) {
  tables <- list(
    length = asNamespace("base")$.__S3MethodsTable__.,
    vec_proxy = asNamespace("vctrs")$.__S3MethodsTable__.
  )
  all(vapply(names(tables), function(generic) {
    # vctrs uses a native fallback rather than dispatching vec_proxy.default.
    method_classes <- if (generic == "length") {
      c(classes, "default")
    } else {
      classes
    }
    all(vapply(paste0(generic, ".", method_classes), function(name) {
      !rlang::env_has(env, name, inherit = TRUE) &&
        !rlang::env_has(globalenv(), name, inherit = TRUE) &&
        !rlang::env_has(tables[[generic]], name)
    }, logical(1)))
  }, logical(1)))
}

# A stringr modifier named by an ordinary namespace lookup or an unmasked
# lexical binding. Qualified calls can load stringr during selection.
is_stringr_pattern_call <- function(expr, env, bound, fn) {
  modifiers <- c("regex", "fixed", "coll", "boundary")
  namespace <- static_call_ns(expr)
  name <- static_call_name(expr)
  if (identical(namespace, "stringr")) {
    return(name %in% modifiers && is_name_only_namespace(expr, env, bound))
  }
  fn_env <- environment(fn)
  if (!is.null(namespace) || !isNamespace(fn_env) ||
        !identical(unname(getNamespaceName(fn_env)), "stringr") ||
        name %in% names(tidyselect::vars_select_helpers)) {
    return(FALSE)
  }
  any(vapply(modifiers, function(modifier) {
    identical(fn, getExportedValue("stringr", modifier))
  }, logical(1)))
}

# The environment holding the first lexical binding, or emptyenv() when
# absent. Callers supply the lexical start and a single binding name.
selection_binding_env <- function(env, name) {
  while (!identical(env, emptyenv()) && !rlang::env_has(env, name)) {
    env <- rlang::env_parent(env)
  }
  env
}

# Whether the first lexical binding is active or an unforced promise.
# The caller can permit the stock lazy definitions needed for base
# operations and tidyselect context lookups.
selection_binding_deferred <- function(env, name,
                                       allow_namespace_promises = TRUE) {
  env <- selection_binding_env(env, name)
  if (identical(env, emptyenv())) {
    return(FALSE)
  }
  if (rlang::env_binding_are_active(env, name)[[1L]]) {
    return(TRUE)
  }
  rlang::env_binding_are_lazy(env, name)[[1L]] && (
    !allow_namespace_promises ||
      !(identical(env, baseenv()) || identical(env, asNamespace("base")) ||
          (identical(env, asNamespace("tidyselect")) &&
             name %in% c("peek_vars", "peek_data")))
  )
}

# The namespace operator a qualified call head uses, through transparent
# parentheses, or `NULL` for an unqualified call.
selection_namespace_operator <- function(expr) {
  if (is.null(static_call_ns(expr))) {
    return(NULL)
  }
  head <- unparenthesized_name(static_call_head(expr))
  rlang::as_string(static_call_head(head))
}

# Whether namespace lookup is settled without column types or caller code.
# An absent operator fails from names alone; an unqualified head needs no
# lookup. `bound` names formals whose values cannot be established statically.
is_name_only_namespace <- function(expr, env, bound = character()) {
  operator <- selection_namespace_operator(expr)
  if (is.null(operator)) {
    return(TRUE)
  }
  if (operator %in% bound || selection_binding_deferred(
    env, operator, allow_namespace_promises = FALSE
  )) {
    return(FALSE)
  }
  if (!rlang::env_has(env, operator, inherit = TRUE)) {
    return(TRUE)
  }
  identical(
    rlang::env_get(env, operator, default = NULL, inherit = TRUE),
    get(operator, envir = baseenv(), inherits = FALSE)
  )
}

# A statically named function available without forcing caller bindings, or
# `NULL` for an unresolved callee. `bound` excludes formals from lexical lookup.
# Direct selection expressions see tidyselect's helper mask before `env`.
selection_argument_function <- function(expr, env, bound, context = FALSE) {
  name <- static_call_name(expr)
  namespace <- static_call_ns(expr)
  if (is.null(name) || (is.null(namespace) && name %in% bound)) {
    return(NULL)
  }
  if (is.null(namespace) && context) {
    helper <- tidyselect::vars_select_helpers[[name]]
    if (!is.null(helper)) {
      return(helper)
    }
  }
  function_position <- is.null(namespace) &&
    rlang::is_symbol(static_call_head(expr))
  if (is.null(namespace)) {
    env <- selection_binding_env(env, name)
  } else {
    if (!is_name_only_namespace(expr, env, bound) ||
          !namespace %in% loadedNamespaces()) {
      return(NULL)
    }
    env <- asNamespace(namespace)
    if (identical(selection_namespace_operator(expr), "::") &&
          namespace != "base") {
      # An export can name an imported binding, which lives outside the
      # namespace frame. Read the export map before touching the binding.
      exports <- getNamespaceInfo(env, "exports")
      name <- rlang::env_get(exports, name, default = NULL)
      if (is.null(name)) {
        return(NULL)
      }
      env <- selection_binding_env(env, name)
    }
  }
  repeat {
    if (!rlang::env_has(env, name) || selection_binding_deferred(env, name)) {
      return(NULL)
    }
    value <- rlang::env_get(env, name)
    if (rlang::is_missing(value)) {
      return(NULL)
    }
    if (is.function(value)) {
      return(value)
    }
    # Only a bare callee skips a nonfunction. A parenthesized or qualified
    # head first evaluates to the value held by its exact binding.
    if (!function_position) {
      return(NULL)
    }
    env <- selection_binding_env(rlang::env_parent(env), name)
  }
}

# Whether this call reads tidyselect's `.data` pronoun. Only bare `$` and
# `[[` heads do so. Both halves are settled by the column names. `$` looks
# up the symbol beside it and `[[` a constant subscript. Tidyselect refuses
# every other spelling under the pronoun on sight -- a nonconstant subscript,
# a non-string subscript, or a `$` whose right side is no symbol. So the
# subject is the pronoun rather than the two shapes of subscript, and #346's
# premise that `.data[[var]]` costs a read is measured in
# `investigation/what-the-data-pronoun-settles-in-a-selection.md`.
#
# The operand is compared with the `.data` symbol as written rather than
# through a redundant pair: tidyselect refuses `(.data)$region`, so reading
# through the pair here would answer for a spelling it rejects.
is_selection_data_pronoun <- function(expr) {
  if (!rlang::is_call(unparenthesized_call(expr), c("$", "[["), ns = "")) {
    return(FALSE)
  }
  parts <- static_call_args(expr)
  length(parts) == 2L && identical(parts[[1L]], quote(.data))
}

# Let caller warning handlers run before typed metadata acquisition (ADR 0005).
# Return warning identities per boundary the canonical pass can muffle.
with_discarded_selections <- function(expr) {
  warnings <- list()
  restart <- NULL
  withCallingHandlers(expr, warning = function(cnd) {
    key <- selection_warning_key(cnd)
    # lifecycle signals a warning and then calls warning() under one restart.
    # The canonical filter muffles that whole boundary, so count it once.
    if (length(warnings) > 0L &&
          identical(key, warnings[[length(warnings)]]) &&
          !is.null(restart) &&
          any(vapply(computeRestarts(), identical, logical(1), y = restart))) {
      return(invisible(NULL))
    }
    warnings[[length(warnings) + 1L]] <<- key
    restart <<- findRestart("muffleWarning")
  })
  warnings
}

# Run canonical selections, withholding only occurrences already delivered by
# the discarded pass. Each prior occurrence can withhold one canonical warning.
with_preflight_warning_filter <- function(expr, warnings) {
  withCallingHandlers(expr, warning = function(cnd) {
    if (length(warnings) > 0L) {
      key <- selection_warning_key(cnd)
      matches <- which(vapply(warnings, identical, logical(1), y = key))
      if (length(matches) > 0L) {
        warnings <<- warnings[-matches[[1L]]]
        tryInvokeRestart("muffleWarning")
      }
    }
  })
}

# Selection-warning identity includes the blamed call so distinct contexts
# cannot consume each other's preflight occurrences.
selection_warning_key <- function(cnd) {
  list(class(cnd), conditionMessage(cnd), conditionCall(cnd))
}

is_name_only_selection <- function(arg, data_vars, allow_caller_code = TRUE,
                                   allow_data_peek = NULL) {
  is_name_only_expr(
    rlang::quo_get_expr(arg),
    env = rlang::quo_get_env(arg),
    data_vars = data_vars,
    allow_caller_code = allow_caller_code,
    allow_data_peek = allow_data_peek
  )
}

# A names-only data frame for tidyselect name repair and uniqueness checks.
grouping_name_proxy <- function(data_vars) {
  columns <- stats::setNames(as.list(seq_along(data_vars)), data_vars)
  vctrs::new_data_frame(columns, n = 1L, class = "margin_grouping_name_proxy")
}

# Keep the synthetic columns in tidyselect without inheriting receiver methods.
#' @exportS3Method tidyselect::tidyselect_data_proxy
tidyselect_data_proxy.margin_grouping_name_proxy <- function(x) {
  x
}

# Preserve tidyselect's default predicate support for the synthetic frame.
#' @exportS3Method tidyselect::tidyselect_data_has_predicates
tidyselect_data_has_predicates.margin_grouping_name_proxy <- function(x) {
  TRUE
}

# Let tidyselect's vector assertion see the synthetic frame as it is.
#' @exportS3Method vctrs::vec_proxy
vec_proxy.margin_grouping_name_proxy <- function(x, ...) {
  x
}

# Expose the stored names directly, including to tidyselect::peek_data() users.
#' @export
names.margin_grouping_name_proxy <- function(x) {
  attr(x, "names", exact = TRUE)
}

# Whether tidyselect's active names can be read without dtplyr metadata.
dtplyr_data_peek_name_only <- function(env, bound, from_peek_data = TRUE) {
  # tidyselect installs the active names after proxy dispatch.
  proxy_methods <- c(
    "tidyselect_data_proxy.data.table", "tidyselect_data_proxy.data.frame"
  )
  tidyselect_ns <- asNamespace("tidyselect")
  if (!selection_methods_absent(
    tidyselect_ns, character(), proxy_methods,
    registry = tidyselect_ns$.__S3MethodsTable__.
  )) {
    return(FALSE)
  }
  !from_peek_data || selection_methods_absent(env, bound, c(
    "names.data.table", "names.data.frame", "names.default"
  ))
}

# Whether DuckDB's tibble receiver preserves captured selection-context names.
duckdb_data_peek_name_only <- function(env, bound, from_peek_data = TRUE) {
  tidyselect_ns <- asNamespace("tidyselect")
  selection_methods_absent(
    tidyselect_ns, character(), c(
      "tidyselect_data_proxy.tbl_df", "tidyselect_data_proxy.tbl",
      "tidyselect_data_proxy.data.frame"
    ), registry = tidyselect_ns$.__S3MethodsTable__.
  ) && tibble_data_peek_name_only(env, bound, from_peek_data)
}

# Whether names() dispatch can be skipped for lazy Arrow and SQL tibbles.
tibble_data_peek_name_only <- function(env, bound, from_peek_data = TRUE) {
  !from_peek_data || selection_methods_absent(env, bound, c(
    "names.tbl_df", "names.tbl", "names.data.frame", "names.default"
  ))
}

# Whether names() dispatch can be skipped for a plain data frame.
frame_data_peek_name_only <- function(env, bound, from_peek_data = TRUE) {
  !from_peek_data || selection_methods_absent(env, bound, c(
    "names.data.frame", "names.default"
  ))
}

# Check the lexical scope and registered methods without forcing them.
selection_methods_absent <- function(
  env, bound, methods, registry = asNamespace("base")$.__S3MethodsTable__.
) {
  !any(methods %in% bound |
         rlang::env_has(env, methods, inherit = TRUE) |
         rlang::env_has(globalenv(), methods, inherit = TRUE) |
         rlang::env_has(registry, methods))
}

# Validate a mixed specification's leading selections without running caller
# code. Expansion supplies the canonical order and nested-family validation;
# the first unresolved selection stops the discarded pass, not just its family.
# Completed occurrences and a product prefix with a shared unresolved suffix
# can settle the duplicate error.
# Returns the dimension prefix resolved before that stop.
# `fixed` is a `fixed_keys()` record; its columns are those already resolved
# from names, or NULL if unresolved.
validate_leading_selections <- function(
  preflight, data_vars, fixed, .duplicates, duplicates_choices,
  allow_data_peek = NULL
) {
  proxy <- grouping_name_proxy(data_vars)
  resolved <- new.env(parent = emptyenv())
  resolved$dimensions <- character()
  resolved$completed <- list()
  resolved$incomplete <- list()
  resolved$offset <- 0L
  resolved$width <- 1L
  duplicate <- if (identical(.duplicates, "error")) {
    new.env(parent = emptyenv())
  }
  resolve_selection <- function(arg) {
    if (!is_name_only_selection(
      arg, data_vars, allow_caller_code = FALSE,
      allow_data_peek = allow_data_peek
    )) {
      invokeRestart("needs_typed_selection")
    }
    selected <- resolve_grouping_selection(arg, proxy)
    resolved$dimensions <- union(resolved$dimensions, selected)
    selected
  }
  emit <- if (identical(.duplicates, "error")) {
    function(family = NULL, incomplete = NULL, whole = FALSE, offset = 0L,
             width = 1L, witness = NULL) {
      if (!is.null(incomplete)) {
        resolved$incomplete <- incomplete
        resolved$offset <- offset
        resolved$width <- width
        resolved$witness <- witness %||% resolved$witness
      } else {
        resolved$completed[[length(resolved$completed) + 1L]] <- family
        resolved$witness <- duplicate$witness
      }
    }
  }
  withRestarts(
    expand_grouping_family(
      preflight, resolve_selection, emit,
      drop_duplicates = identical(.duplicates, "drop"), duplicate = duplicate
    ),
    needs_typed_selection = function(selected = character()) {
      resolved$stopped <- TRUE
      NULL
    }
  )
  validate_grouping_overlap(fixed, resolved$dimensions)
  # Sets from a stopped selection onward are unknown and can join or merge any
  # group the evidence shows, so a stopped pass names an example (#1616).
  complete <- !isTRUE(resolved$stopped)
  if (!is.null(emit)) {
    if (!is.null(resolved$witness)) {
      abort_duplicate_witness(resolved$witness, duplicates_choices)
    }
    if (!is.null(duplicate$witness)) {
      completed <- unlist(resolved$completed, recursive = FALSE)
      keys <- grouping_set_keys(completed, resolved$dimensions)
      validate_unique_grouping_sets(keys, duplicates_choices,
                                    complete = complete,
                                    key_label = function(key) {
                                      grouping_key_label(
                                        key, resolved$dimensions
                                      )
                                    })
      return(invisible(resolved$dimensions))
    }
    completed <- unlist(resolved$completed, recursive = FALSE)
    incomplete <- duplicate_prefix_candidates(resolved$incomplete)
    dimensions <- unique(unlist(c(completed, incomplete), use.names = FALSE))
    # The unknown suffix can change whether a completed set equals an
    # incomplete one. Keep their keys separate while numbering them together.
    pending_keys <- grouping_set_keys(incomplete, dimensions)
    # Unknown suffix choices share no membership evidence with each other.
    # First and last choices prove the boundary positions without expanding
    # the unknown suffix. Equal prefixes repeat at each chosen position.
    choices <- unique(c(1, resolved$width))
    pending_ids <- rep(seq_along(pending_keys) - 1L, each = length(choices)) *
      resolved$width + rep(choices, times = length(pending_keys))
    pending_keys <- paste0(
      rep(pending_keys, each = length(choices)), ":",
      rep(choices, times = length(pending_keys)),
      recycle0 = TRUE
    )
    keys <- c(
      paste0("0", grouping_set_keys(completed, dimensions),
             recycle0 = TRUE),
      paste0("1", pending_keys, recycle0 = TRUE)
    )
    set_ids <- c(seq_along(completed),
                 length(completed) + resolved$offset + pending_ids)
    validate_unique_grouping_sets(keys, duplicates_choices, set_ids,
                                  complete = complete,
                                  # A completed set's key is its membership
                                  # behind a `0`; a pending prefix's names no
                                  # whole set.
                                  key_label = function(key) {
                                    if (startsWith(key, "0")) {
                                      grouping_key_label(
                                        substring(key, 2L), dimensions
                                      )
                                    }
                                  })
  }
  invisible(resolved$dimensions)
}

# A product prefix is distinct if each factor can be identified using its
# private dimensions. Universally present columns identify no factor.
duplicate_prefix_candidates <- function(families) {
  if (product_has_private_keys(families)) {
    return(list())
  }
  cross_grouping_families(families)
}

# Private columns identify each factor's choice in the combined set.
product_has_private_keys <- function(families) {
  required <- lapply(families, function(family) Reduce(intersect, family))
  required <- Reduce(union, required, init = character())
  varying <- lapply(families, function(family) {
    setdiff(unique(unlist(family, use.names = FALSE)), required)
  })
  dimensions <- unlist(varying, use.names = FALSE)
  shared <- dimensions[duplicated(dimensions)]
  all(vapply(seq_along(families), function(i) {
    private <- setdiff(varying[[i]], shared)
    anyDuplicated(grouping_set_keys(families[[i]], private)) == 0L
  }, logical(1)))
}

# Reject dimensions that are also among the already resolved fixed keys of a
# `fixed_keys()` record. Its source is what the refusal names (ADR 0024).
validate_grouping_overlap <- function(fixed, dimensions) {
  overlap <- intersect(fixed$columns, dimensions)
  if (length(overlap) == 0L) {
    return(invisible(NULL))
  }
  # The columns arrive alone in an `i` bullet, per ADR 0023's condition 2:
  # how many of them there are is the caller's decision.
  if (fixed$from_groups) {
    abort_marginplyr(c(
      paste0(
        "{cli::qty(length(overlap))}Fixed grouping column{?s} of {.arg .data} ",
        "cannot also appear in {.arg .grouping}:"
      ),
      i = "{.var {overlap}}.",
      i = paste0(
        "Call {.fun dplyr::ungroup} first, or remove ",
        "{cli::qty(length(overlap))}{?it/them} from {.arg .grouping}."
      )
    ))
  }
  abort_marginplyr(c(
    "Columns cannot appear in both {.arg .by} and {.arg .grouping}:",
    i = "{.var {overlap}}."
  ))
}

# The only site that reads a nested argument. It answers with the
# specification, whether names alone settle the plan, and one record per
# argument: `quo` is the selection quosure and `nested` is this function's
# answer for it, a preflight of the same shape for a nested specification and
# `NULL` for a column selection. Expansion below reads that answer instead of
# taking one. Pending arguments suspend this traversal until its caller supplies
# the typed snapshot; `previous` retains the completed readings (ADR 0008).
#
# `spec` is `NULL` only for the absent `.grouping`, which
# `compile_grouping_spec_impl()` fills in. An empty `args` beside any other
# `spec` is a specification a caller wrote no arguments for.
# `ancestors` holds the specifications on this branch only, so independent
# uses of one specification remain independent readings.
# `pending` carries a suspension across nested nodes, leaving later arguments
# unread until the typed continuation.
# `local_proxy` preserves local receiver dispatch during name-only capture.
# `allow_data_peek` guards names reads through the names-only proxy.
preflight_grouping_spec <- function(
  grouping_spec,
  data_vars,
  ancestors = list(),
  data_proxy = NULL,
  previous = NULL,
  pending = new.env(parent = emptyenv()),
  local_proxy = NULL,
  allow_data_peek = NULL
) {
  if (!is.null(previous) && !isTRUE(previous$deferred)) {
    return(previous)
  }
  stopifnot(is.character(data_vars), !anyNA(data_vars))
  validate_grouping_spec_early(grouping_spec)
  if (is.null(grouping_spec)) {
    return(list(spec = NULL, args = list(), name_only = TRUE))
  }
  if (any(vapply(
    ancestors, rlang::is_reference, logical(1), y = grouping_spec
  ))) {
    abort_cyclic_grouping_spec()
  }
  ancestors <- c(ancestors, list(grouping_spec))

  rule <- find_grouping_kind_rule(grouping_spec$type)
  stopifnot(!is.null(rule))
  # Over the whole call before the loop reads any argument, so a call carrying
  # a renaming selection as well is answered by the refusal that needs no data
  # (ADR 0005).
  check_named_grouping_args(grouping_spec, rule)
  name_only <- TRUE
  deferred <- FALSE
  args <- vector("list", length(grouping_spec$args))
  for (i in seq_along(grouping_spec$args)) {
    if (isTRUE(pending$blocked)) {
      args[[i]] <- list(
        quo = grouping_spec$args[[i]], nested = NULL, deferred = TRUE
      )
      deferred <- TRUE
      name_only <- FALSE
      next
    }
    prior <- previous$args[[i]]
    captured <- if (!is.null(prior$arg)) {
      list(quo = prior$arg, wrappers = prior$wrappers)
    } else if (!is.null(prior) && !isTRUE(prior$deferred)) {
      list(quo = prior$quo, wrappers = list())
    } else {
      capture_nested_arg(grouping_spec$args[[i]])
    }
    arg <- captured$quo
    # The refusal is here rather than in the reader below because this is the
    # frame holding what the diagnostic names: the constructor and the
    # argument's position (#261). Which spellings count as empty, and why the
    # question is put to the quosure, are `is_empty_argument()`'s.
    if (is_empty_argument(arg)) {
      abort_empty_grouping_arg(rule$constructor, i)
    }
    reused <- !is.null(prior) && !isTRUE(prior$deferred)
    reading <- if (reused) {
      if (is.null(prior$nested)) prior else list(nested = prior$nested$spec)
    } else {
      read_grouping_arg(
        arg, data_vars, captured$wrappers, data_proxy, local_proxy,
        allow_data_peek = if (is.null(local_proxy)) allow_data_peek
      )
    }
    if (isTRUE(reading$deferred)) {
      pending$blocked <- TRUE
      args[[i]] <- reading
      deferred <- TRUE
      name_only <- FALSE
      next
    }
    if (is.null(reading$nested)) {
      if (!reused && !reading$evaluated) {
        check_ambiguous_nested_name(arg, grouping_spec, rule, data_vars)
      }
      name_only <- name_only && is_name_only_selection(
        reading$quo, data_vars, allow_data_peek = allow_data_peek
      )
      args[[i]] <- reading
      next
    }

    nested_preflight <- preflight_grouping_spec(
      reading$nested, data_vars, ancestors, data_proxy,
      previous = prior$nested, pending = pending, local_proxy = local_proxy,
      allow_data_peek = allow_data_peek
    )
    if (!isTRUE(nested_preflight$deferred)) {
      rule$validate_nested(grouping_spec, nested_preflight$spec)
    }
    name_only <- name_only && nested_preflight$name_only
    deferred <- deferred || isTRUE(nested_preflight$deferred)
    args[[i]] <- list(quo = arg, nested = nested_preflight)
  }
  list(spec = grouping_spec, args = args, name_only = name_only, rule = rule,
       deferred = deferred)
}

# Complete a suspended preflight against the operation's one typed snapshot.
# The earlier argument records keep every completed caller reading intact.
complete_grouping_preflight <- function(preflight, data_vars, data_proxy) {
  if (!isTRUE(preflight$deferred)) {
    return(preflight)
  }
  preflight_grouping_spec(
    preflight$spec, data_vars, data_proxy = data_proxy, previous = preflight
  )
}

# Reject tagged arguments that carry a value, leaving empty arguments for the
# positional refusal in `preflight_grouping_spec()`.
check_named_grouping_args <- function(grouping_spec, rule) {
  arg_names <- rlang::names2(grouping_spec$args)
  named <- which(nzchar(arg_names))
  if (length(named) == 0L) {
    return(invisible(NULL))
  }
  empty <- vapply(grouping_spec$args[named], function(arg) {
    # Read the forwarded expression without processing injections. If capture
    # fails, the tag is still refused before interpreting its contents.
    captured <- tryCatch(
      capture_nested_arg(arg, capture = rlang::enquo0)$quo,
      error = function(cnd) arg
    )
    is_empty_argument(captured)
  }, logical(1))
  named <- named[!empty]
  if (length(named) == 0L) {
    return(invisible(NULL))
  }
  abort_named_grouping_arg(
    rule$constructor,
    paste0(
      arg_names[named],
      " = ",
      vapply(grouping_spec$args[named], rlang::as_label, character(1))
    )
  )
}

# Captures the spelling-gate quosure through forwarded arguments, recording
# qualified parentheses separately for selection evaluation. `capture` decides
# whether a forwarded promise processes injections; no promise value is forced.
capture_nested_arg <- function(arg, capture = rlang::enquo) {
  wrappers <- list()
  repeat {
    if (is_empty_argument(arg)) {
      return(list(quo = arg, wrappers = wrappers))
    }
    expr <- unparenthesized_value(rlang::quo_get_expr(arg))
    env <- rlang::quo_get_env(arg)
    if (rlang::is_quosure(expr)) {
      forwarded <- expr
    } else if (is_numbered_dot_reference(expr) && has_lexical_dots(env)) {
      # Lexical dots own the diagnostic for an absent position; without them
      # the spelling may name an input column.
      forwarded <- rlang::eval_bare(rlang::call2(capture, expr), env)
    } else {
      return(list(quo = arg, wrappers = wrappers))
    }
    if (!identical(
      unparenthesized_value(rlang::quo_get_expr(arg), ns = ""), expr
    )) {
      wrappers <- c(wrappers, list(arg))
    }
    arg <- forwarded
  }
}

# Restores the ordinary-call boundaries around a resolved selection quosure,
# including its retained preflight value, in each wrapper's captured
# environment.
restore_nested_arg <- function(arg, wrappers) {
  for (wrapper in rev(wrappers)) {
    arg <- rlang::quo_set_expr(
      wrapper, replace_nested_arg_value(rlang::quo_get_expr(wrapper), arg)
    )
  }
  arg
}

# Replaces the forwarded leaf of a nonempty parenthesis chain without changing
# the calls that establish its evaluation boundary.
replace_nested_arg_value <- function(expr, value) {
  if (!is_redundant_parens(expr)) {
    return(value)
  }
  expr[[2L]] <- replace_nested_arg_value(expr[[2L]], value)
  expr
}

# A call frame stores supplied dots as a dots object and empty dots as the
# missing marker. An unrelated active binding or promise must remain unforced.
has_lexical_dots <- function(env) {
  if (selection_binding_deferred(
    env, "...", allow_namespace_promises = FALSE
  )) {
    return(FALSE)
  }
  dots <- rlang::env_get(env, "...", default = NULL, inherit = TRUE)
  rlang::is_missing(dots) || typeof(dots) == "..."
}

# The spelling a nested position reads an argument by: the caller's expression
# with its redundant parentheses removed (#178, #259). Every caller here runs
# downstream of `preflight_grouping_spec()`'s refusal of an empty argument
# (#261) and is handed none.
nested_arg_expr <- function(arg) {
  unparenthesized_value(rlang::quo_get_expr(arg))
}

# Refuses the one argument both readings claim: a bare name that is a column of
# the input and is bound to a specification of a kind this position admits.
# ADR 0026 holds that decision -- why such a name is refused rather than
# resolved either way, what makes the second reading available, and what
# reading the binding costs a caller. This is the site it names: the preflight,
# on the branch where the gate above answered "selection".
#
# The two conditions on the name below are the two that made the gate answer
# "selection" for a symbol, asked again here because the gate reports which
# reading it took and not why. A name nothing binds has no second reading, and
# a name the data does not hold is resolved by the gate itself.
#
# The kinds this position admits are asked before the binding is read: where a
# position admits none, the answer is already known, and reading a caller's
# binding to establish it would force a promise for nothing.
#
# The shape test comes before anything is bound to a local, and it is
# `is_name_part()` rather than a bare symbol test. Both halves are the rule
# `R/utils.R` states for every reader a walk asks first: binding R's empty
# argument raises `missingArgError` on the next read of it, and the empty
# argument is itself a symbol whose name is `""` (#168, #174). The caller
# refuses an empty argument before either reader is reached (#261), so the rule
# is followed here for what a caller could stop holding rather than for what one
# arrives with.
#
# A specification reading this site cannot complete is not a reading the
# position has, so the selection reading stands -- for a binding that raises
# when it is read, other than with R's time limit, and for an object whose kind
# the shared readers answer `NULL` for (ADR 0008).
#
# `rule` is the parent's own, which the caller already holds because it
# validates nested arguments with it; deriving it again here would be the same
# lookup twice. It is derived from the parent's kind, so the pair handed to the
# memo below carries nothing that memo's key does not.
check_ambiguous_nested_name <- function(arg, parent, rule, data_vars) {
  if (!is_name_part(nested_arg_expr(arg))) {
    return(invisible(NULL))
  }
  expr <- nested_arg_expr(arg)
  name <- rlang::as_string(expr)
  env <- rlang::quo_get_env(arg)
  if (!name %in% data_vars || !rlang::env_has(env, name, inherit = TRUE)) {
    return(invisible(NULL))
  }
  admitted <- admitted_nested_kinds(parent, rule)
  if (length(admitted) == 0L) {
    return(invisible(NULL))
  }

  # Read the binding of the unwrapped name even when the caller masks `(`.
  value <- tryCatch(
    rlang::eval_tidy(expr, env = env),
    error = function(cnd) unless_time_limit(cnd, NULL)
  )
  if (!inherits(value, "margin_grouping_spec")) {
    return(invisible(NULL))
  }
  kind <- grouping_kind_name(grouping_spec_kind(value))
  if (is.null(kind) || !kind %in% admitted) {
    return(invisible(NULL))
  }
  abort_ambiguous_nested_name(name)
}

# Which kinds a nested position under `parent` admits. `rule` is `parent`'s own
# kind rule, which the caller holds. What this answer decides and how it is
# derived is ADR 0026's; the registry the kinds are enumerated from is
# ADR 0008's.
#
# Two things that derivation needs are the code below's to carry. `rule` is put
# to a stand-in of each kind, and the stand-in is built with one argument --
# `list(rlang::quo(NULL))`, not an empty list -- which is the arity the ADR
# requires. And the memo's key is `parent$type`, the field a kind is read off.
#
# The invariant that is this memo's own rather than the ADR's: the first
# computation for a kind is made with the real parent, so no parent asked about
# here is a specification that was not written.
#
# Memoized as `grouping_kind_rules()` is, and for the same reason: the table it
# derives from is fixed for the session.
admitted_nested_kinds <- local({
  admitted <- list()

  function(parent, rule) {
    parent_kind <- parent$type
    known <- admitted[[parent_kind]]
    if (!is.null(known)) {
      return(known)
    }
    kinds <- names(grouping_kind_rules())
    accepted <- vapply(
      kinds,
      function(kind) {
        tryCatch(
          {
            rule$validate_nested(
              parent,
              new_grouping_spec(kind, list(rlang::quo(NULL)))
            )
            TRUE
          },
          # Only the rule's own refusal is an answer; anything else
          # propagates and leaves nothing stored.
          marginplyr_error = function(cnd) FALSE
        )
      },
      logical(1)
    )
    admitted[[parent_kind]] <<- unname(kinds[accepted])
    admitted[[parent_kind]]
  }
})

# The one way to turn a Grouping specification into a plan: preflight the
# specification, then compile what the preflight resolved. Every call site is
# here, `prepare_grouping_plan()`'s two compilation passes included, so a test
# that compiles through this function runs the sequence production runs. It was
# not always so — production reached `compile_grouping_spec_impl()` directly and
# performed the preflight and the `.duplicates` matching for itself, leaving
# this wrapper a second source of truth that only tests exercised (#119).
# `test-grouping-plan.R` holds the namespace to a single caller of the
# implementation so that cannot come back.
#
# `duplicates_choices` is the calling verb's own vocabulary, never the Margin
# one: a verb that narrows it hands its list down rather than being re-checked
# against the wider one (#110), and the hard-coded `margin_duplicates_choices`
# this replaces is what put the nesting verbs' narrowing beyond a test's reach.
# It has no default for the reason it has none in `normalize_margin_options()`
# — a default here is what let the nesting verbs be validated against a list
# their own formals exclude, and `compile_grouping_spec_impl()`'s membership
# assert would not catch it, since the wider list admits the narrower one's
# every value. `.duplicates` defaults to whichever list the caller stated,
# which keeps `match_margin_choice()`'s "an untouched formal stands for its
# first entry" idiom working for a narrowed vocabulary.
#
# `preflight` carries the reading each nested argument got, so a caller running
# more than one pass over one specification hands the same preflight to each
# and no pass reads a nested quosure of its own. A recognized nested argument
# is therefore evaluated once per call, whichever passes run (ADR-0008). It
# arrives complete: a name-only preflight never suspends, and
# `prepare_grouping_plan()` resumes any other against the typed snapshot
# before compiling it, so the default reading suits only a specification
# names alone settle.
compile_grouping_spec <- function(
  .grouping,
  data_vars,
  data_proxy = NULL,
  fixed = fixed_keys(),
  .duplicates = duplicates_choices,
  duplicates_choices,
  preflight = preflight_grouping_spec(.grouping, data_vars)
) {
  .duplicates <- match_margin_choice(
    .duplicates,
    choices = duplicates_choices,
    arg_name = ".duplicates"
  )
  stopifnot(identical(preflight$spec, .grouping), !isTRUE(preflight$deferred))
  compile_grouping_spec_impl(
    preflight,
    data_vars = data_vars,
    data_proxy = data_proxy,
    fixed = fixed,
    .duplicates = .duplicates,
    duplicates_choices = duplicates_choices
  )
}

# Takes the preflight rather than the specification inside it, because
# expansion below needs the reading each nested argument got (ADR 0008).
compile_grouping_spec_impl <- function(preflight,
                                       data_vars,
                                       data_proxy,
                                       fixed,
                                       .duplicates,
                                       duplicates_choices) {
  .by <- fixed$columns
  stopifnot(is.character(.by), !anyNA(.by), rlang::is_bool(fixed$from_groups))
  stopifnot(.duplicates %in% duplicates_choices)
  if (is.null(data_proxy)) {
    data_proxy <- grouping_name_proxy(data_vars)
  }

  # A backstop behind the resolutions that produce `.by`, not a Package
  # condition: each of them binds every value to `data_vars` already, so no
  # documented call reaches this (ADR 0015, #159). They are
  # `dplyr::group_vars()` of a grouped input, which `check_dropped_groups()`
  # has held to that set; a name-based selection resolved against
  # `grouping_name_proxy(data_vars)`, this same set; and a selection column
  # names alone cannot settle, resolved against the typed snapshot, whose
  # columns are that set on every backend. A `.by` source that could invent a
  # name is the thing that has to justify itself here. The `.by`/`.grouping`
  # overlap check below is the opposite case and stays a Package condition: an
  # ordinary call reaches it.
  unknown_by <- setdiff(.by, data_vars)
  if (length(unknown_by) > 0L) {
    stop(
      "Unknown `.by` column",
      if (length(unknown_by) == 1L) " " else "s ",
      paste0("`", unknown_by, "`", collapse = ", "),
      ".",
      call. = FALSE
    )
  }

  # The absent `.grouping` stands for the empty grouping set. Preflighted
  # rather than written out here, so that one function answers what a record
  # holds.
  if (is.null(preflight$spec)) {
    preflight <- preflight_grouping_spec(
      new_grouping_spec("set", list()),
      data_vars
    )
  }

  duplicate <- if (identical(.duplicates, "error")) {
    new.env(parent = emptyenv())
  }
  expanded <- unname(expand_grouping_family(
    preflight, function(arg) resolve_grouping_selection(arg, data_proxy),
    drop_duplicates = identical(.duplicates, "drop"), duplicate = duplicate
  ))
  dimensions <- unique(unlist(expanded, use.names = FALSE))

  validate_grouping_overlap(fixed, dimensions)
  if (!is.null(duplicate$witness)) {
    abort_duplicate_witness(duplicate$witness, duplicates_choices)
  }

  normalized <- lapply(
    expanded,
    function(set) c(.by, dimensions[dimensions %in% set])
  )
  keys <- grouping_set_keys(normalized, dimensions)
  if (identical(.duplicates, "error")) {
    validate_unique_grouping_sets(keys, duplicates_choices,
                                  key_label = function(key) {
                                    grouping_key_label(key, dimensions)
                                  })
  }

  if (identical(.duplicates, "drop")) {
    keep <- !duplicated(keys)
    normalized <- normalized[keep]
  }
  # Expansion refused every family it could prove too large without building
  # it; this is the count of the plan itself, after the duplicate policy.
  check_grouping_set_count(length(normalized))

  masks <- matrix(
    0L,
    nrow = length(normalized),
    ncol = length(dimensions),
    dimnames = list(NULL, dimensions)
  )
  if (length(dimensions) > 0L) {
    for (i in seq_along(normalized)) {
      masks[i, ] <- as.integer(!dimensions %in% normalized[[i]])
    }
  }

  structure(
    list(
      # The name the field spells, not the field as read (#317, ADR 0008). The
      # preflight above ran the guard, so the field is one name and this is
      # never `NULL`.
      kind = grouping_kind_name(preflight$spec$type),
      by = unique(.by),
      by_from_groups = fixed$from_groups,
      dimensions = dimensions,
      sets = normalized,
      set_ids = seq_along(normalized),
      grouping_masks = masks,
      duplicates = .duplicates
    ),
    class = "margin_grouping_plan"
  )
}

# One membership key per occurrence in the caller's ordered dimensions.
grouping_set_keys <- function(sets, dimensions) {
  vapply(sets, grouping_set_key, character(1), dimensions = dimensions)
}

# Encode set membership as bits in the order of `dimensions`.
grouping_set_key <- function(set, dimensions) {
  paste(as.integer(dimensions %in% set), collapse = "")
}

# Reject repeated membership keys at the supplied occurrence positions.
# `complete` says the keys are every occurrence of the plan, so their groups
# are its whole duplicate partition; otherwise the group holding the earliest
# position is reported as an example.
#
# `key_label` names the set a key encodes, or answers `NULL` for a key that
# carries more than membership; the repeated set is named wherever every
# reported key has a name.
validate_unique_grouping_sets <- function(keys, duplicates_choices,
                                          set_ids = seq_along(keys),
                                          complete = TRUE,
                                          key_label) {
  abort_plan_witness <- function(positions, key) {
    abort_duplicate_witness(
      list(family = "the grouping plan", positions = positions),
      duplicates_choices,
      set = key_label(key)
    )
  }
  if (length(keys) > duplicate_report_limit) {
    repeated <- anyDuplicated(keys)
    if (repeated > 0L) {
      original <- match(keys[[repeated]], keys)
      abort_plan_witness(set_ids[c(original, repeated)], keys[[repeated]])
    }
    return(invisible(NULL))
  }
  duplicate_keys <- duplicated(keys) | duplicated(keys, fromLast = TRUE)
  if (!any(duplicate_keys)) {
    return(invisible(NULL))
  }
  groups <- split(set_ids[duplicate_keys], keys[duplicate_keys])
  sets <- lapply(names(groups), key_label)
  # A partition holding a key no set names is reported as an incomplete pass's
  # is, by one example, rather than with a gap in the sets it names.
  if (!complete || !all(lengths(sets) == 1L)) {
    earliest <- which.min(vapply(groups, min, numeric(1)))
    abort_plan_witness(sort(groups[[earliest]]), names(groups)[[earliest]])
  }
  # Each group is already comma-joined. Join groups here to preserve that
  # formatting through cli; codetools cannot see the use in its template.
  # nolint start: object_usage_linter.
  positions <- paste(
    vapply(groups, paste, collapse = ", ", character(1)),
    collapse = "; "
  )
  # nolint end
  abort_marginplyr(c(
    paste0(
      "Duplicate grouping sets were produced at ",
      "{cli::qty(length(groups))}{?positions/position groups}:"
    ),
    i = "{positions}.",
    i = "{cli::qty(length(sets))}Repeated set{?s}: {.code {unlist(sets)}}.",
    i = "Use {.or {.code {duplicate_alternatives(duplicates_choices)}}}."
  ))
}

# A membership key over `dimensions` as the set it encodes, spelled as the
# guides spell a grouping set: `(region, store)`, and `()` for the empty one.
grouping_key_label <- function(key, dimensions) {
  members <- dimensions[strsplit(key, "", fixed = TRUE)[[1L]] == "1"]
  labels <- vapply(
    lapply(members, as.name), deparse, character(1), backtick = TRUE
  )
  paste0("(", paste(labels, collapse = ", "), ")")
}

# Show two positions with the same membership in the named family, and the set
# they share where `set` names it.
abort_duplicate_witness <- function(witness, duplicates_choices, set = NULL) {
  if (!is.null(set)) {
    abort_marginplyr(c(
      paste0("Duplicate grouping sets were produced. For example, these ",
             "positions in {witness$family} have the same set:"),
      i = "{paste(witness$positions, collapse = ', ')}.",
      i = "Repeated set: {.code {set}}.",
      i = "Use {.or {.code {duplicate_alternatives(duplicates_choices)}}}."
    ))
  }
  abort_marginplyr(c(
    paste0("Duplicate grouping sets were produced. For example, these ",
           "positions in {witness$family} have the same set:"),
    i = "{paste(witness$positions, collapse = ', ')}.",
    i = "Use {.or {.code {duplicate_alternatives(duplicates_choices)}}}."
  ))
}

# Offer the calling verb's other duplicate policies. Nest excludes keep (#110).
duplicate_alternatives <- function(duplicates_choices) {
  alternatives <- setdiff(duplicates_choices, "error")
  offered <- paste0("\"", alternatives, "\"")
  offered[[1L]] <- paste0(".duplicates = ", offered[[1L]])
  offered
}

# The families a specification expands to. Every function below it takes the
# preflight the caller holds, and reads each argument's reading off the record
# beside that argument's quosure rather than taking one (ADR 0008). A column
# selection is resolved here and not there, so it is resolved once per pass,
# through the resolver that pass supplies. Optional `emit` observes families
# in order for prefix validation. Before deferring to typed
# selection, the observer can receive incomplete occurrences as a list of
# product factors. `whole` means that evidence covers every position of
# the emitting node if its selections succeed. `offset` counts preceding
# occurrences not already emitted as completed families. `width` is the number
# of unresolved suffix choices following each incomplete prefix. `witness`
# carries a proved repeat in a family too large to enumerate. Expansion
# returns the family in plan order and ignores the observer's return value.
# With a stored duplicate witness, it can emit and return just the combined
# dimensions for overlap validation.
expand_grouping_family <- function(preflight, resolve_selection,
                                   emit = NULL, drop_duplicates = FALSE,
                                   duplicate = NULL) {
  rule <- find_grouping_kind_rule(preflight$spec$type)
  if (is.null(rule)) {
    stop("Unknown Grouping specification kind.", call. = FALSE)
  }
  rule$expand(preflight, resolve_selection, emit, drop_duplicates, duplicate)
}

# Notify a prefix observer of completed occurrences and return them unchanged.
emit_grouping_family <- function(family, emit) {
  if (!is.null(emit) && length(family) > 0L) {
    emit(family)
  }
  family
}

# Emit one occurrence after resolving the entire set.
expand_single_grouping_set <- function(preflight, resolve_selection, emit,
                                       drop_duplicates, duplicate) {
  set <- resolve_grouping_set(preflight, resolve_selection, !is.null(emit))
  emit_grouping_family(list(set), emit)
}

# Read a selection, stopping prefix validation at a pending argument.
grouping_selection_quo <- function(arg) {
  if (isTRUE(arg$deferred)) {
    invokeRestart("needs_typed_selection")
  }
  arg$quo
}

# Resolve one set, carrying its known columns if the observed pass defers.
resolve_grouping_set <- function(preflight, resolve_selection,
                                 observe = FALSE) {
  args <- preflight$args
  selected <- vector("list", length(args))
  columns <- function() {
    unique(as.character(unlist(selected, use.names = FALSE)))
  }
  resolve <- resolve_selection
  if (observe) {
    resolve <- function(arg) {
      withRestarts(resolve_selection(arg), needs_typed_selection = function() {
        invokeRestart("needs_typed_selection", columns())
      })
    }
  }
  for (i in seq_along(args)) {
    arg <- args[[i]]
    if (isTRUE(arg$nested$deferred)) {
      invokeRestart("needs_typed_selection")
    }
    # Preflight refuses nested specifications in a set (ADR 0015, #159).
    stopifnot(is.null(arg$nested))
    selected[[i]] <- resolve(grouping_selection_quo(arg))
  }
  columns()
}

# Each branch of a union contributes its occurrences directly to the plan.
expand_grouping_sets <- function(preflight, resolve_selection, emit,
                                 drop_duplicates, duplicate) {
  if (!is.null(emit) && length(preflight$args) > 1L) {
    # An incomplete branch accounts for only part of this union.
    emit_union <- emit
    emit <- function(family = NULL, incomplete = NULL, whole = FALSE,
                     offset = 0L, width = 1L, witness = NULL) {
      emit_union(family, incomplete, offset = offset, width = width,
                 witness = witness)
    }
  }
  limit <- grouping_set_limit()
  family <- list()
  seen <- character()
  for (arg in preflight$args) {
    # Past the limit, the next branch is not read: a nested family can build
    # many sets, and even a bare selection can need a lazy input's column
    # types, which the pass it unwinds to queries for. Only after the last
    # branch is the union's count exact.
    if (length(family) > limit) {
      abort_grouping_set_limit(limit, constructor = "grouping_sets")
    }
    branch <- if (is.null(arg$nested)) {
      emit_grouping_family(
        list(resolve_selection(grouping_selection_quo(arg))), emit
      )
    } else {
      expand_grouping_family(
        arg$nested, resolve_selection, emit, drop_duplicates, duplicate
      )
    }
    # Under "drop" only a branch's new memberships can reach the plan, which
    # keeps the first occurrence of each, so a repeat is dropped here rather
    # than carried to the plan's own deduplication.
    if (drop_duplicates) {
      keys <- vapply(branch, grouping_membership_key, character(1))
      fresh <- !duplicated(keys) & !keys %in% seen
      branch <- branch[fresh]
      seen <- c(seen, keys[fresh])
    }
    family <- c(family, branch)
  }
  check_grouping_set_count(length(family), "grouping_sets")
  family
}

# A set's membership as one string, whatever the order or repetition of its
# columns. Each name is prefixed by its byte length, so no two memberships
# share a key whatever characters the names hold.
#
# The names are ordered by the hex of their bytes: the radix method refuses a
# non-ASCII name with no encoding mark, which a name read from a symbol is, and
# locale collation would make the order depend on the session (#1859).
grouping_membership_key <- function(set) {
  columns <- unique(set)
  bytes <- vapply(
    columns,
    function(name) paste(charToRaw(name), collapse = ""),
    character(1),
    USE.NAMES = FALSE
  )
  columns <- columns[order(bytes, method = "radix")]
  paste0(nchar(columns, type = "bytes"), ":", columns, collapse = "")
}

resolve_grouping_units <- function(preflight, resolve_selection) {
  units <- unlist(
    lapply(
      preflight$args,
      function(arg) {
        if (is.null(arg$nested)) {
          cols <- resolve_selection(grouping_selection_quo(arg))
          return(lapply(cols, function(col) col))
        }
        # Classified as the guard that admitted this argument classifies
        # (#324): a comparison on the field as read fires here, untyped, for
        # exactly the population that guard now admits.
        if (isTRUE(arg$nested$deferred) &&
              !identical(grouping_kind_name(arg$nested$spec$type), "set")) {
          invokeRestart("needs_typed_selection")
        }
        stopifnot(identical(grouping_kind_name(arg$nested$spec$type), "set"))
        cols <- resolve_grouping_set(arg$nested, resolve_selection)
        if (length(cols) == 0L) {
          abort_empty_composite()
        }
        list(cols)
      }
    ),
    recursive = FALSE
  )

  if (length(units) == 0L) {
    abort_empty_grouping_units(preflight$spec$type)
  }
  units
}

# Emit the rollup after resolving every unit.
expand_rollup <- function(preflight, resolve_selection, emit, drop_duplicates,
                          duplicate) {
  units <- resolve_grouping_units(preflight, resolve_selection)
  if (!is.null(duplicate)) {
    check_repeated_grouping_units(units, "rollup")
  }
  family <- lapply(
    rev(seq.int(0L, length(units))),
    function(n) {
      if (n == 0L) character() else unique(unlist(units[seq_len(n)]))
    }
  )
  emit_grouping_family(family, emit)
}

# Emit the cube after resolving every unit.
expand_cube <- function(preflight, resolve_selection, emit, drop_duplicates,
                        duplicate) {
  units <- resolve_grouping_units(preflight, resolve_selection)
  if (!is.null(duplicate)) {
    check_repeated_grouping_units(units, "cube")
  }
  if (drop_duplicates) {
    dimensions <- unique(unlist(units, use.names = FALSE))
    family <- cross_product_cube(list(character()), units, dimensions)$sets
    return(emit_grouping_family(family, emit))
  }
  n <- length(units)
  if (!is.null(duplicate) && 2^n > duplicate_report_limit) {
    if (is.null(duplicate$witness)) {
      duplicate$witness <- cube_duplicate_witness(units)
    }
    if (!is.null(duplicate$witness)) {
      family <- list(unique(unlist(units, use.names = FALSE)))
      return(emit_grouping_family(family, emit))
    }
  }
  emit_grouping_family(cube_grouping_family(units), emit)
}

# A unit equal to an earlier one repeats a grouping set in a `rollup()` and in a
# `cube()` alike, so under `.duplicates = "error"` the repeat is named as the
# argument the caller wrote twice: the duplicate-set refusal's `.duplicates`
# remedy would hide it.
check_repeated_grouping_units <- function(units, constructor) {
  repeated <- which(duplicated(lapply(units, sort)))
  if (length(repeated) == 0L) {
    return(invisible(NULL))
  }
  # Read only from the cli template below, which codetools cannot see.
  columns <- units[[repeated[[1L]]]] # nolint: object_usage_linter.
  abort_marginplyr(c(
    "{.fun {constructor}} selects {.var {columns}} in more than one argument.",
    i = "Remove the repeated argument."
  ))
}

# Enumerate resolved cube units in descending subset size and combination order.
cube_grouping_family <- function(units) {
  n <- length(units)
  check_grouping_set_count(2^n, "cube")
  indices <- unlist(
    lapply(
      rev(seq.int(0L, n)),
      function(size) utils::combn(seq_len(n), size, simplify = FALSE)
    ),
    recursive = FALSE
  )
  lapply(indices, function(index) {
    if (length(index) == 0L) character() else unique(unlist(units[index]))
  })
}

duplicate_report_limit <- 256L

# A cube repeats the full set if any unit contains only shared columns.
# The size-(n - 1) combinations omit units in reverse order.
cube_duplicate_witness <- function(units, family = "a cube") {
  columns <- unlist(units, use.names = FALSE)
  shared <- columns[duplicated(columns)]
  redundant <- which(vapply(units, function(unit) {
    all(unit %in% shared)
  }, logical(1)))
  if (length(redundant) == 0L) {
    return(NULL)
  }
  omitted <- length(units) - max(redundant) + 2L
  list(family = family, positions = c(1L, omitted))
}

# Resolve factors in order. Keep their families separate until the last
# factor resolves, so an unresolved selection can stop a large product.
expand_grouping_product <- function(preflight, resolve_selection, emit,
                                    drop_duplicates, duplicate) {
  if (drop_duplicates) {
    family <- distinct_grouping_product(preflight, resolve_selection)
    return(emit_grouping_family(family, emit))
  }
  args <- preflight$args
  if (is.null(emit) && !is.null(duplicate)) {
    family <- expand_single_cube_product(args, resolve_selection, duplicate)
    if (!is.null(family)) return(family)
  }
  observed <- !is.null(emit) && length(args) > 0L
  if (observed) {
    families <- vector("list", length(args))
    for (i in seq_along(args)) {
      families[[i]] <- observe_product_factor(
        args[[i]], families[seq_len(i - 1L)], args[-seq_len(i)],
        resolve_selection, emit, duplicate
      )
    }
  } else {
    families <- lapply(args, expand_grouping_factor,
                       resolve_selection = resolve_selection,
                       drop_duplicates = FALSE, duplicate = duplicate)
  }
  witness_family <- duplicate_product_family(families, duplicate)
  if (!observed || !is.null(witness_family)) {
    return(emit_grouping_family(
      witness_family %||% cross_grouping_families(families), emit
    ))
  }
  check_grouping_set_count(prod(lengths(families)), "grouping_spec")
  n <- length(args)
  left <- cross_grouping_families(families[-n])
  right <- families[[n]]
  # The observer already received the occurrences of the first left choice.
  c(combine_grouping_factors(left[1L], right),
    emit_grouping_family(combine_grouping_factors(left[-1L], right), emit))
}

# Keep one cube unexpanded while its singleton neighbors resolve in order.
# Their dimensions are present at every cube position in the product.
expand_single_cube_product <- function(args, resolve_selection, duplicate) {
  cube <- which(vapply(args, function(arg) {
    identical(arg$nested$spec$type, "cube") && !isTRUE(arg$deferred)
  }, logical(1)))
  if (length(cube) != 1L ||
        !all(vapply(args[-cube], single_grouping_factor, logical(1)))) {
    return(NULL)
  }
  families <- lapply(seq_along(args), function(index) {
    arg <- args[[index]]
    if (index == cube) {
      resolve_grouping_units(arg$nested, resolve_selection)
    } else {
      expand_grouping_factor(arg, resolve_selection, FALSE)
    }
  })
  units <- families[[cube]]
  if (2^length(units) > duplicate_report_limit) {
    covered <- unique(unlist(families[-cube], use.names = FALSE))
    duplicate$witness <- duplicate$witness %||%
      cube_duplicate_witness(units) %||%
      cube_duplicate_witness(lapply(units, setdiff, y = covered),
                             family = "a Cartesian product")
    if (!is.null(duplicate$witness)) {
      return(list(unique(as.character(unlist(families, use.names = FALSE)))))
    }
  }
  # Without a witness, each unit in a large cube has a private uncovered key.
  families[[cube]] <- cube_grouping_family(units)
  cross_grouping_families(families)
}

# Once a duplicate is proved, preserve only the dimensions needed for overlap
# validation. The caller has already resolved all factors in selection order.
duplicate_product_family <- function(families, duplicate) {
  if (is.null(duplicate)) {
    return(NULL)
  }
  duplicate$witness <- duplicate$witness %||% large_product_witness(families)
  if (!is.null(duplicate$witness)) {
    list(unique(as.character(unlist(families, use.names = FALSE))))
  }
}

# Small products use the complete diagnostic. For larger ones, private columns
# can establish uniqueness without walking the product.
large_product_witness <- function(families, family = "a Cartesian product") {
  if (prod(lengths(families)) > duplicate_report_limit &&
        !product_has_private_keys(families)) {
    product_duplicate_witness(families, family)
  }
}

# Walk left-major choices until a membership repeats. Storage grows with
# the distinct memberships visited rather than the number of occurrences.
product_duplicate_witness <- function(families, family) {
  dimensions <- unique(unlist(families, use.names = FALSE))
  widths <- lengths(families)
  choices <- rep(1L, length(widths))
  seen <- new.env(parent = emptyenv())
  limit <- grouping_set_limit()
  position <- 1
  repeat {
    # Every position walked so far holds a distinct membership.
    if (position > limit + 1) {
      abort_grouping_set_limit(limit, constructor = "grouping_spec")
    }
    sets <- Map(`[[`, families, choices)
    key <- grouping_set_key(unlist(sets, use.names = FALSE), dimensions)
    # Environment names have a byte limit. Compare exact keys within each
    # short bucket so a hash collision cannot discard a distinct set.
    bucket <- rlang::hash(key)
    previous <- seen[[bucket]]
    original <- match(key, names(previous))
    if (!is.na(original)) {
      return(list(family = family,
                  positions = c(previous[[original]], position)))
    }
    seen[[bucket]] <- c(previous, stats::setNames(position, key))

    remaining <- which(choices < widths)
    if (length(remaining) == 0L) {
      return(NULL)
    }
    pivot <- max(remaining)
    choices[pivot] <- choices[pivot] + 1L
    choices[seq_along(choices) > pivot] <- 1L
    position <- position + 1
  }
}

# Observe the first left choice crossing the tail. A fixed-size unresolved
# suffix fixes the positions of equal prefixes without settling its membership.
observe_product_factor <- function(arg, prefix, suffix,
                                   resolve_selection, emit, duplicate) {
  tail <- length(suffix) == 0L
  single_suffix <- function() {
    all(vapply(suffix, single_grouping_factor, logical(1)))
  }
  first <- lapply(prefix, `[`, 1L)
  prefix_witness <- duplicate$witness
  completed <- list()
  observe <- function(family = NULL, incomplete = NULL, whole = FALSE,
                      offset = 0L, width = 1L, witness = NULL) {
    if (is.null(incomplete)) {
      completed <<- c(completed, family)
      if (tail) {
        emit(cross_grouping_families(c(first, list(family))))
      }
    } else if (whole && !is.na(grouping_factors_size(suffix)) &&
                 width * grouping_factors_size(suffix) <= 2^53) {
      size <- grouping_factors_size(suffix)
      if (!tail) {
        offset <- offset + length(completed)
      }
      emit(incomplete = c(prefix, incomplete), whole = TRUE,
           offset = offset * size, width = width * size, witness = witness)
    } else if (!is.na(grouping_factors_size(suffix)) &&
                 width * grouping_factors_size(suffix) <= 2^53) {
      size <- grouping_factors_size(suffix)
      # Tail occurrences have already been emitted; other completed choices
      # still precede this evidence without reaching the outer observer.
      if (!tail) {
        offset <- offset + length(completed)
      }
      emit(incomplete = c(first, incomplete), offset = offset * size,
           width = width * size, witness = witness)
    }
  }
  withRestarts(
    expand_grouping_factor(arg, resolve_selection, FALSE, observe, duplicate),
    needs_typed_selection = function(selected = character()) {
      width <- grouping_factors_size(c(list(arg), suffix))
      if (!is.na(width)) {
        witness <- prefix_witness %||% large_product_witness(
          prefix, family = "a Cartesian product prefix"
        )
        if (!is.null(witness)) {
          emit(incomplete = prefix, whole = TRUE, width = width,
               witness = witness)
          invokeRestart("needs_typed_selection", selected)
        }
      }
      if (!is.na(width) && width > 1L) {
        known <- duplicate_prefix_candidates(prefix)
        dimensions <- unique(unlist(known, use.names = FALSE))
        if (width * length(known) <= 2^53 &&
              anyDuplicated(grouping_set_keys(known, dimensions))) {
          # Whole-product evidence includes the first left choice's emitted
          # branches, so count those positions only once.
          offset <- if (tail) -length(completed) else 0L
          emit(incomplete = prefix, whole = TRUE, offset = offset,
               width = width)
        }
      }
      if (!tail && length(completed) > 0L && single_suffix()) {
        # Only the first left choice has fixed positions while this factor
        # remains partial. Every completed branch has the same singleton tail.
        known <- cross_grouping_families(c(first, list(completed)))
        dimensions <- unique(unlist(known, use.names = FALSE))
        if (anyDuplicated(grouping_set_keys(known, dimensions))) {
          emit(incomplete = list(known))
        }
      }
      if (single_grouping_factor(arg) && single_suffix()) {
        if (any(lengths(prefix) > 1L)) {
          emit(incomplete = c(prefix, list(list(selected))), whole = TRUE)
        } else {
          selected <- Reduce(union, c(unlist(first, recursive = FALSE),
                                      list(selected)))
        }
      }
      invokeRestart("needs_typed_selection", selected)
    }
  )
}

# Cross the factor families in left-major order.
cross_grouping_families <- function(families) {
  check_grouping_set_count(prod(lengths(families)), "grouping_spec")
  Reduce(combine_grouping_factors, families, init = list(character()))
}

# Whether this preflighted factor yields one set if its selections succeed.
single_grouping_factor <- function(arg) {
  size <- grouping_factor_size(arg)
  !is.na(size) && size == 1L
}

# Count occurrences without resolving selections, or return NA when their
# answers decide the count. Every caller holds a preflighted factor.
grouping_factor_size <- function(arg) {
  if (isTRUE(arg$deferred)) {
    return(NA_real_)
  }
  if (is.null(arg$nested)) {
    return(1L)
  }
  rule <- arg$nested$rule
  if (is.null(rule$size)) NA_real_ else rule$size(arg$nested)
}

# A product's count is fixed only when every factor's count is fixed and the
# occurrence positions remain exactly representable as doubles.
grouping_factors_size <- function(args) {
  size <- prod(vapply(args, grouping_factor_size, numeric(1)))
  if (!is.na(size) && is.finite(size) && size <= 2^53) size else NA_real_
}

# Resolve one factor, optionally observing its completed occurrences.
expand_grouping_factor <- function(arg, resolve_selection, drop_duplicates,
                                   emit = NULL, duplicate = NULL) {
  if (is.null(arg$nested)) {
    return(emit_grouping_family(
      list(resolve_selection(grouping_selection_quo(arg))), emit
    ))
  }
  expand_grouping_family(arg$nested, resolve_selection, emit, drop_duplicates,
                         duplicate)
}

# Cross fully resolved factors in left-major order, preserving occurrences.
combine_grouping_factors <- function(product, family) {
  unlist(
    lapply(product, function(left) {
      lapply(family, function(right) union(left, right))
    }),
    recursive = FALSE
  )
}

# A direct nested product contributes its factors in caller order. Regrouping
# their Cartesian combinations preserves left-major occurrence order.
flatten_product_factors <- function(preflight) {
  factors <- lapply(preflight$args, function(arg) {
    flatten <- arg$nested$rule$flatten_product
    if (!is.null(flatten)) {
      return(flatten(arg$nested))
    }
    list(arg)
  })
  unlist(factors, recursive = FALSE)
}

# Resolve a factor into ordered branches and the columns common to every set.
# A rule can defer enumeration while still resolving its selections now.
resolve_product_factor <- function(arg, resolve_selection) {
  resolve_factor <- arg$nested$rule$resolve_factor
  if (!is.null(resolve_factor)) {
    return(resolve_factor(arg$nested, resolve_selection))
  }
  sets <- expand_grouping_factor(arg, resolve_selection, TRUE)
  list(branches = list(list(sets = sets)), required = Reduce(intersect, sets))
}

# Resolve each union branch in order, leaving deferred choices intact.
resolve_product_union <- function(preflight, resolve_selection) {
  factors <- lapply(preflight$args, resolve_product_factor,
                    resolve_selection = resolve_selection)
  list(
    branches = unlist(lapply(factors, `[[`, "branches"), recursive = FALSE),
    required = Reduce(intersect, lapply(factors, `[[`, "required"))
  )
}

# Resolve cube units now so empty selections fail in caller order.
resolve_product_cube <- function(preflight, resolve_selection) {
  units <- resolve_grouping_units(preflight, resolve_selection)
  list(branches = list(list(units = units)), required = character())
}

# Resolve a preflighted product's flattened factors in caller order.
resolve_product_factors <- function(preflight, resolve_selection) {
  lapply(
    flatten_product_factors(preflight), resolve_product_factor,
    resolve_selection = resolve_selection
  )
}

# Resolve nested product factors without enumerating their choices. Their
# common columns are supplied by every occurrence of the product branch.
resolve_product_product <- function(preflight, resolve_selection) {
  factors <- resolve_product_factors(preflight, resolve_selection)
  list(
    branches = list(list(factors = factors)),
    required = Reduce(union, lapply(factors, `[[`, "required"),
                      init = character())
  )
}

# Each set's membership on `dimensions` as one row of 30-bit words, so two sets
# share a row exactly when they hold the same columns of `dimensions`.
membership_words <- function(sets, dimensions) {
  width <- max(1L, (length(dimensions) + 29L) %/% 30L)
  words <- matrix(0L, length(sets), width)
  row <- rep(seq_along(sets), lengths(sets))
  position <- match(unlist(sets, use.names = FALSE), dimensions) - 1L
  present <- !is.na(position)
  row <- row[present]
  position <- position[present]
  distinct <- !duplicated(row + position * length(sets))
  row <- row[distinct]
  position <- position[distinct]
  if (length(row) > 0L) {
    # A word's bits are distinct powers of two, so their sum is their union.
    sums <- rowsum(2^(position %% 30L), row + (position %/% 30L) *
                     length(sets))
    words[as.numeric(rownames(sums))] <- as.integer(sums)
  }
  words
}

# The union of two equally shaped word matrices, row by row.
union_words <- function(words, other) {
  matrix(bitwOr(words, other), nrow(words), ncol(words))
}

# Cross the ordered prefix sets with a family resolved in full, in Cartesian
# order, keeping the first of each membership on `dimensions`. Answers the kept
# sets and the prefix set each extends.
cross_product_sets <- function(product, family, dimensions) {
  limit <- grouping_set_limit()
  words <- membership_words(product, dimensions)
  family_words <- membership_words(family, dimensions)
  family_size <- length(family)
  seen <- words[0L, , drop = FALSE]
  parent <- integer()
  choice <- integer()
  # About 65,536 candidates at a time, so a refusal comes before every
  # candidate exists.
  block <- max(1L, 65536L %/% family_size)
  for (start in seq.int(1L, length(product), by = block)) {
    left <- rep(seq.int(start, min(length(product), start + block - 1L)),
                each = family_size)
    right <- rep(seq_len(family_size), length.out = length(left))
    candidates <- union_words(words[left, , drop = FALSE],
                              family_words[right, , drop = FALSE])
    first <- vctrs::vec_unique_loc(candidates)
    fresh <- first[!vctrs::vec_in(candidates[first, , drop = FALSE], seen)]
    seen <- rbind(seen, candidates[fresh, , drop = FALSE])
    parent <- c(parent, left[fresh])
    choice <- c(choice, right[fresh])
    if (length(parent) > limit) {
      abort_grouping_set_limit(limit, constructor = "grouping_spec")
    }
  }
  sets <- Map(function(i, j) union(product[[i]], family[[j]]), parent, choice)
  list(sets = unname(sets), parent = parent)
}

# Cross the ordered prefix sets with a cube one unit at a time. A candidate's
# place in Cartesian order is its prefix set's position, then the cube's own
# order: more units first, then the earliest units. Two candidates with one
# membership gain the same later units, so the one placed first stays first,
# and only it is kept. A unit's choices are recorded as "0" for including it,
# which sorts before "1" for omitting it. Answers as `cross_product_sets()`.
cross_product_cube <- function(product, units, dimensions) {
  limit <- grouping_set_limit()
  constructor <- if (length(product) == 1L) "cube" else "grouping_spec"
  words <- membership_words(product, dimensions)
  parent <- seq_along(product)
  size <- integer(length(parent))
  choices <- character(length(parent))
  for (unit in units) {
    unit_words <- membership_words(list(unit), dimensions)
    included <- union_words(words, unit_words[rep(1L, nrow(words)), ,
                                              drop = FALSE])
    candidates <- rbind(included, words)
    parent <- c(parent, parent)
    size <- c(size + 1L, size)
    choices <- c(paste0(choices, "0"), paste0(choices, "1"))
    ordered <- order(parent, -size, choices, method = "radix")
    first <- ordered[vctrs::vec_unique_loc(candidates[ordered, , drop = FALSE])]
    words <- candidates[first, , drop = FALSE]
    parent <- parent[first]
    size <- size[first]
    choices <- choices[first]
    # The kept sets never shrink from one unit to the next, though a later
    # factor of the product can merge them (ADR 0046).
    if (length(first) > limit) {
      abort_grouping_set_limit(limit, constructor = constructor)
    }
  }
  sets <- Map(function(i, chosen) {
    chosen <- units[strsplit(chosen, "", fixed = TRUE)[[1L]] == "0"]
    union(product[[i]], unique(unlist(chosen, use.names = FALSE)))
  }, parent, choices)
  list(sets = unname(sets), parent = parent)
}

# Retain the first occurrence of each product set. Columns required by every
# choice of a later factor cannot distinguish two prefixes in the final plan.
distinct_grouping_product <- function(preflight, resolve_selection) {
  factors <- resolve_product_factors(preflight, resolve_selection)
  cross_resolved_product(list(character()), factors)$sets
}

# Cross the ordered prefix sets with resolved factors in turn. `required` holds
# the columns every choice of the enclosing product's later factors supplies.
# Answers the kept sets in Cartesian order and the prefix set each extends.
cross_resolved_product <- function(product, factors, required = character()) {
  factor_required <- lapply(factors, function(factor) factor$required)
  remaining <- rev(Reduce(union, rev(factor_required), init = character(),
                          accumulate = TRUE))[-1L]
  remaining <- lapply(remaining, union, y = required)
  parent <- seq_along(product)
  for (i in seq_along(factors)) {
    step <- distinct_product_step(product, factors[[i]], remaining[[i]])
    product <- step$sets
    parent <- parent[step$parent]
  }
  list(sets = product, parent = parent)
}

# Keep the first union of each membership in Cartesian order, crossing every
# prefix set with each branch of the factor at once. Omit required suffix
# columns from the memberships and retain the selected columns as written.
# Answers the kept sets and the prefix set each extends.
distinct_product_step <- function(product, factor, required) {
  branches <- factor$branches
  factor_columns <- as.character(unique(unlist(branches, use.names = FALSE)))
  dimensions <- setdiff(
    union(unique(unlist(product, use.names = FALSE)), factor_columns), required
  )
  limit <- grouping_set_limit()
  cross <- function(branch) {
    # A nested product's prefix is crossed with these prefix sets too, so it
    # counts toward the limit as it would written flat (ADR 0046).
    if (!is.null(branch$factors)) {
      cross_resolved_product(product, branch$factors, required)
    } else if (is.null(branch$units)) {
      cross_product_sets(product, branch$sets, dimensions)
    } else {
      cross_product_cube(product, branch$units, dimensions)
    }
  }
  # Each crossing refuses once its own kept sets pass the limit.
  if (length(branches) == 1L) {
    return(cross(branches[[1L]]))
  }
  crossed <- vector("list", length(branches))
  seen <- membership_words(list(), dimensions)
  for (i in seq_along(branches)) {
    crossed[[i]] <- cross(branches[[i]])
    # A union past the limit stops before its next branch.
    seen <- vctrs::vec_unique(rbind(
      seen, membership_words(crossed[[i]]$sets, dimensions)
    ))
    if (nrow(seen) > limit) {
      abort_grouping_set_limit(limit, constructor = "grouping_spec")
    }
  }
  # A union's choices follow the prefix set, then the branch, then the
  # branch's own order, which each crossing already answers in.
  sets <- unlist(lapply(crossed, `[[`, "sets"), recursive = FALSE)
  parent <- unlist(lapply(crossed, `[[`, "parent"))
  branch <- rep(seq_along(crossed), lengths(lapply(crossed, `[[`, "parent")))
  ordered <- order(parent, branch, method = "radix")
  first <- ordered[vctrs::vec_unique_loc(
    membership_words(sets[ordered], dimensions)
  )]
  list(sets = sets[first], parent = parent[first])
}

grouping_kind_rules <- local({
  rules <- NULL

  function() {
    if (is.null(rules)) {
      rules <<- list(
        set = list(
          constructor = "grouping_set",
          validate_empty = allow_empty_grouping,
          validate_nested = reject_nested_in_set,
          size = function(preflight) 1L,
          expand = expand_single_grouping_set
        ),
        sets = list(
          constructor = "grouping_sets",
          validate_empty = validate_empty_grouping_sets,
          validate_nested = allow_nested_grouping,
          size = function(preflight) {
            sum(vapply(preflight$args, grouping_factor_size, numeric(1)))
          },
          resolve_factor = resolve_product_union,
          expand = expand_grouping_sets
        ),
        rollup = list(
          constructor = "rollup",
          validate_empty = validate_empty_grouping_units,
          validate_nested = validate_nested_grouping_units,
          expand = expand_rollup
        ),
        cube = list(
          constructor = "cube",
          validate_empty = validate_empty_grouping_units,
          validate_nested = validate_nested_grouping_units,
          resolve_factor = resolve_product_cube,
          expand = expand_cube
        ),
        product = list(
          constructor = "grouping_spec",
          validate_empty = allow_empty_grouping,
          validate_nested = allow_nested_grouping,
          size = function(preflight) {
            grouping_factors_size(preflight$args)
          },
          flatten_product = flatten_product_factors,
          resolve_factor = resolve_product_product,
          expand = expand_grouping_product
        )
      )
    }
    rules
  }
})

# The name a kind read off an object is, or `NULL` where it is none: one
# character element carrying no attribute, and not the missing one. Every caller
# holds a value nothing has validated, and every reader of one shares this, as
# they share the read in `grouping_spec_kind()`. What it decides, why it answers
# with the name rather than with whether there is one, and why the answer
# carries no attribute are ADR 0008's, in its amendments for a kind classified
# with its class off and for a kind read as a name and compared as a value.
grouping_kind_name <- function(kind) {
  # `is.character()` and `unclass()` are primitives that dispatch on neither S3
  # nor S4, so neither reaches a method the value carries: the type test is R's
  # own, and stripping is what puts the two questions below to a character
  # vector with no class rather than to whatever the class defines for them
  # (#289). Every remaining attribute comes off with it, because `identical()`
  # reads them all and that is what a consumer compares this answer with (#317).
  # `attributes<-` is a primitive too, and by then there is no class left for
  # anything to dispatch on.
  if (!is.character(kind)) {
    return(NULL)
  }
  name <- unclass(kind)
  attributes(name) <- NULL
  if (length(name) != 1L || is.na(name)) {
    return(NULL)
  }
  name
}

# `NULL` both for a kind that is no name and for a name the registry does not
# know, so a caller that has to tell those apart asks `grouping_kind_name()`
# instead of reading this answer.
find_grouping_kind_rule <- function(kind) {
  name <- grouping_kind_name(kind)
  if (is.null(name)) {
    return(NULL)
  }
  grouping_kind_rules()[[name]]
}

grouping_constructor_names <- function() {
  unname(vapply(
    grouping_kind_rules(),
    function(rule) rule$constructor,
    character(1)
  ))
}

# Reads a nonempty nested argument into a specification or a selection quosure.
# A name outside the input or a constructor-shaped call can yield an ordinary
# selection; its preflight value stays in that argument's environment for the
# typed pass (ADR 0008). `wrappers` holds captured qualified call boundaries;
# `evaluated` distinguishes a retained answer from an unread column name.
read_grouping_arg <- function(arg, data_vars, wrappers, data_proxy,
                              local_proxy,
                              allow_data_peek = NULL) {
  expr <- nested_arg_expr(arg)
  authored <- restore_nested_arg(arg, wrappers)
  env <- rlang::quo_get_env(authored)
  evaluation <- unparenthesized_value(rlang::quo_get_expr(authored), ns = "")
  qualified <- is_redundant_parens(evaluation)
  selection <- list(quo = authored, nested = NULL, evaluated = FALSE)
  if (
    !qualified && is.symbol(expr) &&
      is_name_only_expr(expr, env = env, data_vars = data_vars)
  ) {
    return(selection)
  }

  # Spelling gates evaluation: selection helpers need a selection context.
  # Constructor spellings still run the caller's own function (ADR 0019).
  # Colliding names are read separately by `check_ambiguous_nested_name()`.
  is_constructor_call <-
    !is.null(static_spelling_name(expr, "grouping_constructor"))
  should_evaluate <-
    is_constructor_call ||
    is.symbol(expr) ||
    (!is.language(expr) &&
     (!qualified || inherits(expr, "margin_grouping_spec")))
  if (!should_evaluate) {
    return(selection)
  }

  # The constructor's name may be bare inside an authored namespace call
  # in the callee. Inspect the written head before that qualifier is stripped.
  constructor_head <- if (is_constructor_call) static_call_head(expr)
  namespace_head <- unparenthesized_value(constructor_head, ns = "")
  authored_namespace <- qualified || !is.null(static_call_ns(expr)) ||
    is_redundant_parens(namespace_head)
  evaluate <- function() rlang::eval_tidy(rlang::new_quosure(evaluation, env))
  value <- if (is_constructor_call || authored_namespace) {
    if (!is_name_only_grouping_arg(authored, data_vars, allow_data_peek)) {
      if (is.null(data_proxy)) {
        return(c(selection, list(
          deferred = TRUE, arg = arg, wrappers = wrappers
        )))
      }
      # dbplyr's generic proxy invents logical columns from names. It cannot
      # answer an unknown caller's type reads faithfully (ADR 0008).
      if (inherits(data_proxy, "tbl_lazy")) {
        # A masked constructor never runs here, so its remedy is the one that
        # applies rather than collecting the input.
        check_masked_constructor(rlang::new_quosure(expr, env))
        abort_marginplyr(c(
          "Can't provide a faithful typed selection context for this call.",
          i = "This SQL backend supplies column names without their R types.",
          i = paste0(
            "Collect the input with {.code dplyr::collect()} and pass the ",
            "resulting data frame."
          )
        ))
      }
    }
    # Caller conditions leave the generated capture unchanged (ADR 0008).
    outcome <- NULL
    capture <- function(value) {
      outcome <<- tryCatch(
        list(value = value), error = function(cnd) list(error = cnd)
      )
      integer()
    }
    proxy <- data_proxy %||% local_proxy %||% grouping_name_proxy(data_vars)
    tidyselect::eval_select(
      rlang::new_quosure(rlang::call2(capture, evaluation), env), proxy
    )
    if (!is.null(outcome$error)) {
      check_masked_constructor(rlang::new_quosure(expr, env))
      stop(outcome$error)
    }
    outcome$value
  } else {
    evaluate()
  }
  if (is_constructor_call && !inherits(value, "margin_grouping_spec")) {
    check_masked_constructor(rlang::new_quosure(expr, env))
  }
  selection$evaluated <- TRUE
  if (inherits(value, "margin_grouping_spec")) {
    return(list(quo = arg, nested = value))
  }
  if (is.symbol(expr) || is_constructor_call || qualified) {
    name <- if (is_constructor_call) {
      static_call_name(expr)
    } else if (is.symbol(expr)) {
      rlang::as_string(expr)
    }
    # Keep the call spelling for tidyselect diagnostics, but answer from the
    # preflight value without forcing the caller's arguments again.
    retained <- if (is_constructor_call || qualified) {
      function(...) value
    } else {
      value
    }
    selection_env <- rlang::env(env)
    # tidyselect strips bare pairs around the selection before evaluation.
    if (qualified) {
      rlang::env_bind(selection_env, `::` = function(...) retained)
    } else if (is_redundant_parens(constructor_head, ns = "")) {
      # Answer at the outermost pair without forcing any inner callee lookup.
      rlang::env_bind(selection_env, `(` = function(...) retained)
    } else if (is_redundant_parens(constructor_head)) {
      parenthesis <- function(...) retained
      rlang::env_bind(selection_env, `::` = function(...) parenthesis)
    } else if (is_constructor_call && !is.null(static_call_ns(expr))) {
      operator <- selection_namespace_operator(expr)
      rlang::env_bind(selection_env, !!operator := function(...) retained)
    } else {
      rlang::env_bind(selection_env, !!name := retained)
    }
    selection$quo <- rlang::quo_set_env(authored, selection_env)
  }
  selection
}

# Whether a recognized caller expression needs only the names selection
# context. The caller supplies the input names and the expression's own scope,
# and asks only of an argument whose spelling through every pair of
# parentheses is a constructor call, a name, or a value.
is_name_only_grouping_arg <- function(arg, data_vars, allow_data_peek) {
  expr <- unparenthesized_value(rlang::quo_get_expr(arg), ns = "")
  env <- rlang::quo_get_env(arg)
  if (rlang::is_quosure(expr)) {
    return(is_name_only_grouping_arg(expr, data_vars, allow_data_peek))
  }
  if (is_redundant_parens(expr)) {
    fn <- selection_argument_function(
      rlang::call2(expr[[1L]]), env, character()
    )
    return(identical(fn, base::`(`) && is_name_only_grouping_arg(
      rlang::new_quosure(expr[[2L]], env), data_vars, allow_data_peek
    ))
  }
  if (is_name_part(expr)) {
    return(!selection_binding_deferred(
      env, rlang::as_string(expr), allow_namespace_promises = FALSE
    ))
  }
  if (!is.language(expr)) {
    return(TRUE)
  }
  name <- static_spelling_name(expr, "grouping_constructor")
  stopifnot(!is.null(name))
  stock <- get(name, envir = asNamespace("marginplyr"), inherits = FALSE)
  selection_call_parens_safe(expr, env) &&
    identical(selection_argument_function(expr, env, character()), stock) &&
    all(vapply(static_call_args(expr), grouping_capture_name_only, logical(1),
               env = env, data_vars = data_vars,
               allow_data_peek = allow_data_peek))
}

# Whether constructor capture can run against names alone. Quosures already
# present are opaque values; only injection operands execute during capture.
grouping_capture_name_only <- function(expr, env, data_vars, allow_data_peek) {
  if (rlang::is_missing(expr)) {
    return(TRUE)
  }
  if (rlang::is_quosure(expr)) {
    return(TRUE)
  }
  if (rlang::is_call(expr, "!", n = 1L) &&
        rlang::is_call(expr[[2L]], "!", n = 1L)) {
    operand <- expr[[2L]][[2L]]
    splice <- rlang::is_call(operand, "!", n = 1L)
    return(grouping_injection_name_only(
      if (splice) operand[[2L]] else operand, env, allow_data_peek,
      splice = splice
    ))
  }
  if (rlang::is_call(expr, "{", n = 1L) &&
        rlang::is_call(expr[[2L]], "{", n = 1L)) {
    operand <- expr[[2L]][[2L]]
    if (!is_name_part(operand)) {
      return(FALSE)
    }
    name <- rlang::as_string(operand)
    binding <- selection_binding_env(env, name)
    if (identical(binding, emptyenv()) ||
          rlang::env_binding_are_active(binding, name)[[1L]]) {
      return(FALSE)
    }
    captured <- capture_grouping_binding(operand, env)
    if (is.null(captured)) {
      return(FALSE)
    }
    if (is_captured_grouping_quosure(captured$written[[1L]], captured$quo)) {
      return(grouping_capture_name_only(
        rlang::quo_get_expr(captured$quo), rlang::quo_get_env(captured$quo),
        data_vars, allow_data_peek
      ))
    }
    return(is_name_only_selection(
      captured$quo, data_vars, allow_caller_code = FALSE,
      allow_data_peek = allow_data_peek
    ))
  }
  !(is.call(expr) || is.pairlist(expr)) ||
    all(vapply(as.list(expr), grouping_capture_name_only, logical(1),
               env = env, data_vars = data_vars,
               allow_data_peek = allow_data_peek))
}

# Whether an injection operand reads known values without running caller code.
# Deferred promises are defused, not forced; `seen` bounds forwarded cycles.
grouping_injection_name_only <- function(expr, env, allow_data_peek,
                                         splice = FALSE, seen = list()) {
  if (rlang::is_missing(expr)) {
    return(TRUE)
  }
  if (rlang::is_quosure(expr)) {
    return(TRUE)
  }
  if (is_name_part(expr)) {
    name <- rlang::as_string(expr)
    binding <- selection_binding_env(env, name)
    if (identical(binding, emptyenv())) {
      return(TRUE)
    }
    key <- list(env = binding, name = name)
    if (any(vapply(seen, identical, logical(1), y = key)) ||
          rlang::env_binding_are_active(binding, name)[[1L]]) {
      return(FALSE)
    }
    if (selection_binding_deferred(
      env, name, allow_namespace_promises = FALSE
    )) {
      captured <- capture_grouping_binding(expr, env)
      if (is.null(captured)) {
        return(FALSE)
      }
      if (is_captured_grouping_quosure(captured$written[[1L]], captured$quo)) {
        return(TRUE)
      }
      return(grouping_injection_name_only(
        rlang::quo_get_expr(captured$quo), rlang::quo_get_env(captured$quo),
        allow_data_peek, splice, c(seen, list(key))
      ))
    }
    value <- rlang::env_get(binding, name)
    return(!splice || is_name_only_splice_value(value))
  }
  if (!is.language(expr)) {
    return(!splice || is_name_only_splice_value(expr))
  }
  if (!selection_call_parens_safe(expr, env)) {
    return(FALSE)
  }
  fn <- selection_argument_function(expr, env, character(), context = TRUE)
  if (identical(fn, base::quote)) {
    return(TRUE)
  }
  if (identical(fn, base::list)) {
    return(all(vapply(static_call_args(expr), grouping_injection_name_only,
                      logical(1), env = env, seen = seen,
                      allow_data_peek = allow_data_peek)))
  }
  is_name_only_helper_arg(
    expr, env, allow_caller_code = FALSE, allow_data_peek = allow_data_peek
  )
}

# Whether splicing a materialized value needs no caller-defined coercion.
is_name_only_splice_value <- function(value) {
  if (rlang::is_missing(value)) {
    return(TRUE)
  }
  if (identical(class(value), c("quosures", "list"))) {
    return(all(vapply(unclass(value), rlang::is_quosure, logical(1))))
  }
  !is.object(value) &&
    (is.null(value) || is.atomic(value) || is.list(value) || is.pairlist(value))
}

# The gate above reads spellings, so a specification a caller's own function
# returns arrives here, where a column selection is expected. tidyselect then
# reports a `margin_grouping_spec` as the wrong kind of object for a position
# where a specification is exactly what belongs, which is a diagnostic that
# contradicts itself (#190). The contract the position actually has -- a
# constructor spelling or a name -- is what the caller needs told, together
# with the binding that makes their call work.
#
# The refused value is read from the condition rather than by evaluating the
# quosure again to identify it: tidyselect has already evaluated it once, and
# ADR 0008 fixes how often a caller's quosure runs. This is marginplyr's own
# report about a position of its own, so it stays parentless, where every
# other failure is an External condition and propagates unchanged (ADR 0015).
#
# A specification stored as a function is refused from the frames instead,
# because tidyselect refuses no function: it calls one, as the predicate form
# of a selection, so the caller was left with base R's untyped complaint about
# the call tidyselect made and no condition named the object (#265). The two
# readings answer one question and reach one refusal. Which of them is
# available is decided by how the object is stored and not by what it is, which
# is why neither is written as the other's fallback.
#
# The frames are read as the error unwinds and the condition after it, because
# a predicate is applied inside `eval_column_selection()` and the frames
# that applied it are gone once it returns. What the handler keeps is the
# condition it read them on, not that it read them: a calling handler runs for
# every error signalled under the selection, one tidyselect goes on to recover
# from included, and a reading kept as a flag would answer for whatever failed
# after it instead.
resolve_grouping_selection <- function(arg, data_proxy) {
  selection_frame <- sys.nframe()
  predicate <- NULL
  selected <- tryCatch(
    withCallingHandlers(
      eval_column_selection(arg, data_proxy),
      error = function(cnd) {
        if (is_grouping_spec_predicate(selection_frame, nested_arg_expr(arg))) {
          predicate <<- cnd
        }
      },
      # tidyselect's deprecation of an external vector advises `all_of()`,
      # which refuses a specification as well, so it is not passed on where
      # the vector is one; the refusal that follows names it.
      warning = function(cnd) {
        if (inherits(cnd, "lifecycle_warning_deprecated") &&
              selection_names_grouping_spec(arg)) {
          invokeRestart("muffleWarning")
        }
      }
    ),
    error = function(cnd) {
      label <- rlang::as_label(nested_arg_expr(arg))
      raised <- !is.null(predicate) &&
        any(vapply(condition_chain(cnd), identical, logical(1), predicate))
      if (!raised && !is_grouping_spec_subscript(cnd, label)) {
        # Last, so that a specification tidyselect took for a predicate keeps
        # the refusal written for it above: this reads the failure that speaks
        # for no specification at all.
        if (is_unsupported_predicate(cnd)) {
          abort_selection_predicate(label, cnd)
        }
        computed <- computed_selection_failure(computed_selection_leaves(
          nested_arg_expr(arg), selection_proxy_names(data_proxy)
        ), cnd, rlang::quo_get_env(arg))
        if (!is.null(computed)) {
          abort_computed_grouping_arg(computed)
        }
        stop(cnd)
      }
      abort_nested_grouping_spec(label)
    }
  )
  selected_column_names(selected, data_proxy, on_rename = abort_grouping_rename)
}

# Whether a name `arg` reads is bound, where its quosure looks it up, to a
# Grouping specification. A binding is read only where reading it evaluates
# nothing tidyselect has not: an active binding is passed over, since reading
# it would call it again, and so is a promise, which tidyselect has not forced
# -- a wrapper's argument named like a column it resolved as that column
# (#1803).
selection_names_grouping_spec <- function(arg) {
  env <- rlang::quo_get_env(arg)
  any(vapply(all.vars(nested_arg_expr(arg)), function(name) {
    owner <- env
    while (!identical(owner, emptyenv()) && !rlang::env_has(owner, name)) {
      owner <- parent.env(owner)
    }
    !identical(owner, emptyenv()) &&
      !rlang::env_binding_are_active(owner, name) &&
      !rlang::env_binding_are_lazy(owner, name) &&
      inherits(rlang::env_get(owner, name), "margin_grouping_spec")
  }, logical(1)))
}

# Whether the failure now unwinding is a specification tidyselect took for a
# predicate, in a position that can speak for it.
#
# The label comparison `is_grouping_spec_subscript()` makes has no counterpart
# here, since a condition tidyselect raised about a predicate names no
# subscript. The same distinction is drawn twice instead, because a part of an
# argument reaches this in two ways and neither reading answers the other. The
# caller's expression is the first: tidyselect walks the operators below in
# parts and evaluates everything else whole, so a part is what it applied under
# one of them. Which frame holds the object is the second, and
# `selection_frames()` is where that half is. The position does not speak for a
# part of an argument, for the reason recorded above
# `is_grouping_spec_subscript()`.
#
# The operators are both sets above: a specification reaches this under a
# refused spelling as readily as under one that is walked. `(` is not among
# them because `nested_arg_expr()` has already dropped a redundant pair, and a
# quosure is not, because `is_nameable_call()` declines the call to `~` that
# one is.
is_grouping_spec_predicate <- function(selection_frame, expr) {
  operators <- c(selection_walk_operators(), selection_refused_operators())
  if (!is_nameable_call(expr)) {
    return(FALSE)
  }
  name <- static_call_name(expr)
  if (!is.null(name) && name %in% operators) {
    return(FALSE)
  }
  any(vapply(
    selection_frames(selection_frame),
    holds_grouping_spec_function,
    logical(1)
  ))
}

# The frames tidyselect's own walk opened under this selection, outermost
# first.
#
# A frame is tidyselect's by the namespace its function closes over, never by
# name: reading a private name is what `:::` is, and a namespace that stopped
# opening these frames answers with none rather than raising, which leaves a
# caller the untyped diagnostic they had before this refusal existed.
#
# The walk is what the first of them opens, `eval_column_selection()` having
# called `tidyselect::eval_select()`, and the first exported function reached
# after it is where the walk stops being what is running: a selection helper
# the caller wrote, holding what the caller handed it. `starts_with(spec)`,
# `all_of(spec)`, and `last_col(spec)` each fail a type check under one of
# those, with the specification bound to a formal of the helper or of an
# internal function it delegates to, having applied nothing. The scan therefore
# stops there rather than skipping the helper's own frame, which would still
# reach what it delegates to. Refusing under one of them would answer for a
# part of an argument, which is the distinction recorded above
# `is_grouping_spec_subscript()`.
selection_frames <- function(selection_frame) {
  namespace <- asNamespace("tidyselect")
  exported <- mget(
    getNamespaceExports("tidyselect"),
    envir = namespace,
    mode = "function",
    ifnotfound = list(NULL)
  )
  frames <- list()
  entered <- FALSE
  for (index in seq_len(sys.nframe())) {
    if (index <= selection_frame) {
      next
    }
    fn <- sys.function(index)
    if (!identical(environment(fn), namespace)) {
      next
    }
    if (!entered) {
      entered <- TRUE
      next
    }
    if (any(vapply(exported, identical, logical(1), fn))) {
      break
    }
    frames <- c(frames, list(sys.frame(index)))
  }
  frames
}

# Whether a frame holds a specification stored as a function.
#
# This is where the object is read, because tidyselect holds the value it is
# applying in a binding of the frame that applies it, and that binding outlives
# the call: a predicate whose output tidyselect rejects has already returned.
# What was measured of that frame, and of the shapes a specification stored as
# a function reaches it in, is in
# `investigation/reading-a-specification-tidyselect-called.md`.
#
# A specification stored as anything else is not looked for here. That one
# tidyselect refuses rather than calls, so it arrives in a condition that names
# both the object and the subscript refused, and reading it from a frame
# instead would answer for a sub-selection the position does not speak for.
#
# Nothing is forced to answer. A binding tidyselect has not forced is skipped,
# because forcing one can evaluate the caller's argument a second time
# (ADR 0008); an active binding is skipped because reading one runs a function;
# and `...` is skipped because it is not a binding a value can be read out of.
# What is left can still raise -- a formal a caller of tidyselect left missing
# is bound and unreadable -- and a value that cannot be read is not one
# carrying the class.
holds_grouping_spec_function <- function(frame) {
  names <- setdiff(ls(frame, all.names = TRUE), "...")
  if (length(names) == 0L) {
    return(FALSE)
  }
  readable <- !rlang::env_binding_are_lazy(frame, names) &
    !rlang::env_binding_are_active(frame, names)
  for (name in names[readable]) {
    # A time limit is accepted as the fallback: only a read of a plain
    # binding runs here (`design/architecture.md`, *Exit actions and
    # interrupt suspension*).
    value <- tryCatch(
      get(name, envir = frame, inherits = FALSE),
      error = function(cnd) NULL
    )
    if (is.function(value) && inherits(value, "margin_grouping_spec")) {
      return(TRUE)
    }
  }
  FALSE
}

# The refused subscript travels in the condition's `i` field, at whatever depth
# of the chain `condition_chain()` describes.
#
# What the position can speak for is its own argument, so the refusal has to
# name that argument and not a part of it: tidyselect reports the sub-selection
# it refused, and in `c(spec, region)` a specification is genuinely the wrong
# kind of object where it sits. Saying otherwise there would claim the whole
# argument is a specification, which is false, and send a caller to a binding
# they have already made. Comparing the labels is what separates the two, and
# both are written by `rlang::as_label()` from the same expression when the
# argument as a whole is what was refused.
#
# Both sides of that comparison are unparenthesized, which is what makes them
# comparable. tidyselect descends into a `(` call before it refuses anything,
# so `(f(region))` arrives here reported as `f(region)`, and a label written
# from the caller's expression matches neither that nor the argument it wraps
# (#259). `nested_arg_expr()` is what the label is written from for that
# reason.
#
# The refusal then names that same label, so `(f(region))` is refused in the
# words `f(region)` is. ADR 0019's third amendment holds that against
# ADR 0024's spelling rule.
#
# The sub-selection case is unaffected: `c((s), region)` labels the whole
# argument, which is not the `s` tidyselect refused inside it.
#
# Where a column shares the name, tidyselect refuses nothing and none of this
# runs: `c(s, region)` selects the column `s`, which is the one reading a
# selection has for a name the data holds. The ambiguity refusal does not reach
# inside a selection either, and deliberately -- the caller wrote a selection,
# so the specification reading was never available to that argument.
is_grouping_spec_subscript <- function(cnd, label) {
  any(vapply(
    condition_chain(cnd),
    function(condition) {
      inherits(condition$i, "margin_grouping_spec") &&
        identical(condition$subscript_arg, label)
    },
    logical(1)
  ))
}

# The name as a caller writes it in code, which is the name itself wherever R
# parses it as one and a backtick-quoted spelling everywhere else.
# `expr_deparse()` answers which of the two it is -- a syntactic name should
# not pay backticks it does not need -- and `encodeString()` writes the quoted
# form, because `expr_deparse()`'s own is `` `a`b` `` for a name holding a
# backtick, which does not parse.
quoted_name_spelling <- function(name) {
  deparsed <- rlang::expr_deparse(rlang::sym(name), width = Inf)
  if (identical(deparsed, name)) {
    return(name)
  }
  encodeString(name, quote = "`")
}

# Both bullets are spellings the caller can run rather than descriptions of
# one, so each is built as a value and interpolated as one: the quoting a
# non-syntactic name needs is different inside `all_of()` and after `!!`, and
# neither the name nor the template carries either.
abort_ambiguous_nested_name <- function(name) {
  # Both are read only from the cli template below, which codetools cannot
  # see.
  # nolint start: object_usage_linter.
  column <- paste0("all_of(", encodeString(name, quote = "\""), ")")
  specification <- paste0("!!", quoted_name_spelling(name))
  # nolint end
  abort_marginplyr(c(
    paste0(
      "{.var {name}} is both a column of the input and a name bound to a ",
      "Grouping specification, so a nested position cannot tell which one ",
      "you mean."
    ),
    i = "For the column, write {.code {column}}.",
    i = "For the specification, write {.code {specification}}."
  ))
}

# Reports a cyclic specification with constructor rewrites that break it.
abort_cyclic_grouping_spec <- function() {
  abort_marginplyr(c(
    "The Grouping specification contains a cyclic reference.",
    i = paste0(
      "Use a different name for an extended specification, or inject its ",
      "previous value with {.code !!}."
    ),
    i = "For example, write {.code s <- grouping_sets(!!s, grouping_set())}."
  ))
}

abort_nested_grouping_spec <- function(label) {
  abort_marginplyr(c(
    paste0(
      "{.code {label}} is a Grouping specification, but a nested position ",
      "recognizes one only when it is a call to ",
      "{.or {.fun {grouping_constructor_names()}}}, or a name bound to a ",
      "specification."
    ),
    i = "Anything else is read as a column selection.",
    i = "Assign the specification to a name first, then use that name here."
  ))
}

# tidyselect's evaluation of the selection `arg` against `data_proxy`: the
# positions it selected, under the names the caller gave them.
eval_column_selection <- function(arg, data_proxy) {
  tidyselect::eval_select(
    arg,
    data = data_proxy,
    strict = TRUE,
    error_call = margin_selection_call()
  )
}

# tidyselect reports a selection under the names the caller gave it, so
# `all_of(c(area = "region"))` selects `region` and calls it `area`. A column
# a Margin verb selects — a grouping dimension or a fixed `.by` key alike — is
# a column of the input, so a renamed selection would put a name the data does
# not have into the plan. Renaming is refused here, the one place that sees
# both names, rather than with `eval_select(allow_rename = FALSE)`, whose
# diagnostic says only that renaming is disallowed and never names the pair the
# caller has to fix. A name that repeats its own column renames nothing and is
# left alone.
#
# `selected` is what `eval_column_selection()` returned for `data_proxy`. These
# refusals are about the columns it resolved to, so they are raised outside the
# handlers that read a failure of that evaluation by the selection's spelling.
selected_column_names <- function(selected, data_proxy, on_rename) {
  selected_names <- names(selected)
  # `tidyselect_data_proxy()` is how tidyselect itself sees the columns the
  # positions in `selected` index, so it reads a lazy table's columns rather
  # than the fields of the object holding them, which `names()` would return.
  source_names <- names(tidyselect::tidyselect_data_proxy(data_proxy))[selected]
  captured <- attr(data_proxy, "marginplyr_duckdb_names", exact = TRUE)
  if (!is.null(captured) &&
        (length(source_names) != length(selected) ||
           !all(source_names %in% captured))) {
    abort_marginplyr(c(
      "DuckDB selection proxy returned names absent from the input.",
      i = paste0(
        "Preserve input names in {.fun tidyselect::tidyselect_data_proxy} ",
        "or select columns by their captured names."
      )
    ))
  }
  renamed <- selected_names != source_names
  if (any(renamed)) {
    on_rename(selected_names[renamed], source_names[renamed])
  }
  selected_names
}

# One caller mistake, one diagnostic: `.grouping` and `.by` refuse a renaming
# selection for the same reason, and only the noun and the rule it states
# differ. Two refusals rather than one, with the resolution above handed
# whichever speaks for its selection.
#
# Written out rather than kept as one template with the noun interpolated,
# because the noun is what pluralizes and `{?s}` reads the quantity beside it,
# so a shared template would have to branch on it. ADR 0023's `{?}` rule is
# what refuses that branch, and its third amendment names this pair beside
# `R/share.R`'s helper-position refusal as what an R branch may choose instead.
#
# The pairs arrive alone in an `i` bullet, per ADR 0023's condition 2: how many
# of them there are is the caller's decision.
abort_grouping_rename <- function(selected_names, source_names) {
  abort_marginplyr(c(
    "Can't rename {cli::qty(length(selected_names))}Margin dimension{?s}:",
    i = "{.code {selection_rename_pairs(selected_names, source_names)}}.",
    i = "Margin dimensions must name existing columns."
  ))
}

abort_by_rename <- function(selected_names, source_names) {
  abort_marginplyr(c(
    "Can't rename {cli::qty(length(selected_names))}{.arg .by} column{?s}:",
    i = "{.code {selection_rename_pairs(selected_names, source_names)}}.",
    i = "Fixed {.arg .by} keys must name existing columns."
  ))
}

# The renaming a selection asked for, in the spelling the caller would write to
# fix it. Both halves are caller text, so this is an interpolated value and
# carries no markup of its own; the templates above give it `{.code}`.
selection_rename_pairs <- function(selected_names, source_names) {
  paste0(selected_names, " = ", source_names)
}

# The column names tidyselect sees for `data_proxy`, read from its metadata as
# `selected_column_names()` reads them, so asking sends no query.
selection_proxy_names <- function(data_proxy) {
  names(tidyselect::tidyselect_data_proxy(data_proxy))
}

# Every part of a failed selection that computes a value from columns of the
# input, each as `list(expr, columns)`, in the order tidyselect evaluates them.
# This reads the spelling alone; which part, if any, explains the failure is
# `computed_selection_failure()`'s question. The walk descends the operators
# tidyselect walks. A selection helper, a constructor, a pronoun subscript, an
# operator whatever its qualification -- whose failure is tidyselect's own --
# and a call naming no column are not computed columns.
computed_selection_leaves <- function(expr, data_vars) {
  expr <- unparenthesized_value(expr)
  if (is_selection_walk_call(expr)) {
    return(unlist(lapply(
      static_call_args(expr), computed_selection_leaves, data_vars = data_vars
    ), recursive = FALSE))
  }
  if (!is_nameable_call(expr)) {
    return(list())
  }
  name <- static_call_name(expr)
  if (!is.null(name) && name %in% c(
    selection_leaf_helpers(), "where", grouping_constructor_names(),
    selection_walk_operators(), selection_refused_operators(),
    "(", "$", "[[", "~"
  )) {
    return(list())
  }
  columns <- intersect(expr_var_names(expr), data_vars)
  if (length(columns) == 0L) {
    return(list())
  }
  list(list(expr = expr, columns = columns))
}

# The part among `computed` (from `computed_selection_leaves()`) that the
# computed-expression refusal explains `cnd`, the selection's failure, by, or
# `NULL`; `env` is where the selection's quosure is evaluated. Where
# `failed_selection_part()` names the part that raised the failure, that part
# alone is decided; where it finds that no computed part raised it, none is;
# otherwise every part is. R's unbound-object error ending
# the chain is explained by the first decided part naming that column. Any
# other failure is explained by the first decided part only when no decided
# part's head is the caller's own: a primitive, a `pkg::fun` spelling, or a
# function closing over a namespace, such as `format(dt)` over a column named
# like a function. Where a caller's own function is among them, the failure
# may be its own condition and is re-raised (#1802).
#
# R's unbound-object error carries no class, so it is recognised by the message
# R gives for the same symbol in `emptyenv()`, which follows the session's
# language as the original did. The head is read through
# `selection_argument_function()`, which forces no caller binding and answers
# `NULL`, read here as the caller's, for one it would have to force.
computed_selection_failure <- function(computed, cnd, env) {
  if (length(computed) == 0L) {
    return(NULL)
  }
  failed <- failed_selection_part(computed, cnd)
  if (isFALSE(failed)) {
    return(NULL)
  }
  if (!is.null(failed)) {
    computed <- list(failed)
  }
  chain <- condition_chain(cnd)
  message <- conditionMessage(chain[[length(chain)]])
  for (part in computed) {
    unbound <- vapply(part$columns, function(column) {
      tryCatch(
        eval(as.symbol(column), emptyenv()),
        error = conditionMessage
      )
    }, character(1))
    # A condition need not carry a message string.
    if (rlang::is_string(message) && message %in% unbound) {
      return(part)
    }
  }
  callers <- vapply(computed, function(part) {
    if (!is.null(static_call_ns(part$expr))) {
      return(FALSE)
    }
    fn <- selection_argument_function(part$expr, env, character())
    is.null(fn) || !(is.primitive(fn) || isNamespace(environment(fn)))
  }, logical(1))
  if (any(callers)) NULL else computed[[1L]]
}

# The part among `computed` that tidyselect reports as the one whose evaluation
# failed; `FALSE` where its chain shows that none of them raised it; `NULL`
# where it cannot tell. A value a part returned and tidyselect refused carries
# the part's label as the subscript error's `subscript_arg`; an error raised
# while evaluating a part is wrapped by tidyselect in an "In argument"
# condition whose message is rebuilt here as tidyselect builds it, since the
# label is held nowhere else. Either naming another part answers `FALSE`. A
# chain holding neither cannot tell: a `where()` predicate's error and the
# error of a function a namespace part returned, which tidyselect applies as a
# predicate, both reach it unwrapped. tidyselect leaves the wrapper's message
# empty for a condition whose call is the bare head, so such a failure names
# no part.
failed_selection_part <- function(computed, cnd) {
  labels <- vapply(
    computed, function(part) rlang::as_label(part$expr), character(1)
  )
  wrapper <- function(code) {
    cli::ansi_strip(cli::format_inline("In argument: {.code {code}}."))
  }
  wrapped <- vapply(labels, wrapper, character(1))
  around <- strsplit(wrapper("\u0001"), "\u0001", fixed = TRUE)[[1L]]
  chain <- condition_chain(cnd)
  for (link in chain) {
    if (inherits(link, "vctrs_error_subscript")) {
      arg <- link$subscript_arg
      found <- match(arg, labels)
      named <- is.character(arg) && length(arg) == 1L && nzchar(arg)
    } else if (is.character(link$message) && length(link$message) == 1L) {
      message <- cli::ansi_strip(link$message)
      found <- match(message, wrapped)
      named <- length(around) == 2L && startsWith(message, around[[1L]]) &&
        endsWith(message, around[[2L]])
    } else {
      next
    }
    if (length(found) == 1L && !is.na(found)) {
      return(computed[[found]])
    }
    if (isTRUE(named)) {
      return(FALSE)
    }
  }
  NULL
}

# Two refusals rather than one with the subject interpolated, because the
# subject is markup in one and prose in the other. The failure they replace is
# one `eval_column_selection()` raised and `computed_selection_failure()`
# attributed to `computed`. It is not carried as a cause, because the refusal
# states that attribution in its place.
abort_computed_by <- function(computed) {
  # Read only from the cli template below, which codetools cannot see.
  # nolint start: object_usage_linter.
  label <- rlang::as_label(computed$expr)
  columns <- computed$columns
  # nolint end
  abort_marginplyr(c(
    "{.arg .by} selects existing columns, not computed expressions.",
    i = "{.code {label}} is computed from {.var {columns}}.",
    i = paste0(
      "Create the column with {.fun dplyr::mutate} first, then select it by ",
      "name."
    )
  ))
}

abort_computed_grouping_arg <- function(computed) {
  # Read only from the cli template below, which codetools cannot see.
  # nolint start: object_usage_linter.
  label <- rlang::as_label(computed$expr)
  columns <- computed$columns
  # nolint end
  abort_marginplyr(c(
    paste0(
      "Grouping specification arguments select existing columns, not ",
      "computed expressions."
    ),
    i = "{.code {label}} is computed from {.var {columns}}.",
    i = paste0(
      "Create the column with {.fun dplyr::mutate} first, then select it by ",
      "name."
    )
  ))
}
