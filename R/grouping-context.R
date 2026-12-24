#' Identify rows produced by a grouping operation
#'
#' [grouping_bit()] and [grouping_id()] are contextual summary helpers for
#' [summarize_with_margins()]. They distinguish values that are absent from a
#' grouping set from ordinary missing values in the source data.
#'
#' Like every contextual helper, they are refused outside that verb, including
#' in a later [dplyr::filter()] of its result. To keep or drop subtotal rows,
#' store the helper as a summary column and filter on that column, as the
#' first example does.
#'
#' On a database table, a later verb is dbplyr's, which hands the name to the
#' database. A database with a function of that name answers with its own
#' meaning. DuckDB has a `grouping_id()` of its own: in a later `summarise()`
#' grouped by the column it names, it returns `0` in every row, Margin rows
#' included. Read a Margin result's grouping from the column `.id` names or from
#' a column written inside the Margin summary.
#'
#' [grouping_bit()] corresponds to SQL `GROUPING(x)`: it returns `1L` when
#' `x` is absent from the grouping set and `0L` otherwise.
#' [grouping_id()] combines those flags as a bit mask; its last argument is
#' the least-significant bit. It accepts up to 31 distinct columns.
#'
#' Written with no columns, [grouping_id()] reads every Margin dimension --
#' each column `.grouping` selects -- of the resolved plan, in plan order. That
#' is the order [inspect_grouping()] reports, so a bare [grouping_id()] equals
#' that function's `grouping_id` for the grouping set the row came from.
#' Columns fixed by `.by` are not part of that default.
#'
#' The `_bit` suffix emphasizes the `0`/`1` result and deliberately avoids
#' masking [base::grouping()], an unrelated function that returns a permutation
#' for placing equal values next to one another.
#'
#' Columns fixed by `.by` may also be passed to these helpers. Because a `.by`
#' column belongs to every grouping set, [grouping_bit()] is always `0L` for it
#' and it contributes a zero bit to [grouping_id()].
#'
#' @section Grouping identity values:
#' marginplyr exposes four related values. Two describe *where* a grouping-set
#' occurrence sits in one ordered Grouping plan; two describe *which*
#' dimensions are absent from a row. Only the first pair can tell repeated
#' identical grouping sets apart:
#'
#' | Value | Meaning | Duplicate grouping-set occurrences |
#' |---|---|---|
#' | `.id` | One-based position in the resolved Grouping plan | Distinct with `.duplicates = "keep"` | # nolint: line_length_linter.
#' | [inspect_grouping()] `$set_id` | The same position before execution | Distinct with `.duplicates = "keep"` | # nolint: line_length_linter.
#' | [grouping_bit()] | Whether one chosen dimension is absent | The same for identical absence patterns | # nolint: line_length_linter.
#' | [grouping_id()] | Bit mask for chosen absent dimensions | The same for identical absence patterns | # nolint: line_length_linter.
#'
#' The correspondence between `.id` and `set_id` holds for one resolved `.by`,
#' `.grouping`, and `.duplicates`. Reordering or deduplicating a Grouping
#' specification changes both, so `.id` is not a durable business key.
#'
#' Grouping identifiers, the values [grouping_id()] returns, encode absence
#' and need not be consecutive. A `rollup(region, store)` plan therefore has
#' `.id` values `1L`, `2L`, and `3L` but [grouping_id()] values `0L`, `1L`,
#' and `3L`: identifier `2` would mean `region` absent while `store` remains,
#' which the declared hierarchy never produces. A `cube(region, store)` plan
#' contains every mask, so its identifiers are `0L`, `1L`, `2L`, and `3L`.
#'
#' Neither value records physical row order. Pass `.sort` to a Margin verb for
#' margins next to the rows they summarize; see *[Margin order][margin_verbs]*
#' in [margin_verbs]. Call [dplyr::arrange()] for any order `.sort` does not
#' express.
#'
#' Displayed Margin labels are not identity. A source value can equal its
#' Margin label, and a source missing value can print exactly like a
#' typed-missing Margin value, so retain one of these helpers or `.id` when
#' the two must be told apart. The complete label, factor, and missing-value
#' contract is *[Display labels and grouping identity][margin_verbs]* in
#' [margin_verbs].
#'
#' [Grouping identity][guide] works through these values with executable
#' examples.
#'
#' [guide]: https://sayuks.github.io/marginplyr/vignettes/grouping_identity.html
#'
#' @section Forwarding a column from your own function:
#' A function of your own forwards the column its caller wrote by embracing
#' it, as it would for dplyr: `grouping_bit({{ col }})`. The spellings `{{ }}`
#' abbreviates, `!!rlang::enquo(col)` and `!!rlang::ensym(col)`, are accepted
#' too, and a column name held as a string is injected as
#' `!!rlang::sym(name)`. Only the name is read. It is resolved against the
#' Grouping plan, as every bare column here is, so the environment the
#' caller's expression came from is not consulted and an injection carrying
#' anything but a name is refused exactly where writing that expression out
#' would be.
#'
#' *Call a Margin verb from your own function* in
#' [Recipes for common reporting tasks][recipes] forwards grouping columns,
#' a measure, and a fixed key into a Margin verb by each of these routes, and
#' passes a Grouping specification as an argument.
#'
#' [recipes]: https://sayuks.github.io/marginplyr/vignettes/recipes.html#call-a-margin-verb-from-your-own-function
#'
#' @param x A bare Margin dimension -- a column `.grouping` selects -- or a
#'   fixed `.by` key, whose bit is always `0L`.
#' @param ... Bare Margin dimensions or fixed `.by` keys. Passing none reads
#'   every Margin dimension of the resolved plan.
#'
#' @return Used inside [summarize_with_margins()], one value per result row.
#'   [grouping_bit()] gives an integer flag: `1L` where the column is absent
#'   from the row's grouping set, `0L` where it is present. [grouping_id()]
#'   gives an integer bit mask of those flags. A database may return either
#'   as a double; *How the value is computed* says where.
#'
#' @section How the value is computed:
#' Local data frames and `dtplyr` steps return R
#' integers, because the value is known for each grouping-set branch and is
#' substituted before execution. Arrow and every backend taking the portable
#' `UNION ALL` path receive that same constant as a literal in their own
#' query. Only a backend actually running native `GROUP BY GROUPING SETS`
#' emits SQL `GROUPING()`, so PostgreSQL falls back to the literal whenever
#' `.duplicates = "keep"` sends it down the portable path.
#'
#' Native `GROUPING()` is emitted only for a helper outside every aggregate:
#' SQL does not allow it as an aggregate's argument. A summary with a helper
#' inside an aggregate, such as `sum(v * grouping_bit(b))`, or inside any
#' call the SQL dialect of the backend does not translate as a plain scalar,
#' takes the portable `UNION ALL` path, where the helper is the literal. So
#' does one with a helper dbplyr does not carry into the SQL because it
#' evaluates that argument in R, as under `c()` or, on PostgreSQL, as the
#' digits of `round()`, where that evaluation returns. An error it raises
#' stands, as for `c(grouping_bit(b) + 1L)`. A helper piped into an aggregate,
#' as in `(v * grouping_bit(b)) %>% sum(na.rm = TRUE)`, counts as inside it.
#'
#' Where a database runs `GROUP BY GROUPING SETS`, a helper written as a start
#' or end position of `substr()`, `substring()` or `stringr::str_sub()` is
#' refused, because dbplyr translates those positions only from an R constant.
#' Branch on the helper with `if_else()` or `case_when()` instead, with
#' constant positions in each branch, as in
#' `if_else(grouping_bit(a) == 1L, substr(x, 2L, 3L), substr(x, 1L, 3L))`.
#'
#' The flag or identifier is the same value on every backend, but an
#' aggregate whose argument varies with rows only through a helper, such as
#' `sum(grouping_id(a, b))`, aggregates a constant and follows its
#' backend: it counts the constant once per group on a local data frame and
#' in `dtplyr`, and once per row wherever the helper is a query literal, as
#' plain `sum(1)` differs between a data frame and a database table. Arrow is
#' the exception: it cannot aggregate the constant, so the summary is refused
#' until the Arrow input is collected. Combine
#' the helper with a column that varies by row, as in
#' `sum(v * grouping_id(a, b))`, or put it outside the aggregate, as in
#' `n() * grouping_id(a, b)`, for a value that agrees everywhere.
#'
#' A direct output of either helper remains numeric even when a remote Margin
#' result has zero rows. This includes a supported literal `across()` lambda
#' whose entire result is the helper. Direct `collect()` and supported direct
#' `compute()` retain the type; backends may return integer or double.
#' Expressions around a helper, ordinary summaries, and later lazy dplyr
#' transformations follow the type rules of their backend.
#'
#' Where a database runs `GROUP BY GROUPING SETS`, [grouping_id()] of two
#' or more columns is a numeric expression rather than an integer one.
#' PostgreSQL refuses a bit operator on it, so write
#' `bitwAnd(as.integer(grouping_id(a, b)), 1L)` rather than
#' `bitwAnd(grouping_id(a, b), 1L)`; the same applies to `bitwOr()`,
#' `bitwXor()`, `bitwShiftL()` and `bitwShiftR()`.
#' @family grouping plans and grouping identity
#' @family contextual summary helpers
#' @export
#' @examples
#' # Online-direct sales have a source NA store. grouping_bit(store) is 0 for
#' # that detail row but 1 when ROLLUP removes store to create a subtotal.
#' by_store <- summarize_with_margins(
#'   .data = dplyr::filter(retail_sales, year == 2026L, month == "Jan"),
#'   revenue = sum(revenue),
#'   # Always 0 for a `.by` column, which no grouping set removes.
#'   year_absent = grouping_bit(year),
#'   store_is_total = grouping_bit(store),
#'   level = grouping_id(region, store),
#'   .by = year,
#'   .grouping = rollup(region, store)
#' )
#' by_store
#'
#' # Keep only the store rows by filtering on the stored column; the helper
#' # itself is refused outside summarize_with_margins().
#' dplyr::filter(by_store, store_is_total == 0L)
#'
#' # Keeping typed missing values makes the Grouping bits essential: a source
#' # missing store and a generated store margin both print as NA, and only the
#' # margin's Grouping bit is 1.
#' summarize_with_margins(
#'   .data = dplyr::filter(retail_sales, year == 2026L, month == "Jan"),
#'   revenue = sum(revenue),
#'   store_is_total = grouping_bit(store),
#'   level = grouping_id(),
#'   .grouping = rollup(region, store),
#'   .margin_label = NULL
#' )
grouping_bit <- function(x) {
  abort_marginplyr(
    "{.fun grouping_bit} can only be used inside {.fun summarize_with_margins}."
  )
}

#' @rdname grouping_bit
#' @export
grouping_id <- function(...) {
  abort_marginplyr(
    "{.fun grouping_id} can only be used inside {.fun summarize_with_margins}."
  )
}

# `helpers`, an environment or `NULL`, collects the marker of each helper
# rewritten, for `grouping_helpers_reach_sql()`. `unchanging`, an environment or
# `NULL`, keeps the rewrites no grouping set or target changes, those of the
# dots without a helper, for the next rewrite of the same `dots`.
rewrite_grouping_dots <- function(dots,
                                  plan,
                                  grouping_set = NULL,
                                  sql = FALSE,
                                  con = NULL,
                                  mark_outputs = FALSE,
                                  helpers = NULL,
                                  unchanging = NULL) {
  stopifnot(is.list(dots), inherits(plan, "margin_grouping_plan"))

  rewritten <- lapply(
    seq_along(dots),
    function(index) {
      quo <- dots[[index]]
      expr <- rlang::quo_get_expr(quo)
      kept <- if (index <= length(unchanging$dots)) unchanging$dots[[index]]
      if (!is.null(kept) && identical(kept$expr, expr)) {
        rewritten <- kept$rewritten
      } else {
        compiled <- new.env(parent = emptyenv())
        rewritten <- rewrite_grouping_expr(
          expr, plan = plan, grouping_set = grouping_set, sql = sql, con = con,
          helpers = helpers, compiled = compiled
        )
        if (is.environment(unchanging) && is.null(compiled$helper)) {
          unchanging$dots[[index]] <- list(expr = expr, rewritten = rewritten)
        }
      }
      if (mark_outputs) {
        rewritten <- mark_grouping_output_values(
          expr, rewritten, rlang::quo_get_env(quo)
        )
      }
      rlang::new_quosure(rewritten, env = rlang::quo_get_env(quo))
    }
  )
  stats::setNames(rewritten, names(dots))
}

# Refuses an invalid Grouping helper call in `dots` against the compiled `plan`,
# and returns nothing. The refusals are those `rewrite_grouping_dots()` raises,
# and they depend on the call and the plan but not on the grouping set, so one
# rewrite against the first set decides them. `unchanging` is that
# function's.
check_grouping_helper_calls <- function(dots, plan, unchanging = NULL) {
  rewrite_grouping_dots(dots, plan, grouping_set = plan$sets[[1L]], sql = FALSE,
                        unchanging = unchanging)
  invisible(NULL)
}

# Refuses a Grouping helper call in the caller's unplanned `dots` that the call
# alone decides -- its arity, a non-bare or a repeated column -- and returns
# nothing, so ADR 0005 can place it ahead of typed metadata acquisition. The
# walk is `contains_grouping_helper()`'s, which reaches a helper in an
# `across()` lambda before expansion; the plan-dependent refusals stay with
# `check_grouping_helper_calls()`.
check_grouping_helper_args <- function(dots) {
  visit <- function(expr, state) {
    if (!rlang::is_call(expr)) {
      return(NULL)
    }
    helper <- grouping_helper_name(expr)
    if (!is.null(helper)) {
      grouping_helper_vars(static_call_args(expr), helper, plan = NULL)
      return(NULL)
    }
    list(parts = searched_call_parts(expr))
  }
  lapply(dots, function(dot) {
    expr <- rlang::quo_get_expr(dot)
    if (may_spell_family(expr, "grouping")) search_language(expr, visit)
  })
  invisible(NULL)
}

# `compiled`, an environment or `NULL`, is left holding the name of a helper
# the rewrite compiled.
rewrite_grouping_expr <- function(expr,
                                  plan,
                                  grouping_set,
                                  sql,
                                  con,
                                  helpers = NULL,
                                  compiled = NULL) {
  rewrite_language(expr, function(expr, state) {
    if (!rlang::is_call(expr)) {
      return(list(value = expr))
    }
    helper <- grouping_helper_name(expr)
    if (!is.null(helper)) {
      if (!is.null(compiled)) {
        compiled$helper <- helper
      }
      value <- compile_grouping_helper(
        expr, helper, plan, grouping_set, sql, con
      )
      if (!is.null(helpers)) {
        value <- mark_grouping_helper(value, helpers)
      }
      return(list(value = value))
    }
    # A helper the caller quoted is language data rather than a request to
    # compile, so the rewrite descends past it: `deparse1(quote(
    # grouping_bit(region)))` answered `"0L"` in one branch and `"1L"` in
    # another, which is the branch-local constant this helper exists to
    # produce and not the object the caller wrote (#179).
    list(
      map = function(rewrite) {
        parenthesize_helper_subject(
          expr, rewrite_evaluated_call_parts(expr, function(part) rewrite(part))
        )
      },
      finish = identity
    )
  })
}

# `rewritten`, the rewrite of `expr`, with the compiled helper parenthesized
# where `expr` is a `case_match()` whose subject is a Grouping helper call.
# dbplyr's translation refuses a subject that is neither a name nor a call, and
# the helper compiles to neither, though the caller wrote a call (#1973). Only
# a helper the caller wrote is wrapped: a literal subject stays refused, as
# dbplyr refuses it.
parenthesize_helper_subject <- function(expr, rewritten) {
  subject <- case_match_subject_index(expr)
  if (length(subject) == 0L || is.na(subject)) {
    return(rewritten)
  }
  # `is.call()` answers `FALSE` for an empty argument rather than evaluating it.
  if (
    !is.call(unwrap_injected_quosure(static_call_args(expr)[[subject]])) ||
      is.null(grouping_helper_name(
        unwrap_injected_quosure(static_call_args(expr)[[subject]])
      ))
  ) {
    return(rewritten)
  }
  map_call_parts(rewritten, function(part, index) {
    if (identical(index, subject)) rlang::call2("(", part) else part
  })
}

# The constant or SQL a call to the Grouping helper `helper` compiles to in
# `grouping_set`.
compile_grouping_helper <- function(expr, helper, plan, grouping_set, sql,
                                    con) {
  vars <- grouping_helper_vars(static_call_args(expr), helper, plan)

  if (identical(helper, "grouping_bit")) {
    if (sql) {
      return(grouping_sql_expr(vars[[1]], con))
    }
    return(as.integer(!vars[[1]] %in% grouping_set))
  }

  if (sql) {
    return(grouping_id_sql_expr(vars, con))
  }

  bits <- as.integer(!vars %in% grouping_set)
  weights <- 2L ^ rev(seq_along(bits) - 1L)
  as.integer(sum(bits * weights))
}

# Which grouping-context helper this call spells, or `NULL` for anything else.
# It names the family this module rewrites, so the rewrite above asks a question
# in its own vocabulary rather than quoting a registry key, and the one place
# that key is written down is here. `test-static-expression-analysis.R` asserts
# it by name, as one of the analyses that must read a formula as a `~` call.
grouping_helper_name <- function(expr) {
  static_spelling_name(expr, "grouping")
}

# Whether `rewrite_grouping_dots()` would replace anything in this expression.
# One reader needs it: an unnamed summary carrying a Grouping helper is named
# before the rewrite runs, because the rewrite is what leaves each branch a
# different expression to deparse (#430).
#
# The walk is `find_summary_context_helpers()`'s rather than the rewrite's own,
# for the reason that function gives: a helper the caller quoted is language
# data, and `rewrite_grouping_expr()` descends past it without rewriting it, so
# a search that read it would answer for a summary nothing rewrites.
contains_grouping_helper <- function(expr) {
  isTRUE(search_language(expr, function(expr, state) {
    if (!rlang::is_call(expr)) {
      return(NULL)
    }
    if (!is.null(grouping_helper_name(expr))) {
      return(list(value = TRUE))
    }
    list(parts = searched_call_parts(expr))
  }, first = TRUE))
}

# Whether any summary holds a Grouping helper that native `GROUPING()` cannot
# replace, because a call between it and the top of its expression, or one a
# data pipe hands it to, is not one `con`'s dialect translates as a plain
# scalar. Such a summary takes the portable adapter (ADR 0009). The caller holds
# a connection on a native grouping-sets backend. A helper under plain scalars
# alone may still not reach the SQL, which `grouping_helpers_reach_sql()` asks
# of the translation.
grouping_helper_needs_literal <- function(dots, con) {
  translation <- dbplyr::sql_translation(con)
  plain_scalar_call <- function(expr) {
    name <- static_call_name(expr)
    !is.null(name) &&
      exists(name, envir = translation$scalar, inherits = FALSE) &&
      !exists(name, envir = translation$aggregate, inherits = FALSE) &&
      !exists(name, envir = translation$window, inherits = FALSE)
  }
  any(vapply(
    dots,
    function(quo) {
      grouping_helper_under_call(rlang::quo_get_expr(quo), plain_scalar_call)
    },
    logical(1)
  ))
}

# Whether a Grouping helper in `expr` sits under a call `plain_scalar_call()`
# refuses, or in a data pipe into one. The walk is
# `contains_grouping_helper()`'s, which reads the parts the Grouping rewrite
# compiles. `across()`, `if_any()`, `if_all()`, a lambda, and the `list()`
# holding `.fns` are containers: the native adapter hands `across()` to dbplyr
# unexpanded, so a helper in a lambda body is judged by the calls in that body.
grouping_helper_under_call <- function(expr,
                                       plain_scalar_call,
                                       in_fns = FALSE) {
  if (!contains_grouping_helper(expr) ||
        !is.null(grouping_helper_name(expr))) {
    return(FALSE)
  }
  selection_name <- static_spelling_name(expr, "selection")
  selection <- isTRUE(selection_name %in% c("across", "if_any", "if_all"))
  container <- selection || rlang::is_call(expr, c("~", "function")) ||
    (in_fns && identical(static_call_name(expr), "list"))
  if (!container && !plain_scalar_call(expr)) {
    return(TRUE)
  }
  piped_into <- unwrap_injected_quosure(data_piped_call(expr))
  if (!is.null(piped_into) && !plain_scalar_call(piped_into)) {
    return(TRUE)
  }
  any(vapply(
    searched_call_parts(expr),
    grouping_helper_under_call,
    logical(1),
    plain_scalar_call = plain_scalar_call,
    in_fns = selection
  ))
}

# `fragment`, the SQL a written Grouping helper compiles to, carrying a marker
# no other helper in `helpers` has. DuckDB and PostgreSQL allow no `@` in an
# unquoted identifier, so a marker is neither a name of the caller's nor the
# start of another marker.
mark_grouping_helper <- function(fragment, helpers) {
  marker <- paste0("@marginplyr_helper_", length(helpers$markers) + 1L, "@")
  helpers$markers <- c(helpers$markers, marker)
  structure(fragment, marginplyr_helper = marker)
}

# `expr` with each fragment `mark_grouping_helper()` marked replaced by what
# `replace` returns for its marker.
replace_marked_helpers <- function(expr, replace) {
  rewrite_language(expr, function(expr, state) {
    if (is.call(expr)) {
      return(list(
        map = function(rewrite) {
          rebuilt <- as.call(lapply(as.list(expr), rewrite))
          attributes(rebuilt) <- attributes(expr)
          rebuilt
        },
        finish = identity
      ))
    }
    marker <- attr(expr, "marginplyr_helper", exact = TRUE)
    list(value = if (is.null(marker)) expr else replace(expr, marker))
  })
}

# Whether every Grouping helper in `markers` is SQL in the query of the native
# summaries dbplyr captured as `exprs`. Where dbplyr evaluates an argument in
# R, a fragment there becomes `NULL`, a string literal or nothing, so `exprs`
# is rendered with each fragment's marker in its place and the markers are
# looked for (ADR 0009, #2120). A render that raises anything but R's time
# limit answers `TRUE`: the native query raises the same error when it is
# rendered.
grouping_helpers_reach_sql <- function(exprs, markers, con) {
  marked <- lapply(
    exprs, replace_marked_helpers, function(fragment, marker) {
      dbplyr::sql(marker)
    }
  )
  # The options keep this render from using up a condition dbplyr reports once
  # a session, which the caller's own query is still to report.
  render <- function() {
    old <- options(
      rlib_warning_verbosity = "quiet", lifecycle_verbosity = "quiet",
      rlib_message_verbosity = "quiet"
    )
    on.exit(options(old), add = TRUE)
    suppressMessages(suppressWarnings(dbplyr::translate_sql_(
      marked, con = con, window = FALSE, context = list(clause = "SELECT")
    )))
  }
  rendered <- tryCatch(
    suspendInterrupts(render()),
    error = function(cnd) unless_time_limit(cnd, NULL)
  )
  if (is.null(rendered)) {
    return(TRUE)
  }
  text <- paste(sql_outside_quotes(rendered), collapse = " ")
  all(vapply(markers, grepl, logical(1), text, fixed = TRUE))
}

# The columns a Grouping helper call names, refusing the call where it is
# invalid. `plan = NULL` asks only what the call decides: written columns are
# returned unchecked against a plan, and `grouping_id()` naming none returns
# none.
grouping_helper_vars <- function(args, helper, plan) {
  # Each argument is read as a value rather than bound to a name, for the reason
  # `static_call_args()` gives: one of them may be R's empty argument, which is
  # a symbol whose name is `""`. `is.symbol()` therefore read one as a bare
  # column and `as.character()` wrote `""` into `vars`, so the caller was told
  # about a column nobody wrote -- `grouping_id(region, )` named `` `` `` as
  # missing from the plan, and `grouping_id(, )` named it a duplicate, because
  # both empty arguments read as the same name (#181). `is_name_part()` is the
  # question actually being asked: a symbol, and not the empty argument.
  #
  # An argument can also arrive as an injected quosure, which is what a
  # tidy-eval wrapper forwarding a bare column has to hand, so every question
  # below is asked of what `unwrap_injected_args()` carried out of them rather
  # than of the wrappers (#169). Only the carried expression decides: a quosure
  # carrying a bare name is one, and a quosure carrying anything else gets
  # exactly the answer that expression gets written without the injection. The
  # message reads the arguments as written, because whether one arrived injected
  # is the fact the unwrapping discards.
  carried <- unwrap_injected_args(args)

  # The empty argument is refused ahead of the arity checks so that the answer
  # does not depend on which check runs first. `grouping_bit(, )` is two
  # arguments to the parser, so arity is what catches it today, and a message
  # counting columns describes neither of the two things the caller wrote.
  # Nothing else moves: a non-column that is not empty -- `grouping_bit(1, 2)`
  # -- still reaches the arity diagnostic first, which is the one a caller
  # passing two of anything needs.
  if (any(vapply(carried, rlang::is_missing, logical(1)))) {
    abort_not_a_grouping_column(helper, args)
  }

  if (identical(helper, "grouping_bit") && length(carried) != 1L) {
    abort_marginplyr("{.fun grouping_bit} requires exactly one column.")
  }
  if (identical(helper, "grouping_bit") && names_other_than_x(args)) {
    abort_marginplyr(
      "{.fun grouping_bit} takes its column unnamed or as {.arg x}."
    )
  }
  # A call naming no columns falls to the plan's dimensions, in plan order,
  # and not to its `.by` (ADR 0009).
  #
  # Written back as symbols rather than returned, so the column cap below stays
  # at one site. Every other check between here and it passes by construction:
  # `plan$dimensions` holds distinct names drawn from `allowed`.
  if (identical(helper, "grouping_id") && length(carried) == 0L) {
    carried <- lapply(plan$dimensions, rlang::sym)
  }

  # The compound question, asked here even though the check above has already
  # answered half of it: this is the test protecting `rlang::as_string()` below,
  # and what it must be true of is the whole of what a column is. Narrowing it
  # to `is.symbol()` on the grounds that nothing empty survives the pre-check
  # would make the reordering above load-bearing for correctness rather than
  # for which diagnostic a caller reads.
  if (!all(vapply(carried, is_name_part, logical(1)))) {
    abort_not_a_grouping_column(helper, args)
  }

  # Compared with the plan's names, so read as `expr_var_names()` says.
  vars <- vapply(carried, rlang::as_string, character(1))
  if (anyDuplicated(vars)) {
    abort_marginplyr("{.fun {helper}} does not accept duplicate columns.")
  }
  if (identical(helper, "grouping_id") && length(vars) > 31L) {
    abort_marginplyr("{.fun grouping_id} supports at most 31 columns.")
  }
  if (is.null(plan)) {
    return(vars)
  }
  allowed <- unique(c(plan$by, plan$dimensions))
  unknown <- setdiff(vars, allowed)
  if (length(unknown) > 0L) {
    # The columns arrive alone in an `i` bullet, per ADR 0023's condition 2:
    # how many of them there are is the caller's decision.
    #
    # The refusal left behind inflects both its noun and its verb, which is the
    # one site ADR 0023's `{?}` rule describes that way. `cli::qty()` is what
    # carries the count across the split: both markers would otherwise read the
    # vector, and the split is what took it out of the line they sit in.
    abort_marginplyr(c(
      paste0(
        "{cli::qty(length(unknown))}Column{?s} {?is/are} not part of ",
        "{.arg .by} or {.arg .grouping}:"
      ),
      i = "{.var {unknown}}."
    ))
  }

  vars
}

# The one refusal both of the name checks above reach: an argument that is not a
# bare column, whether it is R's empty argument or something else entirely.
# Written as a function rather than as a message bound once and passed twice,
# because the structural gate reads `abort_marginplyr()`'s own argument and
# refuses a template bound elsewhere -- the shape `abort_ambiguous_parent()`
# takes in `R/share.R`. What the gate rules out is the bound template; a
# literal inside a helper it reads exactly as it reads one at each raising
# site, which is what leaves the choice between one helper and two copies open.
#
# `injected_quosure_clause()` reaches the template as an interpolated value
# carrying no markup, for the reasons `R/share.R` states above the other site
# that appends it: cli reads the template and not the value, so the caller's
# braces are inert, and the clause is empty at a call that injected nothing, so
# it follows prose already in a line rather than taking a bullet that would
# sometimes hold a marker and nothing after it. The line it follows here is the
# refusal, this refusal having no bullet to follow instead -- which is where the
# flat form put it too, so every pin reading it composes as it did.
#
# ADR 0023's condition 2 does not move it, under the element-count reading its
# first amendment records: this is one clause about one expression and not a
# part the caller decides the count of -- the shape `{.code {label}}` already
# has in `R/grouping-plan.R`'s nested-specification refusal, where an arbitrary
# deparsed caller expression stands in a main line with two `i` bullets beside
# it.
#
# `call` is forwarded rather than left to its default, because
# `abort_marginplyr()` blames its own caller: defaulted here it would name this
# helper rather than the frame the checks above are in, which is the call the
# flat form blamed.
abort_not_a_grouping_column <- function(helper,
                                        args,
                                        call = rlang::caller_call()) {
  abort_marginplyr(
    paste0(
      "{.fun {helper}} only accepts bare grouping ",
      "columns.{injected_quosure_clause(args)}"
    ),
    call = call
  )
}

grouping_sql_expr <- function(var, con) {
  if (is.null(con)) {
    # "grouping expressions" is the `GROUPING()` SQL built below, not a
    # Grouping specification, so `CONTEXT.md`'s *Avoid: Grouping expression*
    # does not reach this line. It is the one use of the term the glossary
    # bans that is not a use of the term the glossary means, and it stands.
    stop("A database connection is required for SQL grouping expressions.")
  }
  dbplyr::sql_glue2(con, "GROUPING({.id var})")
}

grouping_id_sql_expr <- function(vars, con) {
  if (length(vars) == 0L) {
    # A plan with no dimensions reaches this adapter over its `.by` columns
    # alone, and has no `GROUPING()` term for the mask to be built from: the
    # reduction below would have nothing to reduce and would answer `NULL`.
    # The literal is the constant the local path computes for that plan.
    return(dbplyr::sql_glue2(con, "{0L}"))
  }

  terms <- lapply(
    seq_along(vars),
    function(i) {
      grouping_call <- grouping_sql_expr(vars[[i]], con)
      weight <- 2L ^ (length(vars) - i)
      if (weight == 1L) {
        grouping_call
      } else {
        # Not `2`, an integer, on which PostgreSQL's `grouping_id(a, b) / 2L`
        # truncates (#1897), and not `2.0`, dbplyr's rendering of a double,
        # whose decimal digit shows once the mask becomes text (#2126).
        dbplyr::sql(sprintf("%s * %.0f.", grouping_call, weight))
      }
    }
  )

  if (length(terms) == 1L) {
    return(terms[[1L]])
  }
  # dbplyr splices this fragment verbatim into the caller's expression, so the
  # sum carries its own parentheses: unwrapped, `grouping_id() * 10L` binds the
  # multiplication to the last term alone (#1569). A one-column mask is a single
  # `GROUPING()` call and needs none.
  #
  # Read only from the glue string below, which codetools cannot see.
  mask <- Reduce( # nolint: object_usage_linter.
    function(x, y) {
      dbplyr::sql_glue2(con, "{.sql x} + {.sql y}")
    },
    terms
  )
  dbplyr::sql_glue2(con, "({.sql mask})")
}

# Reads the result expression through parentheses and one-expression blocks.
grouping_output_leaf <- function(expr) {
  expr <- unparenthesized_value(expr)
  if (rlang::is_call(expr, "{") && length(expr) == 2L) {
    return(grouping_output_leaf(expr[[2L]]))
  }
  expr
}

# Marks only helper-valued outputs, before dbplyr expands their actual names.
mark_grouping_output_values <- function(original, rewritten, env) {
  if (!is.null(grouping_helper_name(grouping_output_leaf(original)))) {
    return(structure(grouping_output_leaf(rewritten),
                     marginplyr_grouping_output = TRUE))
  }
  if (!is_across_call(original)) return(rewritten)
  parsed <- parse_across_arguments(original)
  if (is.null(parsed$fns)) return(rewritten)
  rewritten_args <- static_call_args(rewritten)
  mark_lambda <- function(original, rewritten) {
    original <- unparenthesized_value(original)
    index <- if (rlang::is_call(original, "~") && length(original) == 2L) {
      1L
    } else if (rlang::is_call(original, "function")) {
      2L
    } else {
      return(rewritten)
    }
    args <- static_call_args(original)
    if (is.null(grouping_helper_name(grouping_output_leaf(args[[index]])))) {
      return(rewritten)
    }
    rewritten_parts <- static_call_args(rewritten)
    rewritten_parts[[index]] <- structure(
      grouping_output_leaf(rewritten_parts[[index]]),
      marginplyr_grouping_output = TRUE
    )
    rebuild_static_call(rewritten, rewritten_parts)
  }
  fns <- unparenthesized_value(parsed$fns)
  rewritten_fns <- unparenthesized_value(rewritten_args[[parsed$fns_index]])
  rewritten_args[[parsed$fns_index]] <- if (
    is_known_function_list_call(fns, env)
  ) {
    rebuild_static_call(rewritten_fns, Map(
      mark_lambda, static_call_args(fns), static_call_args(rewritten_fns)
    ))
  } else {
    mark_lambda(fns, rewritten_fns)
  }
  rebuild_static_call(rewritten, rewritten_args)
}

# Reads helper result provenance after dbplyr expands summary outputs.
grouping_marked_output <- function(expr) {
  isTRUE(attr(expr, "marginplyr_grouping_output"))
}

# Drops helper provenance after partial evaluation, before SQL translation.
strip_grouping_output_markers <- function(expr) {
  attr(expr, "marginplyr_grouping_output") <- NULL
  expr
}
