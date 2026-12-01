#' Build a Grouping specification
#'
#' These constructors describe SQL-style grouping operations for the
#' `.grouping` argument of [summarize_with_margins()] and related verbs.
#' Start with [rollup()] when the report follows a hierarchy such as
#' company to region to store. Use [grouping_sets()] for an exact selection of
#' levels, and [cube()] only when every combination is useful.
#'
#' - [grouping_set()] creates one grouping set. With no columns it represents
#'   the empty set `()`.
#' - [grouping_sets()] forms the union of its arguments.
#' - [rollup()] creates hierarchical prefixes.
#' - [cube()] creates every subset of its dimensions.
#' - [grouping_spec()] forms the Cartesian product of its arguments — every
#'   grouping set of one combined with every grouping set of the next — like
#'   comma-separated SQL `GROUP BY` items.
#'
#' [rollup()] reads its arguments in order, so list levels coarsest first:
#' `rollup(region, store)` gives (region, store), (region), and (). Written
#' the other way round, `rollup(store, region)` gives store totals and no
#' region subtotal.
#'
#' A [grouping_set()] nested directly inside [rollup()] or [cube()] is a
#' composite dimension. Its columns are added or removed together.
#'
#' What each constructor accepts as an argument besides column selections,
#' and what it means with no arguments:
#'
#' | Constructor | Nested specifications | Zero arguments |
#' |---|---|---|
#' | `grouping_set()` | none | the empty set |
#' | `grouping_sets()` | any | error |
#' | `rollup()` / `cube()` | only a non-empty `grouping_set()` | error |
#' | `grouping_spec()` | any | the empty set |
#'
#' [rollup()] and [cube()] also refuse arguments that together select no
#' column.
#'
#' Constructors select existing columns; they do not compute one, so
#' `rollup(format(day, "%Y"))` fails even when `day` exists. Create a derived
#' dimension with [dplyr::mutate()] first, as *Computed grouping columns* in
#' [Get started][computed] shows.
#'
#' Each form expands to these grouping sets. A [rollup()] of n dimensions
#' gives n + 1 sets, a [cube()] gives 2^n, and a [grouping_spec()] the
#' product of its arguments' counts:
#'
#' | Form | Expands to |
#' |---|---|
#' | `rollup(a, b)` | (a, b), (a), () |
#' | `rollup(c(a, b))` | (a, b), (a), (): two dimensions |
#' | `cube(a, b)` | (a, b), (a), (b), () |
#' | `grouping_sets(a, b)` | (a), (b): each argument is one set |
#' | `grouping_sets(c(a, b))` | (a, b) |
#' | `grouping_spec(rollup(a), b)` | (a, b), (b) |
#' | `cube(grouping_set(a, b), c)` | (a, b, c), (a, b), (c), () |
#'
#' Because a [cube()] doubles with each dimension, a Grouping plan holding
#' more than 4,096 grouping sets -- a `cube()` of 13 columns -- is refused
#' unless `options(marginplyr.max_grouping_sets = )` raises the limit;
#' *[Grouping plan size][margin_verbs]* in [margin_verbs] states how the sets
#' are counted and what the limit does not protect against.
#'
#' A [cube()] lists its sets from the most dimensions to the fewest.
#' [inspect_grouping()] lists the sets any specification expands to, in the
#' order `.id` numbers them, and *Choose the grouping operation* in
#' [Get started][operations] works through each form.
#'
#' Combining forms can produce the same grouping set more than once. Every
#' [rollup()] and [cube()] contains the empty set, so
#' `grouping_sets(rollup(a), rollup(b))` contains `()` twice; `rollup(a, a)`
#' gives (a) twice. Column order within a set does not distinguish it, so
#' `grouping_sets(c(a, b), c(b, a))` also repeats one set, while a column
#' written twice within one set counts once: `grouping_set(a, a)` is the
#' single set (a). Margin verbs and [inspect_grouping()] refuse a repeated set
#' unless `.duplicates` says to drop or keep it, naming the set; a column one
#' [rollup()] or [cube()] selects in more than one argument is refused as that
#' instead.
#'
#' A column that belongs in every grouping set, such as a reporting month, is
#' best passed as the Margin verb's `.by`. Written inside [grouping_spec()]
#' it is a Margin dimension instead, as every column `.grouping` selects is, so
#' the plan has no Grand total set and [share_of_total()] and
#' [share_of_parent()] are refused.
#'
#' A resolved Grouping plan can be read back in four ways: `.id`,
#' [inspect_grouping()]`$set_id`, [grouping_bit()], and [grouping_id()].
#' [grouping_bit()] compares them; [Grouping identity][guide] works
#' through the same values with executable examples.
#'
#' [guide]: https://sayuks.github.io/marginplyr/vignettes/grouping_identity.html
#' [computed]: https://sayuks.github.io/marginplyr/vignettes/get_started.html#computed-grouping-columns
#' [operations]: https://sayuks.github.io/marginplyr/vignettes/get_started.html#choose-the-grouping-operation
#'
#' @param ... <[`tidy-select`][dplyr::dplyr_tidy_select]> Column selections
#'   and, where the constructor accepts them, nested Grouping specifications.
#'   The constructor table in Details gives which nested specifications each
#'   constructor accepts and what no arguments mean. Which of the two readings
#'   an argument gets, and what is refused rather than read either way, is
#'   *How an argument is read*.
#'
#' @return A Grouping specification for use in `.grouping`. Its arguments are
#'   stored unevaluated and read when a Margin verb or [inspect_grouping()]
#'   receives data, so one specification can be reused across inputs, and a
#'   misspelled column is reported by that call rather than by the
#'   constructor. Printing it shows the constructor call as written, nested
#'   constructors included; [inspect_grouping()] shows the grouping sets it
#'   expands to for an input.
#'
#' @section How an argument is read:
#' A nested Grouping specification is recognized by how it is written: a
#' call to one of these constructors, or a name bound to a specification.
#' Redundant parentheses are transparent to that reading, because `(` is the
#' identity function: `(s)` is the specification `s` is, and
#' `(rollup(region))` is the call it wraps, however many pairs deep.
#' Any other argument is a column selection, so a call of your own that
#' returns a specification is refused where it is nested even though it is
#' accepted as `.grouping` itself. Assign what it returns to a name and use
#' that name: `s <- my_spec(region)`, then `grouping_sets(s, grade)`. A
#' specification written inside a selection, as in `c(s, grade)`, is a
#' selection containing something it cannot select, and is refused as one —
#' unless the input has a column named `s`, when the selection takes that
#' column, as any selection does with a name the data holds.
#'
#' A recognized constructor call runs once per argument occurrence, in your
#' environment, against the input's columns: a data frame's own columns, or a
#' lazy input's schema. If a lazy input cannot supply its column types safely,
#' a call that needs them is refused before it runs; collect the input and
#' pass the resulting data frame instead.
#'
#' An argument left empty gets neither reading, and is refused naming the
#' constructor and the position: `grouping_sets(, region)` reports that its
#' first argument is empty. A trailing comma is not an empty argument,
#' because R captures no argument for it, so `grouping_sets(region, )` is
#' `grouping_sets(region)`, and passing no arguments at all means what `...`
#' above says it means for each constructor.
#'
#' A name both readings claim is refused rather than guessed. Where the
#' input has a column named `s` and `s` is also bound to a nested Grouping
#' specification the position accepts, the call names both readings and the
#' spelling that settles each: `all_of("s")` selects the column whatever is
#' bound, and `!!s` uses the specification whatever columns the input has.
#' What a position accepts is what decides whether there are two readings,
#' so a colliding name is refused in [grouping_sets()] and [grouping_spec()]
#' whatever specification it is bound to, in [rollup()] and [cube()] only
#' when it is bound to a [grouping_set()], and never in [grouping_set()],
#' which takes no nested Grouping specification at all. A name bound to
#' anything that is not a specification is a column, as it always was.
#'
#' A nested reference back to an ancestor specification is refused as cyclic.
#' When extending a specification, use a different name or inject the previous
#' value: after `s <- grouping_set(region)`, write
#' `s <- grouping_sets(!!s, grouping_set())`. Writing `grouping_sets(s, ...)`
#' under the same name makes `s` refer to the new specification itself.
#' Reusing a specification in independent branches is allowed.
#'
#' A Margin dimension keeps its input column name. Inside a selection,
#' `c(region = region)` and `all_of(c(region = "region"))` both select `region`
#' under its own name. A selection that changes the name, such as
#' `c(area = region)`, is refused. Rename the result with [dplyr::rename()].
#'
#' Constructors take positional arguments, so `rollup(region = region)` and
#' `rollup(area = region)` both raise errors. A call such as
#' `rollup(region, .by = year)` reports `.by` as a named constructor argument.
#' Pass `.by = year` to the Margin verb.
#'
#' data.table exports its own `rollup()` and `cube()`, so attaching it after
#' marginplyr masks these two constructors. A `.grouping` that reaches
#' data.table's function, directly or nested inside another constructor, is
#' refused with an error naming `data.table::rollup()` or
#' `data.table::cube()`. Write `marginplyr::rollup()` and
#' `marginplyr::cube()`, or attach marginplyr after data.table and write
#' `data.table::rollup()` for data.table's own.
#'
#' @family grouping plans and grouping identity
#' @seealso [summarize_with_margins()], [expand_with_margins()],
#'   [nest_with_margins()], and [nest_by_with_margins()], the Margin verbs
#'   that consume a Grouping specification.
#' @export
#' @examples
#' # The operations team needs store, region, and company totals for each
#' # reporting month. Columns in `.by` remain in every grouping set.
#' summarize_with_margins(
#'   .data = retail_sales,
#'   revenue = sum(revenue),
#'   .by = c(year, month),
#'   .grouping = rollup(region, store)
#' )
#'
#' # Finance instead needs a few specific views, including the all-period
#' # grand total represented by an empty grouping set.
#' summarize_with_margins(
#'   .data = retail_sales,
#'   revenue = sum(revenue),
#'   .grouping = grouping_sets(
#'     grouping_set(year, month),
#'     grouping_set(region, product),
#'     grouping_set()
#'   )
#' )
#'
#' # A cube gives merchandising every combination of product and channel.
#' summarize_with_margins(
#'   .data = retail_sales,
#'   revenue = sum(revenue),
#'   .by = c(year, month),
#'   .grouping = cube(product, channel)
#' )
#'
#' # grouping_sets() unions two independent hierarchies. Both rollups contain
#' # the empty set, so duplicate grouping sets are dropped explicitly.
#' independent_totals <- summarize_with_margins(
#'   .data = retail_sales,
#'   revenue = sum(revenue),
#'   .grouping = grouping_sets(
#'     rollup(year, month),
#'     rollup(region, store)
#'   ),
#'   .duplicates = "drop"
#' )
#' # Dropping the duplicate leaves one grand total row.
#' dplyr::filter(independent_totals, year == "Total", region == "Total")
#'
#' # Keeping duplicates intentionally returns the grand total once per
#' # occurrence of the empty set.
#' repeated_grand_totals <- summarize_with_margins(
#'   .data = retail_sales,
#'   revenue = sum(revenue),
#'   .grouping = grouping_sets(
#'     rollup(year, month),
#'     rollup(region, store)
#'   ),
#'   .duplicates = "keep"
#' )
#' dplyr::filter(
#'   repeated_grand_totals,
#'   year == "Total",
#'   region == "Total"
#' )
#'
#' # grouping_spec() takes their Cartesian product instead. Each of the first
#' # rollup's three grouping sets is combined with each of the second's, so
#' # inspect_grouping() reports 3 x 3 = 9 of them, from (year, month, region,
#' # store) down to the grand total.
#' combined_specification <- grouping_spec(
#'   rollup(year, month),
#'   rollup(region, store)
#' )
#' inspect_grouping(
#'   .data = retail_sales,
#'   .grouping = combined_specification
#' )
#' combined_totals <- summarize_with_margins(
#'   .data = retail_sales,
#'   revenue = sum(revenue),
#'   .grouping = combined_specification
#' )
#' # With month and store removed, four of the nine sets remain: year by
#' # region, year, region, and the grand total.
#' dplyr::filter(combined_totals, month == "Total", store == "Total")
#'
#' # A nested grouping_set() is a composite dimension: region and store are
#' # included or removed together. Tidy-select expressions are also accepted.
#' summarize_with_margins(
#'   .data = retail_sales,
#'   revenue = sum(revenue),
#'   .grouping = cube(
#'     grouping_set(region, store),
#'     dplyr::all_of(c("product", "channel"))
#'   )
#' )
#'
#' # A function of your own forwards its caller's columns into a constructor,
#' # here through `...`; `{{ }}` and `all_of()` work the same way.
#' revenue_report <- function(data, ...) {
#'   summarize_with_margins(
#'     data,
#'     revenue = sum(revenue),
#'     .grouping = rollup(...)
#'   )
#' }
#' revenue_report(retail_sales, region, store)
#'
#' # A simulated PostgreSQL table shows the native GROUPING SETS translation
#' # without requiring a database server.
#' postgres_sales <- dbplyr::tbl_lazy(
#'   retail_sales,
#'   con = dbplyr::simulate_postgres()
#' )
#' postgres_sales |>
#'   summarize_with_margins(
#'     revenue = sum(revenue, na.rm = TRUE),
#'     .grouping = grouping_spec(
#'       rollup(year, month),
#'       rollup(region, store)
#'     )
#'   ) |>
#'   dplyr::show_query()
grouping_set <- function(...) {
  args <- capture_grouping_args(...)
  new_grouping_spec("set", args)
}

#' @rdname grouping_set
#' @export
grouping_sets <- function(...) {
  args <- capture_grouping_args(...)
  new_grouping_spec("sets", args)
}

#' @rdname grouping_set
#' @export
rollup <- function(...) {
  args <- capture_grouping_args(...)
  new_grouping_spec("rollup", args)
}

#' @rdname grouping_set
#' @export
cube <- function(...) {
  args <- capture_grouping_args(...)
  new_grouping_spec("cube", args)
}

#' @rdname grouping_set
#' @export
grouping_spec <- function(...) {
  args <- capture_grouping_args(...)
  new_grouping_spec("product", args)
}

# Capture public injection without rewriting authored empty constructor syntax.
# A factory may inspect any argument as language before deciding what to run.
capture_public_grouping <- function(quo, written) {
  if (is_captured_grouping_quosure(written, quo)) {
    return(quo)
  }
  capture <- function(x) rlang::enquo(x)
  env <- rlang::quo_get_env(quo)
  expr <- preserve_grouping_quosures(rlang::quo_get_expr(quo))
  rlang::eval_bare(rlang::call2(capture, expr), env)
}

# Capture tagged arguments without interpreting their values, so preflight can
# report their original names. Untagged arguments retain tidy-eval capture,
# including injections and the omission of a trailing empty argument. Already
# captured quosures retain their own injection boundary. The caller must be
# the constructor itself.
capture_grouping_args <- function(...) {
  written <- as.list(substitute(list(...)))[-1L]
  args <- rlang::enquos0(...)
  if (length(args) == 0L || any(nzchar(rlang::names2(args)))) {
    return(args)
  }
  expressions <- lapply(args, rlang::quo_get_expr)
  captured <- vapply(seq_along(args), function(i) {
    is_captured_grouping_quosure(written[[i]], args[[i]])
  }, logical(1))
  protected <- lapply(expressions, preserve_grouping_quosures)
  if (!any(captured) && identical(expressions, protected)) {
    return(rlang::enquos(
      ..., .ignore_empty = "trailing"
    ))
  }
  capture <- function(...) rlang::enquos(..., .ignore_empty = "none")
  positions <- seq_along(args)
  # Omit the last raw empty argument before splicing can remove a successor.
  if (rlang::is_missing(expressions[[length(args)]])) {
    positions <- positions[-length(positions)]
  }
  args <- lapply(positions, function(i) {
    arg <- args[[i]]
    if (captured[[i]]) {
      return(list(arg))
    }
    rlang::eval_bare(rlang::call2(
      capture, !!!list(protected[[i]])
    ), rlang::quo_get_env(arg))
  })
  rlang::new_quosures(as.list(unlist(args, recursive = FALSE)))
}

# Whether defusal exposed a passed quosure's body. substitute() drops its
# attributes; an ordinary formula keeps its tilde in the captured expression.
is_captured_grouping_quosure <- function(written, captured) {
  !rlang::is_missing(written) && rlang::is_call(written, "~", n = 1L) &&
    !identical(written, rlang::quo_get_expr(captured))
}

# Defuse a non-active binding, retaining its raw syntax and captured scope.
capture_grouping_binding <- function(expr, env) {
  # A time limit is accepted as the fallback: only defusal of a plain binding
  # runs here (`design/architecture.md`, *Exit actions and interrupt
  # suspension*).
  tryCatch(list(
    written = list(rlang::eval_bare(rlang::call2(base::substitute, expr), env)),
    quo = rlang::eval_bare(rlang::call2(rlang::enquo0, expr), env)
  ), error = function(cnd) NULL)
}

# Keep quosures and empty constructor syntax opaque to another injection pass.
preserve_grouping_quosures <- function(expr) {
  # Injection operands execute as written in the caller's environment.
  if (rlang::is_call(expr, "!", n = 1L) &&
        rlang::is_call(expr[[2L]], "!", n = 1L)) {
    return(expr)
  }
  if (rlang::is_missing(expr)) {
    return(rlang::missing_arg())
  }
  if (rlang::is_quosure(expr) ||
        !is.null(static_spelling_name(expr, "grouping_constructor")) &&
          any(vapply(utils::head(static_call_args(expr), -1L),
                     rlang::is_missing, logical(1)))) {
    # Insert the original value without another recursive injection pass.
    value <- function() expr
    return(rlang::call2("!", rlang::call2("!", rlang::call2(value))))
  }
  if (is.call(expr) || is.pairlist(expr)) {
    parts <- lapply(as.list(expr), preserve_grouping_quosures)
    out <- if (is.call(expr)) as.call(parts) else as.pairlist(parts)
    attributes(out) <- attributes(expr)
    return(out)
  }
  expr
}

new_grouping_spec <- function(type, args) {
  structure(
    list(type = type, args = args),
    class = "margin_grouping_spec"
  )
}

#' @exportS3Method
#' @noRd
print.margin_grouping_spec <- function(x, ...) {
  cat(paste0(format(x), "\n"), sep = "")
  invisible(x)
}

# The printed lines: a header naming the kind, then the constructor call.
#' @exportS3Method
#' @noRd
format.margin_grouping_spec <- function(x, ...) {
  # The kind is read through `grouping_spec_kind()`, the reader the two guards
  # that can be handed an unvalidated object share, because this site asks
  # their question of the same field: whether the object can be asked for a
  # kind at all. It is not every object a class can sit on that answers, and
  # reading `$` before establishing that much printed no line at all -- base
  # R's own error from this line instead (#264). #262 fixed the guards and left
  # this site, because a guard has a refusal to reach and a print method has
  # none, so the answer there was not available here.
  #
  # What is printed for an object that cannot be asked is the line an object
  # answering `NULL` already prints: the naming below answers nothing for a
  # kind that is absent, and a read that raised is absent for this line's
  # purposes, whatever raised it but R's time limit. Reporting which of the two
  # it was would be a printed line saying what the object is, and that is the
  # guards' sentence to say -- the same distinction `grouping_spec_kind()`
  # itself declines to draw.
  #
  # Binding the kind is what makes the read one: what is named below is the
  # value the read returned, not the field asked a second time. ADR 0008's
  # amendment for a specification the printer could not read decides that
  # count, and states what reading through a shared function costs.
  kind <- grouping_spec_kind(x)
  c(
    paste0(
      "<marginplyr Grouping specification: ",
      grouping_kind_printed_name(kind),
      ">"
    ),
    grouping_spec_call_lines(x, kind)
  )
}

# The constructor call a specification was written as, as the lines it
# deparses to, or no lines. `kind` is the value the header's read returned.
# Where the lines are written, and why the argument list is read inside a
# catch, are ADR 0008's amendment for a printed specification's call.
grouping_spec_call_lines <- function(x, kind) {
  call <- grouping_spec_call(x, kind)
  if (is.null(call) || length(call) == 1L) {
    return(character())
  }
  rlang::expr_deparse(call)
}

# The constructor call `x` was written as, or `NULL` where no rule names `kind`
# or its argument list cannot be read. `kind` is a value already read from `x`.
grouping_spec_call <- function(x, kind) {
  rule <- find_grouping_kind_rule(kind)
  if (is.null(rule)) {
    return(NULL)
  }
  args <- tryCatch(x$args, error = function(cnd) unless_time_limit(cnd, NULL))
  if (!is.list(args) || !all(vapply(args, rlang::is_quosure, logical(1)))) {
    return(NULL)
  }
  rlang::call2(
    rule$constructor,
    !!!lapply(args, function(arg) {
      inline_grouping_spec_calls(rlang::quo_squash(arg))
    })
  )
}

# `expr` with each specification injected into it as a value replaced by that
# specification's own call, at any depth. rlang deparses such a value as a
# placeholder that names no constructor and does not parse (#1823); one whose
# call cannot be read keeps it. Parts are replaced in place, so the parentheses
# the caller wrote stay where they were.
inline_grouping_spec_calls <- function(expr) {
  if (inherits(expr, "margin_grouping_spec")) {
    call <- grouping_spec_call(expr, grouping_spec_kind(expr))
    if (is.null(call)) {
      return(expr)
    }
    return(call)
  }
  if (!is.call(expr)) {
    return(expr)
  }
  for (index in seq_along(expr)) {
    if (inherits(expr[[index]], "margin_grouping_spec") ||
          is.call(expr[[index]])) {
      expr[[index]] <- inline_grouping_spec_calls(expr[[index]])
    }
  }
  expr
}

# The name a kind prints under, or the empty string where it has none. The
# caller holds a kind some object answered with, or `NULL` where none could be
# read; nothing about it has been established.
#
# The kind stored on a specification is internal, and three of the five are not
# the name of any function a caller can write, so the rules' own constructor
# names them: a new kind names itself correctly here without an edit. The three
# answers are a kind a rule names, a kind that is one name no rule knows and so
# names itself, and a kind that is no name at all. ADR 0008's amendment for a
# kind that is no name decides the last, which falls here as the empty string
# (#268).
#
# Deciding which of the three a kind takes is `grouping_kind_name()`'s, which
# every reader of an unvalidated kind shares. What this site holds afterwards is
# a name or nothing, so the `cat()` below takes a character whichever branch
# answers.
grouping_kind_printed_name <- function(kind) {
  name <- grouping_kind_name(kind)
  if (is.null(name)) {
    return("")
  }
  rule <- find_grouping_kind_rule(name)
  if (is.null(rule)) name else rule$constructor
}
