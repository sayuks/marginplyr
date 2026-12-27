# Drop known internal columns without revalidating local or dtplyr output names.
# Other lazy inputs keep their backend's projection behavior.
drop_margin_columns <- function(data, columns) {
  if (is.data.frame(data) || inherits(data, "dtplyr_step")) {
    removals <- stats::setNames(rep(list(NULL), length(columns)), columns)
    return(dplyr::mutate(data, !!!removals))
  }
  dplyr::select(data, -dplyr::all_of(columns))
}

# Recognize names that selection rejects or R reads as dot arguments.
margin_dot_dot_names <- function(names) {
  grepl("^\\.\\.\\.$|^\\.\\.[[:space:]]*[+-]?[0-9]+$", names)
}

# Whether a symbol spells a positive numbered-dots reference in R. Capture
# decides whether that argument is present; this reads no value.
is_numbered_dot_reference <- function(expr) {
  rlang::is_symbol(expr) &&
    grepl("^\\.\\.[[:space:]]*\\+?0*[1-9][0-9]*$", rlang::as_string(expr))
}

# Evaluate a local operation under safe names for dot-dot columns it reads
# and any additional names the caller identifies as unsafe for its operation.
# Other columns keep their names; any retained aliases are restored afterwards.
# The caller reserves names its transform creates. Lazy inputs retain their
# backend's own name handling.
with_margin_column_aliases <- function(data, read, transform,
                                       reserved = character(),
                                       unsafe = character()) {
  special <- if (is.data.frame(data)) {
    read[margin_dot_dot_names(read) | read %in% unsafe]
  } else {
    character()
  }
  if (length(special) == 0L) {
    return(transform(data, function(name) name))
  }
  aliases <- stats::setNames(new_margin_internal_names(
    length(special), c(names(data), read, reserved),
    prefix = "..marginplyr_column_"
  ), special)
  rename <- function(data, from, to) {
    names <- names(data)
    hit <- match(names, from)
    names[!is.na(hit)] <- to[hit[!is.na(hit)]]
    if (!inherits(data, "sf")) {
      return(rlang::set_names(data, names))
    }
    # A renamed sf frame is rebuilt, so its active geometry and relations
    # follow the new names (#1939).
    margin_sf_column_step(
      data, function(frame) rlang::set_names(frame, names),
      rlang::set_names(to, from)[intersect(from, names(data))]
    )
  }
  data <- rename(data, names(aliases), unname(aliases))
  result <- transform(data, function(name) {
    if (name %in% special) unname(aliases[[name]]) else name
  })
  rename(result, unname(aliases), names(aliases))
}

# Prepare local subclasses for operations on columns through dplyr's tibble
# conversion. Bare data frames and lazy inputs retain their existing shape.
margin_column_source <- function(data) {
  if (!is.data.frame(data) || length(class(data)) == 1L) {
    return(data)
  }
  dplyr::as_tibble(data, .name_repair = "minimal")
}

# Remove the groups of a frame the caller wrote no `ungroup()` for. sf's
# `ungroup()` method rebuilds the frame through `st_as_sf()`, which resets its
# relations even when there are no groups to remove, so an sf frame without
# groups is returned as it is (ADR 0044, #1955). Every other frame takes
# `ungroup()`, which `duckplyr-input.R` relies on for a duckplyr frame.
margin_ungroup <- function(data) {
  if (inherits(data, "sf") && length(dplyr::group_vars(data)) == 0L) {
    return(data)
  }
  dplyr::ungroup(data)
}

# A grouped Arrow Table or RecordBatch as a new handle on the same data, and
# every other input as it is. An Arrow verb such as `select()` removes the
# groups of the handle it is given in place (#2115).
separate_arrow_groups <- function(data) {
  if (!inherits(data, "ArrowTabular") ||
        length(dplyr::group_vars(data)) == 0L) {
    return(data)
  }
  data$ReplaceSchemaMetadata(data$metadata)
}

# Whether `data` is an sf frame with more than one geometry (`sfc`) column,
# whose sets `bind_margin_branches()` binds as column frames (ADR 0044, #1924).
margin_has_several_geometries <- function(data) {
  inherits(data, "sf") &&
    sum(vapply(data, inherits, logical(1), "sfc")) > 1L
}

# A step that only renames, subsets or reorders an sf result's columns, or
# orders its rows, for the package's own bookkeeping (ADR 0044, *an sf
# result's bookkeeping runs on the column frame*). `step` receives the
# result's columns as a plain frame of the same backing and returns that frame
# with the new names; `renamed` names each column it renamed by its old name.
# The sf result is rebuilt once by `margin_sf_reconstruct()`, whose crs and
# precision it keeps, in the column order the step returned, and each retained
# column keeps its attribute-geometry relation. The caller passes a `step`
# that keeps the active geometry column.
margin_sf_column_step <- function(data, step, renamed = character()) {
  new_name <- function(name) {
    hit <- match(name, names(renamed))
    ifelse(is.na(hit), name, unname(renamed)[hit])
  }
  frame <- data
  class(frame) <- setdiff(class(frame), "sf")
  agr <- sf::st_agr(data)
  attr(frame, "sf_column") <- NULL
  attr(frame, "agr") <- NULL
  frame <- step(frame)
  template <- frame
  attr(template, "sf_column") <- new_name(attr(data, "sf_column"))
  class(template) <- class(data)
  result <- margin_sf_reconstruct(frame, template, keep_order = TRUE)
  # Each result column's relation is read from the column it came from, so a
  # column renamed onto a name the step dropped does not take the dropped one's.
  source <- names(result)
  hit <- match(source, unname(renamed))
  source[!is.na(hit)] <- names(renamed)[hit[!is.na(hit)]]
  kept <- source %in% names(agr)
  if (any(kept)) {
    sf::st_agr(result)[names(result)[kept]] <- agr[source[kept]]
  }
  result
}

# Rebuild the sf frame `template` describes from `data`, as
# `dplyr::dplyr_reconstruct()` does through sf's method. `data` holds the
# active geometry column `template` names. That method's tibble conversion
# refuses a name of the form `...` or `..j` (ADR 0044, #1939), so a frame
# holding one, or a rebuild with `keep_order = TRUE`, takes the same steps
# without that check. Those keep the `sfc` columns where they stand, where
# that method puts them last on a data-frame backing.
margin_sf_reconstruct <- function(data, template, keep_order = FALSE) {
  if (!keep_order && !any(margin_dot_dot_names(names(data)))) {
    return(dplyr::dplyr_reconstruct(data, template))
  }
  data <- vctrs::new_data_frame(
    data, row.names = .row_names_info(data, type = 0L)
  )
  if (inherits(template, "tbl_df")) {
    data <- dplyr::as_tibble(data, .name_repair = "minimal")
  }
  sf::st_as_sf(
    data, sf_column_name = attr(template, "sf_column"),
    crs = sf::st_crs(template), precision = sf::st_precision(template),
    sfc_last = FALSE
  )
}

# Move known Margin columns to the front of an ungrouped result. Relocation
# keeps selected local subclass columns in place. An sf result reorders its
# column frame (ADR 0044, #1950). Selection validates dot-dot output names, so
# other local inputs with those use output aliases, and Arrow uses relocation
# when such names occur. dtplyr projects safe aliases before restoring its
# public names.
reorder_margin_columns <- function(data, leading) {
  if (inherits(data, "dtplyr_step") &&
        any(margin_dot_dot_names(margin_col_names(data)))) {
    return(margin_safe_column_reads(
      data, margin_col_names(data), function(source, safe_name) {
        columns <- vapply(leading, safe_name, character(1), USE.NAMES = FALSE)
        dplyr::select(source, dplyr::all_of(columns), dplyr::everything())
      }
    ))
  }
  if (inherits(data, "arrow_dplyr_query") &&
        any(margin_dot_dot_names(margin_col_names(data)))) {
    # Arrow's relocate method captures its selection before tidy evaluation.
    return(do.call(dplyr::relocate, list(data, leading)))
  }
  if (!is.data.frame(data)) {
    return(dplyr::select(data, dplyr::all_of(leading), dplyr::everything()))
  }
  if (inherits(data, "sf")) {
    return(margin_sf_column_step(data, function(frame) {
      frame[unique(c(leading, names(frame)))]
    }))
  }
  if (!any(margin_dot_dot_names(margin_col_names(data)))) {
    return(dplyr::relocate(data, dplyr::all_of(leading)))
  }
  # An alias round-trip must not leave retained subclass metadata naming the
  # aliases after the ordinary column names have been restored.
  data <- margin_column_source(data)
  columns <- unique(c(leading, margin_col_names(data)))
  aliases <- stats::setNames(columns, seq_along(columns))
  result <- dplyr::select(data, dplyr::all_of(aliases))
  rlang::set_names(result, columns)
}

# rlang soft-deprecated unquoting inside the `.data` pronoun, and signals a
# lifecycle condition when `expr()` sees it — twice per Margin operation, into
# whatever condition handler the caller has installed. Building the call
# directly produces the identical expression, `.data[["name"]]`, without the
# signal. The name must stay a literal: a bare symbol would be resolved
# against the data mask when the generated expression runs.
margin_column_pronoun <- function(name) {
  # An invariant, not a Package condition (ADR-0015): every call site passes a
  # column name it already holds as a string, so no rewrite of a public call
  # reaches this. A symbol arriving here would build the mask-resolving
  # reference the comment above warns about, silently.
  stopifnot(is.character(name), length(name) == 1L, !is.na(name))
  rlang::call2("[[", rlang::sym(".data"), name)
}

# Evaluate a generated expression under names safe for R dot arguments,
# data.table special variables and dtplyr's logical constants. `read` names
# source and output columns. `transform` receives their temporary names and
# returns a result; `reserved` keeps its output names out of the alias set.
# An output target in `read` can be absent from `.data`, so aliases avoid
# `read` as well as the current columns.
margin_safe_column_reads <- function(.data, read, transform,
                                     reserved = character()) {
  if (is.data.frame(.data)) {
    return(with_margin_column_aliases(.data, read, transform, reserved))
  }
  if (!inherits(.data, "dtplyr_step")) {
    return(transform(.data, function(name) name))
  }
  # dtplyr translates the bare symbols `T` and `F` to logical constants rather
  # than reading columns of those names.
  special <- read[
    margin_dot_dot_names(read) |
      read %in% c(".", ".N", ".I", ".SD", ".SDall", ".GRP", ".NGRP", ".BY",
                  ".ROW", ".xSD", ".iSD", "T", "F")
  ]
  if (length(special) == 0L) {
    return(transform(.data, function(name) name))
  }
  data_vars <- margin_col_names(.data)
  aliases <- new_margin_internal_names(
    length(special),
    used_names = c(data_vars, read, reserved),
    prefix = "..marginplyr_dtplyr_column_"
  )
  names(aliases) <- special
  # An omitted summary dimension can be an output target absent from the input.
  present <- intersect(special, data_vars)
  # `step_setnames()` preserves dot-dot outputs that tidyselect refuses.
  rename_columns <- utils::getFromNamespace("step_setnames", "dtplyr")
  renamed <- rename_columns(
    .data, present, unname(aliases[present]),
    in_place = TRUE, rename_groups = TRUE
  )
  safe_name <- function(name) {
    if (name %in% special) unname(aliases[[name]]) else name
  }
  result <- transform(renamed, safe_name)
  retained <- aliases[aliases %in% margin_col_names(result)]
  rename_columns(
    result, unname(retained), names(retained),
    in_place = TRUE, rename_groups = TRUE
  )
}

# How an internal function is spelled as the head of an expression a backend
# defers: the head of `deferred_private_call()` for this namespace.
marginplyr_private_call <- function(name) {
  deferred_private_call("marginplyr", name)[[1L]]
}

# Return the evaluation environment after staging a call around a summary.
# A literal captured in the empty environment has no names to resolve, but the
# staged namespace operator needs base. Other expressions keep their capture.
wrapped_summary_env <- function(quo) {
  env <- rlang::quo_get_env(quo)
  if (identical(env, rlang::empty_env()) &&
        !is.language(rlang::quo_get_expr(quo))) {
    return(rlang::base_env())
  }
  env
}

assert_logical_scalar <- function(x) {
  # Read only from the cli template below, which codetools cannot see.
  nm <- deparse(substitute(x)) # nolint: object_usage_linter.
  if (!(isTRUE(x) || isFALSE(x))) {
    abort_marginplyr(paste0(
      "{.arg {nm}} must be a logical scalar ",
      "({.code TRUE} or {.code FALSE})."
    ))
  }
}

# NA_character_ is allowed
assert_string_scalar <- function(x) {
  # Read only from the cli template below, which codetools cannot see.
  nm <- deparse(substitute(x)) # nolint: object_usage_linter.
  if (!(is.character(x) && length(x) == 1)) {
    abort_marginplyr("{.arg {nm}} must be a character vector of length 1.")
  }
}

# The classes stay in the line that offers them, and that is ADR 0023's
# condition 2 read as the element count it is: the vector is this function's own
# constant, so the caller decides neither how many entries arrive nor how long
# they render. A bullet is what stands between a *caller's* vector and a very
# long line, and there is no caller's vector here.
#
# `{.code}` rather than `{.cls}` for the same reason `assert_margin_input()`
# below uses `{.cls}`: that one names the class an object has, and cli renders
# a vector under `{.cls}` as one object's class chain --
# `<data.frame/dtplyr_step>` -- which is not what a list of alternatives means.
# ADR 0023's fourth amendment records the measurement and puts both spellings
# in the style table.
#
# `{.or}` is the join, which is the other half of what a list of alternatives
# is: `must be one of` asks the reader to pick one, so the serial `and` cli
# joins a vector with by default would read as a conjunction. This is the same
# call `match_margin_choice()` makes about an option vocabulary, and the
# `toString()` comma both replace was neutral between the two readings.
#
# `expand_with_margins()` is not named beside `dplyr::collect()`, under the
# rule ADR 0012's second amendment states. It takes the same Grouping
# specification and stays lazy, but it returns rows rather than the list column
# this call asked for. A `RecordBatchReader` that reaches this refusal remains
# on the nesting path rather than the reusable-input or inspection path.
assert_nest_possible <- function(x) {
  # Read only from the cli template below, which codetools cannot see.
  nm <- deparse(substitute(x)) # nolint: object_usage_linter.
  valid_classes <- c("data.frame", "dtplyr_step")
  if (!inherits(x, valid_classes)) {
    abort_marginplyr(c(
      paste0(
        "{.arg {nm}} must be one of the following classes, which can be ",
        "nested: {.or {.code {valid_classes}}}."
      ),
      i = "Collect it with {.fun dplyr::collect} first.",
      i = paste0(
        "Collection changes the default of {.arg .check_margin_label} from ",
        "{.code FALSE} to {.code TRUE}; set it explicitly when ",
        "re-running this call."
      )
    ))
  }
}

# Whether dplyr's S3 generic `generic` has a method for one of `x`'s classes,
# either registered or defined where dispatch from dplyr's namespace finds it.
# dplyr registers no default for the generics this is asked about, so `FALSE`
# means the generic cannot dispatch on `x`.
dispatches_dplyr_generic <- function(x, generic) {
  # `getS3method()` finds the registration table through the generic's
  # environment, so a generic rebound in dplyr's namespace, as
  # `testthat::local_mocked_bindings()` does, hides every registered method.
  # dplyr's own table holds the registrations either way.
  registered <- get(".__S3MethodsTable__.", envir = asNamespace("dplyr"))
  any(vapply(
    class(x),
    function(cls) {
      if (exists(paste(generic, cls, sep = "."), envir = registered,
                 inherits = FALSE)) {
        return(TRUE)
      }
      # A method defined but never registered, such as one in the global
      # environment, is in no table. `envir` names the namespace that owns the
      # generic. The default is the caller's frame, where the generic is not
      # visible from inside this package, so every class would look
      # unsupported.
      !is.null(utils::getS3method(
        generic, cls, optional = TRUE, envir = asNamespace("dplyr")
      ))
    },
    logical(1L)
  ))
}

# Admission is duck-typed rather than a class whitelist: marginplyr supports
# any input the dplyr verbs it calls can handle, and a whitelist would reject
# a backend that works. `group_vars()` is the first dplyr generic every Margin
# operation reaches, so an input without a method for it cannot proceed, and
# saying so here keeps the diagnostic in the caller's terms instead of
# surfacing "no applicable method for 'group_vars'".
#
# Admissibility is decided by looking for a method rather than by calling the
# generic and catching whatever comes back. A backend's `group_vars()` can
# fail for its own reasons, and catching every error would report that failure
# as the caller having supplied the wrong kind of object.
assert_margin_input <- function(x) {
  # Read only from the cli template below, which codetools cannot see.
  nm <- deparse(substitute(x)) # nolint: object_usage_linter.
  if (dispatches_dplyr_generic(x, "group_vars")) {
    return(invisible(NULL))
  }

  # Separate calls rather than one clause an `if` chooses between and
  # splice, because the structural gate reads `abort_marginplyr()`'s own
  # argument and refuses a computed template. What the branch picks is a whole
  # element, which is what ADR 0023's third amendment admits; the cost is the
  # refusal and the remedy, written out in each arm.
  #
  # `NULL` is a spelling the caller typed, so it is `{.code}`; the other arms
  # name the class the object supplied actually has, which is `{.cls}` --
  # rendering the `<matrix>` this refusal has always shown, and the reason the
  # style table has that row at all (ADR 0023's fourth amendment).
  if (is.null(x)) {
    abort_marginplyr(c(
      paste0(
        "{.arg {nm}} must be a data frame or a lazy table that supports ",
        "dplyr verbs."
      ),
      i = "{.code NULL} was supplied.",
      i = paste0(
        "Convert it to a data frame or a lazy table that supports dplyr ",
        "verbs first."
      )
    ))
  }
  # A specification here is the arguments written in the wrong order, which
  # no conversion answers.
  if (inherits(x, "margin_grouping_spec")) {
    abort_marginplyr(c(
      paste0(
        "{.arg {nm}} must be a data frame or a lazy table that supports ",
        "dplyr verbs."
      ),
      i = "A {.cls {class(x)[[1L]]}} was supplied.",
      i = paste0(
        "Pass the data first and the Grouping specification as ",
        "{.arg .grouping}."
      )
    ))
  }
  abort_marginplyr(c(
    paste0(
      "{.arg {nm}} must be a data frame or a lazy table that supports ",
      "dplyr verbs."
    ),
    i = "A {.cls {class(x)[[1L]]}} was supplied.",
    i = paste0(
      "Convert it to a data frame or a lazy table that supports dplyr verbs ",
      "first."
    )
  ))
}

# A Margin operation needs every grouping-set branch to start from the same
# reusable input. A direct reader and an Arrow query whose source graph contains
# one both fail that precondition; ADR 0012 records the refusal and its remedy.
assert_reusable_margin_input <- function(x) {
  # Read only from the cli template below, which codetools cannot see.
  nm <- deparse(substitute(x)) # nolint: object_usage_linter.
  if (arrow_input_has_source(x, "RecordBatchReader")) {
    abort_marginplyr(c(
      paste0(
        "{.arg {nm}} must not be or depend on a ",
        "{.cls RecordBatchReader}."
      ),
      i = "Materialize it with {.fun arrow::as_arrow_table} first."
    ))
  }
}

# The name and namespace a static analysis reads from a call, and `NULL` when
# there is none to read. Anything that is not a call answers `NULL` too, so a
# site may ask without a guard of its own; the sites that keep one keep it for
# a read it makes beside this, such as walking `as.list(expr)[-1L]`.
#
# `rlang::call_name()` and `rlang::call_ns()` do not answer a formula as the
# call to `~` that it is: both unwrap a one-sided formula to its right-hand
# side. When that side is a bare symbol they raise "`call` must be a defused
# call, not a symbol" -- an untyped condition of the class ADR-0015
# separates -- and when it is not they answer a different call, so
# `~ .data$share` reads as a `$` call and the analysis enters a branch written
# for another shape, carrying the formula as the expression that branch then
# reads `[[2L]]` of (#163). `rlang::call_args()` unwraps the same way, which is
# how a formula reached the direct-share path and was computed as the share it
# is not -- measured on 5f078ea, and the one shape of this whose misread
# raises nothing.
#
# Every analysis that reads a name recognizes a call by that name, none of them
# recognizes `~`, and each already has an answer for a name it does not know:
# walk the call's parts, or report the shape as one it does not handle. A
# formula is therefore a call with no name, and the analysis treats it as the
# `~` call it is rather than as its right-hand side.
#
# An injected quosure is a call to `~` as well, and gets the same answer for a
# stronger reason. Every site reads operands from the node it has just named --
# `expr[[2L]]`, `as.list(expr)[-1L]`, `length(expr)` -- and a quosure answers
# none of those as the call it carries: `rlang::quo(.data$share)[[2L]]` is
# `.data$share` rather than `.data`, and warns that subsetting a quosure is
# deprecated, while `length()` of any quosure is 2. Naming a quosure for the
# call inside it would split the name from the operands, which is the defect
# this removes rather than a fix for it. Falling through costs nothing:
# `as.list()` of a quosure yields the expression it carries, so a walk reaches
# that expression as a part and analyses it there, where the operands are its
# own.
#
# A call `static_head_facts()` reads is answered from its head alone, with what
# `rlang::call_name()` and `rlang::call_ns()` answer for it. The other shapes
# go through `nameable_call()`.
static_call_name <- function(expr) {
  facts <- static_head_facts(expr)
  if (!is.null(facts)) {
    return(facts$name)
  }
  named <- nameable_call(expr)
  if (is.null(named)) {
    return(NULL)
  }
  if (has_plain_symbol_head(named)) {
    if (identical(named[[1L]], quote(`::`)) ||
          identical(named[[1L]], quote(`:::`))) {
      return(NULL)
    }
    return(rlang::as_string(named[[1L]]))
  }
  rlang::call_name(named)
}

static_call_ns <- function(expr) {
  facts <- static_head_facts(expr)
  if (!is.null(facts)) {
    if (is.null(facts$name) || is.symbol(expr[[1L]])) {
      return(NULL)
    }
    owner <- static_symbol_facts(expr[[1L]][[2L]])
    if (!is.null(owner)) {
      return(owner$name)
    }
  }
  named <- nameable_call(expr)
  if (is.null(named) || has_plain_symbol_head(named)) {
    return(NULL)
  }
  rlang::call_ns(named)
}

# `named` is what `nameable_call()` answered, and not `NULL`. A call headed by
# `~`, which `nameable_call()` hands back for `(`~`)(x)`, and a call carrying a
# class, whose `[[` may be a method, are left to rlang.
has_plain_symbol_head <- function(named) {
  !is.object(named) && is.symbol(named[[1L]]) &&
    !identical(named[[1L]], quote(`~`))
}

# What a call's head alone decides, for the heads nearly every node has: a
# symbol `static_symbol_facts()` reads, `pkg::name` over two symbols, a function
# object, or another call that spells no name, in parentheses or not. `NULL` for
# anything else, which leaves the answer to the readers below.
#
# `name` is the name `static_call_name()` answers. `whole` says that
# `language_capture_formal()` lists no formal of that name and that it is in no
# family of independent data-mask operations or data pipes. `ordinary` says also
# that `is_reflective_evaluation()` does not list it and that it is not
# `function`. A head spelling no name is both. `families` are the
# static-spelling families that may list the name: every family deriving its
# names is among them, since those are not read here.
static_head_facts <- function(expr) {
  if (!is.call(expr) || is.object(expr)) {
    return(NULL)
  }
  if (is.symbol(expr[[1L]])) {
    name <- as.character(expr[[1L]])
    facts <- if (nzchar(name)) static_name_facts[[name]]
    return(if (is.null(facts)) static_symbol_facts(expr[[1L]]) else facts)
  }
  if (is.function(expr[[1L]])) {
    return(nameless_head_facts)
  }
  if (!is.call(expr[[1L]])) {
    return(NULL)
  }
  head <- expr[[1L]]
  if (may_be_parenthesized(head) || identical(head[[1L]], quote(`~`))) {
    return(if (wraps_ordinary_call(head)) nameless_head_facts)
  }
  if (!identical(head[[1L]], quote(`::`)) &&
        !identical(head[[1L]], quote(`:::`))) {
    return(nameless_head_facts)
  }
  if (length(head) == 3L && is.symbol(head[[2L]]) && is.symbol(head[[3L]])) {
    static_symbol_facts(head[[3L]])
  }
}

# Whether `head` is one unqualified pair of parentheses around a call that is
# neither a name nor another pair, as `(function(x) x)(y)` writes it.
wraps_ordinary_call <- function(head) {
  !is.object(head) && identical(head[[1L]], quote(`(`)) &&
    length(head) == 2L && is.call(head[[2L]]) && !is.object(head[[2L]]) &&
    is.symbol(head[[2L]][[1L]]) &&
    !is.null(static_symbol_facts(head[[2L]][[1L]]))
}

nameless_head_facts <- list(name = NULL, ordinary = TRUE, whole = TRUE)

# The facts of each spelling a head has been read as, kept for the session: a
# spelling's facts depend on nothing but this package's own tables.
static_name_facts <- new.env(parent = emptyenv())

# `static_head_facts()` for one symbol. `NULL` for the empty argument, for the
# operators the readers below take apart, and for a spelling that is not
# printable ASCII or holds the `<U+` escape `expr_var_names()` describes, which
# `rlang::as_string()` could answer differently from `as.character()`.
static_symbol_facts <- function(symbol) {
  name <- as.character(symbol)
  if (!nzchar(name)) {
    return(NULL)
  }
  facts <- static_name_facts[[name]]
  if (!is.null(facts)) {
    return(facts)
  }
  if (name %in% c("(", "~", "::", ":::") || grepl("[^ -~]|<U\\+", name)) {
    return(NULL)
  }
  derived <- derived_spelling_families()
  written <- setdiff(static_spelling_families(), derived)
  families <- written[vapply(written, function(family) {
    name %in% static_spelling_names(family)
  }, logical(1))]
  masks <- c(independent_mask_families, "data_pipe")
  whole <- is.null(language_capture_formal(name)) && !any(masks %in% families)
  facts <- list(
    name = name,
    families = c(families, derived),
    ordinary = whole && !is_reflective_evaluation(name) &&
      !identical(name, "function"),
    whole = whole
  )
  static_name_facts[[name]] <- facts
  facts
}

# Whether `is_redundant_parens()` could accept a call, read from its head: `(`,
# qualified or not, or a class that leaves the question to rlang.
may_be_parenthesized <- function(expr) {
  if (!is.call(expr)) {
    return(FALSE)
  }
  # Before the head is read, since a quosure warns when it is subset.
  if (is.object(expr)) {
    return(TRUE)
  }
  if (is.symbol(expr[[1L]])) {
    return(identical(expr[[1L]], quote(`(`)))
  }
  is.call(expr[[1L]]) && length(expr[[1L]]) == 3L &&
    identical(expr[[1L]][[3L]], quote(`(`))
}

# Whether `rlang::call_name()` and `rlang::call_ns()` may be asked about this
# node at all: it is a call, and not a call to `~`. It does not promise a name
# -- a call whose head is itself a call has none, and both answer `NULL` for
# it, which every site is already written to handle since #100 made the name
# read NULL-safe.
is_nameable_call <- function(expr) {
  is.call(expr) && !rlang::is_call(expr, "~")
}

# The node a name is read from: this call with its redundant parentheses
# removed, and `NULL` where there is no name to read. Where the parentheses were
# around the head, the node is rebuilt without them. The rebuilt node is used
# for naming alone, never handed back to a rewrite, so the head a walk puts
# back is still the head the caller wrote.
#
# The shape test comes before anything is bound to a local, which is the rule
# `static_call_args()` states, applied to the two readers every walk asks first.
# `expr` here is a call part like any other, so it can be R's empty argument,
# and `is.call()` answers that as `FALSE` while
# `expr <- ...` would bind the missing marker and raise `missingArgError` on the
# next read of it (#168, #174).
#
# A call `is_nameable_call()` accepts whose head is a symbol other than `(`
# has no parentheses for the readers below to remove, around itself or around
# its head, and is its own answer. That is nearly every node a walk asks about.
# A call carrying a class and a constructed call whose head is R's empty
# argument are left to the readers below.
nameable_call <- function(expr) {
  if (!is_nameable_call(expr)) {
    return(NULL)
  }
  if (!is.object(expr) && is.symbol(expr[[1L]]) &&
        !identical(expr[[1L]], quote(`(`)) && !rlang::is_missing(expr[[1L]])) {
    return(expr)
  }
  unwrapped <- unparenthesized_call(expr)
  head <- static_call_head(unwrapped)
  spelled <- unparenthesized_name(head)
  if (identical(spelled, head)) {
    return(unwrapped)
  }
  rlang::call2(spelled, !!!static_call_args(unwrapped))
}

# The three readers below read through redundant parentheses, so
# `(grouping_id)(region)`, `(grouping_id(region))`, and `grouping_id(region)`
# reach every analysis in the package as one call. ADR 0019's *redundant
# parentheses are read through, in one place* is authoritative for that
# reading and for where it stops.
#
# Everything a pair of parentheses wraps, however many pairs deep. This is the
# reading for a position holding a value -- a `.fns` argument, a name given to
# `get()` -- where `(x)` is the value of `x` and nothing else.
#
# It stops at R's empty argument rather than unwrapping to it, so that nothing
# below can bind the missing marker to a local: the first read of such a local
# raises base R's untyped `missingArgError`, naming this frame's variable rather
# than anything the caller wrote (#168, #174). A constructed `(` call holding
# one wraps no value to read, which is the answer stopping gives.
# A namespace filter limits which pairs this reader peels.
unparenthesized_value <- function(expr, ns = NULL) {
  while (is_redundant_parens(expr, ns) && !rlang::is_missing(expr[[2L]])) {
    expr <- expr[[2L]]
  }
  expr
}

# The name a head or a function reference spells, unwrapped only down to a
# name. ADR 0019's *redundant parentheses are read through, in one place*
# names that boundary; this is the reader it stops at.
#
# The early return is the other half of the missing-marker rule above. This is
# asked of an argument a caller may have left empty -- an `across()` `.fns` is
# one -- and an argument that is not a pair of parentheses is given straight
# back rather than reaching the local below.
unparenthesized_name <- function(expr) {
  if (!is_redundant_parens(expr)) {
    return(expr)
  }
  spelled <- unparenthesized_value(expr)
  if (is_name_part(spelled) || rlang::is_call(spelled, c("::", ":::"))) {
    return(spelled)
  }
  expr
}

# The call a node is, through parentheses wrapped around the whole of it. A
# pair wrapping anything but a call is kept: `(share)` wraps a bare symbol, and
# that symbol is a genuine data-mask read which the walks report by descending
# into the `(` call as they descend into any other, so unwrapping it would hand
# a walk a symbol where it has just tested for a call.
#
# `is_nameable_call()` rather than `rlang::is_call()` is what keeps an injected
# quosure or formula wrapped. Both are calls to `~` carrying an environment and
# a class, and a node reached through this is the node `rebuild_static_call()`
# rebuilds around -- from the outer `(` call's attributes, which are none. That
# is the identity loss #165 removed, arriving one pair of parentheses later.
unparenthesized_call <- function(expr) {
  if (!is_redundant_parens(expr)) {
    return(expr)
  }
  spelled <- unparenthesized_value(expr)
  if (is_nameable_call(spelled)) {
    return(spelled)
  }
  expr
}

# A pair of parentheses R evaluates as itself: the call `(` really is, holding
# the one argument the parser gives it. A constructed call to `(` holding any
# other number is not a pair a reader may drop.
# The optional filter uses the namespace matching rules of `rlang::is_call()`.
# An empty string matches only an unqualified pair.
is_redundant_parens <- function(expr, ns = NULL) {
  may_be_parenthesized(expr) && length(expr) == 2L &&
    rlang::is_call(expr, "(", ns = ns)
}

# Whether unwrapping answers a different node, which is what a reader that
# restarts on what the parentheses wrap has to know before it restarts. Asked
# here rather than compared at each site so that every reader that restarts
# shares one test, and so that none of them binds the answer to a local: a call
# part may be R's empty argument, and `unparenthesized_value()` stops at one
# rather than answering it.
is_parenthesized <- function(expr) {
  may_be_parenthesized(expr) && !identical(unparenthesized_value(expr), expr)
}

# Whether a pair of parentheses wraps R's empty argument. This is the question
# `unparenthesized_value()` stopping cannot be read as an answer to: it stops
# both at a pair holding the empty argument and at everything that is not a
# pair, and a reader that has to tell an empty argument from an expression
# needs those apart. Asked of what that function answered, so however many
# pairs a caller wrapped, one is what arrives here (#261).
wraps_empty_argument <- function(expr) {
  is_redundant_parens(expr) && rlang::is_missing(expr[[2L]])
}

# Whether a caller left this argument empty, in either spelling R gives them:
# the empty argument itself, or the same argument inside redundant
# parentheses. The second is read through for the reason every other reading
# reads through a pair (#178, #259, ADR 0019) -- `(` is the identity function,
# so a pair wrapping the empty argument wraps nothing to read either. Only an
# injection or a constructed call spells it, since the parser rejects
# `f((), x)`.
#
# Check each injected quosure before reading its expression: parentheses can
# enclose a quosure whose payload is itself empty. Each nonempty quosure keeps
# its own environment for the reader that later evaluates it.
is_empty_argument <- function(quo) {
  repeat {
    if (rlang::quo_is_missing(quo)) {
      return(TRUE)
    }
    expr <- unparenthesized_value(rlang::quo_get_expr(quo))
    if (wraps_empty_argument(expr)) {
      return(TRUE)
    }
    if (!rlang::is_quosure(expr)) {
      return(FALSE)
    }
    quo <- expr
  }
}

# The head and the arguments of a call a walk descends into, and the node
# rebuilt around rewritten arguments. `static_call_name()` above answers what a
# walk asks of a node it does not descend into; these three are what it asks of
# one it does.
#
# All three read through the parentheses the name read reads through, so a node
# has one name and one set of operands rather than a name taken from
# `(f(x))`'s content and operands taken from its wrapper. That split is the
# defect the quosure paragraph below describes, and it is the same defect
# whichever node the two readings disagree about.
#
# All three exist for the same node the name read exists for. A quosure is a
# call to `~`, so a walk descends into it, and the spellings a walk reaches for
# -- `expr[[1L]]`, `as.list(expr)[-1L]` -- are the two rlang soft-deprecated on
# a quosure in 0.4.0. Walking one therefore signals a lifecycle condition into
# whatever handler the caller has installed, which is the class of signal
# `margin_column_pronoun()` above exists to avoid producing. `as.list()` is the
# subtler half: it keeps the quosure's class on the list it returns, so it is
# the `[-1L]` after it that dispatches to rlang's deprecated method (#165).
#
# The rebuild is the half that changed an answer rather than only a signal.
# `rlang::call2()` and `as.call()` build a plain call, so the environment and
# the class a quosure carries were dropped and dplyr was handed a one-sided
# formula where the caller injected a quosure: `sum(!!rlang::quo(dplyr::n()))`
# reached the summary as `sum(~dplyr::n())` and `sum()` was given a language
# object. A formula object a caller injects loses the same two attributes, and
# nothing tests for it -- `rlang::is_formula()` reads the call's shape rather
# than its class -- so a lambda came out resolving against whatever mask it
# landed in rather than where it was written. Carrying the attributes across
# covers both, and covers a plain call for free, which has none.
#
# A `~` written in source is untouched by any of this: the verb captures it
# unevaluated, so the node is a bare call with no attributes to lose. The
# exposure is injection, for a quosure and a formula alike.
#
# Every site reading a node's parts goes through these, including the many a
# name match has already told cannot hold a quosure -- a `list()` of `.fns`, a
# `{` block, a `pick()` call. Those sites are safe as they stand, and routing
# them here anyway is what makes the rule checkable rather than remembered:
# neither deprecated spelling survives anywhere in `R/` outside this block, so
# a walk written the old way is one grep away rather than a signal nobody sees
# until a caller installs a handler.
static_call_head <- function(expr) {
  if (is.call(expr) && !may_be_parenthesized(expr)) {
    return(expr[[1L]])
  }
  if (rlang::is_quosure(expr)) {
    return(quote(`~`))
  }
  unparenthesized_call(expr)[[1L]]
}

# An element of what this returns can be R's empty argument, so a caller reads
# the parts by subscript -- `lapply()`, `vapply()`, or `parts[[i]]` under a
# `seq_along()` loop -- and never as `for (part in static_call_args(expr))`.
# All three of the first form pass the empty symbol as a value, which forces
# without error; `for` binds the missing marker to a variable instead, and the
# first read of that variable raises base R's untyped `missingArgError` naming
# the loop variable rather than anything the caller wrote (#168). This is not a
# contrived shape: every empty-index spelling has one, and `x[, "col"]` is
# everyday R that `dplyr::summarise()` accepts.
#
# What `for` does is bind, so `part <- parts[[index]]` does it too: the rule is
# about the binding rather than about the loop, and lifting one part into a
# local is how the same condition reached an `across()` rebuild (#174). Read
# the part where it is used, and ask `is_name_part()` below what it is.
#
# `test-utils.R` scans the namespace for both spellings.
static_call_args <- function(expr) {
  if (is.call(expr) && !may_be_parenthesized(expr)) {
    # What `as.list()` answers for a call without a class, undispatched.
    return(as.vector(expr, "list")[-1L])
  }
  if (rlang::is_quosure(expr)) {
    return(list(rlang::quo_get_expr(expr)))
  }
  as.list(unparenthesized_call(expr))[-1L]
}

# Whether a call part names something: a symbol, and not the empty argument.
# The second half is what `rlang::is_symbol()` cannot answer on its own, and
# every site that reads a name out of a part needs it -- the empty argument is
# a symbol whose name is `""`, so a bare symbol test reports a column, a
# binding, or an output called `""`, which nothing the caller wrote can be
# (#174). Asked of a part read by subscript, never of one bound to a name,
# which is the rule above.
is_name_part <- function(part) {
  !missing(part) && is.symbol(part) && nzchar(as.character(part))
}

# The names `all.vars()` reads from `expr`, spelled as the data spells them. A
# session whose native encoding cannot represent a name holds its symbol as an
# escape (`<U+5730><U+57DF>`), and that escape is what `all.vars()`,
# `as.character()` and `deparse()` return, while `rlang::as_string()` returns
# the UTF-8 name the input's columns carry (#1855).
expr_var_names <- function(expr) {
  vapply(
    all.vars(expr),
    function(name) rlang::as_string(as.symbol(name)),
    character(1),
    USE.NAMES = FALSE
  )
}

# What an injected quosure carries, and the part itself where there is none.
# `rlang::enquo()` is what the tidy-eval idiom hands the author of a wrapper, so
# `!!rlang::enquo(col)` is the ordinary spelling for forwarding the bare column
# that wrapper's own caller wrote. A quosure is not a symbol, so a helper
# reading a bare name refused one while telling the caller they had not written
# a bare name -- which they had, one call further out (#169). Read through this
# before asking what a part is, and the injected spelling gets the answer the
# written one gets, rather than a second answer of its own.
#
# The recursion is not defensive: a quosure can carry another, and one level of
# unwrapping would hand the test back the shape it was written to see through.
# It is written as a recursion rather than as a `while` loop for the reason
# `static_call_args()` gives above: the loop form assigns the carried expression
# to a name, so a quosure carrying the empty argument raised base R's untyped
# `missingArgError` naming this function's own parameter. Handed on as an
# argument the same value forces without error, and returned it stays a value.
#
# What this does not carry across is the environment. ADR 0019's *an injected
# name is read for the name it carries* is authoritative for why discarding it
# is the decision rather than a limitation.
unwrap_injected_quosure <- function(part) {
  if (!rlang::is_quosure(part)) {
    return(part)
  }
  unwrap_injected_quosure(rlang::quo_get_expr(part))
}

# The same reading over a whole argument list, which is how both validators of
# a bare name use it -- `grouping_helper_vars()` for the two grouping helpers
# and `validate_share_direct_syntax()` for the two share helpers.
#
# It is a named function rather than an `lapply()` spelled out at those two
# sites, and that is load-bearing rather than tidiness: the empty-argument scans
# in `test-utils.R` recognize a list of a call's parts by the reader that
# produced it, so inlining this would put both callers outside the gate. Why a
# mapping cannot be recognized in a reader's place is recorded there, beside the
# scan that would have to do it.
unwrap_injected_args <- function(args) {
  lapply(args, unwrap_injected_quosure)
}

# Whether a helper call's `args`, as `static_call_args()` read them, name an
# argument other than the helper's one formal `x`. The helper is read rather
# than called, so R's matching never runs: such a name is the unused argument
# R would refuse. `grouping_bit()`, `share_of_total()` and `share_of_parent()`
# ask it; `grouping_id()` takes dots, where R accepts any name.
names_other_than_x <- function(args) {
  !all(rlang::names2(args) %in% c("", "x"))
}

# What a diagnostic adds when the part it refuses arrived by injection. What is
# refused here really is not a bare name -- the case where it is one is accepted
# above and reaches no diagnostic at all -- so the headline is accurate and the
# clause is not there to correct it. It is there because the expression the
# headline is about does not appear at the call the caller is reading: the
# source says `grouping_id(!!q)`, and nothing in `only accepts bare grouping
# columns` says what `q` turned out to hold. The written spellings need no such
# clause, because there the refused expression is on the page (#169).
#
# It takes the whole argument list rather than one part, because the part that
# arrived injected need not be the one a positional message would name. It says
# nothing where no argument is an injected non-name, which is what keeps it out
# of a refusal that has nothing to do with an injection.
#
# And it takes the arguments as they were written rather than what
# `unwrap_injected_args()` carried out of them, which is the one thing its
# callers cannot pass instead: whether a part arrived injected is exactly the
# fact the unwrapping discards, and it is the fact this reports. Unwrapping the
# one part it names a second time is the price of that, over an argument list
# whose length a caller typed.
#
# Which messages compose it is each caller's decision and not this function's,
# and the two callers decide it differently on purpose. The share helper's
# headline covers the arity and the name-ness together -- "exactly one bare
# name" -- so a two-argument call carrying an injected non-name is described by
# both halves and takes the clause. `grouping_bit()` counts columns in a message
# of its own, deliberately reached before the non-column one (#181), and a
# caller who passed two of anything needs that count rather than a remark about
# one of them; so that message does not compose the clause and this cannot add
# it. What is one answer across the four helpers is which injected forms are
# accepted, not which diagnostic wins when a caller has made two mistakes.
injected_quosure_clause <- function(parts) {
  injected <- vapply(
    parts,
    function(part) {
      rlang::is_quosure(part) && !is_name_part(unwrap_injected_quosure(part))
    },
    logical(1)
  )
  if (!any(injected)) {
    return("")
  }
  paste0(
    " The injected quosure carries `",
    call_part_label(unwrap_injected_quosure(parts[[which(injected)[[1L]]]])),
    "`, which is not a bare name."
  )
}

# How a call part is written back into a diagnostic that refuses it for not
# being a name. Named for what it does rather than with the `static_` prefix the
# readers above carry: those answer what a node *is*, and this one turns one
# into text.
#
# `rlang::as_label()` is the house spelling elsewhere and is the wrong one here:
# it reads `.data$region` as `region`, so a message saying the part is not a
# bare name would quote it as one. `deparse1()` gives back what the caller
# wrote. The empty argument deparses to nothing at all, and is named as rlang
# names it rather than as an empty pair of backticks.
call_part_label <- function(part) {
  if (rlang::is_missing(part)) {
    return("<empty>")
  }
  deparse1(part)
}

# `head` defaults to the head the node already has. A caller supplies another
# when it rewrites a computed head or qualifies a recognized spelling
# (`qualify_static_spelling()`). It goes through this rather than through
# `expr[[1L]] <-` so that the quosure and formula attributes are carried across
# by the one function that knows to carry them.
rebuild_static_call <- function(expr, args, head = static_call_head(expr)) {
  # An invariant, not a Package condition (ADR-0015): a quosure carries exactly
  # one expression, so rebuilding one around any other number of arguments
  # would attach its class to a `~` call that is not a quosure at all -- an
  # object rlang's own accessors would then misread. No rewrite of a public
  # call reaches this: the two walks that hand a quosure here map the
  # arguments `static_call_args()` gave them one to one, and the ones that
  # change an argument count are named `across()` and `pick()` calls.
  stopifnot(!rlang::is_quosure(expr) || length(args) == 1L)
  # On a pipe's right the caller's pair selects applying a function value
  # rather than inserting `.` into it, so a pair the rebuilt argument lost goes
  # back however its head reads (ADR 0019, *a rebuilt call keeps the caller's
  # pair*).
  if (length(args) == 2L &&
        !is.null(static_spelling_name(expr, "data_pipe")) &&
        is_parenthesized(static_call_args(expr)[[2L]]) &&
        !is_parenthesized(args[[2L]])) {
    args[[2L]] <- rlang::call2("(", args[[2L]])
  }
  rebuilt <- call_from_parts(head, args)
  # Argument names live in the call's own pairlist tags rather than in an
  # attribute, so this replaces nothing `call2()` just set.
  attributes(rebuilt) <- attributes(expr)
  # The head and arguments were read through a pair around the whole call, and
  # one pair goes back around the rebuilt call unless it is a qualified name, a
  # function literal or a `list()` or `c()` collection (ADR 0019, *a rebuilt
  # call keeps the caller's pair*).
  if (may_be_parenthesized(expr) &&
        !identical(unparenthesized_call(expr), expr) &&
        !rlang::is_call(rebuilt, c("::", ":::", "function")) &&
        !rlang::is_call(rebuilt, c("list", "c"), ns = c("", "base"))) {
    return(rlang::call2("(", rebuilt))
  }
  # dplyr expands an unnamed top-level across(). Keep a call whose head is
  # parenthesized on its per-group evaluation path even when the head is
  # qualified (ADR 0019).
  if (is_parenthesized(static_call_head(expr)) &&
        identical(static_spelling_name(expr, "selection"), "across")) {
    return(rlang::call2("(", rebuilt))
  }
  rebuilt
}

# `rlang::call2(head, !!!args)`, for arguments already in a list.
call_from_parts <- function(head, args) {
  if (is.symbol(head) || is.call(head)) {
    return(as.call(c(list(head), args)))
  }
  rlang::call2(head, !!!args)
}

# The name each of a call's arguments was given, empty where it was passed
# positionally. An unnamed call carries no names at all rather than empty ones,
# which is the case every site reading both name and position has to fill in.
argument_names <- function(args) {
  arg_names <- names(args)
  if (is.null(arg_names)) {
    return(rep("", length(args)))
  }
  arg_names
}

# The argument a call gives one formal, matched by name and then by position,
# which is how R matches the primitives the analyses here read. Returned as a
# list of length one or an empty list, so that an argument written as `NULL` is
# not read as an absent one.
#
# Through the shared reader rather than `rlang::call_args()`, because every
# caller asks this of a call it has just named: reading the arguments any other
# way is what splits a name taken from `(quote(x))`'s content off the operands
# of its wrapper.
call_formal_argument <- function(expr, formal, positional = TRUE) {
  args <- static_call_args(expr)
  args[call_formal_index(args, formal, positional = positional)]
}

# Where that argument sits, and `0L` when the call supplies none. The two
# answers are one matching rule read two ways: a site reading the argument
# takes the value, and one that has to put something back where the caller
# wrote it takes the position.
call_formal_index <- function(args, formal, positional = TRUE) {
  arg_names <- argument_names(args)
  index <- match(formal, arg_names, nomatch = 0L)
  if (index == 0L && positional) {
    index <- match("", arg_names, nomatch = 0L)
  }
  index
}

# Whether a call supplies an argument beyond the one it takes in `formal`,
# either by naming one of `other_names` or by leaving one more argument unnamed
# than `formal` accounts for. Language recovery uses this to recognize an
# explicit substitution environment.
call_supplies_other_argument <- function(expr, formal, other_names) {
  args <- static_call_args(expr)
  arg_names <- argument_names(args)
  if (any(arg_names %in% other_names)) {
    return(TRUE)
  }
  sum(arg_names == "") > as.integer(!(formal %in% arg_names))
}

# The formal a language-capturing primitive takes its captured argument in,
# `NA_character_` where it captures every argument it is given, and `NULL` for
# a call that captures nothing. R evaluates a captured argument nowhere:
# `quote()` answers it unchanged, `substitute()` answers it with names replaced
# from an environment, and `expression()` collects however many it is given.
# Until something evaluates what one of them returns, the expression under it
# is data the caller is carrying rather than code the data mask runs, so no
# analysis here may read a helper, a selection, or a column reference out of
# it, and no rewrite may replace what is inside it (#179).
#
# `expression()` is here because `static_language_values()` already recovers
# it: the two halves of one boundary would otherwise disagree about the same
# call, reading it as a language object where `eval()` runs it and as ordinary
# code everywhere else.
#
# `evalq()` evaluates its captured argument, so it stays outside this boundary.
# Qualified bquote's explicit substitutions are visited separately. New captures
# require their namespace: a bare name may be the caller's own function.
language_capture_formal <- function(call_name) {
  if (is.null(call_name)) {
    return(NULL)
  }
  switch(call_name,
    quote = ,
    substitute = ,
    bquote = ,
    expr = ,
    quo = "expr",
    expression = NA_character_,
    NULL
  )
}

# Which of a call's arguments are captured that way, as a logical vector over
# `static_call_args()`. Everything else the call holds is evaluated:
# `substitute()`'s `env` is an ordinary operand, and so is every argument of a
# call that captures nothing.
#
# A capture is recognized only where it is written plainly -- `quote()`, or
# `base::quote()`. A qualifier naming another namespace is another package's
# function, and a computed head names nothing this can read, so both fall
# through to the walk that reports the symbols under them. That asymmetry is
# the point: reading a capture where there is none costs a diagnostic about a
# column the caller did write, while missing one is the silent miss #130 fixed
# this walk to prevent, and no static reading tells `pkg::quote()` from
# `base::quote()` except the qualifier itself.
#
# What the name alone cannot rule out is a caller who binds a function of their
# own to it. A binding this analysis can see is answered where the bound names
# are known, in `call_part_symbols()`; one made outside the expression --
# `quote <- function(e) e` in the calling environment -- is the undecidable
# case `is_reflective_lookup()` records for `f <- get`, and it resolves the
# same way, by reading what the name says.
#
# A call carrying more arguments than the primitive takes is not the shape this
# recognizes either. R refuses `quote(a, b)` when it runs, so the argument
# beyond the captured one is reported rather than protected, which is the same
# direction the length tests in `expression_data_symbols()` resolve toward.
#
# `bound` is what the caller knows about the names in scope where this call
# sits, and a bare head naming one of them is not claimed as a capture: a block
# that binds `quote` to a function of its own and then calls it evaluates the
# argument. R's function lookup skips a non-function binding, so the name may
# still reach `base::quote()` and the parts be data after all -- undecidable
# here, and answered in the direction that analyses rather than the one that
# hides. A qualified head is out of reach of any binding and keeps its capture.
#
# A head written inside parentheses is refused for the original three captures,
# regardless of `bound`. `(quote)(x)` evaluates its head as a value, so function
# lookup never runs and *any* binding wins -- a column, a preceding summary, or
# a caller's own function, none of which this can see. Claiming the capture
# would stop reporting `x`, which is the silent miss #130 fixed this walk to
# prevent, so the undecidable head resolves toward analysing as every other one
# does. This is the asymmetry `R/contextual-helpers.R` records: a capture
# answers to the environment, and a Contextual helper never does, which is why
# recognizing one through the same parentheses is right there and wrong here.
# Qualified bquote and rlang captures admit parentheses: their function value
# is fixed by the namespace rather than supplied by the data mask.
#
# Only the share dependency walk passes a set, because it is the only analysis
# that tracks bindings and the only one whose wrong answer is silence about a
# wrong number (#130, #162). The searches and the rewrites pass none, and that
# is the reading they already give every name they match: a locally bound
# `across` is resolved as a selection today, and a locally bound `cur_group` is
# refused as the branch-local helper. Their wrong answer is a diagnostic or an
# uncompiled helper, both of which the caller sees.
captured_call_parts <- function(expr,
                                call_name = static_call_name(expr),
                                bound = character()) {
  if (isTRUE(static_head_facts(expr)$whole)) {
    return(rep(FALSE, length(expr) - 1L))
  }
  args <- static_call_args(expr)
  captured <- rep(FALSE, length(args))
  formal <- language_capture_formal(call_name)
  if (is.null(formal)) {
    return(captured)
  }
  call_head <- static_call_head(expr)
  namespace <- static_call_ns(expr)
  qualified_capture <- call_name %in% c("bquote", "expr", "quo") &&
    !is.null(namespace)
  if (is_redundant_parens(call_head) && !qualified_capture) {
    return(captured)
  }
  if (rlang::is_symbol(call_head) && rlang::as_name(call_head) %in% bound) {
    return(captured)
  }
  if (call_name %in% c("bquote", "expr", "quo")) {
    owner <- if (identical(call_name, "bquote")) "base" else "rlang"
    if (!identical(namespace, owner)) {
      return(captured)
    }
  } else if (!is.null(namespace) && !identical(namespace, "base")) {
    return(captured)
  }
  if (is.na(formal)) {
    return(rep(TRUE, length(args)))
  }
  index <- call_formal_index(args, formal)
  if (call_name %in% c("bquote", "expr", "quo")) {
    partial <- match(TRUE, vapply(argument_names(args), function(name) {
      nzchar(name) && startsWith(formal, name)
    }, logical(1)), nomatch = 0L)
    if (partial != 0L) {
      index <- partial
    }
  }
  if (index == 0L) {
    return(captured)
  }
  captured[[index]] <- TRUE
  captured
}

# Whether a recognized capture uses bquote's substitution grammar. `captured`
# is the boundary already established by `captured_call_parts()`.
is_bquote_capture <- function(expr, captured) {
  any(captured) && identical(static_call_name(expr), "bquote")
}

# Visit only bquote's evaluated `.()` operands, retaining the literal tree.
# bquote reads plain macro heads even inside quoted calls and function formals.
# Splicing is outside this supported grammar and is refused before rewriting.
map_bquote_substitutions <- function(expr, visit, splice = FALSE) {
  if (is.pairlist(expr)) {
    return(as.pairlist(lapply(
      as.list(expr), map_bquote_substitutions, visit = visit, splice = splice
    )))
  }
  if (!rlang::is_call(expr)) {
    return(expr)
  }
  head <- expr[[1L]]
  if (rlang::is_symbol(head, "..") && !identical(splice, FALSE)) {
    abort_marginplyr(c(
      "Cannot analyze splicing inside a {.fun bquote} capture.",
      "i" = "Use {.code .()} or build the language outside the Margin verb."
    ))
  }
  if (rlang::is_symbol(head, ".") && length(expr) >= 2L) {
    expr[2L] <- list(visit(expr[[2L]]))
    return(expr)
  }
  parts <- lapply(as.list(expr), map_bquote_substitutions,
                  visit = visit, splice = splice)
  rebuilt <- as.call(parts)
  attributes(rebuilt) <- attributes(expr)
  rebuilt
}

# The operands a bquote capture evaluates, in their written order. The mapper
# is also used for rewriting so both walks see exactly the same substitutions.
bquote_substitution_parts <- function(expr, splice = FALSE) {
  parts <- list()
  map_bquote_substitutions(expr, function(part) {
    parts[length(parts) + 1L] <<- list(part)
    part
  }, splice = splice)
  parts
}

# bquote's splice control, read as syntax without evaluating the caller's
# value. Only a literal FALSE, including the default, rules out splicing.
bquote_splice_argument <- function(expr) {
  matched <- match.call(base::bquote, unparenthesized_call(expr))
  splice <- c(call_formal_argument(matched, "splice", positional = FALSE),
              list(FALSE))
  unparenthesized_value(splice[[1L]])
}

# A computed call head is evaluated before the call's arguments. A symbol is
# only a function lookup; a call in that position can itself run a Contextual
# helper, including one inside a function literal or an `if` condition.
evaluated_call_head <- function(expr) {
  head <- static_call_head(expr)
  if (rlang::is_call(head)) {
    return(list(head))
  }
  list()
}

# The default expressions in a function literal's formal pairlist. A default
# is evaluated if the function reads that argument, so a static walk reads it
# as it already reads the body. Other pairlists are not function formals.
function_formal_defaults <- function(expr) {
  if (!identical(static_call_name(expr), "function")) {
    return(list())
  }
  as.list(static_call_args(expr)[[1L]])
}

# Rebuild a function literal's formal pairlist around rewritten defaults.
# `as.list()` preserves an omitted default as R's missing marker; mapping by
# index passes it through without binding it to a local name.
rewrite_function_formals <- function(formals, rewrite) {
  as.pairlist(lapply(as.list(formals), rewrite))
}

# The arguments of a call a walk analyzes in the current data mask, excluding
# language captures and arguments owned by independent operations. A search
# that descends into a call reaches its parts
# through this rather than through `static_call_args()` directly, which is what
# keeps one reading of the boundary from being four.
evaluated_call_args <- function(expr,
                                call_name = static_call_name(expr),
                                bound = character()) {
  if (isTRUE(static_head_facts(expr)$whole)) {
    return(static_call_args(expr))
  }
  captured <- captured_call_parts(expr, call_name, bound = bound)
  args <- static_call_args(expr)
  if (is_bquote_capture(expr, captured)) {
    substitutions <- bquote_substitution_parts(
      args[[which(captured)]], splice = bquote_splice_argument(expr)
    )
  } else {
    substitutions <- list()
  }
  c(args[!(captured | independent_mask_call_parts(expr))], substitutions)
}

# The call a rewrite gives back after visiting its computed head, evaluated
# arguments, and function defaults. Captured and independently owned arguments
# stay as written. `rewrite_head` lets a caller preserve the different
# expansion boundary dplyr gives a computed head, and `rewrite_at` gives the
# rewrite of the argument at an index. With `skip_owned` false the independently
# owned arguments are visited too.
#
# The arguments are read by index rather than mapped over, because a rewrite
# has to put its replacements back in the positions they came from, and the
# names have to be carried across with them: they live in the call's pairlist
# tags, which `rebuild_static_call()` takes from this list, so an index map that
# dropped them would turn `across(value, .names = "{.col}")` into a call whose
# template is a positional argument.
rewrite_evaluated_call_parts <- function(expr, rewrite,
                                         rewrite_head = rewrite,
                                         rewrite_at = function(index) rewrite,
                                         skip_owned = TRUE) {
  captured <- captured_call_parts(expr)
  if (skip_owned) captured <- captured | independent_mask_call_parts(expr)
  language_index <- readable_language_index(expr)
  head <- static_call_head(expr)
  evaluated_head <- evaluated_call_head(expr)
  if (length(evaluated_head)) {
    head <- rewrite_head(evaluated_head[[1L]])
    # A head the caller parenthesized selects the consumer's evaluation path,
    # so the pair the rebuild drops around a qualified name goes back here (ADR
    # 0019, *a rebuilt call keeps the caller's pair*).
    if (is_parenthesized(evaluated_head[[1L]]) &&
          rlang::is_call(head, c("::", ":::"))) {
      head <- rlang::call2("(", head)
    }
  }
  map_call_parts(
    expr,
    function(part, index) {
      rewrite <- rewrite_at(index)
      if (captured[[index]]) {
        if (is_bquote_capture(expr, captured)) {
          return(map_bquote_substitutions(
            part, rewrite, splice = bquote_splice_argument(expr)
          ))
        }
        return(part)
      }
      if (index == 1L && identical(static_call_name(expr), "function") &&
            is.pairlist(part)) {
        return(rewrite_function_formals(part, rewrite))
      }
      if (index == language_index) {
        return(rewrite_evaluated_language(part, rewrite))
      }
      rewrite(part)
    },
    head = head
  )
}

# The call rebuilt around its head and parts a walk mapped one to one.
# Arguments are read by index so each replacement returns to its position.
# Names live in pairlist tags, which `rebuild_static_call()` takes from this
# list; dropping them would make `.names` a positional argument in `across()`.
map_call_parts <- function(expr, map, head = static_call_head(expr)) {
  parts <- static_call_args(expr)
  mapped <- lapply(
    seq_along(parts),
    function(index) map(parts[[index]], index)
  )
  rebuild_static_call(expr, stats::setNames(mapped, names(parts)), head = head)
}

# Whether a search of `expr` for a call or a function of one of these `names`
# could answer one. `FALSE` rules the search out; `TRUE` leaves it to the
# search, which also reads where each name is written.
may_spell_name <- function(expr, names) {
  spelled <- spelled_names(expr)
  is.null(spelled) || any(names %in% spelled)
}

# Every name `expr` spells, function defaults and captured language included,
# for a search to rule itself out by before it visits a node. `NULL` where only
# the visit can tell, because the names written may not be the whole answer or
# the visit may raise.
#
# The answers for the latest expressions are kept, because one verb call asks
# about the same argument from several readers. An expression is found by the
# address of its node, and is the one kept where it equals the entry's copy. The
# node itself is not kept, since its caller can still put a value in it.
spelled_names <- function(expr) {
  if (!is.call(expr)) {
    names <- all.names(expr)
    return(if (!may_hide_names(names)) names)
  }
  node <- rlang::obj_address(expr)
  index <- match(node, spelled_names_kept$nodes)
  if (!is.na(index)) {
    kept <- spelled_names_kept$entries[[index]]
    if (identical(expr, kept$copy)) {
      return(kept$names)
    }
    spelled_names_kept$nodes[[index]] <- ""
  }
  read <- read_spelled_names(expr)
  if (isTRUE(read$holdable)) {
    index <- spelled_names_kept$latest %% length(spelled_names_kept$nodes) + 1L
    spelled_names_kept$latest <- index
    # An interrupt between these must leave no address with another's names.
    spelled_names_kept$nodes[[index]] <- ""
    spelled_names_kept$entries[[index]] <- list(
      copy = rlang::duplicate(expr), names = read$names
    )
    spelled_names_kept$nodes[[index]] <- node
  }
  read$names
}

spelled_names_kept <- new.env(parent = emptyenv())
spelled_names_kept$nodes <- character(16L)
spelled_names_kept$entries <- vector("list", 16L)
spelled_names_kept$latest <- 0L

# `spelled_names()` read from the nodes, one level of the call at a time.
read_spelled_names <- function(expr) {
  names <- all.names(expr)
  if (may_hide_names(names)) {
    return(NULL)
  }
  operators <- any(names %in% structural_operators())
  holdable <- TRUE
  level <- list(expr)
  repeat {
    types <- vapply(level, typeof, character(1))
    calls <- level[types == "language"]
    formals <- if (operators) level[types == "pairlist"]
    read <- types %in% c("language", if (operators) "pairlist", "symbol",
                         "NULL")
    holdable <- holdable &&
      all(vapply(level[!read], is_written_constant, logical(1))) &&
      all(vapply(c(calls, formals), has_written_attributes, logical(1)))
    if (length(calls) == 0L && length(formals) == 0L) {
      return(list(names = names, holdable = holdable))
    }
    # The parts of a quosure keep its class, so rlang would see it subset.
    if (any(vapply(calls, is.object, logical(1)))) {
      return(NULL)
    }
    parts <- lapply(calls, as.vector, "list")
    heads <- lapply(parts, `[[`, 1L)
    symbols <- vapply(heads, is.symbol, logical(1))
    named <- parts[symbols]
    callees <- vapply(heads[symbols], as.character, character(1))
    if (!all(nzchar(callees)) ||
          !all(symbols | vapply(heads, is.call, logical(1)) |
                 vapply(heads, is.function, logical(1))) ||
          holds_empty_argument(named[callees %in% c("<-", "=")]) ||
          (operators && !all(vapply(parts, has_written_parts, logical(1))))) {
      return(NULL)
    }
    if (length(formals) > 0L) {
      parts <- c(parts, lapply(formals, as.vector, "list"))
      defaults <- unlist(lapply(formals, function(defaults) {
        lapply(as.vector(defaults, "list"), all.names)
      }))
      if (may_hide_names(defaults)) {
        return(NULL)
      }
      names <- c(names, defaults)
    }
    level <- unlist(parts, recursive = FALSE, use.names = FALSE)
  }
}

# Whether an expression that spells `names` may read as one that spells others:
# language it builds from a string, a `bquote()` whose splicing is refused, or a
# name `rlang::as_string()` answers unescaped, as `expr_var_names()` describes.
may_hide_names <- function(names) {
  any(names %in% c("as.name", "as.symbol", "str2lang", "str2expression",
                   "parse", "bquote")) ||
    any(grepl("<U+", names, fixed = TRUE))
}

is_written_constant <- function(value) {
  is.atomic(value) &&
    ((length(value) == 1L && is.null(attributes(value))) ||
       is_written_srcref(value))
}

is_written_srcref <- function(value) {
  is.integer(value) && inherits(value, "srcref") &&
    all(names(attributes(value)) %in% c("srcfile", "class")) &&
    inherits(attr(value, "srcfile"), "srcfile")
}

# Whether a node carries no attribute but its names and source references.
has_written_attributes <- function(node) {
  values <- attributes(node)
  if (is.null(values)) {
    return(TRUE)
  }
  all(vapply(names(values), function(name) {
    value <- values[[name]]
    switch(name,
      names = TRUE,
      srcref = is.list(value) &&
        all(vapply(value, is_written_srcref, logical(1))),
      srcfile = inherits(value, "srcfile"),
      wholeSrcref = is_written_srcref(value),
      FALSE
    )
  }, logical(1)))
}

# Whether any of these calls' elements is R's empty argument.
holds_empty_argument <- function(parts) {
  any(vapply(
    unlist(parts, recursive = FALSE), identical, logical(1), quote(expr = )
  ))
}

# The operators a search may raise on where a call holds one as no parser
# writes it.
structural_operators <- function() c("~", "::", ":::", "function")

# Whether a call's elements, head first, hold no structural operator among the
# arguments, and hold two symbols after `::` or `:::` and formals after
# `function`.
has_written_parts <- function(parts) {
  arguments <- parts[-1L]
  symbols <- arguments[vapply(arguments, is.symbol, logical(1))]
  if (any(vapply(symbols, as.character, character(1)) %in%
            structural_operators())) {
    return(FALSE)
  }
  if (!is.symbol(parts[[1L]])) {
    return(TRUE)
  }
  switch(as.character(parts[[1L]]),
    `::` = ,
    `:::` = length(symbols) == 2L && length(arguments) == 2L,
    `function` = length(arguments) >= 2L &&
      typeof(arguments[[1L]]) %in% c("pairlist", "NULL"),
    TRUE
  )
}

# The walks below hold their own worklist, so an expression is walked as deep as
# R evaluates it (ADR 0044's amendment, #1860).
#
# `search_language()` answers what `visit(node, state)` reports for `expr` and
# for the parts beneath it, in pre-order. `visit` returns `NULL` for a node
# with nothing to report and nothing beneath it, or a list of `value`, kept
# unless `NULL`; `parts`, the nodes to visit next; and `state`, what they are
# visited with, the node's own where it is absent. With `first` the walk stops
# at the first value and answers it, or `NULL`; otherwise it answers every
# value in a list.
search_language <- function(expr, visit, state = NULL, first = FALSE) {
  nodes <- list(expr)
  # `NULL` while every pending node is visited with `state`.
  states <- NULL
  size <- 1L
  found <- list()
  while (size > 0L) {
    if (!is.null(states)) {
      state <- states[[size]]
    }
    # Read by subscript, so an empty argument reaches `visit` as R's missing
    # marker rather than being bound here.
    answer <- visit(nodes[[size]], state)
    size <- size - 1L
    if (!is.null(answer$value)) {
      if (first) {
        return(answer$value)
      }
      found[length(found) + 1L] <- list(answer$value)
    }
    count <- length(answer$parts)
    if (count > 0L) {
      pushed <- size + seq_len(count)
      nodes[pushed] <- answer$parts[count:1L]
      if ("state" %in% names(answer)) {
        if (is.null(states)) {
          states <- rep(list(state), size)
        }
        states[pushed] <- answer["state"]
      } else if (!is.null(states)) {
        states[pushed] <- list(state)
      }
      size <- size + count
    }
  }
  if (first) NULL else found
}

# `expr` rewritten from its parts up. `enter(node, state)` answers either
# `list(value = )`, the node's rewrite without visiting its parts, or
# `list(map = , finish = )`: `map(rewrite)` rebuilds the node calling
# `rewrite(part, state)` for each part, as `rewrite_evaluated_call_parts()`
# calls its rewrite, and `finish(mapped)` turns that rebuilt node into its
# rewrite. Nodes are entered and finished in the order a recursive rewrite
# would enter and finish them.
#
# The first `shallow` levels recurse, which runs each `map` once; the worklist
# takes over beneath them, so the stack stays bounded however deep `expr` is.
rewrite_language <- function(expr, enter, state = NULL, shallow = 12L) {
  if (shallow == 0L) {
    return(rewrite_deep_language(expr, enter, state))
  }
  step <- enter(expr, state)
  if (is.null(step$map)) {
    return(step$value)
  }
  step$finish(step$map(function(part, part_state = NULL) {
    rewrite_language(part, enter, part_state, shallow - 1L)
  }))
}

# `rewrite_language()` from a worklist. `map` first runs with each part standing
# for itself, which names the parts; once those are rewritten it runs again,
# given the rewrite of each part identical to one already named. A part built
# from another's rewrite -- the operand `rewrite_evaluated_language()` quotes
# into a capture's body -- differs on that run, so it is rewritten in turn and
# `map` runs once more.
rewrite_deep_language <- function(expr, enter, state) {
  pending <- function(node, node_state, parent, index) {
    frame <- new.env(parent = emptyenv())
    frame$node <- list(node)
    frame$state <- node_state
    frame$parent <- parent
    frame$index <- index
    frame
  }
  stack <- list(pending(expr, state, NULL, 0L))
  size <- 1L
  while (size > 0L) {
    frame <- stack[[size]]
    if (is.null(frame$step)) {
      frame$step <- enter(frame$node[[1L]], frame$state)
      frame$node <- NULL
      frame$parts <- frame$states <- frame$results <- list()
      frame$stale <- integer()
    }
    if (is.null(frame$step$map)) {
      rewritten <- frame$step["value"]
    } else {
      parts <- part_states <- results <- list()
      stale <- integer()
      count <- 0L
      mapped <- frame$step$map(function(part, part_state = NULL) {
        count <<- count + 1L
        parts[count] <<- list(part)
        part_states[count] <<- list(part_state)
        known <- count <= length(frame$parts) &&
          !count %in% frame$stale &&
          identical(part, frame$parts[[count]]) &&
          identical(part_state, frame$states[[count]])
        if (known) {
          results[count] <<- frame$results[count]
          return(frame$results[[count]])
        }
        results[count] <<- list(NULL)
        stale <<- c(stale, count)
        part
      })
      if (length(stale) == 0L) {
        rewritten <- list(frame$step$finish(mapped))
      } else {
        frame$parts <- parts
        frame$states <- part_states
        frame$results <- results
        frame$stale <- stale
        for (index in rev(stale)) {
          size <- size + 1L
          stack[[size]] <- pending(parts[[index]], part_states[[index]],
                                   frame, index)
        }
        next
      }
    }
    size <- size - 1L
    parent <- frame$parent
    if (is.null(parent)) {
      return(rewritten[[1L]])
    }
    parent$results[frame$index] <- rewritten
    parent$stale <- parent$stale[parent$stale != frame$index]
  }
}

# `rlang::as_label(expr)`, for an expression as deep as R evaluates.
# `as_label()` makes several R calls per level of `expr`, so where it fails the
# label is that of the copy with each part 100 levels down written `...`, which
# it reaches (ADR 0044's amendment, #1860). Any error but R's time limit falls
# back, since R gives its stack error a class only from 4.2.0; one the depth
# did not cause is raised again by the copy's label.
expression_label <- function(expr) {
  tryCatch(rlang::as_label(expr), error = function(cnd) {
    unless_time_limit(cnd, rlang::as_label(cut_language(expr, 100L)))
  })
}

# `expr` with each part `depth` levels down written `...`, a quosure and a
# function's formals kept as such.
cut_language <- function(expr, depth) {
  rewrite_language(expr, function(expr, level) {
    parts <- label_parts(expr)
    if (length(parts) == 0L) {
      return(list(value = expr))
    }
    # A function's formals stay a pairlist, so their values are cut instead:
    # `function` with `...` in place of its formals does not deparse.
    if (level >= depth && !is.pairlist(expr)) {
      return(list(value = quote(...)))
    }
    list(
      map = function(rewrite) {
        if (rlang::is_quosure(expr)) {
          return(rlang::quo_set_expr(expr, rewrite(parts[[1L]], level + 1L)))
        }
        rebuilt <- lapply(parts, rewrite, level + 1L)
        rebuilt <- if (is.pairlist(expr)) {
          as.pairlist(rebuilt)
        } else {
          as.call(rebuilt)
        }
        attributes(rebuilt) <- attributes(expr)
        rebuilt
      },
      finish = identity
    )
  }, state = 0L)
}

# What `cut_language()` reads beneath a node: a quosure's expression, and
# a call's or pairlist's elements.
label_parts <- function(expr) {
  if (rlang::is_quosure(expr)) {
    return(list(rlang::quo_get_expr(expr)))
  }
  if (is.call(expr) || (is.pairlist(expr) && !is.null(expr))) {
    return(as.list(expr))
  }
  list()
}

# Where a rewrite may open a capture: the argument an `eval()` runs, and only
# where what it runs is statically readable. `eval(substitute(x, env))`
# substitutes from an environment this analysis cannot read, so what reaches
# the mask is unknown -- and a rewrite that opened it anyway would compile a
# helper the searches beside it contribute nothing about, which is the same
# index read three ways instead of one.
readable_language_index <- function(expr, call_name = static_call_name(expr)) {
  if (is.null(evaluated_language_parts(expr, call_name = call_name))) {
    return(0L)
  }
  evaluated_language_index(expr, call_name = call_name)
}

# The argument an `eval()` runs, rewritten as the code it becomes. A capture
# written there is opened, because the mask evaluates what it holds after all:
# `eval(quote(grouping_bit(region)))` compiled to its branch constant before
# the boundary was drawn, and leaving the capture closed sent the helper itself
# to the caller, which reports that it can only be used inside the verb they
# are already inside (#179).
#
# Only a capture written out can be opened. Language built at run time --
# `eval(str2lang("grouping_bit(region)"))` -- has nothing in the source to
# rewrite, and it reached the helper before this ticket exactly as it does
# after: what a search can recover by parsing, a rewrite cannot put back.
rewrite_evaluated_language <- function(expr, rewrite) {
  captured <- captured_call_parts(expr)
  if (!any(captured)) {
    return(rewrite(expr))
  }
  if (is_bquote_capture(expr, captured)) {
    return(map_call_parts(expr, function(part, index) {
      if (!captured[[index]]) {
        return(rewrite(part))
      }
      # A substitution runs before the recovered body. Quote its rewritten
      # operand during the body rewrite so it is visited exactly once, even
      # where the body's own capture or data-mask boundary would hide it.
      protected <- map_bquote_substitutions(part, function(operand) {
        rlang::call2(rlang::expr(base::quote), rewrite(operand))
      }, splice = bquote_splice_argument(expr))
      rewritten <- rewrite(protected)
      map_bquote_substitutions(rewritten, function(operand) {
        static_call_args(operand)[[1L]]
      }, splice = bquote_splice_argument(expr))
    }))
  }
  map_call_parts(expr, function(part, index) rewrite(part))
}

# The readers below say what a call names and what language it holds. They
# answer questions about an expression and decide nothing about it: which
# function a head names however it is spelled, which primitives resolve a name
# or evaluate language, and which language object a call is statically known to
# build. Every walk in the package reads through them -- the share dependency
# walk in `R/share.R`, the two rewrites, and the three searches -- and each
# decides for itself what to do with the answer.
#
# They live here rather than beside the walk that first needed them, in #173
# and then #179, so that the dependency runs one way. `R/share.R` owns every
# contextual share decision, as design/architecture.md records, and a shared
# reader that lived there would be a deep module the grouping-context rewrite
# and the summary-selection searches had to reach into for a fact that is not
# about shares at all.
#
# The function an expression statically names, however it spells it: a symbol,
# a namespace qualifier, redundant parentheses, or a call to a primitive whose
# purpose is to name a function. `get("get")("share")`,
# `match.fun("get")("share")` and `getFunction("get")("share")` all invoke the
# same primitive as `get("share")`, and a branch matching on the call's own
# name sees none of them, because a call whose head is a call has no name.
#
# What none of those spellings change is that the head is a read: `(f)`,
# `match.fun("f")` and the rest are evaluated in the mask as values rather than
# through R's function lookup. `call_part_symbols()` reports that read, and
# every caller of this unions the two answers.
#
# A literal string is here for `do.call()`, which takes its function that way.
static_callee_name <- function(callee) {
  # `is_name_part()` rather than `rlang::is_symbol()`, for the reason that
  # function gives: the empty argument is a symbol whose name is `""`, so a
  # bare symbol test answers a callee named `""`, which nothing the caller
  # wrote can be (#174). It answers no name instead, which is what an
  # unreadable head already answers.
  if (is_name_part(callee)) {
    return(rlang::as_name(callee))
  }
  facts <- static_head_facts(callee)
  if (!is.null(facts) && (is.null(facts$name) ||
                            !facts$name %in% names(function_naming_formals))) {
    return(NULL)
  }
  if (!rlang::is_call(callee)) {
    named <- static_character_value(callee)
    if (is.null(named) || length(named) != 1L) {
      return(NULL)
    }
    return(named)
  }
  # Through the shared reading of a redundant pair rather than a test of its
  # own. This branch is where #130 first recorded the shape, and it predates
  # #178; leaving it written out kept two rules for one pair of parentheses,
  # which disagreed about a `(` call built by hand with two arguments -- a node
  # this dropped and every other reader kept.
  if (is_parenthesized(callee)) {
    return(static_callee_name(unparenthesized_value(callee)))
  }
  if (rlang::is_call(callee, c("::", ":::")) && length(callee) >= 3L) {
    return(static_callee_name(callee[[3L]]))
  }
  call_name <- static_call_name(callee)
  if (is.null(call_name)) {
    return(NULL)
  }
  formal <- function_naming_formal(call_name)
  if (is.null(formal)) {
    return(NULL)
  }
  static_callee_name_from(callee, formal)
}

# The name a function-naming primitive was given, where that name is statically
# knowable. One that is not leaves the head unnamed, which is the answer for
# any other computed head: the walk reports the head's own reads and treats the
# call as the ordinary call it cannot recognize.
#
# `match.fun()` returns a function it is handed, so its `FUN` is read as
# `do.call()`'s `what` is: `match.fun(get)` names `get` as `match.fun("get")`
# does (#1830). The other primitives take a string, and a name handed to one is
# a variable holding the name to look up. `rlang::as_function()` and
# `rlang::as_closure()` handed a function are that function under another name,
# as `identity(get)` is, and stay outside the walk with every other function
# held as a value (#1652).
static_callee_name_from <- function(callee, formal) {
  argument <- call_formal_argument(callee, formal)
  if (length(argument) == 0L) {
    return(NULL)
  }
  if (identical(formal, "FUN")) {
    return(static_callee_name(argument[[1L]]))
  }
  named <- static_character_value(argument[[1L]])
  if (is.null(named) || length(named) != 1L) {
    return(NULL)
  }
  named
}

# The formal each function-naming primitive takes its name in, and `NULL` for a
# call that names no function. `mget()` and `exists()` are absent because
# neither can answer a function to call: one answers a list and the other a
# flag.
function_naming_formal <- function(call_name) {
  function_naming_formals[[call_name]]
}

function_naming_formals <- list(
  match.fun = "FUN", getFunction = "name", get = "x", get0 = "x"
)

# The primitives that resolve a name given as a string. Each searches ordinary
# lexical scope from an environment that, under a data mask, is the mask, so a
# name one of them is handed is a mask read exactly as the symbol is.
#
# `dynGet()` is deliberately absent: it searches the calling frames rather than
# the lexical scope, so it does not reach the mask -- measured, not assumed.
#
# One of these reached as a *value* rather than as a callee is out of reach of
# any static walk. Which function a value holds is undecidable in general --
# `f <- get` is the smallest case -- so a walk answering it would have to
# over-report every call it cannot name, and that is nearly all of them. In
# `sapply(c("share"), get)` the environment `get()` searches from is the frame
# that called it, inside `sapply()`, so that call raises rather than reading a
# column.
is_reflective_lookup <- function(callee_name) {
  !is.null(callee_name) &&
    callee_name %in% c("get", "get0", "mget", "exists")
}

# The primitives that evaluate a language object. `evalq()` is absent because
# it quotes its first argument, so the general walk already reports the symbols
# under it -- adding it here would answer the same thing twice.
is_reflective_evaluation <- function(callee_name) {
  !is.null(callee_name) &&
    callee_name %in% c("eval", "eval.parent", "eval_tidy", "eval_bare")
}

# The function a call reaches, read from its own name where it has one and from
# its head where it does not. `(get)("share")` and `match.fun("get")("share")`
# name the primitive through a head that is a call, so a site matching on the
# call's name alone sees neither (#130, #173).
#
# `call_name` is taken rather than read again because every caller has read it
# already, and reading a node's name once is what the analysis sites here were
# folded down to (#163). That is also why the readers below thread it: one
# search hands its own read all the way through.
resolved_callee_name <- function(expr, call_name = static_call_name(expr)) {
  if (!is.null(call_name)) {
    return(call_name)
  }
  static_callee_name(static_call_head(expr))
}

# Where in a call's arguments the language it evaluates sits, and `0L` for a
# call that evaluates none. The searches, the rewrites, and the dependency walk
# open the same argument, so its position is read once here.
evaluated_language_index <- function(expr, call_name = static_call_name(expr)) {
  if (!is_reflective_evaluation(resolved_callee_name(expr, call_name))) {
    return(0L)
  }
  call_formal_index(static_call_args(expr), "expr")
}

# The language a call is statically known to evaluate: `list()` for a call that
# evaluates none, and `NULL` where what it evaluates is not knowable. The two
# empty answers are the ones `static_language_values()` separates, kept apart
# because each reader resolves them differently -- the walk turns `NULL` into
# the marker, a search into nothing, and a rewrite into a capture it may not
# open.
#
# An `envir` argument is not an exemption, here or at the walk that used to ask
# this question alone. `eval()`'s `enclos` defaults to `parent.frame()`, which
# under a data mask is the mask, so a supplied `envir` that is a list or a data
# frame leaves the mask on the lookup path -- `eval(as.name("share"),
# list(a = 1))` reads the share, measured rather than assumed. Which of the two
# an argument evaluates to is not decidable here.
evaluated_language_parts <- function(expr, call_name = static_call_name(expr)) {
  if (!is.null(call_name) && !is_reflective_evaluation(call_name)) {
    return(list())
  }
  index <- evaluated_language_index(expr, call_name = call_name)
  if (index == 0L) {
    return(list())
  }
  static_language_values(static_call_args(expr)[[index]])
}

# Everything a search descends into in the current operation: the computed
# head, evaluated arguments, function defaults, and language handed to `eval()`.
# Independently owned arguments stay with their own operation. Reading these
# together prevents a search over ordinary arguments alone from letting
# `eval(quote(cur_group_id()))` run and answer a branch-local identifier, which
# is the value that guard exists to refuse.
#
# Language that is not statically readable contributes nothing rather than a
# marker. The dependency walk has an alias set to compare an over-report
# against and turns an unreadable one into a read of every alias; a search has
# nothing to compare, so refusing on one would reject `eval(built)` wherever it
# appears, which is legal code and always was.
searched_call_parts <- function(expr, call_name = static_call_name(expr)) {
  facts <- static_head_facts(expr)
  if (isTRUE(facts$ordinary) && !is.null(facts$name)) {
    head <- static_call_head(expr)
    # A qualified name is a computed head too.
    return(c(if (!is.symbol(head)) list(head), static_call_args(expr)))
  }
  language <- evaluated_language_parts(expr, call_name = call_name)
  if (is.null(language)) {
    language <- list()
  }
  c(evaluated_call_head(expr),
    evaluated_call_args(expr, call_name = call_name),
    function_formal_defaults(expr), language)
}

# The language objects or written capture bodies handed to `eval()`, and
# `NULL` where they are not knowable. An empty list is a third answer:
# a constant evaluates to itself and looks nothing up.
#
# The constructors that hide a name from the walk need a case, and so do the
# two that capture one. A name written as a string was never reported by the
# walk of the call's parts, and a name written under `quote()` or
# `substitute()` no longer is, since the mask evaluates neither (#179) -- so
# this is the only thing standing between `eval(quote(share))` and the silence
# that #173 removed.
#
# A capture evaluated in place, as `evalq()` evaluates its argument, needs no
# case of its own: the walk of the call's parts reports the symbol under it as
# it always did.
#
# A bquote capture carries its written body even with substitutions; the
# `unresolved` attribute records that their resulting language is unknown.
static_language_values <- function(expr) {
  if (rlang::is_symbol(expr)) {
    # The symbol names a value, and which language object that value holds is
    # not visible here.
    return(NULL)
  }
  if (!rlang::is_call(expr)) {
    return(list())
  }
  call_name <- static_call_name(expr)
  if (is.null(call_name)) {
    return(NULL)
  }
  captured <- captured_call_parts(expr, call_name)
  if (any(captured) && call_name %in% c("bquote", "expr", "quo")) {
    value <- static_call_args(expr)[captured]
    if (is_bquote_capture(expr, captured)) {
      substitutions <- bquote_substitution_parts(
        value[[1L]], splice = bquote_splice_argument(expr)
      )
      if (length(substitutions)) {
        attr(value, "unresolved") <- TRUE
      }
    }
    return(value)
  }
  if (identical(call_name, "quote")) {
    return(call_formal_argument(expr, "expr"))
  }
  if (identical(call_name, "substitute")) {
    # What `substitute()` answers is its captured argument with names replaced
    # from `env`. A call supplying one is a substitution this walk cannot read,
    # so the language reaching `eval()` is unknown; a call supplying none
    # substitutes from the mask, which leaves a column and an earlier summary
    # alias alone -- measured under dplyr -- so the expression arrives as
    # written.
    if (call_supplies_other_argument(expr, "expr", "env")) {
      return(NULL)
    }
    return(call_formal_argument(expr, "expr"))
  }
  if (identical(call_name, "expression")) {
    return(static_call_args(expr))
  }
  if (call_name %in% c("as.name", "as.symbol")) {
    return(recovered_name_values(call_formal_argument(expr, "x")))
  }
  if (identical(call_name, "str2lang")) {
    return(parsed_language_values(call_formal_argument(expr, "s")))
  }
  if (identical(call_name, "str2expression")) {
    return(parsed_language_values(call_formal_argument(expr, "text")))
  }
  if (identical(call_name, "parse")) {
    # Matched by name alone: `parse()`'s first positional argument is a
    # connection, and what a connection holds is not knowable here.
    return(parsed_language_values(
      call_formal_argument(expr, "text", positional = FALSE)
    ))
  }
  NULL
}

# The symbols a statically known string names. An empty string is dropped
# rather than turned into a symbol, because `as.name("")` is an error in R and
# the walk must raise none of its own.
recovered_name_values <- function(argument) {
  if (length(argument) == 0L) {
    return(NULL)
  }
  text <- static_character_value(argument[[1L]])
  if (is.null(text)) {
    return(NULL)
  }
  lapply(text[nzchar(text)], as.name)
}

# The language a statically known string parses to. Parsing is not evaluation:
# nothing the caller wrote runs here, which is what lets the recovery happen
# during planning at all. Text that does not parse is reported as unknown
# rather than raised, since the call itself raises R's own condition when it
# runs.
parsed_language_values <- function(argument) {
  if (length(argument) == 0L) {
    return(NULL)
  }
  text <- static_character_value(argument[[1L]])
  if (is.null(text)) {
    return(NULL)
  }
  # A time limit is accepted as the fallback: only R's parser runs here
  # (`design/architecture.md`, *Exit actions and interrupt suspension*).
  parsed <- tryCatch(
    str2expression(paste(text, collapse = "\n")),
    error = function(cnd) NULL
  )
  if (is.null(parsed)) {
    return(NULL)
  }
  as.list(parsed)
}

# Match syntax without evaluating arguments. Invalid calls retain no matches.
# Partial-match warnings belong to execution.
static_matched_arguments <- function(expr, definition, expand_dots = TRUE) {
  # A time limit is accepted as the fallback: only `match.call()` runs here
  # (`design/architecture.md`, *Exit actions and interrupt suspension*).
  tryCatch(
    as.list(suppressWarnings(match.call(
      definition, expr, expand.dots = expand_dots, envir = emptyenv()
    )))[-1L],
    error = function(cnd) NULL
  )
}

# The character vector an expression is statically known to be, and `NULL`
# where it is not. A literal is one, and so is a `c()` of literals, which is
# how a caller writes the vector `mget()` takes; anything else names a value
# this walk cannot see without running it. Supplying a concatenation check
# requires unclassed literals and verifies each call instead of its spelling.
static_character_value <- function(expr, is_concat = NULL) {
  # A literal is a value, so the parentheses a caller may have written around
  # one are read through as they are everywhere else: `get(("share"))` names
  # what `get("share")` names. Read by recursion rather than by rebinding
  # `expr`, which is an argument a `c()` above may have left empty (#174).
  #
  # `is_parenthesized()` and not `is_redundant_parens()`, because that argument
  # may also be a pair wrapping the empty one. `unparenthesized_value()` stops
  # at such a pair rather than unwrapping to it, so the weaker test restarted
  # this reader on the node it was called with, and `get(())` exhausted the
  # evaluation stack before dplyr saw the call (#349).
  if (is_parenthesized(expr)) {
    return(static_character_value(unparenthesized_value(expr), is_concat))
  }
  if (is.character(expr)) {
    if ((!is.null(is_concat) && is.object(expr)) || anyNA(expr)) {
      return(NULL)
    }
    return(expr)
  }
  concat <- if (is.null(is_concat)) {
    rlang::is_call(expr, "c")
  } else {
    is_concat(expr)
  }
  if (!concat) {
    return(NULL)
  }
  values <- lapply(static_call_args(expr), static_character_value,
                   is_concat = is_concat)
  if (any(vapply(values, is.null, logical(1)))) {
    return(NULL)
  }
  recovered <- unlist(values, use.names = FALSE)
  if (is.null(recovered)) {
    # `c()` of nothing, which names nothing.
    return(character())
  }
  recovered
}

# Required because dtplyr is an optional Suggest rather than an Import: it
# brings data.table, which reads this flag from the calling namespace.
# data.table fixes the spelling of this name, so it cannot follow the package's
# object naming convention.
.datatable.aware <- TRUE # nolint: object_name_linter.

utils::globalVariables(".data")

# Build a generated call whose export lookup runs at collection. Bind the
# `::` operator object so the lazy root cannot replace it; its symbol arguments
# print as one call by name, as in `deferred_private_call()`.
deferred_export_call <- function(namespace, name, ...) {
  helper <- rlang::call2(base::`::`, rlang::sym(namespace), rlang::sym(name))
  rlang::call2(helper, ...)
}

# Build a generated call to `namespace`'s internal `name`, looked up when the
# backend evaluates the expression. Embed the `:::` operator object so dtplyr
# cannot resolve either the helper or its namespace operator in the caller's
# lazy root. The operator's symbol arguments keep a printed query, such as
# dtplyr's `show_query()`, to one call by name.
deferred_private_call <- function(namespace, name, ...) {
  helper <- rlang::call2(base::`:::`, rlang::sym(namespace), rlang::sym(name))
  rlang::call2(helper, ...)
}

# Answer the SQL options a `verb` method's `sql_options` and dbplyr's
# deprecated `cte` argument stand for, refusing both together as dbplyr's own
# method does. A supplied `cte` carries dbplyr 2.6.0's deprecation warning.
# The caller passes its own two formals, either possibly missing.
margin_resolve_sql_options <- function(verb, sql_options, cte,
                                       frame = rlang::caller_env(),
                                       user_env = rlang::caller_env(2)) {
  rlang::check_exclusive(sql_options, cte, .require = FALSE, .frame = frame)
  if (missing(cte)) {
    return(sql_options)
  }
  lifecycle::deprecate_warn(
    "2.4.0", paste0(verb, "(cte)"),
    with = I(paste0(verb, "(sql_options = sql_options(cte = TRUE))")),
    env = asNamespace("dbplyr"), user_env = user_env
  )
  dbplyr::sql_options(cte = cte)
}
