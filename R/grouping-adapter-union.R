# The portable adapter: the `UNION ALL` composition every branch list ends in,
# the one place the package combines branches, and -- because it is also the one
# place the caller's own summary expressions are handed to a backend once per
# grouping set -- where a backend that would absorb one is refused (ADR 0025).
#
# `Reduce(dplyr::union_all, branches)` is
# quadratic in the number of branches (#111): on an eager backend each step
# re-copies the accumulated frame, and on a lazy one dbplyr re-aligns every
# branch already folded in against the branch being added. The count is 2^n for
# a cube over n dimensions, so a ten-dimension cube folds 1024 branches, and the
# local backend has no `native_grouping_sets` capability, so it always folds.
#
# There is no single linear substitution, because a branch list is eager or
# lazy depending on the input the verb was handed, and only the eager one can
# be combined in one call. The two paths below are therefore chosen from the
# branches rather than from the operation's backend: what is being combined is
# what decides, and `build_lazy_parent_mapping()` in `R/share.R` reaches this
# from every backend despite its name.
combine_margin_branches <- function(branches, preserve_labels = FALSE,
                                    rbind_branches = FALSE) {
  # An invariant, not a Package condition (ADR-0015): a plan holds at least one
  # grouping set, and the share module gates its own call on a non-empty
  # mapping list. `Reduce()` answered `NULL` here, which is not a result any
  # caller could use.
  stopifnot(is.list(branches), length(branches) > 0L)

  if (length(branches) == 1L) {
    return(branches[[1L]])
  }
  if (is.data.frame(branches[[1L]])) {
    return(bind_margin_branches(branches))
  }
  union_margin_branches(
    branches,
    preserve_labels = preserve_labels, rbind_branches = rbind_branches
  )
}

# Isolate each dtplyr Margin branch when it executes, even when a row filter
# returns its source by reference. Preparation has already refused Mutable
# steps (ADR 0029); building this step reads no rows (ADR 0020).
dtplyr_margin_input <- function(.data, backend) {
  if (!identical(backend$kind, "dtplyr")) {
    return(.data)
  }
  dtplyr_deferred_copy(isolate_dtplyr_cached_inputs(.data))
}

# Build a lazy copy of an admitted immutable dtplyr step. step_call() requires
# a string, but dt_call() preserves a computed head in the stored field.
dtplyr_deferred_copy <- function(step) {
  step_call <- utils::getFromNamespace("step_call", "dtplyr")
  step <- step_call(step, "copy")
  # Bind the generated namespace operator without changing authored calls.
  step[["fun"]] <- rlang::call2(
    base::`::`, rlang::sym("data.table"), rlang::sym("copy")
  )
  step
}

# Bind the prepared dtplyr source once per execution and give each expansion
# branch a writable copy. dtplyr evaluates locals in a fresh environment at
# execution, after the existing cached inputs have been assigned (ADR 0020).
dtplyr_expand_shared_input <- function(step) {
  dt_call <- utils::getFromNamespace("dt_call", "dtplyr")
  dt_sources <- utils::getFromNamespace("dt_sources", "dtplyr")
  step_locals <- utils::getFromNamespace("step_locals", "dtplyr")
  unique_name <- utils::getFromNamespace("unique_name", "dtplyr")
  name <- new_margin_internal_names(
    1L, c(names(dt_sources(step)), names(step[["locals"]])),
    prefix = paste0(".marginplyr_source", unique_name(), "_")
  )
  source <- step_locals(step, stats::setNames(list(dt_call(step)), name), name)
  dtplyr_deferred_copy(source)
}

# Isolate each cached-table reference in an admitted immutable dtplyr graph.
# Saved cache bindings are rebuilt from the isolated parents so later caches
# retain the same protection. This constructs deferred steps without row work.
isolate_dtplyr_cached_inputs <- function(step) {
  for (field in dtplyr_step_input_fields(step)) {
    step[[field]] <- isolate_dtplyr_cached_inputs(step[[field]])
    step[["locals"]] <- utils::modifyList(
      step[["locals"]], step[[field]][["locals"]]
    )
  }
  if (inherits(step, "dtplyr_step_assign")) {
    dt_call <- utils::getFromNamespace("dt_call", "dtplyr")
    step[["locals"]][[step[["name"]]]] <- dt_call(step[["parent"]])
    # Copy before a downstream setnames()/setorder() can write to the alias.
    return(dtplyr_deferred_copy(step))
  }
  step
}

# Preserve a prepared SQLite input as one relation before anchors and branches
# reuse it. Compound operands cannot carry an outer LIMIT or ORDER BY. Keep
# those clauses inside the rendered input, and retain its window-order metadata.
# An input carrying a Boolean-word column that
# `sqlite_unbound_subquery_input()` answers TRUE for is bound too (#1927,
# #1948). The caller supplies known column names so creating the relation
# reads nothing (ADR 0020).
sqlite_margin_input <- function(.data, backend, data_vars) {
  if (!identical(backend$kind, "sql") ||
        !inherits(dbplyr::remote_con(.data), "SQLiteConnection")) {
    return(.data)
  }
  if (is.null(.data$lazy_query$limit) &&
        length(.data$lazy_query$order_by) == 0L &&
        !(length(sqlite_boolean_columns(data_vars)) > 0L &&
            sqlite_unbound_subquery_input(.data$lazy_query))) {
    return(.data)
  }
  sql_margin_input_relation(.data, backend, data_vars)
}

# Whether an input carrying a Boolean-word column is bound by position (#1948).
# SQLite reads such a column by name only straight from a named table: in any
# subquery it gives the column a generated name. Each summary branch's key
# projection is folded into the input's outermost select or join list, which
# names every input column, so wherever that list reads from a subquery the
# word must not be read by name.
#
# The source chain is the input's select layers and the left input (`x`) of
# each `lazy_multi_join_query` (left, inner and cross joins, folded chains
# included) and `lazy_semi_join_query` (semi and anti joins). The answer is
# TRUE when the chain passes at least one join, or ends at a set operation or
# a raw `sql()` source, which is also what `collapse()` leaves. Over a chain of
# select layers ending at a bare named table it is FALSE: the alias rewrite
# reaches that table already.
#
# Two stops end the walk early:
# - a `lazy_rf_join_query` (right and full joins): answers TRUE when reached
#   beneath another layer or join and its left input is a bare named table
#   (#2011), and FALSE otherwise. Directly under the verb the join is already
#   outermost, and non-bare left inputs stay unbound (#1940);
# - a `lazy_multi_join_query` whose select list takes a Boolean-word column
#   from a right input that is not a bare table and names it there, which
#   answers FALSE. Native dbplyr fails over that name too, so binding would
#   only change the SQL of a call that fails either way (#1940). dbplyr 2.6.0's
#   unexported `join_can_use_star()` decides whether it writes that input's
#   star instead, which names nothing.
sqlite_unbound_subquery_input <- function(query) {
  joined <- FALSE
  above <- FALSE
  repeat {
    if (inherits(query, "lazy_rf_join_query")) {
      return(above && sqlite_bare_table(query$x))
    }
    if (inherits(query, "lazy_multi_join_query")) {
      if (sqlite_join_names_right_word(query)) {
        return(FALSE)
      }
      joined <- TRUE
    } else if (inherits(query, "lazy_semi_join_query")) {
      joined <- TRUE
    } else if (!inherits(query, "lazy_select_query")) {
      break
    }
    above <- TRUE
    query <- query$x
  }
  joined || inherits(query, c("lazy_union_query", "lazy_set_op_query")) ||
    (inherits(query, "lazy_base_remote_query") && inherits(query$x, "sql"))
}

# Whether `join`, a `lazy_multi_join_query`, names in its select list a
# Boolean-word column it takes from a right input that is not a bare table.
sqlite_join_names_right_word <- function(join) {
  vars <- join$vars
  word_var <- sqlite_boolean_word(vars$var)
  inputs <- c(list(join$x), join$joins$table)
  for (i in unique(vars$table[vars$table != 1L & word_var])) {
    bare <- sqlite_bare_table(inputs[[i]])
    # A copy of dbplyr 2.6.0's unexported `join_can_use_star()`.
    at <- which(vars$table == i)
    input_vars <- dbplyr::op_vars(inputs[[i]])
    starred <- length(input_vars) > 1L &&
      identical(vars$var[at], input_vars) &&
      identical(vars$name[at], input_vars) && all(diff(at) == 1L)
    if (!bare && !starred) {
      return(TRUE)
    }
  }
  FALSE
}

# Render a SQL input with only its known public columns, retaining window-order
# metadata and keeping SQLite Boolean-word aliases outside opaque SQL. The
# enclosing SELECT keeps selection clauses inside each compound operand.
sql_margin_input_relation <- function(.data, backend, data_vars) {
  input_order <- dbplyr::op_sort(.data)
  input_anchor <- sql_margin_source_anchor(.data)
  # Keep Boolean-word names out of the opaque input SQL (#826).
  con <- dbplyr::remote_con(.data)
  boolean_columns <- if (inherits(con, "SQLiteConnection")) {
    sqlite_boolean_columns(data_vars)
  } else {
    character()
  }
  private_names <- new_margin_internal_names(
    length(boolean_columns), data_vars, prefix = "..marginplyr_input_",
    backend = backend
  )
  if (length(boolean_columns) > 0L) {
    if (inherits(.data, "marginplyr_sqlite_typed_result") &&
          sqlite_typed_result_direct(.data)) {
      # The companion already isolates source aliases; keep its output names
      # private before SQLite can lose Boolean-word aliases in a subquery.
      .data <- sqlite_boolean_query(
        attr(.data, "marginplyr_typed_union"), source = NULL,
        aliases = stats::setNames(private_names, boolean_columns),
        public = FALSE
      )
    } else if (sqlite_select_chain_names_word(.data$lazy_query)) {
      .data <- sqlite_boolean_source_in_place(
        .data, stats::setNames(private_names, boolean_columns), backend
      )
    } else {
      .data <- sqlite_boolean_input_relation(
        .data, stats::setNames(private_names, boolean_columns)
      )
    }
    data_vars[match(boolean_columns, data_vars)] <- private_names
    if (".env" %in% data_vars) {
      .data <- sql_quote_generated_columns(.data)
    }
  }
  if (inherits(backend$dialect, "sql_dialect_mssql") &&
        is.null(.data$lazy_query$limit)) {
    # SQL Server forbids an unbounded ORDER BY inside a derived table (#994).
    # Its window ordering is retained separately in input_order.
    .data$lazy_query$order_by <- NULL
  }
  input_sql <- sql_render_layers(.data)
  input_sql <- dbplyr::sql_query_select(
    con, dbplyr::escape(dbplyr::ident(data_vars), con = con),
    dbplyr::sql_query_wrap(con, input_sql)
  )
  relation <- dplyr::tbl(con, input_sql, vars = data_vars)
  if (length(boolean_columns) > 0L) {
    source <- relation$lazy_query
    relation <- sql_rename_columns(
      relation, stats::setNames(private_names, boolean_columns)
    )
    if (".env" %in% data_vars) {
      # Restoring Boolean names creates another projection before finalization.
      relation <- sql_quote_generated_columns(relation)
    }
    attr(relation, "marginplyr_boolean_input_query") <- source
  }
  relation <- restore_input_window_order(relation, input_order)
  if (!is.null(input_anchor)) {
    attr(relation, "marginplyr_input_anchor") <- list(
      query = relation$lazy_query, anchor = input_anchor
    )
  }
  relation
}

# Recover a direct SQLite result's zero-row public type anchor across input
# enclosure. A changed lazy query no longer owns that anchor (ADR 0031).
sql_margin_source_anchor <- function(.data) {
  if (inherits(.data, "marginplyr_sqlite_typed_result") &&
        sqlite_typed_result_direct(.data)) {
    anchor <- attr(.data, "marginplyr_public_anchor")
    aliases <- attr(.data, "marginplyr_boolean_aliases")
    if (length(aliases) > 0L) {
      anchor <- sql_rename_columns(anchor, aliases)
    }
    attr(anchor, "marginplyr_declared_types") <-
      attr(.data, "marginplyr_declared_types")
    attr(anchor, "marginplyr_collect_errors") <-
      attr(.data, "marginplyr_anchor_collect_errors")
    return(anchor)
  }
  input <- attr(.data, "marginplyr_input_anchor")
  if (!is.null(input) && identical(.data$lazy_query, input$query)) {
    return(input$anchor)
  }
  NULL
}

# A generic SQL backend has no schema-only prototype. SQLite consequently
# reports a compound column of all SQL NULLs as logical when the omitted branch
# is first, even if another branch passes a character dimension through. A
# zero-row anchor keeps each carried source column in the first SELECT without
# reading it. Declared output columns use a top-level SQL cast so SQLite
# assigns their types when `compute()` creates an empty table. Source displays
# are dimensions the arms carry as text under a display label; they cast the
# source reference to text, which keeps its SQLite collation and gives a server
# that types a set operation strictly one type across the arms (#1586).
# The query executes only when the caller collects or computes the result
# (ADR 0020).
sql_margin_type_anchor <- function(.data, branch, source_columns,
                                   declared_types = character(),
                                   source_displays = character()) {
  branch_columns <- all_col_names(branch)
  source_columns <- intersect(
    setdiff(source_columns, names(declared_types)), branch_columns
  )
  .data <- sql_margin_source_anchor(.data) %||% .data
  if (inherits(.data$lazy_query, "lazy_select_query")) {
    # The anchor is the first compound operand, which cannot carry an ORDER BY
    # or row limit, and over zero rows neither changes a column (#1643).
    .data$lazy_query$limit <- NULL
    .data$lazy_query$order_by <- NULL
  }
  aliases <- character()
  if (inherits(dbplyr::remote_con(.data), "SQLiteConnection")) {
    if (length(sqlite_boolean_columns(source_columns)) == 0L &&
          sqlite_select_chain_names_word(.data$lazy_query,
                                         over_select = TRUE)) {
      # Such a layer fails wherever the input is read whole, so the anchor
      # reads only the columns it projects (#1958).
      .data <- sql_select_columns(.data, source_columns)
    }
    aliases <- sqlite_boolean_query_aliases(.data)
    aliases <- aliases[intersect(names(aliases), margin_col_names(.data))]
    if (length(aliases) > 0L) {
      .data <- sqlite_boolean_input_relation(.data, aliases)
    }
  }
  sql_types <- c(integer = "INTEGER", double = "REAL",
                 character = "TEXT")
  projections <- stats::setNames(lapply(branch_columns, function(name) {
    if (name %in% source_columns) {
      column <- sqlite_boolean_names(name, aliases)
      if (name %in% source_displays) {
        return(rlang::expr(as.character(!!dbplyr::ident(column))))
      }
      return(rlang::sym(column))
    }
    if (name %in% names(declared_types)) {
      return(dbplyr::sql(paste0(
        "CAST(NULL AS ", sql_types[[declared_types[[name]]]], ")"
      )))
    }
    NA
  }), branch_columns)
  anchor <- sql_filter_constant(.data, FALSE)
  # dbplyr takes time quadratic in the number of expressions `mutate()` and
  # `transmute()` are handed and linear in the number `select()` is, so only
  # the columns that are not a plain source reference are computed (#1997).
  plain <- vapply(projections, is.symbol, logical(1))
  sources <- branch_columns
  sources[plain] <- vapply(projections[plain], as.character, character(1))
  # A computed column named like a source a plain column reads -- a caller's
  # output spelled as a SQLite boolean alias -- would replace that source
  # before `select()` read it, so such an anchor keeps the one `transmute()`.
  if (any(branch_columns[!plain] %in% sources[plain])) {
    return(dplyr::transmute(anchor, !!!projections))
  }
  if (!all(plain)) {
    anchor <- sql_mutate_columns(anchor, projections[!plain])
  }
  sql_select_columns(anchor, stats::setNames(sources, branch_columns))
}

# `dots` are the caller's summaries and `type_states` what evaluating each
# unnamed one recorded. `source_data` is an sf input.
injected_sf_geometry <- function(result, source_data, dots, type_states) {
  geometry <- attr(source_data, "sf_column")
  geometries <- names(result)[vapply(result, inherits, logical(1), "sfc")]
  if (!identical(geometries, geometry)) {
    return(FALSE)
  }
  proxy <- vctrs::vec_slice(margin_column_source(source_data), 0L)
  dot_names <- rlang::names2(dots)
  for (i in seq_along(dots)) {
    ptype <- type_states[[i]]$ptype
    # A frame value discards its Assigned summary name (ADR 0028).
    if (nzchar(dot_names[[i]]) && !is.data.frame(ptype)) {
      outputs <- dot_names[[i]]
    } else {
      expr <- rlang::quo_get_expr(dots[[i]])
      kind <- data_frame_valued_summary_kind(expr)
      outputs <- if (!is.null(kind) && kind %in% c("across", "pick")) {
        known_data_frame_output_names(
          expr, rlang::quo_get_env(dots[[i]]), proxy
        )
      } else if (is.data.frame(ptype)) {
        names(ptype)
      } else if (!is.null(ptype)) {
        rlang::as_label(expr)
      } else {
        character()
      }
      if (length(outputs) == 0L) {
        return(FALSE)
      }
    }
    if (geometry %in% outputs) {
      return(FALSE)
    }
  }
  TRUE
}

# Combine eager branches with the same columns in one pass, preserving their
# names. The column check retains `union_all()`'s strictness: filling a
# missing column would hide a defect in the branch builders.
bind_margin_branches <- function(branches) {
  check_branch_columns(branches)
  labels <- combine_margin_column_labels(branches)
  template <- branches[[1L]]
  public_names <- names(branches[[1L]])
  private_names <- paste0(
    "marginplyr_column_", seq_along(public_names), recycle0 = TRUE
  )
  branches <- lapply(branches, function(branch) {
    columns <- names(branch)
    if (anyDuplicated(columns) || !all(nzchar(columns))) {
      vctrs::vec_as_names(columns, repair = "check_unique")
    }
    # Protect exact public names, including triple-dot suffixes (#784), while
    # leaving vector-internal name repair to ordinary vctrs combination.
    rename_margin_branch_columns(branch, public_names, private_names)
  })
  result <- withCallingHandlers(
    vctrs::vec_rbind(!!!branches),
    vctrs_error_incompatible_type = function(cnd) {
      stop(restore_margin_combine_args(cnd, private_names, public_names))
    }
  )
  result <- rename_margin_branch_columns(result, private_names, public_names)
  if (margin_has_several_geometries(template)) {
    # The column frame bound the sets without sf's `vec_ptype2()` method,
    # which native combination reaches and which puts every `sfc` column
    # last; this puts them where it would (ADR 0044, #1925).
    geometries <- vapply(result, inherits, logical(1), "sfc")
    result <- result[c(which(!geometries), which(geometries))]
  }
  # Native union_all restores dataset metadata after its vector binding. For
  # sf, that reconstruction is also what restores a tibble backing vctrs
  # drops; sf stays outside `standard_margin_frame()`, which also gates the
  # metadata copied onto nesting cells (ADR 0044, #1905 amendment).
  if (inherits(template, "sf")) {
    result <- margin_sf_reconstruct(result, template)
  } else if (standard_margin_frame(template)) {
    result <- dplyr::dplyr_reconstruct(result, template)
  }
  restore_margin_variable_labels(result, labels)
}

# Restate a vctrs combination refusal in the caller's column names. vctrs
# writes each argument as `..<branch>$<column>` into `x_arg`, `y_arg` and the
# already-formatted message, so the private top-level name is replaced in all
# three; the condition is otherwise re-signalled as raised.
restore_margin_combine_args <- function(cnd, private_names, public_names) {
  restore <- function(arg) {
    if (!is.character(arg) || length(arg) != 1L) {
      return(arg)
    }
    parts <- regmatches(
      arg, regexec("^(\\.\\.[0-9]+\\$)([^$]+)(.*)$", arg)
    )[[1L]]
    index <- match(parts[3L], private_names)
    if (is.na(index)) {
      return(arg)
    }
    paste0(parts[2L], public_names[[index]], parts[4L])
  }
  for (field in c("x_arg", "y_arg")) {
    private <- cnd[[field]]
    public <- restore(private)
    if (!identical(private, public)) {
      cnd$message <- gsub(
        paste0("`", private, "`"), paste0("`", public, "`"),
        cnd$message, fixed = TRUE
      )
      cnd[[field]] <- public
    }
  }
  cnd
}

# Rename a branch's known columns through dplyr so subclass metadata follows.
# Dot-dot names and sf branches with multiple geometries use a column frame,
# which `bind_margin_branches()` binds; any other sf branch is rebuilt from
# it (ADR 0044, #1950).
rename_margin_branch_columns <- function(data, from, to) {
  if (margin_has_several_geometries(data)) {
    return(rlang::set_names(
      margin_column_source(data), to[match(names(data), from)]
    ))
  }
  if (inherits(data, "sf")) {
    return(margin_sf_column_step(
      data,
      function(frame) rlang::set_names(frame, to[match(names(frame), from)]),
      rlang::set_names(to, from)
    ))
  }
  if (any(margin_dot_dot_names(c(from, to)))) {
    return(rlang::set_names(
      margin_column_source(data), to[match(names(data), from)]
    ))
  }
  rename_known_columns(data, from, to)
}

# `names()` rather than `get_col_names()`: this runs on data frames only, where
# it is exact and costs nothing per branch. Column *order* is not checked,
# because `union_all()` accepts a reordered branch and matches by name.
check_branch_columns <- function(branches) {
  expected <- names(branches[[1L]])
  for (i in seq_along(branches)[-1L]) {
    actual <- names(branches[[i]])
    if (length(actual) == length(expected) && setequal(actual, expected)) {
      next
    }
    # Branch, not grouping-set branch: the share module's denominator mappings
    # are combined here too, and they are one per set that has a coarser one
    # rather than one per set.
    stop(
      "Union branch ", i, " does not have the columns of branch 1.\n",
      "Only in branch ", i, ": ",
      toString(setdiff(actual, expected)), "\n",
      "Only in branch 1: ",
      toString(setdiff(expected, actual)),
      call. = FALSE
    )
  }
  invisible(NULL)
}

# Compare eager summary schemas before union. Differences attributable to
# unnamed frame fields are reported first; any other output one set produced
# and another did not is a summary the caller made absent there. Grouping keys
# and the placeholder are already excluded, so every output is the caller's.
# `summaries` is what `new_summary_arguments()` built for the branches.
check_eager_summary_fields <- function(schemas, call, summaries) {
  first <- schemas[[1L]]
  for (schema in schemas[-1L]) {
    fields <- union(
      intersect(setdiff(first$outputs, schema$outputs), first$fields),
      intersect(setdiff(schema$outputs, first$outputs), schema$fields)
    )
    if (length(fields) == 0L) {
      next
    }
    abort_marginplyr(c(
      paste0(
        "Unnamed frame summaries must produce consistent field names ",
        "across grouping sets."
      ),
      i = "Differing fields include {.var {fields}}.",
      i = "Use consistent fields or give the summary a name to pack it."
    ), call = call)
  }
  for (schema in schemas[-1L]) {
    absent <- union(
      setdiff(first$outputs, schema$outputs),
      setdiff(schema$outputs, first$outputs)
    )
    if (length(absent) == 0L) {
      next
    }
    absent <- absent_summary_labels(absent, summaries)
    abort_marginplyr(c(
      paste0(
        "{cli::qty(length(absent))}Summar{?y/ies} {.var {absent}} must be ",
        "present in every grouping set."
      ),
      i = paste0(
        "Return a typed missing value such as {.code NA_real_} in place of ",
        "{.code NULL}."
      )
    ), call = call)
  }
  invisible(NULL)
}

# The summaries the caller wrote that produced the `absent` outputs, given
# what `new_summary_arguments()` built. A named summary and an unnamed scalar
# are their output's name, which is how the caller reads what they wrote. An
# output neither accounts for is a column an unnamed `across()` expanded to:
# with exactly one such call that call is the summary, and with several the
# expanded names are the most that identifies them.
absent_summary_labels <- function(absent, summaries) {
  dots <- summaries$dots
  named <- nzchar(rlang::names2(dots))
  across <- !named & vapply(dots, function(dot) {
    is_across_call(rlang::quo_get_expr(dot))
  }, logical(1))
  written <- ifelse(
    named, rlang::names2(dots), summaries$frame_state$auto_names
  )[!across]
  if (all(absent %in% written) || sum(across) != 1L) {
    return(absent)
  }
  c(intersect(absent, written), summaries$labels[across])
}

# A lazy branch list has to be combined two at a time, since no backend here
# exposes an n-ary `union_all()`. Pairing adjacent branches and halving makes
# the work O(n log n) rather than quadratic and, just as importantly, bounds the
# nesting depth logarithmically: dtplyr builds one step object per pair, and
# collecting a left fold of 512 branches -- a cube over nine dimensions --
# exhausts the C stack.
#
# Re-associating is safe because `UNION ALL` concatenates, so the row sequence
# is the same however the pairs are bracketed. SQLite retains SELECT
# boundaries around compound operands. Other SQL backends let dbplyr flatten
# unions into one compound query.
union_margin_branches <- function(branches, preserve_labels = FALSE,
                                  rbind_branches = FALSE) {
  sqlite <- inherits(branches[[1L]], "tbl_lazy") &&
    inherits(dbplyr::remote_con(branches[[1L]]), "SQLiteConnection")
  if (sqlite) {
    # Keep a first-branch type anchor outermost (ADR 0031).
    first <- branches[[1L]]
    branches <- branches[-1L]
  }
  while (length(branches) > 1L) {
    if (sqlite) {
      branches <- lapply(branches, sqlite_union_operand)
    }
    n <- length(branches)
    pairs <- lapply(
      seq_len(n %/% 2L),
      function(i) {
        branch <- dplyr::union_all(branches[[2L * i - 1L]], branches[[2L * i]])
        if (preserve_labels && inherits(branch, "dtplyr_step")) {
          class(branch) <- c("marginplyr_label_union", class(branch))
        }
        if (rbind_branches && inherits(branch, "dtplyr_step")) {
          class(branch) <- c("marginplyr_bound_rows_union", class(branch))
        }
        branch
      }
    )
    branches <- if (n %% 2L == 1L) c(pairs, branches[n]) else pairs
  }
  if (sqlite) {
    return(dplyr::union_all(
      sqlite_union_operand(first), sqlite_union_operand(branches[[1L]])
    ))
  }
  result <- branches[[1L]]
  if (preserve_labels && inherits(result, "dtplyr_step")) {
    result[["marginplyr_final_union"]] <- TRUE

  }
  result
}

# A nesting caller's row union over a raw or complex column, which data.table's
# `funion()` refuses by type though its cells can hold them (#1879). Every
# other union keeps the native call.
#' @exportS3Method dtplyr::dt_call
#' @noRd
dt_call.marginplyr_bound_rows_union <- function(x, needs_copy = x$needs_copy) {
  native <- NextMethod()
  rlang::call2(
    marginplyr_private_call("bind_dtplyr_margin_rows"),
    native[[2L]], native[[3L]]
  )
}

# `funion(all = TRUE)` without its type refusal: the same name, order and
# class agreement between branches, then `rbindlist()`, which matches columns
# by position and would coerce a disagreement silently. A disagreement is a
# defect in branch construction, so it stays a bare `stop()` (ADR 0015).
bind_dtplyr_margin_rows <- function(x, y) {
  if (!identical(names(x), names(y))) {
    stop("Margin branches have different column names or order.", call. = FALSE)
  }
  x_class <- vapply(x, dtplyr_union_class, character(1))
  y_class <- vapply(y, dtplyr_union_class, character(1))
  if (!identical(x_class, y_class)) {
    column <- names(x)[which(x_class != y_class)[[1L]]]
    stop(
      "Margin branches disagree on the class of column `", column, "`.",
      call. = FALSE
    )
  }
  data.table::rbindlist(list(x, y))
}

# The class `funion()` compares between branches: the first class, with
# factor as character and integer as numeric.
dtplyr_union_class <- function(column) {
  class <- class(column)[[1L]]
  switch(class, factor = "character", integer = "numeric", class)
}

# Make a lazy SQLite branch a single SELECT operand without reading it.
# A compound needs a SELECT boundary to prevent dbplyr from flattening it.
# `seal_margin_compound()` below gives the same boundary without the
# `WHERE (1)`, but this arm's SQL is part of the direct render #1853 holds
# unchanged, so the branch keeps `filter()`.
sqlite_union_operand <- function(branch) {
  if (inherits(branch$lazy_query, "lazy_union_query")) {
    sql_filter_constant(branch, TRUE)
  } else {
    branch
  }
}

# Give a lazy Margin result's public graph one SELECT over its compound, so a
# later verb reads it as one operand: dbplyr 2.6.0 splices a compound operand
# of a set operation without parentheses (#1853). The caller holds a finished
# result whose direct execution, if any, reads a companion query instead.
seal_margin_compound <- function(result) {
  if (inherits(result, "tbl_lazy") &&
        inherits(result$lazy_query, "lazy_union_query")) {
    result$lazy_query <- dbplyr::lazy_select_query(result$lazy_query)
  }
  result
}

# Arrow's absorption marker, matched without regard to case for the warning
# phrasings before and after Arrow 17.0.0 (ADR 0025). Kept as a function so the
# local-result guard can be exercised with a missed marker.
absorbing_warning_marker <- function() {
  "pulling data into R"
}

# Recognise an absorption while its warning is being signalled. The input,
# marker, and signalling origin must all belong to Arrow; caller text alone
# does not establish absorption (ADR 0025).
is_absorbing_backend_warning <- function(cnd, .data) {
  if (!inherits(.data, arrow_input_classes())) {
    return(FALSE)
  }
  text <- conditionMessage(cnd)
  is.character(text) &&
    length(text) == 1L &&
    grepl(absorbing_warning_marker(), text, ignore.case = TRUE) &&
    warning_from_arrow()
}

# Identify the namespace that called the active warning emitter, without
# loading Arrow or inspecting data. Called synchronously from a warning handler.
warning_from_arrow <- function() {
  parents <- sys.parents()
  for (frame in rev(seq_along(parents))) {
    emitter <- sys.function(frame)
    if (!identical(emitter, base::warning) &&
          !identical(emitter, rlang::warn)) {
      next
    }
    origin <- parents[[frame]]
    # rlang::warn() delegates signalling to base::warning(). Follow that
    # emitter chain, not older Arrow frames still evaluating caller code.
    while (origin > 0L &&
             (identical(sys.function(origin), base::warning) ||
                identical(sys.function(origin), rlang::warn))) {
      origin <- parents[[origin]]
    }
    if (origin == 0L) {
      return(FALSE)
    }
    env <- environment(sys.function(origin))
    return(isNamespace(env) && getNamespaceName(env) == "arrow")
  }
  FALSE
}

# Whether the active warning was emitted by `rlang::warn()`, which delegates
# signalling to `base::warning()`. Called synchronously from a warning handler.
warning_via_rlang <- function() {
  parents <- sys.parents()
  for (frame in rev(seq_along(parents))) {
    if (identical(sys.function(frame), base::warning)) {
      origin <- parents[[frame]]
      return(origin > 0L && identical(sys.function(origin), rlang::warn))
    }
  }
  FALSE
}

# Run `run()`, which evaluates a verb on `.data` once, so that an absorption is
# refused before a row is read whatever the caller's `rlib_warning_verbosity`
# (ADR 0025, amendment for #1918). `refuse(cnd)` raises the refusal for the
# absorption warning `cnd`.
#
# Arrow signals its absorption warning through `rlang::warn()`, which signals
# nothing under `"quiet"`, so the handler would have no warning to read. For an
# Arrow input under that setting the option is scoped to `"verbose"` for the
# evaluation and the handler muffles every `rlang::warn()` it does not refuse.
# Caller code inside the evaluation therefore runs under `"verbose"`, and a
# handler of its own sees warnings `"quiet"` would have withheld; the ADR
# records that cost. A base `warning()` is not muffled. The
# scope is entered under suspended interrupts so the option is always restored,
# and `run()` alone is interruptible (`design/architecture.md`, *Exit actions
# and interrupt suspension*).
watch_for_absorption <- function(.data, refuse, run) {
  quiet <- inherits(.data, arrow_input_classes()) &&
    identical(getOption("rlib_warning_verbosity"), "quiet")
  handler <- function(cnd) {
    if (is_absorbing_backend_warning(cnd, .data)) {
      refuse(cnd)
    } else if (quiet && warning_via_rlang()) {
      rlang::cnd_muffle(cnd)
    }
  }
  if (!quiet) {
    return(withCallingHandlers(run(), warning = handler))
  }
  scoped <- function() {
    old <- options(rlib_warning_verbosity = "verbose")
    on.exit(options(old), add = TRUE)
    allowInterrupts(withCallingHandlers(run(), warning = handler))
  }
  suspendInterrupts(scoped())
}

# The label Arrow writes an absorbed expression by, reproduced so that the
# expression marginplyr handed it can be recognised in the warning it rendered.
# Arrow deparses the expression, keeps the first line, and marks a longer one
# with a trailing ellipsis -- which is neither `rlang::as_label()` nor a whole
# `deparse()`.
#
# The convention is reproduced rather than the internal called, which is ADR
# 0022's rule and its reason: an internal that changed would disagree silently,
# while a convention that changed stops matching, and a label that matches
# nothing is what sends the refusal to name every summary argument instead of
# one. That degradation is the same one ADR 0022 accepts for a span it cannot
# place.
absorbed_expression_label <- function(expr) {
  lines <- deparse(expr)
  if (length(lines) > 1L) paste0(lines[[1L]], "...") else lines[[1L]]
}

# The label Arrow blamed, read off the line its warning opens with. `NA` where
# the warning does not open with one, which is not a hypothetical: the phrasing
# through Arrow 16.0.0 named the offending expression inside a sentence rather
# than on a line of its own, so every version below 17.0.0 takes the degradation
# below rather than placing the blame on one argument.
#
# `[1L]` and not `[[1L]]`, which is what lets a message holding no lines at all
# take that same route rather than a guard of its own: `character(0)[1L]` is
# `NA_character_`, and the pattern matches that no better than it matches a
# sentence. A guard would have been a branch nothing reaches, the handler being
# unable to deliver an empty message -- it matches no marker -- and a branch
# nothing executes is one nothing asserts.
absorbing_warning_label <- function(cnd) {
  first <- strsplit(conditionMessage(cnd), "\n", fixed = TRUE)[[1L]][1L]
  matched <- regmatches(first, regexec("^In (.*): *$", first))[[1L]]
  if (length(matched) == 2L) matched[[2L]] else NA_character_
}

# Which summaries the refusal names, spelled as the caller spelled them (ADR
# 0024). Arrow blames one expression at a time, so a warning it can be placed
# from names one argument; a warning it cannot names them all, which is also
# what the backstop below has to do, having no warning to read. Each of
# `dots` is a quosure, as every summary argument is from its capture at the
# public verb on (ADR 0007).
absorbed_summary_labels <- function(cnd, dots, caller_labels) {
  # The same invariant `branch_argument_map()` opens with, for the same reason
  # (ADR-0015): the pair is parallel, and a misaligned one would quote one
  # argument's expression under another argument's name -- which is the ADR
  # 0024 failure this plumbing exists to prevent, arriving silently.
  stopifnot(length(dots) == length(caller_labels))

  blamed <- absorbing_warning_label(cnd)
  if (is.na(blamed) || length(dots) == 0L) {
    return(caller_labels)
  }
  # Not `summary_argument_labels()`, which spells `name = expr` with
  # `rlang::as_label()`. What has to be recognised here is Arrow's spelling of
  # the expression alone, and the two conventions disagree in exactly the
  # places ADR 0022 records.
  labels <- vapply(
    dots,
    function(dot) {
      absorbed_expression_label(rlang::quo_get_expr(dot))
    },
    character(1),
    USE.NAMES = FALSE
  )
  matched <- which(labels == blamed)
  if (length(matched) == 1L) caller_labels[matched] else caller_labels
}

# The refusal an Absorbing backend earns, and the reason ADR 0025 chose it over
# letting the backend absorb. Both rewrites are given because the second is the
# whole of what refusing buys the caller: an absorbed summary reads every
# column of the input, including the ones it does not use, and a caller who is
# told can read fewer. A caller who is not told cannot.
#
# The summaries arrive alone in an `i` bullet, per ADR 0023's condition 2: how
# many of them there are is the caller's decision, since a warning Arrow's
# older phrasing cannot be placed from names every summary argument rather than
# one. `cli::qty()` is what carries the count across the split, the refusal
# left behind inflecting both its noun and its pronoun with the vector gone
# from the line they sit in -- the same shape as `grouping_helper_vars()`.
abort_absorbed_summary <- function(labels) {
  abort_marginplyr(c(
    paste0(
      "{cli::qty(length(labels))}Arrow cannot evaluate {?this summary/these ",
      "summaries}, so Arrow would read the whole input to compute {?it/them}:"
    ),
    i = "{.code {labels}}.",
    i = paste0(
      "Collect the Arrow input first, then call ",
      "{.fun summarize_with_margins}."
    ),
    i = paste0(
      "Collection changes the default of {.arg .check_margin_label} from ",
      "{.code FALSE} to {.code TRUE}; set it explicitly when ",
      "re-running this call."
    ),
    i = paste0(
      "Select the columns you need before collecting. Arrow reads every ",
      "column of the input, including the ones a summary does not use."
    )
  ))
}

# The caller's expressions are spliced into the `summarize()` call rather than
# forwarded through `...`, which is the shape `grouping-adapter-native.R`
# already uses. Arrow recovers the originating call from its own frame with
# `match.call()`, and a `...`-forwarding wrapper is the one shape it cannot be
# recovered from: the lookup falls through to `base::call`, and subsetting an
# object of type `"special"` raises an untyped error where the backend's own
# answer belonged (#254).
#
# `caller_labels` is `new_summary_arguments()`'s, parallel to `dots`, and is
# what makes the refusal name what the caller wrote rather than what the branch
# rewrote. It is required rather than defaulted: the branch's own dots are the
# rewritten ones, so a default computed from them would answer with a spelling
# ADR 0024 forbids, silently, at whichever call site forgot to pass the labels.
#
# Two things can raise the refusal and they fail in opposite directions, which
# is why both are here. The handler reads Arrow's warning, which is raised
# before the collect, so nothing is read; if the marker ever stops matching it
# does not fire at all. The guard reads the result's class, which cannot stop
# matching, but only after the branch has run. Between them the contract holds
# whichever way Arrow moves: the handler is what keeps the read from happening,
# and the guard is what keeps an absorbed result from ever being returned --
# bounded at one branch, because a Margin operation evaluates the caller's
# expression once per grouping set and this stops at the first.
#
# Over an Arrow input the guard raises the refusal rather than an internal
# invariant, and its second arm inverts that for every other lazy backend.
# Which way each falls is on the guard itself, and ADR 0025 records both. The
# maintainer's signal is `test-query-policy.R`, which fails when a read
# happens at all.
#
# `placeholder_name` names one column the branch adds to its own summary.
# `summarize_margin_union()` decides when it is needed and drops it after the
# result columns are in place.
#
# `assign_after` is a logical vector parallel to `...`, or empty. On a grouped
# dtplyr step a marked summary is an integer constant that would otherwise sit
# in the grouped `j` beside the caller's aggregates, and one constant sends the
# whole `j` out of GForce into per-group base R, which refuses an integer
# `median()` over groups of odd and even size and drops a native label (#1920).
# The step is built once from every summary. When `helpers_stay_distinct_in_j()`
# answers `TRUE` for it, the marked summaries leave that step's `j` and are
# assigned after the grouped summary, as the occurrence identifier is, and the
# columns are put back in the order `j` held them. When it answers `FALSE` the
# marks are dropped and every summary stays in `j`.
summarize_margin_branch <- function(.data,
                                    ...,
                                    .by,
                                    caller_labels,
                                    placeholder_name = NULL,
                                    native_share_outputs = character(),
                                    assign_after = logical(),
                                    sd_columns = NULL,
                                    held_keys = character(),
                                    omitted_keys = character()) {
  dots <- rlang::enquos(...)

  # The placeholder joins what dplyr is handed and not `dots`, which stays the
  # caller's: the handler below places a blamed expression in it by position,
  # and a column the caller did not write has no label to be blamed under.
  #
  # On dtplyr the placeholder is a constant: data.table returns one row for an
  # ungrouped `j` without an aggregate, and dtplyr translates `n()` to `.N`,
  # which it refuses after a caller's summary of that name (#1896).
  summarize_dots <- dots
  marked <- length(assign_after) > 0L && inherits(.data, "dtplyr_step") &&
    length(.by) > 0L
  if (marked) {
    stopifnot(length(assign_after) == length(dots))
  }
  if (!is.null(placeholder_name)) {
    summarize_dots[[placeholder_name]] <- if (inherits(.data, "dtplyr_step")) {
      rlang::quo(1L)
    } else {
      rlang::quo(dplyr::n())
    }
  }

  lambda_inputs <- NULL
  if (inherits(.data, "dtplyr_step")) {
    lambda_inputs <- resolve_dtplyr_lambda_inputs(summarize_dots, .data)
    summarize_dots <- lambda_inputs$dots
  }

  # A summary's name is an output name, so the summaries reach dplyr's dynamic
  # dots and no name is matched to a formal of the dispatched method, such as
  # sf's `do_union` or a generated `.by` (#1892, #970). Arrow keeps early
  # injection, which lets it recover the originating call when reporting an
  # absorbing summary; its method has no formal a summary name could match
  # but a partial `.data`, which still takes dynamic dots.
  #
  # Under early injection each quosure is spliced as `!!quosure`, not bare.
  # Capturing a bare quosure literal walks into it and evaluates an injected
  # `.data[[key]]` subscript in this frame rather than the quosure's
  # environment; dplyr's own `!!` returns the quosure whole (ADR 0007, #1665).
  #
  # An sf set with no geometry key is grouped rather than passed as `.by`:
  # sf's grouped method unions each group's geometry, where its `.by` path
  # refuses more than one row (ADR 0044, #1891). Keys arrive under private
  # names, so a geometry key is recognised by its class, not its name. A set
  # with no key stays on `.by`, which gives it its one row. Grouping turns
  # a data-frame-backed sf into a tibble-backed one, so that class is dropped
  # again and the `sfc` columns put last, which is what `.by` returns on that
  # backing.
  run_summary <- function(summary_input) {
    summary_by <- rlang::expr(dplyr::all_of(!!.by))
    groups <- NULL
    sf_set <- inherits(summary_input, "sf") && length(.by) > 0L
    if (sf_set) {
      sf_set <- !any(vapply(.by, function(key) {
        inherits(summary_input[[key]], "sfc")
      }, logical(1)))
    }
    tibble_input <- inherits(summary_input, "tbl_df")
    if (sf_set) {
      summary_input <- dplyr::group_by(
        summary_input, dplyr::across(dplyr::all_of(.by))
      )
      summary_by <- NULL
      groups <- "drop"
    }
    grouped <- sql_group_columns(summary_input, .by)
    if (!is.null(grouped)) {
      summary_input <- grouped
      summary_by <- NULL
      groups <- "drop"
    }
    data_prefixes <- c(".", ".d", ".da", ".dat", ".data")
    arrow_input <- inherits(summary_input, arrow_input_classes())
    if (!arrow_input) {
      result <- dplyr::summarize(
        .data = summary_input,
        !!!summarize_dots,
        .by = !!summary_by,
        .groups = groups
      )
    } else if (any(names(summarize_dots) %in% data_prefixes)) {
      # `!!!` stays in the call with the list as its operand, so dplyr still
      # splices the summaries as dynamic dots, while the call Arrow recovers
      # holds every value it re-evaluates.
      result <- eval(rlang::call2(
        quote(dplyr::summarize),
        .data = quote(summary_input),
        call("!", call("!", call("!", summarize_dots))),
        .by = summary_by,
        .groups = groups
      ))
    } else {
      unquoted_dots <- lapply(summarize_dots, function(dot) {
        call("!", call("!", dot))
      })
      # Arrow evaluates the call it recovers outside this frame, so `groups`
      # is injected as a value, as `.by` is.
      result <- rlang::inject(dplyr::summarize(
        .data = summary_input,
        !!!unquoted_dots,
        .by = !!summary_by,
        .groups = !!groups
      ))
    }
    if (sf_set && !tibble_input) {
      class(result) <- setdiff(class(result), c("tbl_df", "tbl"))
      result <- margin_sf_column_step(result, function(frame) {
        geometries <- vapply(frame, inherits, logical(1), "sfc")
        frame[c(which(!geometries), which(geometries))]
      })
    }
    result
  }
  result <- watch_for_absorption(
    .data,
    function(cnd) {
      abort_absorbed_summary(absorbed_summary_labels(cnd, dots, caller_labels))
    },
    function() run_summary(.data)
  )

  if (inherits(result, "dtplyr_step")) {
    # Before the passes below, which read the caller's names in `j`.
    result <- restore_dtplyr_pronouns(result, lambda_inputs)
    after_names <- NULL
    if (marked && helpers_stay_distinct_in_j(
      result, rlang::names2(dots)[assign_after]
    )) {
      after_names <- rlang::names2(dots)[assign_after]
      written_names <- names(result$parent$j)[-1L]
      result <- remove_j_outputs(result, after_names)
    }
    result <- prepare_dtplyr_j(
      result, sd_columns, rlang::set_names(.by, held_keys), omitted_keys
    )
    result <- protect_dtplyr_share_measure(result)
    result <- native_margin_scalar_step(result, native_share_outputs)
    if (length(after_names) > 0L) {
      grouped_order <- margin_col_names(result)
      # After the native step, which reads the grouped `j` as the top node.
      result <- dplyr::mutate(
        result,
        !!!lapply(dots[assign_after], function(dot) {
          unwrap_share_ordinary_check(rlang::quo_get_expr(dot))
        })
      )
      result <- dplyr::select(result, dplyr::all_of(order_after_dot_outputs(
        grouped_order, .by, after_names, written_names
      )))
    }
  }

  # A lazy input whose branch came back local was read, and both arms of this
  # are that one fact. Which arm depends on who did the reading, and ADR 0025's
  # *How the refusal is raised* is authoritative for why each falls where it
  # does.
  #
  # The second arm is also what catches a branch list that is part local and
  # part lazy, which `combine_margin_branches()` does not: a lazy-first mix is
  # accepted by `union_all()` and collects to the combined rows.
  if (!is.data.frame(.data) && is.data.frame(result)) {
    if (inherits(.data, arrow_input_classes())) {
      abort_absorbed_summary(caller_labels)
    }
    stop(
      "A lazy input produced a local summary branch, which no backend does.\n",
      "Branch class: ",
      toString(class(result)),
      call. = FALSE
    )
  }
  result
}

# Attach the occurrence identifier. The caller marks a columnless branch on
# a backend that would create a row by assigning a scalar to it (#184).
add_grouping_set_id <- function(result,
                                set_id_name,
                                set_id,
                                empty_columnless_branch) {
  if (is.null(set_id_name)) {
    return(result)
  }
  value <- if (empty_columnless_branch) integer() else as.integer(set_id)
  # Injected for the same reason as the factor methods: a bare `set_id` here
  # resolves against the data mask first, so a grouping column of that name
  # would number every row from its own values instead of the branch's
  # grouping-set id.
  margin_safe_column_reads(
    result,
    if (inherits(result, "dtplyr_step")) set_id_name else character(),
    function(source, safe_name) {
      mutate_known_values(
        source, stats::setNames(list(value), safe_name(set_id_name))
      )
    }
  )
}

# Redirect reads of the columns `keys` names to the copies it maps them to,
# such as `g`, `.data$g` or `.data[[nm]]`. On dtplyr this runs before calls
# such as dplyr::n() become engine reads. With `index_only`, as on Arrow, a
# bare name and `.data$g`, which Arrow's column pruning sees, stay as written,
# and a pronoun such as `.data[["k"]]` or `.data$"k"` is redirected. Only there
# are `(.data)` and an `exact` argument read through: dtplyr reads
# `(.data)[[nm]]` and `.data[[nm, exact = TRUE]]` from a `.data` the caller
# binds.
rewrite_key_read <- function(expr, keys, env, bound = character(),
                             index_only = FALSE) {
  if (!index_only && is_name_part(expr) &&
        rlang::as_name(expr) %in% setdiff(names(keys), bound)) {
    return(rlang::sym(keys[[rlang::as_name(expr)]]))
  }
  if (!rlang::is_call(expr) ||
        !any(all.names(expr) %in% c(names(keys), ".data"))) {
    return(expr)
  }
  # A Grouping helper takes the names of the plan, not their copies.
  if (rlang::is_call(expr, c("::", ":::")) ||
        !is.null(grouping_helper_name(expr))) {
    return(expr)
  }
  if (rlang::is_quosure(expr)) {
    env <- rlang::quo_get_env(expr)
  }
  if (is_parenthesized(expr)) {
    expr[[2L]] <- rewrite_key_read(expr[[2L]], keys, env, bound, index_only)
    return(expr)
  }
  if (index_only && rlang::is_call(expr, "[[", n = 3L) &&
        identical(names(expr)[[3L]], "exact")) {
    expr <- expr[c(1L, 2L, 4L, 3L)]
  }
  if (rlang::is_call(expr, c("$", "@", "[["), n = 2L) ||
        (index_only && rlang::is_call(expr, "[[", n = 3L) &&
           identical(names(expr)[[4L]], "exact"))) {
    if (rlang::is_symbol(expr[[2L]], ".env")) {
      return(expr)
    }
    if (rlang::is_call(expr, c("$", "[[")) &&
          is_key_read_pronoun(expr[[2L]], index_only) &&
          !".data" %in% bound) {
      if (rlang::is_call(expr, "[[") && !rlang::is_string(expr[[3L]])) {
        # dtplyr evaluates the index in its quosure environment. Map the
        # resulting name there, leaving that evaluation to dtplyr.
        # Arrow's summarise() keeps only the columns all.vars() finds, so there
        # the copies are named as arguments too.
        expr[[3L]] <- rlang::call2(
          summary_key_alias_head(), expr[[3L]], keys,
          !!!if (index_only) rlang::syms(unname(keys))
        )
        return(expr)
      }
      if (index_only && rlang::is_call(expr, "$") &&
            !rlang::is_string(expr[[3L]])) {
        return(expr)
      }
      name <- rlang::as_name(expr[[3L]])
      if (name %in% names(keys)) {
        return(rlang::sym(keys[[name]]))
      }
      return(expr)
    }
    if (rlang::is_call(expr, c("$", "@"))) {
      # `[[<-` would drop the object of `NULL$key`.
      expr[2L] <- list(
        rewrite_key_read(expr[[2L]], keys, env, bound, index_only)
      )
      return(expr)
    }
  }
  if (rlang::is_call(expr, "function")) {
    bound <- union(bound, names(function_formal_defaults(expr)))
  }
  rewrite <- function(part) {
    rewrite_key_read(part, keys, env, bound, index_only)
  }
  if (rlang::is_call(expr, c("<-", "=", "<<-"), n = 2L) &&
        is_name_part(expr[[2L]])) {
    # `[[<-` would drop the value of `key <- NULL`.
    expr[3L] <- list(rewrite(expr[[3L]]))
    return(expr)
  }
  if (rlang::is_call(expr, "for", n = 3L) && is_name_part(expr[[2L]])) {
    inner <- static_loop_bound_names(expr, bound, list(env = env))
    # `[[<-` would drop the sequence or the body of `for (i in NULL) NULL`.
    expr[3L] <- list(rewrite(expr[[3L]]))
    expr[4L] <- list(
      rewrite_key_read(expr[[4L]], keys, env, inner, index_only)
    )
    return(expr)
  }
  if (rlang::is_call(expr, "{")) {
    return(map_call_parts(expr, function(part, index) {
      rewritten <- rewrite_key_read(part, keys, env, bound, index_only)
      bound <<- static_statement_bound_names(part, bound, list(env = env))
      rewritten
    }))
  }
  name <- static_call_name(expr)
  if (any(name %in% c("with", "eval", "evalq")) &&
        is_known_package_call(expr, name, bound, list(env = env))) {
    fn <- get(name, envir = baseenv())
    args <- static_matched_arguments(expr, fn)
    if (is.null(args)) return(expr)
    if (identical(name, "with") || "envir" %in% names(args)) {
      # Keep language evaluated in an independent mask as written. eval()
      # still evaluates the expression that supplies that language here.
      outer <- names(args) != "expr" | identical(name, "eval")
      args[outer] <- lapply(args[outer], rewrite)
      return(rebuild_static_call(expr, args))
    }
  }
  rewrite_evaluated_call_parts(expr, rewrite)
}

# Whether `x`, the object a `$` or `[[` call subsets, is the data pronoun
# `rewrite_key_read()` redirects through.
is_key_read_pronoun <- function(x, index_only) {
  rlang::is_symbol(if (index_only) unparenthesized_value(x) else x, ".data")
}

# Resolve the one name supplied by a data pronoun, retaining unmatched names
# and invalid indexes for the backend's usual lookup and diagnostic.
summary_key_alias <- function(name, keys, ...) {
  if (rlang::is_string(name) && name %in% names(keys)) keys[[name]] else name
}

# The head a rewritten pronoun index calls `summary_key_alias()` by. Arrow
# compares a deparsed call head with one name, and the closure itself deparses
# to several lines.
summary_key_alias_head <- function() {
  rlang::call2(":::", quote(marginplyr), quote(summary_key_alias))
}

# `rewrite_key_read()` on dtplyr, without the `.fns` that dtplyr evaluates in
# the caller's frame, where a key's name is the caller's variable (#2207).
rewrite_dtplyr_key_read <- function(expr, keys, env) {
  caller_fns <- list()
  hide <- function(node) {
    if (rlang::is_quosure(node)) {
      return(rlang::quo_set_expr(node, hide(rlang::quo_get_expr(node))))
    }
    if (!is.call(node)) {
      return(node)
    }
    if (rlang::is_call(node, c("across", "if_any", "if_all"))) {
      parsed <- parse_across_arguments(node)
      if (is_dtplyr_caller_fns(parsed$fns)) {
        name <- new_margin_internal_names(
          1L, c(all.names(expr), names(caller_fns), keys),
          prefix = "..marginplyr_fns_"
        )
        caller_fns[[name]] <<- alias_dtplyr_lambda_call(parsed$fns, keys)
        node[[parsed$fns_index + 1L]] <- rlang::sym(name)
      }
    }
    for (i in seq_along(node)) {
      if (is.call(node[[i]])) {
        node[[i]] <- hide(node[[i]])
      }
    }
    node
  }
  restore <- function(node) {
    if (rlang::is_quosure(node)) {
      return(rlang::quo_set_expr(node, restore(rlang::quo_get_expr(node))))
    }
    if (!is.call(node)) {
      return(node)
    }
    for (i in seq_along(node)) {
      if (is_name_part(node[[i]]) &&
            as.character(node[[i]]) %in% names(caller_fns)) {
        node[[i]] <- caller_fns[[as.character(node[[i]])]]
      } else if (is.call(node[[i]])) {
        node[[i]] <- restore(node[[i]])
      }
    }
    node
  }
  hidden <- hide(expr)
  rewritten <- rewrite_key_read(hidden, keys, env)
  if (length(caller_fns) == 0L) rewritten else restore(rewritten)
}

# dtplyr reads a `~` lambda, a quosure and the entries of a `list()` beside the
# columns. A quosure is a `~` call.
is_dtplyr_caller_fns <- function(fns) {
  is_name_part(fns) || is_dtplyr_evaluated_fns(fns)
}

is_dtplyr_evaluated_fns <- function(fns) {
  is.call(fns) && !rlang::is_call(fns, c("list", "~"))
}

# Only its value shows whether a call returns a lambda. The call stays unquoted,
# so that the later rewrites and the key-read check still see into it.
alias_dtplyr_lambda_call <- function(fns, keys) {
  if (!is.call(fns) || rlang::is_call(unparenthesized_value(fns), "function")) {
    return(fns)
  }
  rlang::call2(marginplyr_private_call("alias_dtplyr_lambda"), fns, keys)
}

# `fns` is written as a call that dtplyr would evaluate where this one is made.
alias_dtplyr_lambda <- function(fns, keys) {
  funs <- substitute(fns)
  env <- parent.frame()
  # As in `check_dtplyr_evaluated_fns()`, a `return()` in `funs` ends here.
  fns <- eval(funs, env)
  if (rlang::is_call(fns, "list")) {
    for (i in seq_along(fns)[-1L]) {
      if (rlang::is_call(fns[[i]], "~")) {
        fns[[i]] <- alias_dtplyr_lambda_reads(fns[[i]], keys)
      }
    }
    return(fns)
  }
  if (rlang::is_call(fns, "~")) alias_dtplyr_lambda_reads(fns, keys) else fns
}

# dtplyr translates a lambda a call returns without the input, so a bare name
# finds no column there.
alias_dtplyr_lambda_reads <- function(lambda, keys) {
  quosures <- list()
  hide_quosures <- function(part) {
    if (!is.call(part)) {
      return(part)
    }
    if (rlang::is_quosure(part)) {
      name <- new_margin_internal_names(
        1L, c(all.names(lambda), names(quosures), keys),
        prefix = "..marginplyr_lambda_quosure_"
      )
      quosures[[name]] <<- part
      return(rlang::sym(name))
    }
    for (i in seq_along(part)) {
      if (is.call(part[[i]])) {
        part[[i]] <- hide_quosures(part[[i]])
      }
    }
    part
  }
  read_column <- function(name, translated) {
    if (translated) {
      call("$", quote(.data), name)
    } else {
      call("[[", call("list", name), 1L)
    }
  }
  rename <- function(part, env, translated) {
    if (rlang::is_symbol(part, rlang::names2(quosures))) {
      quosure <- quosures[[as.character(part)]]
      # data.table evaluates an untranslated quosure in its own environment,
      # where the key's name is the caller's.
      return(if (translated) {
        rlang::quo_set_expr(quosure, rewrite(
          rlang::quo_get_expr(quosure), rlang::quo_get_env(quosure)
        ))
      } else {
        quosure
      })
    }
    if (rlang::is_symbol(part, unname(keys))) {
      return(read_column(part, translated))
    }
    if (!is.call(part)) {
      return(part)
    }
    if (rlang::is_call(part, "[[", n = 2L) && is.call(part[[3L]]) &&
          identical(part[[3L]][[1L]], summary_key_alias_head())) {
      return(read_column(rlang::sym(eval(part[[3L]], env)), translated))
    }
    translated_args <- translated && !is_dtplyr_untranslated_call(part)
    for (i in seq_along(part)) {
      if (is_name_part(part[[i]]) || is.call(part[[i]])) {
        # dtplyr translates nothing in the head of a call.
        part[[i]] <- rename(part[[i]], env, translated_args && i > 1L)
      }
    }
    part
  }
  rewrite <- function(expr, env) {
    rename(rewrite_key_read(hide_quosures(expr), keys, env), env, TRUE)
  }
  rlang::f_rhs(lambda) <- rewrite(rlang::f_rhs(lambda), environment(lambda))
  lambda
}

# dtplyr passes the arguments of these calls to data.table as they are written,
# where a column is a bare name and there is no `.data`. It translates those of
# an inlined function that it knows, so a read there has to be right either way.
is_dtplyr_untranslated_call <- function(expr) {
  is.function(expr[[1L]]) ||
    rlang::is_call(expr, c("n_distinct", "$", "[["))
}

# Retain caller environments, and dtplyr's auto-name for each rewritten dot
# that is no `across()`, which names its own outputs.
rewrite_key_dots <- function(dots, keys, index_only = FALSE) {
  output_names <- rlang::names2(dots)
  for (i in seq_along(dots)) {
    dot <- dots[[i]]
    original <- rlang::quo_get_expr(dot)
    env <- rlang::quo_get_env(dot)
    expr <- if (index_only) {
      rewrite_key_read(original, keys, env, index_only = TRUE)
    } else {
      rewrite_dtplyr_key_read(original, keys, env)
    }
    if (!identical(expr, original)) {
      if (!nzchar(output_names[[i]]) && !is_across_call(original)) {
        output_names[[i]] <- rlang::as_label(dot)
      }
      dots[[i]] <- rlang::quo_set_expr(dot, expr)
    }
  }
  stats::setNames(dots, output_names)
}

# Whether `expr` names one column as data.table's GForce reads it once dtplyr
# has translated it: a bare name, a `.data` read, or a quosure of either.
is_dtplyr_column_read <- function(expr) {
  if (rlang::is_quosure(expr)) {
    return(is_dtplyr_column_read(rlang::quo_get_expr(expr)))
  }
  rlang::is_symbol(expr) ||
    (rlang::is_call(expr, c("$", "[["), n = 2L) &&
       rlang::is_symbol(expr[[2L]], ".data"))
}

reads_dtplyr_key <- function(expr, keys, env) {
  # A check around this call would take it out of GForce, which computes it
  # where no `first` or `last` is bound.
  if (rlang::is_call(expr, c("first", "last"), n = 1L) &&
        is_dtplyr_column_read(expr[[2L]])) {
    return(FALSE)
  }
  expr <- hide_dtplyr_lambda_columns(expr, keys)
  marker <- new_margin_internal_names(
    1L, all.names(expr), prefix = "..marginplyr_key_read_"
  )
  rewritten <- rewrite_key_read(
    expr, rlang::set_names(rep(marker, length(keys)), keys), env
  )
  reads <- function(part) {
    if (rlang::is_symbol(part, marker)) {
      return(TRUE)
    }
    if (!is.call(part)) {
      return(FALSE)
    }
    if (rlang::is_quosure(part)) {
      return(reads(rlang::quo_get_expr(part)))
    }
    if (identical(part[[1L]], summary_key_alias_head())) {
      name <- part[[2L]]
      return(rlang::is_string(name) && name %in% keys)
    }
    if (rlang::is_call(part, "function")) {
      return(reads(part[[3L]]))
    }
    any(vapply(as.list(part), reads, logical(1)))
  }
  reads(rewritten)
}

# `expr` with the column spelled by a private name in each `~` lambda that an
# `across()`, `if_any()` or `if_all()` in it maps over columns. dtplyr knows
# these calls by name whatever their namespace, and takes a quosure for a
# lambda.
hide_dtplyr_lambda_columns <- function(expr, keys) {
  if (rlang::is_quosure(expr)) {
    return(rlang::quo_set_expr(
      expr, hide_dtplyr_lambda_columns(rlang::quo_get_expr(expr), keys)
    ))
  }
  if (!is.call(expr)) {
    return(expr)
  }
  if (rlang::is_call(expr, c("across", "if_any", "if_all"))) {
    fns_at <- parse_across_arguments(expr)$fns_index + 1L
    if (fns_at > 1L && rlang::is_call(expr[[fns_at]], "list")) {
      for (i in seq_along(expr[[fns_at]])[-1L]) {
        if (is.call(expr[[fns_at]][[i]])) {
          expr[[fns_at]][[i]] <- hide_dtplyr_fn_column(
            expr[[fns_at]][[i]], keys
          )
        }
      }
    } else if (fns_at > 1L && is.call(expr[[fns_at]])) {
      expr[[fns_at]] <- hide_dtplyr_fn_column(expr[[fns_at]], keys)
    }
  }
  for (i in seq_along(expr)) {
    if (is.call(expr[[i]])) {
      expr[[i]] <- hide_dtplyr_lambda_columns(expr[[i]], keys)
    }
  }
  expr
}

# `fn`, an entry of the `.fns` of such a call, with `.x` and `.` renamed if it
# is a `~` lambda (#2134). The key is not dropped instead, because dtplyr looks
# `.data[[".x"]]` up by the string.
hide_dtplyr_fn_column <- function(fn, keys) {
  if (is_parenthesized(fn)) {
    fn[[2L]] <- hide_dtplyr_fn_column(fn[[2L]], keys)
    return(fn)
  }
  if (!rlang::is_call(fn, "~", n = 1L)) {
    return(fn)
  }
  column <- new_margin_internal_names(
    1L, c(keys, all.names(fn)), prefix = "..marginplyr_lambda_column_"
  )
  rename_dtplyr_pronouns(fn, c(.x = column, . = column))
}

# `held` spells each key as the branch's summaries read it, so a special key is
# both its read alias and its own name. `labels` holds the caller's spelling of
# each dot. dtplyr expands only an unwrapped top-level `across()`, so there
# `wrap_dtplyr_across_key_reads()` wraps what its `.fns` compute instead.
wrap_dtplyr_key_reads <- function(dots, held, call_text, labels) {
  validators <- lapply(
    c("check_dtplyr_share_source", "check_dtplyr_share_ordinary"),
    marginplyr_private_call
  )
  output_names <- rlang::names2(dots)
  for (i in seq_along(dots)) {
    dot <- dots[[i]]
    expr <- rlang::quo_get_expr(dot)
    if (is_across_call(expr)) {
      summary <- if (nzchar(output_names[[i]])) {
        output_names[[i]]
      } else {
        labels[[i]]
      }
      dots[[i]] <- rlang::quo_set_expr(dot, wrap_dtplyr_across_key_reads(
        expr, held, rlang::quo_get_env(dot), summary, call_text
      ))
      next
    }
    if (rlang::is_call(expr) && any(vapply(
      validators, identical, logical(1), y = expr[[1L]]
    ))) {
      next
    }
    if (!reads_dtplyr_key(expr, held, rlang::quo_get_env(dot))) {
      next
    }
    if (!nzchar(output_names[[i]])) {
      output_names[[i]] <- rlang::as_label(dot)
    }
    dots[[i]] <- rlang::new_quosure(
      rlang::call2(
        marginplyr_private_call("check_dtplyr_key_read"), expr,
        summary = output_names[[i]], call_text = call_text
      ),
      env = wrapped_summary_env(dot)
    )
  }
  stats::setNames(dots, output_names)
}

# `expr` is a call `is_across_call()` accepts. Returns it unchanged unless a
# `~` lambda in its `.fns`, a `function` literal in its `list()`, or an argument
# it forwards through `...`, reads a key `held` names, or its `.fns` is a call
# dtplyr evaluates, which `check_dtplyr_evaluated_fns()` then evaluates.
wrap_dtplyr_across_key_reads <- function(expr, held, env, summary, call_text) {
  parsed <- parse_across_arguments(expr)
  fns <- unparenthesized_value(parsed$fns)
  # dtplyr takes `list` by name, whatever the caller binds to it.
  is_list <- rlang::is_call(fns, "list")
  entries <- if (is_list) static_call_args(fns) else list(fns)
  present <- !vapply(entries, rlang::is_missing, logical(1))
  # A key forwarded through `...` is read inside the function, which only a
  # lambda body can be checked around, so each function becomes the lambda
  # `inline_dtplyr_forwarded_fn()` writes. Nothing is inlined unless every
  # present entry is a name, a function, a `function` literal, a string inside
  # `list()` or a `::` or `:::` reference outside it, and outside `list()` the
  # entry is read through its parentheses.
  forwarded <- parsed$additional_args
  reading <- vapply(forwarded, function(arg) {
    !rlang::is_missing(arg) && reads_dtplyr_key(arg, held, env)
  }, logical(1))
  inline <- any(reading) && any(present) &&
    all(vapply(entries[present], function(fn) {
      if (!is_list) {
        fn <- unparenthesized_value(fn)
      }
      rlang::is_symbol(fn) || is.function(fn) ||
        rlang::is_call(fn, "function") ||
        (is_list && rlang::is_string(fn)) ||
        (!is_list && rlang::is_call(fn, c("::", ":::")))
    }, logical(1)))
  # Native dtplyr evaluates a call outside `list()`, such as a literal or a
  # name in parentheses, in the caller's frame, and does not translate a call to
  # a function given `...` by its name. So does `wrap_fn()` where each key read
  # forwarded is a one-argument `first()` or `last()`.
  # `resolve_dtplyr_lambda_head()` decides for the other literals.
  as_native <- all(vapply(
    forwarded[reading], rlang::is_call, logical(1), c("first", "last"), n = 1L
  ))
  if (!inline && is_dtplyr_evaluated_fns(parsed$fns)) {
    args <- static_call_args(expr)
    args[[parsed$fns_index]] <- rlang::call2(
      marginplyr_private_call("check_dtplyr_evaluated_fns"),
      rlang::call2(quote(base::quote), parsed$fns),
      held = held, forwards_key = any(reading), summary = summary,
      call_text = call_text
    )
    return(rebuild_static_call(expr, args))
  }
  check_call <- function(value) {
    rlang::call2(
      marginplyr_private_call("check_dtplyr_key_read"), value,
      summary = summary, call_text = call_text
    )
  }
  # What replaces `fn`, or `NULL` where `fn` stays as written.
  wrap_fn <- function(fn) {
    if (!inline && rlang::is_call(fn, "function")) {
      # The literal is called whole, so a `return()` in it is checked too.
      if (!reads_dtplyr_key(fn, held, env)) {
        return(NULL)
      }
      return(function_literal(
        alist(... = ),
        check_call(rlang::call2(
          marginplyr_private_call("call_dtplyr_literal"), call("quote", fn),
          quote(sys.call()), quote(parent.frame())
        ))
      ))
    }
    lambda <- if (inline) unparenthesized_value(fn) else fn
    if (inline) {
      # `resolve_dtplyr_lambda_head()` reads the parentheses.
      if (!is_list && rlang::is_symbol(lambda)) {
        lambda <- parsed$fns
      }
      if (as_native && !is_list && is.call(parsed$fns)) {
        lambda <- eval(parsed$fns, env)
      }
      if (as_native) {
        if (rlang::is_string(lambda)) {
          lambda <- rlang::sym(lambda)
        }
        lambda <- mark_dtplyr_part(lambda)
      }
      lambda <- inline_dtplyr_forwarded_fn(lambda, forwarded)
    }
    # A `.x` in a lambda written above is the caller's, not the column.
    judged <- if (inline) lambda else hide_dtplyr_fn_column(lambda, held)
    # A lambda can be a quosure, on which rlang deprecates `[[`.
    if (!rlang::is_call(judged, "~", n = 1L) ||
          !reads_dtplyr_key(rlang::f_rhs(judged), held, env)) {
      return(if (inline) lambda)
    }
    rlang::f_rhs(lambda) <- check_call(rlang::f_rhs(lambda))
    lambda
  }
  wrapped <- inline
  for (j in which(present)) {
    replacement <- wrap_fn(entries[[j]])
    if (!is.null(replacement)) {
      entries[[j]] <- replacement
      wrapped <- TRUE
    }
  }
  if (!wrapped) {
    return(expr)
  }
  args <- static_call_args(expr)
  args[[parsed$fns_index]] <- if (is_list) {
    rebuild_static_call(fns, entries)
  } else {
    entries[[1L]]
  }
  if (inline) {
    recognized <- c(
      parsed$cols_index, parsed$fns_index, parsed$names_index,
      parsed$unpack_index
    )
    args <- args[-setdiff(seq_along(args), recognized)]
  }
  rebuild_static_call(expr, args)
}

# Spell the generated lambdas of `dots` for dtplyr, which replaces every `.x`
# and `.` of a `~` lambda by the column (#2129). Private names stand for the
# caller's own two, which `names` maps back in the translated step, and for the
# arguments the caller forwards, which `arguments` holds translated for the
# input `data`. `names` is empty where no lambda was generated.
resolve_dtplyr_lambda_inputs <- function(dots, data) {
  generated <- vapply(dots, function(dot) {
    expr <- rlang::quo_get_expr(dot)
    is_across_call(expr) && "dtplyr_lambda_input" %in% all.names(expr)
  }, logical(1))
  if (!any(generated)) {
    return(list(dots = dots, names = character(), arguments = list()))
  }
  vars <- data$vars
  used <- unlist(lapply(dots, function(dot) {
    all.names(rlang::quo_get_expr(dot))
  }))
  private <- new_margin_internal_names(
    2L, c(vars, used), prefix = ".marginplyr_lambda_"
  )
  names(private) <- c(".x", ".")
  arguments <- list()
  dots[generated] <- lapply(dots[generated], function(dot) {
    written <- rlang::quo_get_expr(dot)
    env <- rlang::quo_get_env(dot)
    in_list <- rlang::is_call(
      unparenthesized_value(parse_across_arguments(written)$fns), "list"
    )
    resolve <- function(expr) {
      if (length(expr) > 1L && identical(expr[[2L]], dtplyr_lambda_input())) {
        for (i in seq_along(expr)[-(1:2)]) {
          if (is_name_part(expr[[i]]) || is.call(expr[[i]])) {
            name <- new_margin_internal_names(
              1L, c(vars, used, private, names(arguments)),
              prefix = ".marginplyr_argument_"
            )
            arguments[name] <<- list(
              translate_dtplyr_argument(expr[[i]], env, data, private[["."]])
            )
            expr[[i]] <- rlang::sym(name)
          }
        }
        expr <- resolve_dtplyr_lambda_head(
          expr, env, in_list, vars,
          share = "check_dtplyr_share_scalar" %in% all.names(written)
        )
        expr <- rename_dtplyr_pronouns(expr, private)
        # dtplyr returns the name a `.data$` read holds without looking it up,
        # so a `.x` the caller binds does not stand in for the column.
        expr[[2L]] <- mark_dtplyr_part(quote(.data$.x))
        return(expr)
      }
      for (i in seq_along(expr)) {
        if (is.call(expr[[i]]) && !rlang::is_quosure(expr[[i]])) {
          expr[[i]] <- resolve(expr[[i]])
        }
      }
      expr
    }
    rlang::new_quosure(resolve(written), env)
  })
  list(
    dots = dots, names = stats::setNames(names(private), private),
    arguments = arguments
  )
}

# What native dtplyr makes of `expr`, an argument `across()` forwards from
# `env`: it translates one on its own, before it calls the function with it.
# `list()` keeps an `across()` in `expr` from being read as a summary, and the
# private name `dot` a `.` something in `expr` binds from being read as `.SD`.
translate_dtplyr_argument <- function(expr, env, data, dot) {
  expr <- hide_bound_dot(expr, dot)
  step <- dplyr::summarise(
    data, marginplyr_argument = !!rlang::new_quosure(call("list", expr), env)
  )
  rename_dtplyr_pronouns(step$j[[2L]][[2L]], stats::setNames(".", dot))
}

# `keys` holds the `by` column of each key, by the caller's name of the key, and
# `omitted` the names of the keys the grouping set omits.
prepare_dtplyr_j <- function(step, columns, keys, omitted) {
  if (is.null(columns)) {
    return(step)
  }
  if (inherits(step, "dtplyr_step_group")) {
    step$parent <- prepare_dtplyr_j(step$parent, columns, keys, omitted)
    return(step)
  }
  if (!inherits(step, "dtplyr_step_subset")) {
    return(step)
  }
  vars <- step$parent$vars
  # Before `show_j_columns()`, which adds a `get` to `j`.
  if (length(keys) > 0L && !".BY" %in% vars) {
    step$j <- name_j_keys(step$j, vars, names(keys))
  }
  step$j <- show_j_columns(step$j, vars)
  # After both, which put code beside the first argument of a private call.
  step$j <- bind_nested_key_reads(step$j, keys, omitted, vars)
  step[["marginplyr_sd_columns"]] <- columns
  class(step) <- c("marginplyr_sd_columns", class(step))
  step
}

# Beside `.SDcols`, `j` sees the other columns data.table finds named in it, and
# all of them where it finds `get`.
show_j_columns <- function(expr, vars) {
  may_read_sd <- function(call) {
    any(vapply(c(".SD", "eval"), function(name) {
      columns <- if (name %in% vars) all.names(call, functions = FALSE)
      sum(all.names(call) == name) > sum(columns == name)
    }, logical(1)))
  }
  precede_j_read(expr, vars, may_read_sd, quote(base::quote(get())))
}

name_j_keys <- function(expr, vars, keys) {
  precede_j_read(
    expr, vars, function(call) may_read_dtplyr_by(call, vars),
    rlang::call2(marginplyr_private_call("name_dtplyr_by"), keys)
  )
}

may_read_dtplyr_by <- function(expr, vars) {
  readers <- c("eval", "get", "get0", "mget")
  names <- c(".BY", setdiff(readers, vars))
  isTRUE(search_language(expr, function(node, state) {
    if (is.symbol(node)) {
      return(list(value = if (as.character(node) %in% names) TRUE))
    }
    if (is.character(node)) {
      return(list(value = if (".BY" %in% node) TRUE))
    }
    if (rlang::is_quosure(node)) {
      return(list(parts = list(rlang::quo_get_expr(node))))
    }
    if (!is.call(node) && !is.pairlist(node)) {
      return(NULL)
    }
    parts <- as.list(node)
    if (is.call(node) && is_generated_private_call(node)) {
      return(list(parts = parts[2L]))
    }
    if (!rlang::is_call(node, readers)) {
      return(list(parts = parts))
    }
    if (writes_out_read(node)) list(parts = parts[-1L]) else list(value = TRUE)
  }, first = TRUE))
}

# `call` is a call of `eval()`, `get()`, `get0()` or `mget()`.
writes_out_read <- function(call) {
  if (length(call) < 2L) {
    return(FALSE)
  }
  # Not bound to a name, because an empty argument could not be read from one.
  if (rlang::is_call(call, "eval")) {
    return(!is.language(call[[2L]]) || rlang::is_call(call[[2L]], "quote"))
  }
  is.character(call[[2L]]) || rlang::is_call(call[[2L]], "c") &&
    all(vapply(as.list(call[[2L]])[-1L], is.character, logical(1)))
}

# data.table names the elements of `.BY` after the `by` columns, which are
# private copies of the keys, and fills the one list again for each group.
# Where data.table computes a call of `j` itself, the frame it evaluates a
# setting in holds no `.BY`, and one in an enclosing frame is not this list.
name_dtplyr_by <- function(keys) {
  by <- get0(".BY", parent.frame(), inherits = FALSE)
  if (!is.null(by)) {
    data.table::setattr(by, "names", keys)
  }
}

# Evaluate `statement` before the first argument of `expr` that `may_read()`
# accepts, given as a call of it alone. data.table computes some calls itself,
# by their form, so there `statement` goes into the argument. It is a call,
# because a variable in a setting such as `na.rm` rules that out.
precede_j_read <- function(expr, vars, may_read, statement) {
  is_computed <- function(call) {
    setting <- rlang::names2(call)[-(1:2)]
    plain <- length(setting) == 0L || startsWith(setting[[1L]], "na")
    if (rlang::is_call(call, "mean") && plain && length(call) <= 3L) {
      return(TRUE)
    }
    by_form <- rlang::is_call(call, c("shift", "weighted.mean")) ||
      plain && rlang::is_call(call, c(
        "first", "last", "max", "mean", "median", "min", "prod", "sd", "sum",
        "var"
      ))
    by_form && is.symbol(call[[2L]]) && as.character(call[[2L]]) %in% vars
  }
  for (i in seq_along(expr)[-1L]) {
    if (may_read(expr[c(1L, i)])) {
      part <- expr[[i]]
      goes_inside <- is.call(part) &&
        (is_generated_private_call(part) || is_computed(part))
      expr[[i]] <- if (goes_inside) {
        precede_j_read(part, vars, may_read, statement)
      } else {
        rlang::call2(quote(base::`{`), statement, part)
      }
      break
    }
  }
  expr
}

#' @exportS3Method dtplyr::dt_call
#' @noRd
dt_call.marginplyr_sd_columns <- function(x, needs_copy = x$needs_copy) {
  call <- NextMethod()
  # data.table warns where `.SDcols` is given and it finds no name in `j` that
  # can read `.SD`.
  if (any(c("get", "mget") %in% all.vars(x$j, TRUE))) {
    call[[".SDcols"]] <- x[["marginplyr_sd_columns"]]
  }
  call
}

# Write `dot` for each `.` in `expr` that a formal, a `~` lambda or a pipe
# binds. dtplyr itself reads one in an `across()` as its lambda does. Neither
# `%!>%` nor `%T>%` nor a pipe on their left binds the `.` it starts at, which
# `leading_dot` carries down that side.
hide_bound_dot <- function(expr, dot, bound = FALSE, leading_dot = FALSE) {
  if (rlang::is_symbol(expr, ".")) {
    return(if (bound) rlang::sym(dot) else expr)
  }
  if (rlang::is_quosure(expr)) {
    return(rlang::quo_set_expr(
      expr,
      hide_bound_dot(rlang::quo_get_expr(expr), dot, bound, leading_dot)
    ))
  }
  if (!is.call(expr) ||
        rlang::is_call(expr, c("across", "if_any", "if_all"))) {
    return(expr)
  }
  leading_dot <- leading_dot || is_eager_or_tee_pipe(expr)
  # `dot_binding_parts()` answers for the call inside a pair of parentheses.
  binds <- if (is_redundant_parens(expr)) {
    FALSE
  } else {
    dot_binding_parts(expr, leading_dot)
  }
  binds <- c(FALSE, binds) | bound
  for (i in seq_along(expr)[-1L]) {
    if (is_name_part(expr[[i]]) || is.call(expr[[i]])) {
      expr[[i]] <- hide_bound_dot(expr[[i]], dot, binds[[i]], leading_dot)
    }
  }
  expr
}

# Whether `fn` is evaluated in `env`, the caller's. `fn` is a `function` literal
# taken out of a `list()` and computes no source of a share. One that reads or
# calls a free name the caller does not bind, or holds one of `lookups`, stays
# in the lambda and is evaluated beside the columns.
is_dtplyr_caller_literal <- function(fn, env) {
  fn <- expose_formal_defaults(fn)
  names <- setdiff(all.names(fn), ".")
  lookups <- c("get", "get0", "mget", "exists", "eval", "evalq", "with")
  unbound <- names[!rlang::env_has(env, names, inherit = TRUE)]
  !any(lookups %in% names) &&
    !any(setdiff(unbound, all.vars(fn)) %in% free_called_names(fn)) &&
    !reads_dtplyr_key(fn, unbound, env)
}

# The names the call `expr` calls that no formal around the call binds. No
# formal in `expr` has a default.
free_called_names <- function(expr, bound = character()) {
  parts <- as.list(expr)
  if (rlang::is_call(expr, "function")) {
    bound <- c(bound, names(expr[[2L]]))
    parts <- parts[3L]
  }
  parts <- parts[vapply(parts, is.call, logical(1))]
  head <- if (is.symbol(expr[[1L]])) as.character(expr[[1L]])
  c(
    setdiff(head, bound),
    unlist(lapply(parts, free_called_names, bound = bound))
  )
}

# `expr` with the default of each formal in it moved to the head of the body,
# where `all.names()` and `reads_dtplyr_key()` see it.
expose_formal_defaults <- function(expr) {
  if (rlang::is_call(expr, "function")) {
    formals <- as.list(expr[[2L]])
    has_default <- !vapply(formals, rlang::is_missing, logical(1))
    expr[[3L]] <- rlang::call2(
      "{", !!!unname(formals[has_default]), expr[[3L]]
    )
    formals[] <- alist(x = )
    # No formals are `NULL`, which `[[<-` would take for a deletion.
    expr[2L] <- list(as.pairlist(formals))
  }
  for (i in seq_along(expr)) {
    if (is.call(expr[[i]])) {
      expr[[i]] <- expose_formal_defaults(expr[[i]])
    }
  }
  expr
}

# `expr` with the function it calls spelled for dtplyr. `env` is the caller's,
# `in_list` whether the function is an entry of a `list()`, `vars` the input's
# columns and `share` whether the call is the source of a share.
resolve_dtplyr_lambda_head <- function(expr, env, in_list, vars, share) {
  head <- expr[[1L]]
  # `expr` is also marginplyr's own `dtplyr_share_input_name()` call.
  if (share && !is_generated_private_call(expr)) {
    head <- evaluate_dtplyr_share_fn(head, env)
  }
  if (rlang::is_call(head, "function")) {
    # `rewrite_across_selection()` marks a literal it takes out of a `list()`.
    unlisted <- !is.null(attr(head, "marginplyr_unlisted", exact = TRUE))
    in_caller <- if (unlisted) {
      !share && is_dtplyr_caller_literal(head, env)
    } else {
      !in_list
    }
    if (in_caller) {
      head <- eval(head, env)
    } else if (unlisted || share) {
      # The lambda runs where the step was made, so the literal takes the
      # caller's `.x` and `.` with it. Native dtplyr does not for one in a
      # `list()`, whose oracle in a share is the local data frame, where a
      # column comes first.
      held <- intersect(c(".x", "."), all.names(expose_formal_defaults(head)))
      for (name in setdiff(held, if (share) vars)) {
        if (rlang::env_has(env, name, inherit = TRUE)) {
          # A `list()` keeps a symbol or a call from being evaluated.
          value <- list(rlang::env_get(env, name, inherit = TRUE))
          head <- rlang::call2(
            function_literal(rlang::set_names(alist(x = ), name), head),
            rlang::call2("[[", value, 1L)
          )
        }
      }
    }
  }
  # Native dtplyr evaluates a name in parentheses in the caller's frame. One the
  # caller binds to no function is left to the step's.
  name <- unparenthesized_value(head)
  if (is_parenthesized(head) && rlang::is_symbol(name)) {
    head <- get0(
      as.character(name), env, mode = "function", ifnotfound = name
    )
  }
  # dtplyr errors for a function object it finds no name for when dplyr is not
  # attached. It translates the arms of a `case_match()`, which the private
  # names hide.
  if (is.function(head) || rlang::is_call(expr, "case_match")) {
    head <- mark_dtplyr_part(head)
  }
  expr[[1L]] <- head
  expr
}

# `fn` is not marginplyr's own function.
evaluate_dtplyr_share_fn <- function(fn, env) {
  if (!is.call(fn) || rlang::is_call(fn, c("function", "::", ":::")) ||
        rlang::is_symbol(unparenthesized_value(fn))) {
    return(fn)
  }
  # `eval_tidy()` evaluates in an environment of its own below `env`.
  evaluated <- rlang::eval_tidy(
    rlang::call2(base::list, fn, rlang::call2(base::environment)), env = env
  )
  value <- evaluated[[1L]]
  if (rlang::is_formula(value)) {
    value <- rlang::as_function(value)
  }
  if (!is.function(value)) {
    return(fn)
  }
  if (!identical(environment(value), evaluated[[2L]])) {
    return(value)
  }
  literal <- function_literal(formals(value), body(value))
  attr(literal, "marginplyr_unlisted") <- TRUE
  literal
}

# Without the trailing `NULL`, rlang fails to record the calls behind an error
# the literal raises.
function_literal <- function(formals, body) {
  call("function", as.pairlist(formals), body, NULL)
}

# Rename the symbols `names` maps wherever `expr` holds them. Formals and
# argument names stay as written, because dtplyr replaces neither.
rename_dtplyr_pronouns <- function(expr, names) {
  if (is.symbol(expr)) {
    name <- as.character(expr)
    return(if (name %in% names(names)) rlang::sym(names[[name]]) else expr)
  }
  if (rlang::is_quosure(expr)) {
    return(rlang::quo_set_expr(
      expr, rename_dtplyr_pronouns(rlang::quo_get_expr(expr), names)
    ))
  }
  if (!is.call(expr)) {
    return(expr)
  }
  for (i in seq_along(expr)) {
    if (is_name_part(expr[[i]]) || is.call(expr[[i]])) {
      expr[[i]] <- rename_dtplyr_pronouns(expr[[i]], names)
    }
  }
  expr
}

# Undo in the translated step what `resolve_dtplyr_lambda_inputs()`, whose value
# `inputs` is, wrote for dtplyr alone.
restore_dtplyr_pronouns <- function(step, inputs) {
  if (inherits(step, "dtplyr_step_group")) {
    step$parent <- restore_dtplyr_pronouns(step$parent, inputs)
  } else if (length(inputs$names) > 0L) {
    step$j <- unwrap_dtplyr_lambda_call(
      rename_dtplyr_pronouns(step$j, inputs$names), inputs$arguments
    )
    outputs <- as.list(step$j)[-1L]
    # dtplyr refuses this itself, but could not see into `arguments`.
    # data.table would read the input's column.
    for (i in seq_along(outputs)) {
      if (any(all.vars(outputs[[i]]) %in% names(outputs)[seq_len(i - 1L)])) {
        rlang::abort(paste0(
          "`", names(outputs)[[i]], "` refers to a variable created earlier ",
          "in this summarise().\nDo you need an extra mutate() step?"
        ))
      }
    }
  }
  step
}

# `part` of a generated call, marked until `unwrap_dtplyr_lambda_call()` gives
# it back. dtplyr translates no call by the name of a marked head. Parentheses
# would do that, but R looks a parenthesized name up as a variable, which finds
# a column of that name.
mark_dtplyr_part <- function(part) {
  rlang::call2(dtplyr_lambda_input()[[1L]], part)
}

# Give back each part `mark_dtplyr_part()` marked in `output`, and put in
# `arguments`. dtplyr leaves some arguments as written, such as those of a
# function object it has no name for, of `n_distinct()` and of `[[`, so the
# column can still be a `.data$` read, and data.table has no `.data`.
unwrap_dtplyr_lambda_call <- function(output, arguments) {
  if (identical(output[[1L]], dtplyr_lambda_input()[[1L]])) {
    part <- output[[2L]]
    return(if (rlang::is_call(part, "$")) part[[3L]] else part)
  }
  for (i in seq_along(output)) {
    if (is.call(output[[i]]) && !rlang::is_quosure(output[[i]])) {
      output[[i]] <- unwrap_dtplyr_lambda_call(output[[i]], arguments)
    } else if (is_name_part(output[[i]]) &&
                 as.character(output[[i]]) %in% names(arguments)) {
      output[i] <- arguments[as.character(output[[i]])]
    }
  }
  output
}

# `call` is a call whose head `literal` replaces, and `env` the frame it was
# made from.
call_dtplyr_literal <- function(literal, call, env) {
  call[[1L]] <- literal
  eval(call, env)
}

# `funs` is a call that dtplyr would evaluate where this one is made, for the
# `.fns` of an `across()`, and `forwards_key` is whether that `across()`
# forwards a read of a key `held` names.
check_dtplyr_evaluated_fns <- function(funs, held, forwards_key, summary,
                                       call_text) {
  env <- parent.frame()
  # A warning raised in `funs` has this call, which dtplyr spells the same, and
  # a `return()` in it ends here.
  fns <- eval(funs, env)
  if (rlang::is_call(fns, "~", n = 1L)) {
    # The lambda can be a quosure, on which rlang deprecates `[[`.
    judged <- rlang::f_rhs(hide_dtplyr_fn_column(fns, held))
    if (reads_dtplyr_key(judged, held, environment(fns))) {
      body <- rlang::f_rhs(fns)
      if (rlang::is_symbol(body)) {
        body <- call("$", quote(.data), body)
      }
      rlang::f_rhs(fns) <- rlang::call2(
        marginplyr_private_call("check_dtplyr_key_read"), body,
        summary = summary, call_text = call_text
      )
    }
    return(fns)
  }
  if (!forwards_key || !is.function(fns)) {
    return(fns)
  }
  function(...) {
    check_dtplyr_key_read(
      call_dtplyr_literal(fns, sys.call(), parent.frame()), summary, call_text
    )
  }
}

# Return one summary value for one grouped row of a dtplyr branch.
check_dtplyr_key_read <- function(value, summary, call_text) {
  if (NROW(value) != 1L || length(value) != 1L) {
    abort_marginplyr(
      c(
        paste0(
          "Summary {.var {summary}} reads a grouping column its grouping ",
          "set holds and does not return one value per group."
        ),
        i = paste0(
          "Reduce the column to one value per group, as {.code first()} or ",
          "{.code max()} does."
        )
      ),
      class = "marginplyr_key_read_cardinality_error",
      summary = summary,
      call = if (!is.null(call_text)) parse_call_text(call_text)
    )
  }
  value
}

# The summary expression inside the cardinality check a call with a share
# wraps around an ordinary summary, or `expr` itself where there is no wrapper.
# A helper's single value always satisfies that check, so a helper assigned
# after the grouped summary drops it.
unwrap_share_ordinary_check <- function(expr) {
  if (rlang::is_call(expr) &&
        identical(expr[[1L]],
                  marginplyr_private_call("check_dtplyr_share_ordinary"))) {
    expr[[2L]]
  } else {
    expr
  }
}

# Which summaries are nothing but one Grouping helper, and can leave a grouped
# dtplyr `j` and be assigned after the grouped summary (#1920), or empty when
# none can.
# A summary is kept in `j` when it is unnamed, when its name repeats, when a
# summary that is not a named, unrepeated helper names it as a symbol, or when
# every summary is a named, unrepeated helper: the last leaves no aggregate to
# protect and no summary for the table to start from. The caller's own
# constants are never marked, because the decision reads the expression the
# caller wrote and not the integer it was rewritten to. An `across()` naming its
# output after one is read off dtplyr's own step by
# `helpers_stay_distinct_in_j()`.
direct_helper_outputs <- function(dots) {
  output_names <- rlang::names2(dots)
  direct <- vapply(dots, function(dot) {
    !is.null(grouping_helper_name(grouping_output_leaf(
      unwrap_share_ordinary_check(rlang::quo_get_expr(dot))
    )))
  }, logical(1), USE.NAMES = FALSE)
  direct <- direct & nzchar(output_names) &
    !output_names %in% output_names[duplicated(output_names)]
  if (!any(direct) || all(direct)) {
    return(logical())
  }
  read <- unlist(lapply(
    dots[!direct], function(dot) all.names(rlang::quo_get_expr(dot))
  ), use.names = FALSE)
  direct <- direct & !output_names %in% read
  if (any(direct)) direct else logical()
}

# Whether the summaries called `leaving` can leave the `j` of a grouped dtplyr
# step and be assigned after the grouped summary (#1920). `step` is the step
# dtplyr built from every summary together, so an `across()` naming its output
# after one of them is seen as dtplyr sees it: it leaves that name twice in
# `j`. An `across()` that selects no column adds no entry, so `j` can hold
# nothing but `leaving`, and data.table returns no row for a keyed set whose
# `j` is empty. A step whose `j` is not a named call answers `FALSE`, and so
# does one whose `j` would be left empty, which leaves every helper in `j`.
helpers_stay_distinct_in_j <- function(step, leaving) {
  j <- if (inherits(step, "dtplyr_step_group")) step$parent$j
  if (!rlang::is_call(j) || is.null(names(j))) {
    return(FALSE)
  }
  entries <- names(j)[-1L]
  !anyDuplicated(entries) && !all(entries %in% leaving)
}

# The grouped step without the summaries called `names`, which
# `helpers_stay_distinct_in_j()` has found to be single entries of its `j`. The
# step is edited rather than built again, because dtplyr evaluates the
# caller's bindings and `across()` arguments each time it builds one.
remove_j_outputs <- function(step, names) {
  parent <- step$parent
  parent$j <- parent$j[!names(parent$j) %in% names]
  parent$vars <- setdiff(parent$vars, names)
  step$parent <- parent
  step$vars <- setdiff(step$vars, names)
  step
}

# The column order of a grouped dtplyr branch once its assigned-after summaries
# are back where the caller wrote them (#1920). `grouped_order` is the grouped
# result's own columns, which hold the keys and then every summary left in `j`;
# `written_names` are the names `j` held before `after_names` left it, in the
# order the summaries were written, so an unnamed summary such as `across()`
# that expands to any number of columns is already counted there. Each
# assigned-after summary goes after the columns that preceded it in `j`.
order_after_dot_outputs <- function(grouped_order,
                                    .by,
                                    after_names,
                                    written_names) {
  summary_names <- setdiff(grouped_order, c(.by, after_names))
  ordered <- summary_names
  # Later insertions shift nothing before them, so walking from the last
  # summary back keeps each anchor a position in `summary_names`.
  for (name in rev(after_names)) {
    preceding <- written_names[seq_len(match(name, written_names) - 1L)]
    ordered <- append(ordered, name, after = sum(preceding %in% summary_names))
  }
  c(.by, ordered)
}

# What a grouping set's SQL branch reads for a grouping key the caller names
# outside an aggregate: the group's key where the set holds it and NULL where
# it omits it, which is what the native adapter's one `GROUP BY GROUPING SETS`
# select list gives such a read (#1930). `select` is the branch's
# translated summary rows: dbplyr has already resolved `.data$k`, `across()`
# and local variables to bare column symbols and constants there. A symbol
# naming a grouping variable is a read of that column where dbplyr evaluates it
# as a column's value in the SQL, and only there. A symbol in any other
# position stays as the caller wrote it: the field name after `$`, which dbplyr
# reads unevaluated, and the arguments of a `c()` that dbplyr combines as R
# values, which it does everywhere but on a `case_match()` arm's left side,
# where it translates each as a value. Another translation that does not carry
# a column's SQL through belongs to that class, and nothing here recognises it.
# The branch groups by the private copies in `key_names`, which leaves the
# caller's own column ungrouped.
#
# A call decides the context of everything beneath it, against the
# connection's own `dbplyr::sql_translation()` as ADR 0009's *Grouping helper
# inside an aggregate* amendment reads it: an aggregate or window function is
# one, a plain scalar is another, and a spelling the dialect does not
# translate is a third, which may be an aggregate. A held key is read from its
# private copy, which holds the same values row by row, unless an aggregate or
# window function the dialect translates is above it, where the source column
# stays, as in the native adapter. An omitted dimension reads a missing value,
# and only where every call above it is a plain scalar, because a missing value
# inside an aggregate or an unknown call would silently change what that call
# computes. With `ident_reads` (DuckDB) every read, and otherwise an omitted
# read with an entry in `prototypes`, is an already-quoted identifier
# (`dbplyr::ident_q()`), so each translation that treats a column specially, as
# a cast, `IN`, a field read or an unquoted splice does, treats the read as it
# treats the column. With `ident_reads` a held key is its private copy and an
# omitted one is `ANY_VALUE(k) FILTER (WHERE FALSE)` over the source column, a
# NULL of that column's own type which the branch's aggregate select accepts;
# the class marks it as one read, not as a name. Otherwise a held key is its
# private copy as a symbol, and an omitted read is its prototype as an
# identifier, else `dbplyr::sql("NULL")` and not an R `NA`, because dbplyr
# takes an `NA` for one the caller wrote and `case_match()` turns it into
# `IS NULL` on an arm's left side.
#
# A formula decides nothing: the `case_when()` or `case_match()` arm it forms
# takes the context of the call around it. dbplyr's translation of
# `case_match()` refuses a subject that is neither a name nor a call, so a read
# rewritten to a missing value or to SQL is parenthesised there.
#
# `skip` names the rows the adapter owns, which are never rewritten.
resolve_sql_key_reads <- function(select,
                                  key_names,
                                  grouping_set,
                                  prototypes,
                                  con,
                                  skip = character(),
                                  ident_reads = FALSE) {
  group_vars <- names(key_names)
  rows <- which(!select$name %in% skip)
  rows <- rows[vapply(select$expr[rows], function(expr) {
    (is.call(expr) || is.symbol(expr)) && any(all.names(expr) %in% group_vars)
  }, logical(1))]
  if (length(rows) == 0L) {
    return(select)
  }
  translation <- dbplyr::sql_translation(con)
  # 0 plain scalar, 1 not translated, 2 aggregate or window: only the
  # strongest context above a read matters, so a state is the largest seen.
  call_context <- function(expr) {
    if (rlang::is_call(expr, "~")) {
      return(0L)
    }
    name <- static_call_name(expr)
    if (is.null(name)) {
      return(1L)
    }
    if (exists(name, envir = translation$aggregate, inherits = FALSE) ||
          exists(name, envir = translation$window, inherits = FALSE)) {
      return(2L)
    }
    if (exists(name, envir = translation$scalar, inherits = FALSE)) 0L else 1L
  }
  read <- function(name, context) {
    if (name %in% grouping_set) {
      if (context >= 2L) {
        NULL
      } else if (ident_reads) {
        dbplyr::ident_q(DBI::dbQuoteIdentifier(con, key_names[[name]]))
      } else {
        rlang::sym(key_names[[name]])
      }
    } else if (context == 0L) {
      if (ident_reads) {
        dbplyr::ident_q(paste0(
          "ANY_VALUE(", DBI::dbQuoteIdentifier(con, name),
          ") FILTER (WHERE FALSE)"
        ))
      } else {
        prototype <- prototypes[[name]]
        if (is.null(prototype)) {
          dbplyr::sql("NULL")
        } else {
          dbplyr::ident_q(prototype)
        }
      }
    }
  }
  rewrite <- function(expr) {
    rewrite_language(expr, function(node, context) {
      if (is_name_part(node)) {
        name <- rlang::as_string(node)
        replacement <- if (name %in% group_vars) read(name, context)
        return(list(value = replacement %||% node))
      }
      if (!rlang::is_call(node)) {
        return(list(value = node))
      }
      context <- max(context, call_context(node))
      list(
        map = function(rewrite_part) {
          subject <- case_match_subject_index(node)
          arms <- case_match_arm_indexes(node)
          map_call_parts(node, function(part, index) {
            if (reads_operand_as_text(node, index)) {
              return(part)
            }
            if (index %in% arms) {
              return(rewrite_case_match_arm(part, rewrite_part, context))
            }
            rewritten <- rewrite_part(part, context)
            if (index %in% subject && !identical(rewritten, part) &&
                  !is.symbol(rewritten) && !is.call(rewritten)) {
              rlang::call2("(", rewritten)
            } else {
              rewritten
            }
          })
        },
        finish = identity
      )
    }, state = 0L)
  }
  for (index in rows) {
    select$expr[[index]] <- rewrite(select$expr[[index]])
  }
  select
}

# Whether `expr` leaves the operand at `index` as the caller wrote it: the field
# name after `$`, or an argument of `c()`. The walk does not ask about the
# `c()` on a `case_match()` arm's left side, whose arguments
# `rewrite_case_match_arm()` rewrites as values.
reads_operand_as_text <- function(expr, index) {
  name <- static_call_name(expr)
  identical(name, "c") || (identical(name, "$") && identical(index, 2L))
}

# `arm`, a `case_match()` argument, with each value dbplyr translates on its
# left side rewritten by `rewrite_part(operand, context)`: the argument of a
# `c()` there, or the whole side. Its right side is a value as well. Anything
# but a two-sided formula is rewritten whole.
rewrite_case_match_arm <- function(arm, rewrite_part, context) {
  if (!rlang::is_call(arm, "~", n = 2L)) {
    return(rewrite_part(arm, context))
  }
  map_call_parts(arm, function(side, index) {
    if (index == 1L && rlang::is_call(side, "c")) {
      map_call_parts(side, function(value, position) {
        rewrite_part(value, context)
      })
    } else {
      rewrite_part(side, context)
    }
  })
}

# The positions of the arms of a `case_match()`: its arguments that are neither
# the subject nor `.default` nor `.ptype`; `integer()` for any other call.
case_match_arm_indexes <- function(expr) {
  subject <- case_match_subject_index(expr)
  if (length(subject) == 0L) {
    return(integer())
  }
  arg_names <- rlang::names2(static_call_args(expr))
  settings <- which(arg_names %in% c(".default", ".ptype"))
  setdiff(seq_along(arg_names), c(subject, settings))
}

# The position of the subject `case_match()` reads, which dbplyr's translation
# requires to be a name or a call; `NA` for a `case_match()` that names no
# subject, and `integer()` for any other call.
case_match_subject_index <- function(expr) {
  if (!identical(static_call_name(expr), "case_match")) {
    return(integer())
  }
  arg_names <- rlang::names2(static_call_args(expr))
  index <- match(".x", arg_names)
  if (is.na(index)) match("", arg_names) else index
}

# This is the one function in the package that evaluates the caller's own
# summary expressions more than once, so it is the one that can report an
# External condition once per grouping set and in names the caller never wrote:
# the branches group by the `..marginplyr_key_N` columns allocated below, and
# dplyr builds every context it attaches out of those. `call` is the Margin
# verb a Condition context is owed instead of the internal `summarize()` the
# branch issues; a caller that reaches this directly has none to name and
# leaves the blamed call alone -- and `new_summary_arguments()` without labels
# is the same statement about the argument spelling.
#
# `translated` lists the warnings and messages the native adapter's translation
# of the same summaries reported before a window or a Grouping helper sent the
# call here (ADR 0009).
summarize_margin_union <- function(.data,
                                   summaries,
                                   plan,
                                   margin_labels,
                                   column_info,
                                   reserved_names,
                                   backend = grouping_backend(.data),
                                   set_id_name = NULL,
                                   set_id_is_internal = FALSE,
                                   call = NULL,
                                   translated = list(),
                                   input_window_order = list(),
                                   parent_key_names = character(),
                                   sqlite_fragment_words = character()) {
  # Sealing the input's order with `collapse()` instead would make each branch
  # sort by the caller's keys, and Arrow cannot sort every key.
  .data <- drop_unlimited_arrow_order(.data)
  source_data <- .data
  # Private dtplyr factor keys cross funion() without factor restoration.
  # Original codes keep a declared NA level distinct from a missing code.
  dtplyr_factor_keys <- if (identical(backend$kind, "dtplyr")) {
    intersect(names(parent_key_names), vapply(
      column_info$factors, function(info) info$col, character(1)
    ))
  } else {
    character()
  }
  dots <- summaries$dots
  frame_state <- summaries$frame_state
  group_vars <- unique(c(plan$by, plan$dimensions))
  key_names <- new_margin_internal_names(
    length(group_vars),
    used_names = reserved_names,
    prefix = "..marginplyr_key_",
    backend = backend
  )
  names(key_names) <- group_vars
  # The Grand total branch groups by no key, so dplyr exposes these copies as
  # selectable columns there. Fill the per-operation exclusion before Map.
  if (is.environment(summaries$selection_state)) {
    summaries$selection_state$internal_names <- unname(key_names)
  }

  read_keys <- character()
  if (length(group_vars) > 0L) {
    special_keys <- if (identical(backend$kind, "dtplyr")) {
      intersect(group_vars, data_table_locked_names())
    } else {
      character()
    }
    if (length(special_keys) > 0L) {
      caller_names <- unlist(lapply(dots, all.names), use.names = FALSE)
      aliases <- rlang::set_names(new_margin_internal_names(
        length(special_keys), c(reserved_names, caller_names),
        prefix = "..marginplyr_read_key_"
      ), special_keys)
      rewritten <- rewrite_key_dots(dots, aliases)
      if (!identical(dots, rewritten)) {
        dots <- rewritten
        # data.table binds a `by` column to one value within j. Keep an
        # ungrouped copy for summaries that need all values of that key.
        read_keys <- aliases
      }
    }
    copies <- c(key_names, read_keys)
    .data <- margin_safe_column_reads(
      .data, group_vars,
      function(source, safe_name) {
        key_exprs <- lapply(names(copies), function(name) {
          margin_column_pronoun(safe_name(name))
        })
        names(key_exprs) <- unname(copies)
        if (backend$is_sql) {
          return(sql_mutate_columns(source, key_exprs))
        }
        if (is.data.frame(source)) {
          return(copy_known_columns(
            source, vapply(names(copies), safe_name, character(1)),
            unname(copies)
          ))
        }
        dplyr::mutate(source, !!!key_exprs)
      }
    )
    if (length(special_keys) > 0L) {
      .data <- dplyr::select(.data, -dplyr::all_of(special_keys))
    }
    if (identical(backend$kind, "arrow")) {
      # Arrow keeps only the columns `all.vars()` finds in a summary, so a key
      # read as `.data[["k"]]` is pruned and reads as missing.
      dots <- rewrite_key_dots(dots, key_names, index_only = TRUE)
    }
  }

  # The input's columns, by name, as `.SD` reads them on dtplyr. A key with a
  # name data.table locks has left the input, so its copy stands for it.
  sd_columns <- if (identical(backend$kind, "dtplyr") &&
                      length(group_vars) > 0L) {
    columns <- margin_col_names(source_data)
    names(columns) <- columns
    columns[special_keys] <- key_names[special_keys]
    columns
  }

  # An unpartitioned empty grouping set needs an aggregate in SQL even when
  # the caller supplies scalar summaries: otherwise each constant is selected
  # once per source row, and empty input returns no Grand total row. The same
  # placeholder keeps a no-summary branch renderable on dbplyr (#428). On
  # dtplyr a summary that expands to no output, such as an `across()` matching
  # no column, leaves a zero-column table whose full-size label has no row.
  # The placeholder is dropped after the result is built.
  placeholder_name <- new_margin_internal_names(
    1L,
    used_names = c(reserved_names, unname(key_names)),
    prefix = "..marginplyr_placeholder_",
    backend = backend
  )

  conditions <- new_branch_conditions(
    keys = rlang::set_names(names(key_names), unname(key_names)),
    call = call,
    translated = translated
  )
  # On exit rather than after the loop, so that the branches that ran before an
  # error still report what they raised.
  on.exit(report_branch_warnings(conditions), add = TRUE)

  eager <- is.data.frame(.data)
  # The selection state of a call binding a local share, else `NULL`.
  share_state <- summaries$selection_state
  if (!eager || !is.environment(share_state) ||
        length(share_state$share_aliases) == 0L) {
    share_state <- NULL
  }
  unnamed_dots <- which(
    !nzchar(rlang::names2(dots)) | !is.na(summaries$assigned_names)
  )
  assign_after <- if (identical(backend$kind, "dtplyr")) {
    direct_helper_outputs(dots)
  } else {
    logical()
  }
  branch_schemas <- if (eager && length(plan$sets) > 1L) {
    vector("list", length(plan$sets))
  } else {
    NULL
  }
  keyed <- lengths(plan$sets) > 0L
  key_read_call_text <- if (identical(backend$kind, "dtplyr") &&
                              !is.null(call)) {
    share_call_text(call)
  }
  tryCatch({
    branches <- Map(
      function(grouping_set, set_id) {
        current_dots <- dots
        if (set_id > 1L && !is.null(summaries$subsequent_first)) {
          current_dots[[1L]] <- summaries$subsequent_first
        }
        branch_dots <- rewrite_grouping_dots(
          current_dots,
          plan = plan,
          grouping_set = grouping_set,
          sql = FALSE,
          mark_outputs = is.environment(summaries$grouping_type_state),
          unchanging = summaries$unchanging_rewrites
        )
        if (eager) {
          type_states <- vector("list", length(branch_dots))
          type_states[unnamed_dots] <- lapply(
            unnamed_dots, function(position) new.env(parent = emptyenv())
          )
          alias_state <- if (is.environment(summaries$selection_state) &&
                               length(frame_state$share_sources) > 0L) {
            summaries$selection_state
          } else {
            NULL
          }
          if (!is.null(alias_state)) {
            alias_state$summary_aliases <- alias_state$initial_aliases
          }
          branch_dots <- wrap_local_frame_summaries(
            branch_dots,
            group_vars = group_vars,
            internal_names = c(unname(key_names), unname(parent_key_names)),
            set_id_name = set_id_name,
            set_id_is_internal = set_id_is_internal,
            share_sources = frame_state$share_sources,
            source_definitions = frame_state$source_definitions,
            source_reads = frame_state$source_reads,
            auto_names = frame_state$auto_names,
            type_states = type_states,
            alias_state = alias_state
          )
          branch_dots <- wrap_assigned_local_summaries(
            branch_dots,
            summaries$assigned_names,
            group_vars = group_vars,
            internal_names = c(unname(key_names), unname(parent_key_names)),
            set_id_name = set_id_name,
            set_id_is_internal = set_id_is_internal,
            share_sources = frame_state$share_sources,
            source_definitions = frame_state$source_definitions,
            type_states = type_states,
            alias_state = alias_state,
            source_reads = frame_state$source_reads
          )
          branch_dots <- separate_local_across_labels(branch_dots)
          if (!is.null(share_state)) {
            branch_dots <- bind_local_share_names(
              branch_dots, share_state$share_aliases
            )
          }
        }
        if (identical(backend$kind, "dtplyr") && length(grouping_set) > 0L) {
          held_specials <- intersect(grouping_set, names(read_keys))
          branch_dots <- wrap_dtplyr_key_reads(
            branch_dots,
            held = c(grouping_set, unname(read_keys[held_specials])),
            call_text = key_read_call_text,
            labels = summaries$labels
          )
        }
        needs_placeholder <- length(grouping_set) == 0L &&
          (length(branch_dots) == 0L || backend$is_sql ||
             identical(backend$kind, "dtplyr"))
        placeholder <- if (needs_placeholder) placeholder_name else NULL

        # Only the caller's expressions are wrapped. The checks and the branch
        # builders below raise Package conditions, which carry their own context
        # and are never deduplicated.
        #
        # The map is built per branch rather than once, because `branch_dots`
        # is where `grouping_bit()` has become this branch's own constant, and
        # that is the expression dplyr will quote.
        if (!is.null(summaries$prepare_first_across)) {
          summaries$prepare_first_across(grouping_set, set_id, conditions)
        }
        result <- with_branch_conditions(
          summarize_margin_branch(
            .data = .data,
            !!!branch_dots,
            .by = unname(key_names[grouping_set]),
            caller_labels = summaries$labels,
            placeholder_name = placeholder,
            native_share_outputs = summaries$native_share_outputs,
            assign_after = assign_after,
            sd_columns = unname(
              sd_columns[!names(sd_columns) %in% grouping_set]
            ),
            held_keys = grouping_set,
            omitted_keys = setdiff(group_vars, grouping_set)
          ),
          conditions = conditions,
          restatements = branch_argument_map(branch_dots, summaries$labels)
        )

        if (length(sqlite_fragment_words) > 0L) {
          check_sqlite_boolean_fragments(
            result$lazy_query$select, sqlite_fragment_words,
            skip = c(unname(key_names), placeholder)
          )
        }

        if (backend$is_sql && length(group_vars) > 0L) {
          result$lazy_query$select <- resolve_sql_key_reads(
            result$lazy_query$select, key_names, grouping_set,
            column_info$prototypes, dbplyr::remote_con(result),
            skip = c(unname(key_names), placeholder),
            ident_reads = identical(backend$kind, "duckdb")
          )
        }

        if (length(summaries$sql_share_sources) > 0L) {
          result$lazy_query$select <- guard_sql_share_projections(
            result$lazy_query$select, summaries$sql_share_sources,
            dbplyr::remote_con(result), backend$kind,
            unname(key_names[grouping_set])
          )
        }

        if (is.environment(summaries$grouping_type_state)) {
          select <- result$lazy_query$select
          outputs <- select$name[vapply(select$expr, grouping_marked_output,
                                        logical(1))]
          previous <- summaries$grouping_type_state$names
          summaries$grouping_type_state$names <- if (is.null(previous)) {
            outputs
          } else {
            intersect(previous, outputs)
          }
          result$lazy_query$select$expr <- lapply(
            select$expr, strip_grouping_output_markers
          )
        }

        if (!is.null(share_state)) {
          result <- check_local_share_bindings(
            result, share_state$share_aliases, share_state$share_markers,
            share_state$share_kinds
          )
        }

        injected <- any(keyed) &&
          length(grouping_set) == 0L && inherits(source_data, "sf") &&
          injected_sf_geometry(result, source_data, dots, type_states)

        # Without the placeholder: what this asks about is the names the summary
        # produced, and that column is the adapter's own.
        output_names <- setdiff(margin_col_names(result), placeholder)
        check_summary_output_names(
          output_names,
          group_vars = group_vars,
          internal_names = c(
            unname(key_names[setdiff(group_vars, grouping_set)]),
            unname(parent_key_names)
          ),
          set_id_name = set_id_name,
          set_id_is_internal = set_id_is_internal
        )
        if (!is.null(branch_schemas)) {
          # Capture summary fields before Margin labels add omitted keys.
          branch_schemas[[set_id]] <<- list(
            outputs = setdiff(output_names, unname(key_names[grouping_set])),
            fields = unlist(lapply(type_states[unnamed_dots], function(state) {
              if (is.data.frame(state$ptype)) {
                names(state$ptype)
              } else {
                state$unpacked_fields
              }
            }), use.names = FALSE)
          )
        }
        if (backend$is_sql) {
          public_outputs <- setdiff(
            margin_col_names(result),
            c(unname(key_names), placeholder)
          )
          check_margin_sql_public_names(
            unique(c(group_vars, public_outputs,
                     if (!set_id_is_internal) set_id_name)),
            backend
          )
        }

        if (length(grouping_set) > 0L) {
          rename_pairs <- rlang::set_names(
            rlang::syms(unname(key_names[grouping_set])),
            grouping_set
          )
          dot_dot <- is.data.frame(result) && (
            any(margin_dot_dot_names(grouping_set)) ||
              any(margin_dot_dot_names(names(result)))
          )
          if (inherits(result, "sf")) {
            # sf's `rename()` refuses a dot-dot name (ADR 0044, #1924, #1939,
            # #1950, #1952).
            old <- unname(key_names[grouping_set])
            result <- margin_sf_column_step(
              result,
              function(frame) {
                names(frame)[match(old, names(frame))] <- grouping_set
                frame
              },
              rlang::set_names(grouping_set, old)
            )
          } else if (is.data.frame(result) && dot_dot) {
            # Generic name replacement cannot maintain subclass invariants.
            # Use a column frame when tidyselect cannot rename these outputs.
            result <- margin_column_source(result)
            result_names <- names(result)
            positions <- match(unname(key_names[grouping_set]), result_names)
            result_names[positions] <- grouping_set
            result <- rlang::set_names(result, result_names)
          } else if (backend$kind %in% c("arrow", "dtplyr") &&
                       any(margin_dot_dot_names(margin_col_names(result)))) {
            old <- unname(key_names[grouping_set])
            values <- stats::setNames(lapply(old, margin_column_pronoun),
                                      grouping_set)
            removals <- stats::setNames(rep(list(NULL), length(old)), old)
            result <- dplyr::mutate(result, !!!values, !!!removals)
          } else if (backend$is_sql) {
            result <- sql_rename_columns(result, rlang::set_names(
              unname(key_names[grouping_set]), grouping_set
            ))
          } else if (is.data.frame(result)) {
            result <- rename_known_columns(
              result, unname(key_names[grouping_set]), grouping_set
            )
          } else {
            result <- dplyr::rename(result, !!!rename_pairs)
          }
        }

        if (length(parent_key_names) > 0L) {
          # Included dimensions can still be data.table specials after grouping.
          result <- margin_safe_column_reads(
            result, intersect(names(parent_key_names), grouping_set),
            function(source, safe_name) {
              original_keys <- lapply(
                names(parent_key_names),
                function(dimension) {
                  key <- if (dimension %in% grouping_set) {
                    margin_column_pronoun(safe_name(dimension))
                  } else {
                    value <- column_info$prototypes[[dimension]]
                    if (is.null(value)) NA else value
                  }
                  if (dimension %in% dtplyr_factor_keys) {
                    key <- rlang::expr(as.integer(!!key))
                  }
                  key
                }
              )
              names(original_keys) <- unname(parent_key_names)
              if (backend$is_sql) {
                return(sql_mutate_columns(source, original_keys))
              }
              dplyr::mutate(source, !!!original_keys)
            }
          )
        }

        result <- label_margin_branch(
          result,
          plan = plan,
          grouping_set = grouping_set,
          margin_labels = margin_labels,
          prototypes = column_info$prototypes,
          factor_info = column_info$factors
        )

        # The placeholder keeps a column in each summary branch through ID
        # assignment, so the scalar recycles to the existing groups.
        result <- add_grouping_set_id(
          result,
          set_id_name,
          set_id,
          empty_columnless_branch = FALSE
        )

        # Last, so that the columns the result keeps are all in place before the
        # branch gives up the only one it had: dropping ahead of the identifier
        # would hand the same zero-column query to the same `mutate()`.
        if (!is.null(placeholder)) {
          # A scalar-only SQL result can otherwise have its unused COUNT(*)
          # removed by dbplyr when the placeholder is selected away. Reference
          # it through a visible column without changing that column's value.
          if (backend$is_sql) {
            output_names <- setdiff(
              margin_col_names(result),
              placeholder
            )
            if (length(output_names) > 0L) {
              output_name <- output_names[[1L]]
              output <- margin_column_pronoun(output_name)
              result <- sql_mutate_columns(result, stats::setNames(list(
                rlang::expr(dplyr::if_else(
                  !!margin_column_pronoun(placeholder) >= 0L,
                  !!output, !!output
                ))
              ), output_name))
            }
          }
          # tidyselect refuses dot-dot output names a dtplyr step can hold.
          result <- if (is.data.frame(result) ||
                          identical(backend$kind, "dtplyr")) {
            dplyr::mutate(result, !!placeholder := NULL)
          } else if (backend$is_sql) {
            sql_select_columns(
              result, setdiff(dbplyr::op_vars(result), placeholder)
            )
          } else {
            dplyr::select(result, -dplyr::all_of(placeholder))
          }
        }
        list(branch = result, injected = injected)
      },
      plan$sets,
      plan$set_ids
    )
    injected <- vapply(branches, `[[`, logical(1), "injected")
    branches <- lapply(branches, `[[`, "branch")
    if (any(injected)) {
      precision <- sf::st_precision(source_data)
      # On geographic coordinates s2 gives sf's ungrouped summary precision 0,
      # which combining refuses beside keyed sets carrying the input's
      # (ADR 0044, #1953).
      if (all(vapply(branches[keyed], function(branch) {
        identical(sf::st_precision(branch), precision)
      }, logical(1)))) {
        branches[injected] <- lapply(
          branches[injected], sf::st_set_precision, precision
        )
      }
    }

    if (!is.null(branch_schemas)) {
      check_eager_summary_fields(branch_schemas, call, summaries)
    }

    if (
      identical(backend$kind, "sql") &&
        length(branches) > 1L &&
        length(group_vars) > 0L
    ) {
      # Private Parent keys need the source column's collation in the first
      # SELECT too; NULL anchors would give their comparisons BINARY semantics.
      anchor_keys <- stats::setNames(
        lapply(names(parent_key_names), margin_column_pronoun),
        unname(parent_key_names)
      )
      anchor <- sql_margin_type_anchor(
        sql_mutate_columns(source_data, anchor_keys),
        branches[[1L]],
        source_columns = c(group_vars, unname(parent_key_names)),
        source_displays = labelled_margin_dimensions(margin_labels)
      )
      branches <- c(list(anchor), branches)
    }

    restore_input_window_order(
      combine_margin_branches(branches, preserve_labels = TRUE),
      input_window_order
    )
  }, interrupt = function(cnd) {
    conditions$interrupt <- conditions$interrupt %||% cnd
    NULL
  })
}

# Restores the input's usable dbplyr window ordering on a composed relation.
# ADR 0018's `.sort = "none"` amendment and #493 decide the
# contract; terms the result cannot name follow the native adapter and vanish.
restore_input_window_order <- function(result, input_window_order) {
  if (length(input_window_order) == 0L) {
    return(result)
  }
  result_names <- margin_col_names(result)
  usable <- Filter(
    function(term) all(expr_var_names(term) %in% result_names),
    input_window_order
  )
  if (length(usable) == 0L) {
    return(result)
  }
  # arrange() accepts expressions that window_order() refuses; these terms
  # already belong to the input, so preserve them without re-validating them.
  result$lazy_query$order_vars <- usable
  result
}

# Decide whether the SQL backend can reuse one evaluation of a shared CTE.
# RSQLite's dbGetInfo() returns the linked engine version without sending SQL.
sql_expand_shares_source <- function(con, backend) {
  identical(backend$kind, "postgres") ||
    inherits(con, "duckdb_connection") ||
    (inherits(con, "SQLiteConnection") && !inherits(con, "TestConnection") &&
       numeric_version(DBI::dbGetInfo(con)$db.version) >= "3.35.0")
}

# Substitute a statement-local table for an eligible multi-set SQL input.
# The caller has enclosed the input and recorded any private Boolean aliases.
sql_expand_shared_source <- function(data, backend) {
  con <- dbplyr::remote_con(data)
  columns <- margin_col_names(data)
  boolean_source <- attr(data, "marginplyr_boolean_input_query")
  input <- boolean_source %||% data$lazy_query
  input_columns <- dbplyr::op_vars(input)
  input_sql <- sql_render_layers(input, con = con)
  # The CTE name must not shadow any name in the rendered input.
  input_key <- margin_identifier_key(as.character(input_sql), backend)
  suffix <- 1L
  name <- "marginplyr_expand_source_1"
  while (grepl(name, input_key, fixed = TRUE)) {
    suffix <- suffix + 1L
    name <- paste0("marginplyr_expand_source_", suffix)
  }
  # DuckDB's connection method looks up bare table names. The CTE exists
  # only in the result statement, and dbplyr already has its columns.
  src <- dbplyr::src_dbi(con, auto_disconnect = FALSE)
  source <- dplyr::tbl(src, name, vars = input_columns)
  if (!is.null(boolean_source)) {
    names(input_columns) <- columns
    source <- sql_rename_columns(source, input_columns)
  }
  list(
    source = source,
    name = dbplyr::escape(dbplyr::ident(name), con = con),
    sql = input_sql,
    order = dbplyr::op_sort(data)
  )
}

# Bind the statement-local table inside the union's relation. The caller
# supplies a union whose branches use this exact shared source.
sql_expand_shared_result <- function(result, shared, backend) {
  con <- dbplyr::remote_con(result)
  columns <- margin_col_names(result)
  boolean <- if (inherits(con, "SQLiteConnection")) {
    sqlite_boolean_columns(columns)
  } else {
    character()
  }
  aliases <- stats::setNames(new_margin_internal_names(
    length(boolean), columns, prefix = "..marginplyr_expand_", backend = backend
  ), boolean)
  if (length(aliases) > 0L) {
    result <- sqlite_boolean_query(result, source = NULL, aliases,
                                   public = FALSE)
  }
  if (any(sql_name_needs_quoting(columns))) {
    result <- sql_quote_generated_columns(result)
  }
  # PostgreSQL materializes multiply referenced CTEs with plain AS, including
  # versions before the MATERIALIZED keyword was introduced.
  binding <- if (identical(backend$kind, "postgres")) {
    " AS "
  } else {
    " AS MATERIALIZED "
  }
  sql <- dbplyr::sql(paste0(
    "WITH ", shared$name, binding, "(\n", shared$sql, "\n)\n",
    sql_render_layers(result)
  ))
  # SQLite cannot start a later compound operand with WITH.
  sql <- dbplyr::sql_query_select(
    con, dbplyr::sql("*"), dbplyr::sql_query_wrap(con, sql)
  )
  relation <- dplyr::tbl(con, sql, vars = margin_col_names(result))
  if (length(aliases) > 0L) {
    relation <- sql_rename_columns(relation, aliases)
  }
  restore_input_window_order(relation, shared$order)
}

# A reusable Arrow input whose filesystem partition guarantees cannot overwrite
# later expansion projections. Ordering a private constant retains duplicates
# and nested payload types without reading rows during construction (ADR 0020).
isolate_arrow_partitions <- function(.data) {
  if (!arrow_input_has_source(.data, "FileSystemDataset")) {
    return(.data)
  }
  columns <- margin_col_names(.data)
  key <- new_margin_internal_names(
    1L, columns, prefix = "..marginplyr_arrow_boundary_"
  )
  source <- dplyr::mutate(.data, !!key := 0L)
  # Arrow's ordering node drops partition guarantees. Keep its private key
  # inside the collapsed relation so later branches cannot change its scope.
  source <- dplyr::arrange(source, !!!rlang::syms(key))
  dplyr::collapse(dplyr::select(source, dplyr::all_of(columns)))
}

# Whether a key or one of its packed fields holds an AsIs POSIXlt vector.
contains_asis_posixlt <- function(x) {
  if (is.data.frame(x)) {
    return(any(vapply(x, contains_asis_posixlt, logical(1))))
  }
  inherits(x, "AsIs") && inherits(x, "POSIXlt")
}

# Return the operation's input with local dimensions packed where an omitted
# branch uses a packed typed-missing row. The operation already holds the plan
# and column metadata.
prepare_packed_union_input <- function(operation) {
  data <- operation$data
  packed <- operation$column_info$packed
  if (!identical(operation$backend$kind, "local") || length(packed) == 0L) {
    return(data)
  }
  masks <- operation$plan$grouping_masks[, packed, drop = FALSE]
  columns <- Filter(function(col) {
    x <- data[[col]]
    is_missing_margin_label(operation$margin_labels[[col]]) &&
      (!is.data.frame(x) || contains_asis_posixlt(x))
  }, packed[colSums(masks) > 0L])
  if (length(columns) == 0L) {
    return(data)
  }

  # A row slice represents AsIs POSIXlt as a data frame even inside a packed
  # key, matching the typed-missing prototype. Slice before nesting copies
  # the key for grouping and .keep so they can cross the branch union.
  margin_safe_column_reads(data, columns, function(source, safe_name) {
    aliases <- vapply(columns, safe_name, character(1), USE.NAMES = FALSE)
    rows <- seq_len(nrow(source))
    values <- lapply(aliases, function(col) {
      vctrs::vec_slice(source[[col]], rows)
    })
    names(values) <- aliases
    dplyr::mutate(source, !!!values)
  })
}

# Whether a root table of a dtplyr step has a column with a variable label.
# Reads column attributes only, no rows (ADR 0020).
dtplyr_root_has_label <- function(step) {
  inputs <- dtplyr_step_input_fields(step)
  if (length(inputs) == 0L) {
    return(length(margin_variable_labels(step[["parent"]])) > 0L)
  }
  any(vapply(
    inputs, function(field) dtplyr_root_has_label(step[[field]]), logical(1)
  ))
}

# `backend` is the operation's own, and it sits among the required arguments
# rather than after the optional one so that no positional call can reach a
# different arrangement than the two callers write.
# Nesting supplies typed `identity_cols` and the missing values to write for
# dimensions omitted from a branch, which other Margin verbs leave empty. A
# TRUE `rbind_branches` joins a dtplyr step's branches by `rbindlist()`
# rather than `funion()`; nesting sets it when the input has a raw or complex
# column, and other Margin verbs leave it FALSE.
expand_margin_union <- function(.data,
                                plan,
                                margin_labels,
                                column_info,
                                backend,
                                set_id_name = NULL,
                                identity_cols = character(),
                                identity_missing = list(),
                                rbind_branches = FALSE) {
  public_id <- set_id_name
  arrow_source <- NULL
  shared <- NULL
  if (backend$is_sql) {
    .data <- sql_margin_input_relation(
      .data, backend, margin_col_names(.data)
    )
    if (length(plan$sets) > 1L &&
          sql_expand_shares_source(dbplyr::remote_con(.data), backend)) {
      shared <- sql_expand_shared_source(.data, backend)
      .data <- shared$source
    }
  }
  if (identical(backend$kind, "arrow")) {
    source_names <- arrow_source_names(.data)
    if (!is.null(set_id_name) && (
      margin_dot_dot_names(set_id_name) || set_id_name %in% source_names
    )) {
      # Stage identifiers across the union's partition recovery and the
      # dimension rename's tidyselect validation of supported dot-dot names.
      set_id_name <- new_margin_internal_names(
        1L, c(source_names, set_id_name), prefix = "..marginplyr_arrow_id_"
      )
    }
    # Freeze the public schema before branches change projections: Arrow's
    # computed sort fields must stay inside their source relation (#895).
    # collapse() wraps the query without reading or materializing rows.
    # A query's partition barrier goes below that collapse: a projection above
    # it would read a partition field's stored value even where the caller
    # redefined that name (#1875). A bare Dataset has no columns to project
    # until it is collapsed.
    .data <- if (inherits(.data, "arrow_dplyr_query")) {
      dplyr::collapse(isolate_arrow_partitions(.data))
    } else {
      isolate_arrow_partitions(dplyr::collapse(.data))
    }
    if (length(plan$sets) > 1L) {
      arrow_source <- .data
      arrow_marker <- new.env(parent = emptyenv())
      .data <- mark_arrow_expansion_input(.data, arrow_marker)
    }
  }
  # A dimension without a captured label can still carry one its operand gave
  # it in evaluation (ADR 0042). Without a labelled root column the fill keeps
  # the native call (#1879).
  evaluated_label_columns <- if (identical(backend$kind, "dtplyr") &&
                                   dtplyr_root_has_label(.data)) {
    setdiff(plan$dimensions, names(column_info$labels))
  } else {
    character()
  }
  if (identical(backend$kind, "dtplyr") && length(plan$sets) > 1L) {
    .data <- dtplyr_expand_shared_input(.data)
  }
  # A columnless data.table has zero rows and no dimensions to label, so
  # each expansion branch is also empty and columnless.
  empty_columnless_branch <- backend$invents_row_on_column_add &&
    length(all_col_names(.data)) == 0L

  branches <- Map(
    function(grouping_set, set_id) {
      result <- label_margin_branch(
        .data,
        plan = plan,
        grouping_set = grouping_set,
        margin_labels = margin_labels,
        prototypes = column_info$prototypes,
        factor_info = column_info$factors,
        evaluated_label_columns = evaluated_label_columns
      )
      omitted_identity <- intersect(
        names(identity_cols),
        setdiff(plan$dimensions, grouping_set)
      )
      if (length(omitted_identity) > 0L) {
        # Only nesting supplies identity columns, and it expands through this
        # adapter only for a dtplyr step. dtplyr translates `n()` to `.N`,
        # which cannot be evaluated beside a source column of that name, so an
        # existing column supplies branch size.
        size_col <- margin_col_names(result)[[1L]]
        result <- margin_safe_column_reads(
          result, size_col,
          function(source, safe_name) {
            missing_exprs <- lapply(omitted_identity, function(col) {
              size <- deferred_export_call(
                "base", "length", margin_column_pronoun(safe_name(size_col))
              )
              deferred_export_call(
                "vctrs", "vec_rep", identity_missing[[col]], size
              )
            })
            names(missing_exprs) <- unname(identity_cols[omitted_identity])
            dplyr::mutate(source, !!!missing_exprs)
          }
        )
      }

      add_grouping_set_id(
        result,
        set_id_name,
        set_id,
        empty_columnless_branch = empty_columnless_branch
      )
    },
    plan$sets,
    plan$set_ids
  )

  if (
    identical(backend$kind, "sql") &&
      length(branches) > 1L &&
      length(plan$dimensions) > 0L
  ) {
    # The first compound arm supplies the source column's collation even
    # when the first grouping set omits that dimension.
    anchor <- sql_margin_type_anchor(
      .data,
      branches[[1L]],
      source_columns = all_col_names(.data),
      source_displays = labelled_margin_dimensions(margin_labels)
    )
    branches <- c(list(anchor), branches)
  }

  if (identical(backend$kind, "arrow") && length(plan$dimensions) > 0L) {
    # Arrow can restore a Dataset partition value over a labelled dimension
    # when projecting a union (#750). Carry dimensions under private names
    # across that union so its projection cannot match source partition names.
    dimensions <- plan$dimensions
    private <- new_margin_internal_names(
      length(dimensions),
      c(source_names, set_id_name, public_id),
      prefix = "..marginplyr_arrow_dimension_"
    )
    aliases <- stats::setNames(dimensions, private)
    branches <- lapply(branches, function(branch) {
      dplyr::rename(branch, dplyr::all_of(aliases))
    })
    result <- combine_margin_branches(branches)
    public <- stats::setNames(private, dimensions)
    result <- dplyr::rename(result, dplyr::all_of(public))
  } else {
    result <- combine_margin_branches(
      branches, rbind_branches = rbind_branches
    )
  }
  if (!is.null(shared)) {
    result <- sql_expand_shared_result(result, shared, backend)
  }

  if (!identical(set_id_name, public_id)) {
    result <- dplyr::mutate(
      result, !!public_id := !!rlang::sym(set_id_name), !!set_id_name := NULL
    )
  }
  if (!is.null(arrow_source)) {
    result <- defer_arrow_expansion(result, arrow_source, arrow_marker)
  }
  result
}
