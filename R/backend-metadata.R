# Read column names from backend metadata without applying selection rules.
# Newly produced local summary names need not be valid tidyselect names.
margin_col_names <- function(data) {
  if (standard_margin_frame(data)) {
    return(as.character(names(data)))
  }
  query <- sql_own_query(data, "tbl_vars")
  as.character(if (is.null(query)) {
    dplyr::tbl_vars(data)
  } else {
    dbplyr::op_vars(query)
  })
}

# Names retained anywhere in a reusable Arrow input's source graph, including
# fields hidden by selection or renaming and Hive directory keys absent from
# a Dataset schema. This reads metadata, never rows.
arrow_source_names <- function(.data) {
  if (is.null(.data)) {
    return(character())
  }
  columns <- names(.data)
  if (inherits(.data, "FileSystemDataset")) {
    # Hive keys can survive WithSchema() in fragment partition expressions.
    # Reserve directory keys conservatively, using only the file-path metadata.
    directories <- unlist(
      strsplit(unique(dirname(.data$files)), "/", fixed = TRUE),
      use.names = FALSE
    )
    keys <- sub("=.*$", "", directories[grepl("=", directories, fixed = TRUE)])
    # Nonpartition directories may contain literal, unescaped percent signs.
    encoded <- keys[!grepl("%(?![[:xdigit:]]{2})", keys, perl = TRUE)]
    return(unique(c(columns, keys, utils::URLdecode(encoded))))
  }
  if (inherits(.data, "UnionDataset")) {
    return(unique(c(columns, unlist(
      lapply(.data$children, arrow_source_names), use.names = FALSE
    ))))
  }
  if (!inherits(.data, "arrow_dplyr_query")) {
    return(columns)
  }
  query <- unclass(.data)
  sources <- list(
    query[[".data"]],
    query[["join"]][["right_data"]],
    query[["union_all"]][["right_data"]]
  )
  unique(c(columns, unlist(
    lapply(sources, arrow_source_names), use.names = FALSE
  )))
}

# `get_col_names(data, dplyr::everything())`, without the selection for a lazy
# SQL table or a standard data frame whose names tidyselect accepts. A
# data.table is selected from: `dplyr::select()` drops the element names of its
# columns in place, and what reads the table next has to find them gone.
all_col_names <- function(data) {
  if (inherits(data, "tbl_lazy") ||
        (standard_margin_frame(data) && !inherits(data, "data.table"))) {
    names <- margin_col_names(data)
    if (margin_names_unique(names)) {
      return(names)
    }
  }
  get_col_names(data, dplyr::everything())
}

get_col_names <- function(data, ...) {
  selected <- dplyr::select(.data = data, ...)
  # Drop the grouping metadata attached to dplyr's variable-name vector.
  as.character(dplyr::tbl_vars(selected))
}

# A schema-only copy of a metadata-safe dtplyr graph. Its roots are isolated
# zero-row tables and its row predicates are removed. The caller checks
# metadata safety before using this rewrite (ADRs 0020 and 0029).
zero_row_dtplyr_proxy_input <- function(.data) {
  stopifnot(inherits(.data, "dtplyr_step"))
  if (inherits(.data, "dtplyr_step_assign")) {
    return(zero_row_dtplyr_proxy_input(.data[["parent"]]))
  }
  step <- .data
  # Expanded caches expose reference writes against shared zero-row roots.
  step[["needs_copy"]] <- TRUE
  # Downstream steps inherit cached expressions independently of their parent.
  step[["locals"]] <- list()
  inputs <- dtplyr_step_input_fields(step)
  if (length(inputs) > 0L) {
    for (field in inputs) {
      step[[field]] <- zero_row_dtplyr_proxy_input(step[[field]])
    }
    if (inherits(step, "dtplyr_step_subset") &&
          !is.null(dtplyr_metadata_subset_columns(step))) {
      step[["i"]] <- NULL
    }
  } else {
    source <- step[["parent"]]
    root <- utils::head(source, n = 0L)
    for (column in names(source)) {
      if (isS4(source[[column]])) {
        # data.table can truncate `.Data` without slicing auxiliary S4 slots.
        # Let the vector's own proxy and restoration slice those together.
        data.table::set(root, j = column, value = vctrs::vec_slice(
          source[[column]], integer()
        ))
      }
    }
    step[["parent"]] <- root
  }
  step
}

# The typed selection proxy for a dtplyr step. The verified dtplyr
# method evaluates only isolated zero-row roots; calling it directly avoids
# routing the step through `collect()` or `as_tibble()`.
# The caller has checked metadata safety for `.data` in the same `env`.
isolated_dtplyr_proxy <- function(.data, env = .data[["env"]]) {
  proxy <- zero_row_dtplyr_proxy_input(.data)
  proxy[["env"]] <- env
  as_data_table <- get("as.data.table.dtplyr_step", asNamespace("dtplyr"))
  # Truncate outside dtplyr's query so a lexical head binding cannot run.
  utils::head(as_data_table(proxy), n = 0L)
}

# Whether function lookup reaches the expected function without evaluating an
# active binding or forcing a promise. `fallback` answers for registered methods
# when lexical lookup finds no function. A `top` environment ends the walk.
dtplyr_function_binding <- function(name, env, expected, fallback = FALSE,
                                    top = emptyenv()) {
  while (!identical(env, emptyenv())) {
    if (exists(name, envir = env, inherits = FALSE)) {
      if (bindingIsActive(name, env) ||
            rlang::env_binding_are_lazy(env, name)) {
        return(FALSE)
      }
      value <- rlang::env_get(env, name)
      # An omitted formal is a missing value here rather than a lookup error.
      if (rlang::is_missing(value)) {
        return(FALSE)
      }
      if (is.function(value)) {
        return(identical(value, expected))
      }
    }
    if (identical(env, top)) {
      break
    }
    env <- parent.env(env)
  }
  fallback
}

# Whether an unevaluated registration only reads the expected namespace
# method through base's registerS3method() wrapper. Unknown promises stay
# unread.
dtplyr_standard_method_promise <- function(name, registry, expected, home) {
  ns <- asNamespace("rlang")
  delayed_env <- get0("env_binding_delayed_env", envir = ns, inherits = FALSE)
  delayed_expr <- get0("env_binding_delayed_expr", envir = ns, inherits = FALSE)
  if (!is.function(delayed_env) || !is.function(delayed_expr)) {
    return(FALSE)
  }
  tryCatch({
    wrapper <- delayed_env(registry, as.name(name))
    expr <- delayed_expr(registry, as.name(name))
    if (!identical(expr, quote(get(method, envir = home))) ||
          !is.environment(wrapper) ||
          !dtplyr_function_binding("get", wrapper, base::get)) {
      return(FALSE)
    }
    if (!all(vapply(c("method", "home"), function(field) {
      exists(field, envir = wrapper, inherits = FALSE) &&
        !bindingIsActive(field, wrapper) &&
        !rlang::env_binding_are_lazy(wrapper, field)
    }, logical(1)))) {
      return(FALSE)
    }
    method <- rlang::env_get(wrapper, "method")
    method_home <- rlang::env_get(wrapper, "home")
    is.character(method) && !is.object(method) &&
      identical(unname(method), name) &&
      identical(method_home, home) &&
      identical(get(method, envir = home, inherits = FALSE), expected)
  }, error = function(cnd) unless_time_limit(cnd, FALSE))
}

# Whether the S3 registry holds the expected method, directly or through its
# verified standard registration, without evaluating active or unknown bindings.
# `envir` is the namespace owning the generic's registration table.
# `home` owns the method; `absent` permits a direct namespace-method fallback.
dtplyr_registered_method <- function(name, expected, envir = baseenv(),
                                     home = asNamespace("data.table"),
                                     absent = FALSE) {
  registry <- get(".__S3MethodsTable__.", envir = envir)
  if (!exists(name, envir = registry, inherits = FALSE)) {
    return(absent)
  }
  if (bindingIsActive(name, registry)) {
    return(FALSE)
  }
  if (rlang::env_binding_are_lazy(registry, name)) {
    return(dtplyr_standard_method_promise(name, registry, expected, home))
  }
  identical(rlang::env_get(registry, name), expected)
}

# Whether a generated bare call to `generic` reaches the ordinary generic and
# data.table method. S3 lookup reads the query environment only through its
# top-level environment before the registry. `owner` defines the generic and
# holds its registration table.
dtplyr_dispatch_binding <- function(generic, owner, env) {
  name <- paste0(generic, ".data.table")
  method <- get(name, envir = asNamespace("data.table"))
  dtplyr_function_binding(generic, env, get(generic, envir = owner)) &&
    dtplyr_function_binding(
      name, env, method, top = topenv(env),
      # The fallback promise leaves an inapplicable registration unread.
      fallback = dtplyr_registered_method(name, method, envir = owner)
    )
}

# The namespace defining the generic of a `dtplyr_step_call` that is one of
# dtplyr's `head()`, `distinct()` and `tidyr::drop_na()` translations, with the
# argument shapes those produce, or `NULL` for any other call.
dtplyr_row_call_owner <- function(step) {
  fun <- step[["fun"]]
  args <- step[["args"]]
  vars <- step[["parent"]][["vars"]]
  if (!is.character(fun) || length(fun) != 1L || !is.list(args) ||
        !identical(step[["vars"]], vars)) {
    return(NULL)
  }
  plain_columns <- function(x) {
    is.character(x) && !is.object(x) && all(x %in% vars)
  }
  switch(fun,
    head = if (identical(names(args), "n") && is.numeric(args[["n"]]) &&
                 !is.object(args[["n"]]) && length(args[["n"]]) == 1L &&
                 !is.na(args[["n"]])) {
      asNamespace("utils")
    },
    unique = if (length(args) == 0L ||
                   (identical(names(args), "by") &&
                      plain_columns(args[["by"]]))) {
      baseenv()
    },
    na.omit = if (length(args) == 0L ||
                    (identical(names(args), "cols") &&
                       plain_columns(args[["cols"]]))) {
      asNamespace("stats")
    }
  )
}

# Generated brackets must reach the ordinary generic and data.table method.
# Proxy truncation also dispatches outside the query's lexical environment, so
# the registration must be safe even when a lexical method applies.
dtplyr_bracket_binding <- function(env) {
  method <- get("[.data.table", envir = asNamespace("data.table"))
  dtplyr_function_binding("[", env, base::`[`) &&
    dtplyr_function_binding(
      "[.data.table", env, method, fallback = TRUE
    ) &&
    dtplyr_registered_method("[.data.table", method)
}

# Only base arithmetic over known plain numeric bindings has an output type
# fixed independently of values. Other calls may derive levels or types from
# the rows, even when their zero-row evaluation returns a plausible column.
dtplyr_value_stable_arithmetic <- function(expr, columns, env) {
  if (is.numeric(expr) && length(expr) == 1L && !is.object(expr)) {
    return(TRUE)
  }
  if (is.symbol(expr)) {
    return(as.character(expr) %in% columns)
  }
  if (is.call(expr) && is.symbol(expr[[1L]])) {
    head <- as.character(expr[[1L]])
    if (head %in% c("+", "-", "*", "/", "(", "^", "%%", "%/%") &&
          dtplyr_function_binding(head, env, get(head, envir = baseenv()))) {
      args <- as.list(expr)[-1L]
      return(length(args) %in% c(1L, 2L) && all(vapply(args, function(arg) {
        dtplyr_value_stable_arithmetic(arg, columns, env)
      }, logical(1))))
    }
  }
  FALSE
}

# Whether `x` is an unclassed logical, integer, double or character vector.
dtplyr_plain_column <- function(x) {
  is.atomic(x) && !is.object(x) && is.null(dim(x)) &&
    typeof(x) %in% c("logical", "integer", "double", "character")
}

# A set over plain atomic roots has no factor levels or class-specific
# coercion to infer from matched rows. Derived expressions are checked by the
# step predicate before this condition is used.
dtplyr_plain_roots <- function(step) {
  inputs <- dtplyr_step_input_fields(step)
  if (length(inputs) > 0L) {
    return(all(vapply(inputs, function(field) {
      dtplyr_plain_roots(step[[field]])
    }, logical(1))))
  }
  all(vapply(step[["parent"]], dtplyr_plain_column, logical(1)))
}

# Even plain join keys can promote from integer to double when real rows
# match. Require matching input types before using an empty-input result.
# A join pairs only its keys, which must be plain: a non-key column passes
# through with its own class and levels, while a classed key could reach class
# methods or merge levels from matched rows.
# `FALSE` where the inputs' proxies cannot be built or read, except by R's
# time limit, which is re-signalled.
dtplyr_join_set_types_match <- function(step, env = step[["env"]]) {
  tryCatch({
    left <- dtplyr_selection_proxy(step[["parent"]], env = env)
    right <- dtplyr_selection_proxy(
      step[["parent2"]], env = env
    )
    if (inherits(step, "dtplyr_step_join")) {
      on <- step[["on"]]
      if (!is.list(on)) {
        return(FALSE)
      }
      # dtplyr's `on$x` names `parent`'s keys only in a full join; in every
      # other style it names `parent2`'s.
      full <- identical(step[["style"]], "full")
      left_keys <- if (full) on[["x"]] else on[["y"]]
      right_keys <- if (full) on[["y"]] else on[["x"]]
      if (length(left_keys) != length(right_keys) ||
            !all(left_keys %in% names(left)) ||
            !all(right_keys %in% names(right))) {
        return(FALSE)
      }
      keys <- c(as.list(left)[left_keys], as.list(right)[right_keys])
      if (!all(vapply(keys, dtplyr_plain_column, logical(1)))) {
        return(FALSE)
      }
      left_types <- vapply(left_keys, function(col) {
        typeof(left[[col]])
      }, character(1), USE.NAMES = FALSE)
      right_types <- vapply(right_keys, function(col) {
        typeof(right[[col]])
      }, character(1), USE.NAMES = FALSE)
      return(identical(left_types, right_types))
    }
    identical(
      unname(vapply(left, typeof, character(1))),
      unname(vapply(right, typeof, character(1)))
    )
  }, error = function(cnd) unless_time_limit(cnd, FALSE))
}

# A subset preserves metadata when `j` names existing columns or is literal
# zero with no output columns. Its `i` is never evaluated by the proxy below.
dtplyr_metadata_subset_columns <- function(step) {
  parent_vars <- step[["parent"]][["vars"]]
  j <- step[["j"]]
  if (is.null(j)) {
    if (identical(step[["vars"]], parent_vars)) {
      return(parent_vars)
    }
    return(NULL)
  }
  if (identical(j, 0L) && identical(step[["vars"]], character())) {
    return(character())
  }
  if (!is.call(j)) {
    return(NULL)
  }
  if (identical(j[[1L]], as.name(":=")) && length(j) == 3L &&
        is.null(j[[3L]])) {
    removed <- j[[2L]]
    if (is.call(removed) && identical(removed[[1L]], as.name("c"))) {
      removed <- as.list(removed)[-1L]
      if (!all(vapply(removed, function(x) {
        is.character(x) && length(x) == 1L
      }, logical(1)))) {
        return(NULL)
      }
      removed <- unlist(removed, use.names = FALSE)
    }
    if (is.character(removed) &&
          identical(step[["vars"]], parent_vars[!parent_vars %in% removed])) {
      return(step[["vars"]])
    }
    return(NULL)
  }
  if (!identical(j[[1L]], as.name("."))) {
    return(NULL)
  }
  columns <- as.list(j)[-1L]
  if (length(columns) != length(step[["vars"]]) ||
        !all(vapply(columns, is.symbol, logical(1)))) {
    return(NULL)
  }
  names <- vapply(columns, as.character, character(1))
  if (!all(names %in% parent_vars)) {
    return(NULL)
  }
  names
}

# Whether a dtplyr step's typed metadata can be read without source rows.
# dtplyr evaluates both sides of a combined query in one environment whose
# parent is the outer step's `env`. Keep that lexical parent across the walk.
# A mutate directly over a root admits constants, column copies, and the
# arithmetic grammar above, except over an existing factor under groups;
# later steps may have recast a root column.
dtplyr_metadata_safe_step <- function(step, env = step[["env"]]) {
  inputs <- dtplyr_step_input_fields(step)
  if (!all(vapply(inputs, function(field) {
    dtplyr_metadata_safe_step(step[[field]], env = env)
  }, logical(1)))) {
    return(FALSE)
  }
  if (inherits(step, "dtplyr_step_first")) {
    # Subclasses and replaced methods can recast metadata or write rows.
    # Refuse before isolation can dispatch either head() or `[` (ADR 0020).
    return(
      identical(class(step[["parent"]]), c("data.table", "data.frame")) &&
        dtplyr_registered_method(
          "head.data.table",
          get("head.data.table", envir = asNamespace("data.table")),
          envir = asNamespace("utils")
        ) &&
        # Conversion brackets dispatch outside the caller lexical environment.
        dtplyr_registered_method(
          "[.data.table",
          get("[.data.table", envir = asNamespace("data.table"))
        ) &&
        # The proxy calls the namespace converter when no method is registered.
        dtplyr_registered_method(
          "as.data.table.dtplyr_step",
          get("as.data.table.dtplyr_step", envir = asNamespace("dtplyr")),
          envir = asNamespace("data.table"),
          home = asNamespace("dtplyr"), absent = TRUE
        )
    )
  }
  # Generated brackets use the outer query's lexical environment, including
  # for subsets whose proxy can otherwise be read directly from parent schema.
  brackets <- inherits(step, "dtplyr_step_mutate") ||
    (inherits(step, "dtplyr_step_subset") &&
       (!is.null(step[["i"]]) || !is.null(step[["j"]]))) ||
    (inherits(step, "dtplyr_step_join") &&
       !identical(step[["style"]], "full"))
  if (brackets && !dtplyr_bracket_binding(env)) {
    return(FALSE)
  }
  # Full joins generate a bare merge instead of a bracket operation.
  if (inherits(step, "dtplyr_step_join") &&
        identical(step[["style"]], "full") &&
        !dtplyr_dispatch_binding("merge", baseenv(), env)) {
    return(FALSE)
  }
  if (inherits(step, "dtplyr_step_mutate")) {
    parent <- step[["parent"]]
    if (!inherits(parent, "dtplyr_step_first")) {
      return(FALSE)
    }
    source <- parent[["parent"]]
    numeric_columns <- names(source)[vapply(source, function(x) {
      # Exclude objects before S4 numeric methods can receive source rows.
      !is.object(x) && is.numeric(x)
    }, logical(1))]
    # A grouped `:=` keeps a factor target and appends the levels its values
    # bring, so only the rows can say what they are (#1895).
    factor_columns <- if (length(step[["groups"]]) > 0L) {
      names(source)[vapply(source, is.factor, logical(1))]
    } else {
      character()
    }
    updates <- step[["new_vars"]]
    columns <- names(source)
    scalar_columns <- character()
    for (i in seq_along(updates)) {
      column <- names(updates)[[i]]
      expr <- updates[[i]]
      if (is.null(expr)) {
        columns <- setdiff(columns, column)
        numeric_columns <- setdiff(numeric_columns, column)
        scalar_columns <- setdiff(scalar_columns, column)
        next
      }
      # Braced mutations retain destination columns until the final write,
      # including after a local NULL update.
      existing <- column %in% names(source)
      if (is.atomic(expr) && length(expr) == 1L && !is.object(expr)) {
        scalar <- TRUE
        numeric <- is.numeric(expr)
      } else if (is.symbol(expr) && as.character(expr) %in% columns) {
        # This and dtplyr_value_stable_arithmetic() compare a symbol's
        # session spelling with the data's names, so a name the session cannot
        # spell is refused. Reading it in UTF-8 would only reach dtplyr,
        # which cannot evaluate that symbol either (#1864).
        scalar <- as.character(expr) %in% scalar_columns
        numeric <- as.character(expr) %in% numeric_columns
      } else {
        if (!dtplyr_value_stable_arithmetic(
          expr, numeric_columns, env
        )) {
          return(FALSE)
        }
        scalar <- dtplyr_value_stable_arithmetic(
          expr, intersect(numeric_columns, scalar_columns), env
        )
        numeric <- TRUE
      }
      # Scalar writes, including aliases, can retain stale zero-row metadata.
      if (existing && (scalar || column %in% factor_columns)) {
        return(FALSE)
      }
      columns <- union(columns, column)
      scalar_columns <- setdiff(scalar_columns, column)
      if (scalar) {
        scalar_columns <- union(scalar_columns, column)
      }
      numeric_columns <- setdiff(numeric_columns, column)
      if (numeric) {
        numeric_columns <- union(numeric_columns, column)
      }
    }
    return(TRUE)
  }
  # Grouping and cached-table aliases retain their parent's column metadata.
  if (inherits(step, c("dtplyr_step_group", "dtplyr_step_assign"))) {
    return(identical(step[["vars"]], step[["parent"]][["vars"]]))
  }
  if (inherits(step, "dtplyr_step_call")) {
    fun <- step[["fun"]]
    copy_call <- rlang::call2(
      base::`::`, rlang::sym("data.table"), rlang::sym("copy")
    )
    if (identical(fun, quote(data.table::copy)) ||
          identical(fun, copy_call) ||
          (is.character(fun) &&
             fun %in% c("copy", "setnames", "setcolorder", "setorder"))) {
      return(TRUE)
    }
    # dtplyr binds the names above from data.table; these resolve lexically.
    owner <- dtplyr_row_call_owner(step)
    return(!is.null(owner) && dtplyr_dispatch_binding(fun, owner, env))
  }
  if (inherits(step, "dtplyr_step_subset")) {
    return(!is.null(dtplyr_metadata_subset_columns(step)))
  }
  if (inherits(step, "dtplyr_step_join")) {
    return(dtplyr_join_set_types_match(step, env))
  }
  if (inherits(step, "dtplyr_step_set")) {
    return(dtplyr_plain_roots(step) && dtplyr_join_set_types_match(step, env))
  }
  FALSE
}

# The caller can explicitly materialize a step when its derived schema cannot
# be established without executing upstream operations on source rows.
abort_unsafe_dtplyr_metadata <- function() {
  abort_marginplyr(c(
    paste0(
      "Can't safely determine column metadata for {.arg .data} ",
      "from this dtplyr step."
    ),
    i = paste0(
      "Obtaining its types or factor levels here could evaluate upstream ",
      "operations on source rows."
    ),
    i = paste0(
      "If you want that work to happen now, collect the input with ",
      "{.code dplyr::collect()} and pass the resulting data frame."
    )
  ))
}

# A faithful typed proxy for a dtplyr step, or a refusal before its source rows
# run. Every root is isolated before evaluation so a lexical `head` binding
# cannot receive source rows (ADRs 0020 and 0029).
dtplyr_selection_proxy <- function(.data, env = .data[["env"]]) {
  if (!dtplyr_metadata_safe_step(.data, env)) {
    abort_unsafe_dtplyr_metadata()
  }
  if (inherits(.data, c("dtplyr_step_group", "dtplyr_step_assign"))) {
    return(dtplyr_selection_proxy(
      .data[["parent"]], env = env
    ))
  }
  if (inherits(.data, "dtplyr_step_subset")) {
    parent <- dtplyr_selection_proxy(
      .data[["parent"]], env = env
    )
    columns <- dtplyr_metadata_subset_columns(.data)
    # The list converter refuses `.SD`; assign names only on the fresh proxy.
    proxy <- data.table::as.data.table(
      lapply(unname(columns), function(column) parent[[column]])
    )
    data.table::setnames(proxy, .data[["vars"]])
    return(proxy)
  }
  tryCatch(
    isolated_dtplyr_proxy(.data, env),
    error = function(...) abort_unsafe_dtplyr_metadata()
  )
}

# DuckDB's query() refuses the auxiliary statements that discover dynamic
# PIVOT columns. Qualify the built-in so a caller's macro cannot replace it.
# Keep rendering within the original audit and collect paths (ADR 0027);
# `duckdb_dynamic_pivot_probe()` renders only for the text it sends elsewhere.
# The rendered statement is checked against the catalog reader the caller
# attached (ADR 0020). Its refusal is classed so that the audit render raises
# it rather than recording it, and the statement is never sent. An environment
# attached as `marginplyr_duckdb_held` keeps the statement for the next render
# of the same read.
#' @exportS3Method dbplyr::sql_render
#' @noRd
sql_render.marginplyr_duckdb_selection <- function(query, con = NULL, ...) {
  held <- attr(query, "marginplyr_duckdb_held", exact = TRUE)
  if (!is.null(held$sql)) {
    return(held$sql)
  }
  plain <- query
  # The classes `NextMethod()` would dispatch on.
  class(plain) <- setdiff(class(plain), "marginplyr_duckdb_selection")
  sql <- sql_render_layers(plain, con = con, ...)
  tryCatch(
    validate_duckdb_csv_metadata(
      sql, attr(query, "marginplyr_duckdb_catalog", exact = TRUE)
    ),
    marginplyr_error = function(cnd) {
      class(cnd) <- c("marginplyr_render_refusal", class(cnd))
      stop(cnd)
    }
  )
  sql <- dbplyr::build_sql(
    "SELECT * FROM system.main.query(",
    as.character(sql), ")",
    con = con %||% dbplyr::remote_con(query)
  )
  if (!is.null(held)) {
    held$sql <- sql
  }
  sql
}

# Whether `query`, the lazy query of a zero-row read, only names columns of one
# relation, or orders its outermost layer by them. Rendering it signals no
# warning or message, so the probe and the caller's read can share one render.
duckdb_selection_is_plain <- function(query) {
  if (all(vapply(query$order_by, sql_order_term, NA))) {
    # The zero-row limit keeps the ORDER BY, which dbplyr drops with a warning
    # from a layer without one.
    query["order_by"] <- list(NULL)
  }
  while (sql_names_layer(query)) {
    query <- query$x
  }
  inherits(query, "lazy_base_query")
}

# Match the specific DuckDB parser refusal, including when dbplyr wraps it.
is_duckdb_dynamic_pivot <- function(cnd) {
  any(vapply(condition_chain(cnd), function(error) {
    startsWith(
      error$message %||% "",
      paste0(
        "Parser Error: PIVOT statements without explicit IN clauses ",
        "are not supported in query() function."
      )
    )
  }, logical(1)))
}

# The parser's dynamic-PIVOT condition for `query`, a classed DuckDB zero-row
# read, or NULL when its rendered statement is not one. The wrapper is asked on
# a private, empty database, never on the caller's connection (ADR 0020,
# amendments for #1877 and #1881). Every other outcome there, a catalog error
# included, is NULL, and the caller's read proceeds. A render that fails is
# also NULL: the caller's read renders again and raises or records it there,
# its warnings included.
duckdb_dynamic_pivot_probe <- function(query) {
  # Quiet verbosity keeps this render from consuming rlang's warning state,
  # which the caller's read must still raise from, as
  # `render_sent_query_sql()` does for the audit render.
  render <- function() {
    old <- options(
      rlib_warning_verbosity = "quiet", lifecycle_verbosity = "quiet",
      rlib_message_verbosity = "quiet"
    )
    on.exit(options(old), add = TRUE)
    suppressMessages(suppressWarnings(as.character(dbplyr::sql_render(query))))
  }
  sql <- tryCatch(
    suspendInterrupts(render()),
    error = function(cnd) unless_time_limit(cnd, NULL)
  )
  # The gate is the word, not a parse; PIVOT_WIDER and UNPIVOT carry it too.
  if (is.null(sql) || !grepl("pivot", sql_ascii_lower(sql), fixed = TRUE)) {
    return(NULL)
  }
  statement <- dbplyr::sql(sql)
  # The disconnect belongs to `probe()`, so it runs inside the suspension; the
  # statement itself stays interruptible (`design/architecture.md`, *Exit
  # actions and interrupt suspension*).
  probe <- function() {
    private <- open_private_duckdb()
    on.exit(DBI::dbDisconnect(private, shutdown = TRUE), add = TRUE)
    tryCatch({
      allowInterrupts(with_sent_query(
        "dynamic_pivot", statement, DBI::dbGetQuery(private, statement),
        error_handling = time_limit_handling
      ))
      NULL
    }, error = function(cnd) {
      if (is_duckdb_dynamic_pivot(cnd)) cnd else unless_time_limit(cnd, NULL)
    })
  }
  suspendInterrupts(probe())
}

# A private, empty in-memory DuckDB database. It reads no file and loads no
# extension, so a static PIVOT over a file is refused there by permission and
# not bound a second time. A failure to open it propagates: the question is
# not then asked on the caller's connection instead.
open_private_duckdb <- function() {
  private <- DBI::dbConnect(duckdb::duckdb(shared_home = FALSE, config = list(
    autoinstall_known_extensions = "false",
    autoload_known_extensions = "false"
  )))
  # As a startup option it conflicts with the driver's own temp_directory.
  tryCatch(
    DBI::dbExecute(private, "SET enable_external_access = false"),
    error = function(cnd) {
      DBI::dbDisconnect(private, shutdown = TRUE)
      stop(cnd)
    }
  )
  private
}

# Refuses a dynamic DuckDB PIVOT's typed read; `parent` is DuckDB's parser
# condition, from the private database or the caller's connection.
abort_duckdb_dynamic_pivot <- function(parent, call = rlang::caller_call()) {
  abort_marginplyr(call = call, c(
    "Can't determine column metadata for a dynamic DuckDB PIVOT.",
    i = "Specify the pivot values in a literal {.code IN} list.",
    i = paste0(
      "To discover the values now, collect the input with ",
      "{.code dplyr::collect()} and pass the resulting data frame."
    )
  ), parent = parent)
}

grouping_selection_proxy <- function(.data,
                                     backend = grouping_backend(.data)) {
  if (identical(backend$kind, "arrow")) {
    schema <- arrow::schema(.data)
    proxy <- as.data.frame(schema)
    labels <- lapply(schema$metadata$r$columns, function(column) {
      column$attributes$label
    })
    labels <- labels[vapply(labels, function(label) {
      is.character(label) && !is.object(label) && length(label) == 1L
    }, logical(1))]
    proxy <- restore_margin_variable_labels(proxy, labels)
    if (direct_margin_label_result(.data)) {
      proxy <- restore_margin_variable_labels(
        proxy, attr(.data, "marginplyr_variable_labels", exact = TRUE)
      )
    }
    # Keep the same snapshot's physical types for omitted Margin dimensions.
    attr(proxy, "marginplyr_arrow_schema") <- schema
    return(proxy)
  }
  if (backend$collect_selection_proxy) {
    query <- utils::head(.data, n = 0L)
    duckdb <- identical(backend$kind, "duckdb")
    con <- if (duckdb) dbplyr::remote_con(query)
    # The simulated dialect carries the class name on an S3 object.
    if (isS4(con) && inherits(con, "duckdb_connection")) {
      catalog <- NULL
      # `read = FALSE` returns the snapshot only if one was already read.
      read_catalog <- function(read = TRUE) {
        if (is.null(catalog) && read) catalog <<- duckdb_metadata_catalog(con)
        catalog
      }
      validate_duckdb_csv_query(query$lazy_query, read_catalog)
      attr(query, "marginplyr_duckdb_catalog") <- read_catalog
      class(query) <- c("marginplyr_duckdb_selection", class(query))
      if (duckdb_selection_is_plain(query$lazy_query)) {
        attr(query, "marginplyr_duckdb_held") <- new.env(parent = emptyenv())
      }
      pivot <- duckdb_dynamic_pivot_probe(query)
      if (!is.null(pivot)) {
        abort_duckdb_dynamic_pivot(pivot)
      }
    }
    proxy <- tryCatch(
      with_sent_query(
        "selection_proxy", query, dplyr::collect(query),
        error_handling = function(cnd) {
          if (duckdb && is_duckdb_dynamic_pivot(cnd)) {
            "handled"
          } else {
            "propagated"
          }
        }
      ),
      error = function(cnd) {
        if (!duckdb || !is_duckdb_dynamic_pivot(cnd)) {
          stop(cnd)
        }
        abort_duckdb_dynamic_pivot(cnd)
      }
    )
    # DuckDB can deduplicate names when it binds the nested query. Check the
    # stored schema before any selection methods run on the proxy.
    if (duckdb) {
      captured <- margin_col_names(.data)
      if (!identical(attr(proxy, "names", exact = TRUE), captured)) {
        abort_marginplyr(c(
          "Can't match DuckDB column metadata to the input's captured names.",
          i = paste0(
            "Alias the input columns with unique names, ignoring ASCII letter ",
            "case, and recreate the lazy input with those names."
          )
        ))
      }
      attr(proxy, "marginplyr_duckdb_names") <- captured
    }
    return(proxy)
  }
  .data
}

# The selection proxy's columns, as a plain named list.
#
# `[` is not read here, and a data frame subclass is the reason. The public API
# admits any object dplyr can group (#77), so the proxy for a local backend is
# the caller's own object, and a subclass is free to give `[` other semantics:
# `data.table`'s reads a character index as a join key and errors rather than
# selecting columns. Reading one name at a time is also what keeps this from
# constructing an object of the subclass at all -- the list below is what the
# metadata is read from, so no subclass behaviour reaches the rest of this file.
#
# `[[` is not merely the other base operator. It is the read dplyr itself
# performs on any data frame it accepts -- `dplyr:::pull.data.frame()` is
# `.data[[var]]` -- so routing this through `dplyr::pull()` would reach the same
# operator with a tidyselect resolution on top, and a subclass that redefined it
# would already be failing inside dplyr. #77 admits exactly what dplyr can
# group, so depending on the read dplyr depends on adds no assumption.
#
# That is a boundary rather than a guarantee, and it is worth naming because the
# failure on the wrong side of it is silent. A subclass whose `[[` returned a
# wrong value rather than `NULL` would have that value read as the column's
# levels and prototype, so the Margin label would be added to the wrong factor
# and no diagnostic would say so -- the check below catches only the absent
# case. No detection is available that dplyr does not already need: a column
# read is a column read, and a class breaking it is producing wrong answers in
# the pipeline that grouped it long before reaching here. No such class is
# known, and marginplyr is not the layer that would find one.
#
# Every name is known to be a column by the time this runs, having been resolved
# against the same data by tidyselect, so a `NULL` from `[[` reports a defect
# rather than anything a caller can rewrite their way out of -- either a proxy
# that does not answer for its own columns, or a subclass whose `[[` is not
# column extraction. It is still worth stopping on, and stopping bare: silence
# here would report a column with no levels and no prototype as one the input
# declared that way.
proxy_columns <- function(data_proxy, cols) {
  columns <- stats::setNames(
    lapply(cols, function(col) data_proxy[[col]]),
    cols
  )
  absent <- cols[vapply(columns, is.null, logical(1))]
  if (length(absent) > 0L) {
    stop(
      "The selection proxy has no column",
      if (length(absent) == 1L) " " else "s ",
      paste0("`", absent, "`", collapse = ", "),
      ".",
      call. = FALSE
    )
  }
  columns
}

# Typed SQL missing values for PostgreSQL dimensions. A scalar subquery over
# an empty relation is NULL with its selected column's type, including derived
# columns. The caller supplies the prepared input and resolved dimensions;
# rendering these expressions sends no query (ADR 0020).
postgres_margin_prototypes <- function(.data, dimensions) {
  con <- dbplyr::remote_con(.data)
  empty <- sql_filter_constant(sql_select_columns(.data, dimensions), FALSE)
  # dbplyr reads a generated bare `.env` reference as its lexical pronoun.
  empty_sql <- sql_render_layers(sql_quote_generated_columns(empty))
  stats::setNames(lapply(dimensions, function(column) {
    dbplyr::build_sql(
      "(SELECT ", dbplyr::ident(column), " FROM (", empty_sql,
      ") AS ", dbplyr::ident("..marginplyr_type"), ")", con = con
    )
  }), dimensions)
}

# `carried` names the input columns that reach the result beside the Margin
# dimensions -- a fixed `.by` key, a column the verb passes through, or one it
# folds into a cell. They cross the same branch union and lose a declared NA
# level in the same place, so `factors` covers them too (#415, #421). Which
# columns those are is settled by `prepare_margin_operation()`'s
# `carried_columns`.
#
# `packed`, `arrays`, `lists` and `geometries` retain the dimension names whose
# shapes reject a non-missing label, even when their omitted values use
# backend-native NULLs.
#
# `prototypes` stays keyed to the dimensions alone. It stands for the value a
# branch omitting a dimension writes, and only a dimension is ever omitted.
#
# No query is added. The selection proxy already holds every column for each
# kind that can restore factors, so reading more of it is a second read of the
# one snapshot ADR 0002 acquired rather than a second acquisition.
margin_column_info <- function(data_proxy,
                               dimensions,
                               backend,
                               carried = character()) {
  read <- unique(c(dimensions, carried))
  if (length(read) == 0L) {
    return(list(factors = list(), prototypes = list()))
  }

  if (identical(backend$kind, "postgres") && length(dimensions) > 0L) {
    return(list(
      factors = list(),
      prototypes = postgres_margin_prototypes(data_proxy, dimensions)
    ))
  }

  if (!backend$can_read_schema) {
    return(list(factors = list(), prototypes = list()))
  }

  schema <- proxy_columns(data_proxy, read)

  prototypes <- lapply(schema[dimensions], function(x) {
    if (backend$kind %in% c("local", "dtplyr") ||
          is.data.frame(x) || is.array(x)) {
      value <- vctrs::vec_init(x, 1L)
      # Array names can alias dimnames, which stay on the typed missing row.
      # The class method preserves structural names such as POSIXlt fields.
      if (!is.data.frame(value) && is.null(dim(value))) names(value) <- NULL
      value
    } else if (identical(backend$kind, "duckdb")) {
      dbplyr::sql("NULL")
    } else {
      x[NA_integer_]
    }
  })
  # Read before Arrow scalars replace the R shapes of STRUCT prototypes.
  packed <- dimensions[vapply(prototypes, is.data.frame, logical(1))]
  arrow_schema <- attr(data_proxy, "marginplyr_arrow_schema", exact = TRUE)
  # An extension type's R proxy is not a data frame, so its struct storage is
  # read from the schema (#1944).
  packed <- dimensions[dimensions %in% c(
    packed, margin_extension_structs(dimensions, arrow_schema)
  )]
  if (!is.null(arrow_schema)) {
    # The R prototype loses Arrow widths, precision, and temporal units.
    prototypes <- Map(
      function(value, dimension) {
        type <- arrow_schema$GetFieldByName(dimension)$type
        if (inherits(type, c("DictionaryType", "StructType"))) {
          # A packed R missing row has a valid STRUCT parent. Non-string
          # dictionaries also lose their value type in the R factor proxy.
          # Cast a null scalar to retain the physical type and null validity.
          return(arrow::Scalar$create(NA, type = arrow::null())$cast(type))
        }
        # Arrow cannot rebuild a fixed-size-list Array from its classed R
        # proxy; a bare missing list lets the declared field type supply size.
        if (inherits(value, "arrow_fixed_size_list")) {
          value <- list(NULL)
        }
        arrow::Scalar$create(
          value,
          type = type
        )
      },
      prototypes,
      dimensions
    )
    names(prototypes) <- dimensions
  }
  factors <- if (backend$can_restore_factors) {
    lapply(
      names(schema)[vapply(schema, is.factor, logical(1))],
      function(col) {
        x <- schema[[col]]
        # Admission and reconstruction use the stored strings. A factor
        # subclass can dispatch on the accessor or its returned vector.
        levels <- as.vector(unclass(attr(x, "levels", exact = TRUE)))
        has_na_in_level <- anyNA(levels)
        list(
          col = col,
          levels = levels,
          ordered = is.ordered(x),
          has_na_in_level = has_na_in_level,
          preserve_missing_value = backend$can_encode_factor_missing_values,
          # Whether this column takes the encode-and-rebuild route even where
          # its Margin label is missing and so adds no level. All three terms
          # are necessary and none is implied by the others: only an NA level
          # is at risk, only a union that drops one puts it there, and only a
          # sentinel keeps a value on that level apart from the typed missing
          # a margin row carries, which `as.character()` spells the same way
          # (ADR 0012). Settled here so that both sides of the route --
          # `label_margin_branch()` and `restore_margin_factors()` -- read one
          # answer rather than deciding twice, which is what they would do:
          # neither is handed the backend.
          encode_missing_label = has_na_in_level &&
            backend$drops_na_factor_level_on_union &&
            backend$can_encode_factor_missing_values
        )
      }
    )
  } else {
    list()
  }

  arrays <- dimensions[vapply(prototypes, function(x) {
    is.array(x) && length(dim(x)) > 1L
  }, logical(1))]
  lists <- setdiff(
    margin_list_dimensions(schema[dimensions], backend, arrow_schema),
    arrays
  )
  geometries <- if (backend$kind %in% c("local", "dtplyr")) {
    dimensions[vapply(schema[dimensions], inherits, logical(1), "sfc")]
  } else {
    character()
  }
  if (identical(backend$kind, "duckdb")) {
    # Retain R shapes for label validation before replacing omitted values.
    # DuckDB resolves SQL NULL against the included branch's SQL key type.
    prototypes <- lapply(prototypes, function(x) dbplyr::sql("NULL"))
  }
  list(
    factors = factors, prototypes = prototypes,
    packed = packed, arrays = arrays, lists = lists, geometries = geometries,
    labels = margin_variable_labels(schema)
  )
}

# The names of `columns`, the zero-row proxies of the dimensions, whose key is
# a list on `backend`: an R list-column locally and under dtplyr, a list type
# under Arrow. A DuckDB proxy delivers LIST and BLOB alike as an R list, so it
# names none there; DuckDB's own cast to text keeps distinct LIST values apart.
margin_list_dimensions <- function(columns, backend, arrow_schema = NULL) {
  if (backend$kind %in% c("local", "dtplyr")) {
    return(names(columns)[vapply(columns, vctrs::obj_is_list, logical(1))])
  }
  if (!is.null(arrow_schema)) {
    return(names(columns)[vapply(names(columns), function(name) {
      inherits(
        arrow_storage_type(arrow_schema$GetFieldByName(name)$type),
        c("ListType", "LargeListType", "FixedSizeListType")
      )
    }, logical(1))])
  }
  character()
}

# An Arrow type with an extension type replaced by its storage type. The
# type is read from the schema snapshot and no query is sent (ADR 0020).
arrow_storage_type <- function(type) {
  if (inherits(type, "ExtensionType")) type$storage_type() else type
}

# The `dimensions` whose Arrow type is an extension type with struct storage.
# `arrow_schema` is NULL off Arrow. A plain struct is not named: its R proxy is
# already a data frame.
margin_extension_structs <- function(dimensions, arrow_schema) {
  if (is.null(arrow_schema)) {
    return(character())
  }
  dimensions[vapply(dimensions, function(name) {
    type <- arrow_schema$GetFieldByName(name)$type
    inherits(type, "ExtensionType") &&
      inherits(arrow_storage_type(type), "StructType")
  }, logical(1))]
}
