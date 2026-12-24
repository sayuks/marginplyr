# `R/sql-render.R` writes the SQL of a query dbplyr could render itself, and
# `R/sql-layers.R` and the data frame helpers in `R/margin-metadata.R` build
# what a dplyr verb could return. The answer of dbplyr or of the verb is the
# value each has to give.

sql_layer_table <- function(dialect) {
  sql_layer_source(getExportedValue("dbplyr", dialect)(), "t")
}

sql_layer_source <- function(con, name) {
  dbplyr::tbl_lazy(
    data.frame(a = "x", b = "y", v = 1L, w = 2), con, name = name
  )
}

# Queries of the shapes generated layers and a caller's own verbs leave, and of
# the kinds a render hands back to dbplyr.
#
# The verbs below read `data`'s columns by name, which codetools cannot follow.
# nolint start: object_usage_linter.
sql_layer_queries <- function(data) {
  # A verb takes this call, and dbplyr refuses it when it translates it.
  refused <- quote(paste(a, collapse = ""))
  branch <- dplyr::mutate(data, a = as.character(a), b = "Total")
  missing <- quote(dplyr::if_else(is.na(a), 1L, 0L))
  # dbplyr refuses the name, which its data mask binds to a function.
  masked <- dbplyr::tbl_lazy(
    data.frame(`~` = "x", v = 1L, check.names = FALSE),
    dbplyr::remote_con(data)
  )
  # Aggregates without `na.rm = TRUE`, which dbplyr warns about.
  loud <- dplyr::summarise(data, m = sum(v), l = mean(w), .by = a)
  list(
    source = data,
    constants = dplyr::mutate(data, a = "Total", b = NA, id = 1L),
    conversions = dplyr::mutate(data, a = as.character(a), z = v + 1),
    repeated = dplyr::mutate(data, y = !!missing, z = !!missing),
    quoted_names = dplyr::mutate(data, `a b` = b, `q"x` = a, `e'` = "e'"),
    pronoun_names = dplyr::mutate(data, `TRUE` = a, `.env` = b),
    masked_name = dplyr::select(masked, dplyr::all_of(c("v", "~"))),
    masked_order = dplyr::mutate(
      dbplyr::window_order(masked, .data[["~"]]), z = v + 1
    ),
    masked_group = dplyr::mutate(masked, z = v + 1, .by = dplyr::all_of("~")),
    projection = dplyr::select(data, q = a, v),
    renamed = dplyr::rename(data, k = b),
    literal_sql = dplyr::mutate(data, z = dbplyr::sql("1")),
    several_sql = dplyr::mutate(data, z = dbplyr::sql(c("1", "2"))),
    named_sql = dplyr::mutate(data, z = dbplyr::sql(c(n = "1"))),
    filtered = dplyr::filter(data, v > 1, a %in% c("x", "y")),
    filtered_sql = dplyr::filter(data, dbplyr::sql(c("1", "2"))),
    nothing = dplyr::filter(data, FALSE),
    summary = dplyr::summarise(
      data, n = dplyr::n(), m = sum(v, na.rm = TRUE), .by = c(a, b)
    ),
    loud_summaries = dplyr::union_all(loud, loud),
    loud_several_sql = dplyr::summarise(
      data, m = sum(v), z = dbplyr::sql(c("1", "2"))
    ),
    bare_summary = dplyr::summarise(data, .by = c(a, b, v, w)),
    two_clauses = dplyr::mutate(
      dplyr::filter(data, is.na(a)), z = is.na(a)
    ),
    masked_desc = dplyr::mutate(
      dbplyr::window_order(masked, dplyr::desc(.data[["~"]])), z = v + 1
    ),
    loud_filtered = dplyr::mutate(
      dplyr::filter(data, sum(v) > 1), r = sum(v)
    ),
    having = dplyr::filter(
      dplyr::summarise(data, n = dplyr::n(), .by = a), n > 1
    ),
    windows = dplyr::mutate(
      data, r = sum(v, na.rm = TRUE), s = max(w, na.rm = TRUE), .by = a
    ),
    loud_having = dplyr::filter(
      dplyr::summarise(data, m = sum(v), .by = a), m > 1,
      dbplyr::sql(c("1", "2"))
    ),
    loud_order = dplyr::arrange(dplyr::mutate(data, r = sum(v)), mean(w)),
    loud_window = dplyr::mutate(data, r = sum(v), s = mean(w)),
    mixed_window = dplyr::mutate(data, r = sum(v, na.rm = TRUE), z = v + 1),
    ordered_window = dplyr::mutate(
      dbplyr::window_order(data, a, dplyr::desc(b)), r = cumsum(v),
      s = cumsum(w)
    ),
    framed_window = dplyr::mutate(
      dbplyr::window_frame(dbplyr::window_order(data, a), -1, 0),
      r = sum(v, na.rm = TRUE)
    ),
    arranged = dplyr::arrange(data, a, dplyr::desc(b)),
    dropped = dplyr::select(dplyr::mutate(data, z = v + 1), a, b, v),
    loud_arranged_subquery = dplyr::mutate(
      dplyr::mutate(dplyr::arrange(data, mean(w)), z = v + 1), k = z * 2
    ),
    loud_where_before_window = dplyr::mutate(
      dplyr::filter(data, abs(x = v) > 1), r = sum(v, na.rm = TRUE)
    ),
    refused_above_loud = dplyr::mutate(loud, z = paste(a, collapse = "")),
    arranged_subquery = dplyr::mutate(
      dplyr::mutate(dplyr::arrange(data, a), z = v + 1), k = z * 2
    ),
    refused_before_window = dplyr::mutate(data, z = !!refused, r = sum(v)),
    constant_before_window = dplyr::mutate(data, z = !!as.raw(1), r = sum(v)),
    classed_before_window = dplyr::mutate(data, z = !!I("a"), r = sum(v)),
    invalid_before_window = dplyr::mutate(
      data, z = !!rawToChar(as.raw(255)), r = sum(v)
    ),
    infinite_before_window = dplyr::mutate(data, z = Inf, r = sum(v)),
    refused_over_loud = dplyr::mutate(loud, z = !!as.raw(1), r = sum(m)),
    nested_window = dplyr::mutate(
      data, r = 1 + sum(v, na.rm = TRUE), .by = a
    ),
    having_in_order = head(dplyr::arrange(
      dplyr::filter(
        dplyr::summarise(data, v = sum(v, na.rm = TRUE), .by = a), v > 1
      ),
      sum(v, na.rm = TRUE) > 1
    ), 2),
    limited = dplyr::mutate(head(dplyr::arrange(data, a), 2), z = 1),
    distinct = dplyr::distinct(data, a, b),
    join = dplyr::mutate(dplyr::left_join(data, data, by = "a"), z = 1),
    left_join = dplyr::left_join(data, data, by = c("a", "b")),
    right_join = dplyr::right_join(data, data, by = c("a", "b")),
    filtered_join = dplyr::filter(
      dplyr::left_join(data, data, by = c("a", "b")), v.x > 1
    ),
    nested_union = dplyr::mutate(
      dplyr::union_all(dplyr::union_all(branch, data), branch), id = "k"
    ),
    set_union = dplyr::union(data, branch),
    tables = dplyr::union_all(
      dplyr::mutate(data, z = 1L), dplyr::mutate(
        sql_layer_source(dbplyr::remote_con(data), "other"), z = 2L
      )
    ),
    refused = dplyr::mutate(data, a = !!refused),
    refused_operand = dplyr::union_all(
      data, dplyr::mutate(data, a = !!refused)
    ),
    refused_after_warning = dplyr::summarise(
      data, m = sum(v), a = !!refused, .by = b
    )
  )
}
# nolint end

# What `expr` returns, or the condition it fails with, and what it signals.
sql_layer_outcome <- function(expr) {
  seen <- new.env(parent = emptyenv())
  note <- function(cnd) {
    seen$signals <- c(seen$signals, list(class(cnd), conditionMessage(cnd)))
    tryInvokeRestart("muffleWarning")
    tryInvokeRestart("muffleMessage")
  }
  value <- tryCatch(
    withCallingHandlers(expr, warning = note, message = note),
    error = function(cnd) {
      list(class(cnd), conditionMessage(cnd), conditionCall(cnd))
    }
  )
  list(value = value, signals = seen$signals)
}

expect_same <- function(direct, verb, info = NULL) {
  expect_identical(sql_layer_outcome(direct), sql_layer_outcome(verb),
                   info = info)
}

# dbplyr signals some of its conditions once per session and withholds others
# where `TESTTHAT` is set, which would leave a comparison without them.
local_dbplyr_conditions <- function(frame = parent.frame()) {
  withr::local_envvar(TESTTHAT = "", .local_envir = frame)
  rlang::local_options(
    rlib_warning_verbosity = "verbose", rlib_message_verbosity = "verbose",
    .frame = frame
  )
}

column <- function(name) rlang::call2("[[", quote(.data), name)

test_that("a query renders and builds as dbplyr renders and builds it", {
  local_dbplyr_conditions()

  # Connections that name their dialect, the last of which writes a `WINDOW`
  # clause, and one that names none.
  for (dialect in c("simulate_mssql", "simulate_dbi", "simulate_postgres")) {
    queries <- sql_layer_queries(sql_layer_table(dialect))
    for (label in names(queries)) {
      query <- queries[[label]]
      info <- paste(dialect, label)
      expect_identical(
        sql_layer_outcome(sql_render_layers(query)),
        sql_layer_outcome(dbplyr::sql_render(query)), info = info
      )
      expect_identical(
        sql_layer_outcome(dbplyr::sql_build(sql_mark_layers(query))),
        sql_layer_outcome(dbplyr::sql_build(query)), info = info
      )
    }
  }
})

# `sql_layer_outcome()` muffles a warning before R could raise it as an error.
test_that("a warning that `options(warn = 2)` raises is raised", {
  local_dbplyr_conditions()
  labels <- c("loud_summaries", "loud_window", "refused_after_warning")
  queries <- sql_layer_queries(sql_layer_table("simulate_mssql"))[labels]
  withr::local_options(warn = 2)
  raised <- function(expr) {
    cnd <- expect_error(expr)
    list(class(cnd), conditionMessage(cnd), conditionCall(cnd))
  }

  for (label in labels) {
    query <- queries[[label]]
    expect_identical(
      raised(sql_render_layers(query)), raised(dbplyr::sql_render(query)),
      info = label
    )
    expect_identical(
      raised(dbplyr::sql_build(sql_mark_layers(query))),
      raised(dbplyr::sql_build(query)), info = label
    )
  }
})

# testthat muffles a warning before R reads the option, so this asks the state
# of a render rather than one.
test_that("a `warning.expression` leaves the query to dbplyr", {
  con <- dbplyr::simulate_mssql()
  expect_false(is.null(sql_render_state(con, dbplyr::sql_options())))
  old <- options(warning.expression = quote(stop("raised")))
  on.exit(options(old))
  expect_null(sql_render_state(con, dbplyr::sql_options()))
})

test_that("a dialect's own clauses are written as dbplyr writes them", {
  local_dbplyr_conditions()

  for (dialect in available_simulators(c(
    "simulate_access", "simulate_hana", "simulate_hive", "simulate_impala",
    "simulate_mariadb", "simulate_mysql", "simulate_odbc", "simulate_oracle",
    "simulate_postgres", "simulate_redshift", "simulate_snowflake",
    "simulate_spark_sql", "simulate_sqlite", "simulate_teradata"
  ))) {
    data <- sql_layer_table(dialect)
    summary <- dplyr::filter(
      dplyr::summarise(data, v = sum(v, na.rm = TRUE), .by = a), v > 1L
    )
    query <- dplyr::union_all(
      dplyr::mutate(data, a = "Total", b = as.character(b), k = TRUE),
      dplyr::union_all(
        dplyr::mutate(data, w = cumsum(w), .by = a, .order = b),
        dplyr::mutate(head(dplyr::arrange(summary, v), 2), b = "z", `k l` = a)
      )
    )
    # The class of a finished result is what routes `show_query()`,
    # `collect()` and a caller's later verbs here.
    expect_identical(
      sql_layer_outcome(dbplyr::sql_render(sql_mark_layers(query))),
      sql_layer_outcome(dbplyr::sql_render(query)), info = dialect
    )
  }
})

test_that("a render follows the SQL options a caller sets", {
  data <- sql_layer_table("simulate_postgres")
  query <- dplyr::mutate(
    dplyr::union_all(data, dplyr::mutate(data, a = "Total")), z = 1L
  )

  for (options in list(
    dbplyr::sql_options(cte = TRUE), dbplyr::sql_options(use_star = FALSE),
    dbplyr::sql_options(qualify_all_columns = TRUE)
  )) {
    expect_identical(
      dbplyr::sql_render(sql_mark_layers(query), sql_options = options),
      dbplyr::sql_render(query, sql_options = options)
    )
  }

  withr::local_options(dbplyr_use_colour = TRUE, cli.num_colors = 256L)
  own <- dbplyr::sql_render(query)
  expect_match(as.character(own), "\033", fixed = TRUE)
  expect_identical(dbplyr::sql_render(sql_mark_layers(query)), own)
})

# `local_mocked_s3_method()` looks for a generic by name from the test itself.
sql_translation <- dbplyr::sql_translation
dbplyr_edition <- dbplyr::dbplyr_edition

test_that("a connection of dbplyr's first edition is refused", {
  local_mocked_s3_method(
    "dbplyr_edition", "marginplyr_test_first_edition", function(con) 1L
  )
  con <- dbplyr::simulate_dbi("marginplyr_test_first_edition")
  # Its columns need no translation.
  query <- dplyr::mutate(sql_layer_source(con, "t"), z = !!column("a"))

  expect_error(dbplyr::sql_render(query), "1st edition")
  expect_identical(
    sql_layer_outcome(sql_render_layers(query)),
    sql_layer_outcome(dbplyr::sql_render(query))
  )
})

# A `pool::Pool` is an environment, so an attribute set on it stays with the
# caller, and dbplyr would then read the dialect of one render from it.
test_that("a connection that is a reference is rendered and left as it was", {
  for (reference in list(new.env(), methods::new("externalptr"))) {
    con <- structure(reference, class = class(dbplyr::simulate_dbi()))
    held <- attributes(con)
    data <- sql_layer_source(con, "t")
    query <- dplyr::mutate(data, a = "Total", z = v + 1)

    expect_identical(sql_render_layers(query), dbplyr::sql_render(query))
    expect_identical(attributes(con), held)

    result <- summarize_with_margins(
      data, total = sum(v, na.rm = TRUE), .grouping = rollup(a)
    )
    expect_identical(
      dbplyr::sql_render(result),
      dbplyr::sql_render(summarize_with_margins(
        sql_layer_table("simulate_dbi"), total = sum(v, na.rm = TRUE),
        .grouping = rollup(a)
      ))
    )
    expect_identical(attributes(con), held)
  }
})

# A table whose dialect translates as PostgreSQL's does, after calling `asked`,
# and writes a call of `pair()` as two columns.
local_counted_table <- function(asked, frame = parent.frame()) {
  local_mocked_s3_method(
    "sql_translation", "marginplyr_test_counted_dialect",
    function(con) {
      asked()
      translation <- NextMethod()
      translation$scalar$pair <- function(x) dbplyr::sql(c("1", "2"))
      translation
    },
    frame = frame
  )
  con <- dbplyr::simulate_postgres()
  dialect <- dbplyr::sql_dialect(con)
  class(dialect) <- c("marginplyr_test_counted_dialect", class(dialect))
  dbplyr::tbl_lazy(
    data.frame(a = "x", v = 1L), dbplyr::with_dialect(con, dialect)
  )
}

# Without this, a render that handed every query to dbplyr would pass each
# comparison above.
test_that("one render asks a dialect for its translation table once", {
  asked <- 0L
  # jarl-ignore implicit_assignment: The callback counts its calls.
  data <- local_counted_table(function() asked <<- asked + 1L)
  query <- dplyr::union_all(
    dplyr::mutate(data, a = as.character(a), z = v + 1),
    dplyr::mutate(data, a = "Total", z = v - 1)
  )

  asked <- 0L
  own <- dbplyr::sql_render(query)
  expect_gt(asked, 1L)

  asked <- 0L
  expect_identical(sql_render_layers(query), own)
  expect_identical(asked, 1L)
})

test_that("a summary a dialect writes as two columns is left to dbplyr", {
  query <- dplyr::summarise(local_counted_table(function() NULL), z = pair(a))
  own <- dbplyr::sql_render(query)

  expect_match(as.character(own), "1 AS .*2 AS ")
  expect_identical(sql_render_layers(query), own)
})

# A later dbplyr may hold one field more in a query, or name its class anew.
test_that("a query of an unknown field or class is left to dbplyr", {
  queries <- sql_layer_queries(sql_layer_table("simulate_dbi"))
  for (label in names(queries)) {
    data <- queries[[label]]
    expect_identical(sql_own_query(data), data$lazy_query, info = label)
    later <- data
    later$lazy_query$later_field <- "later"
    expect_null(sql_own_query(later), info = label)
    class(data$lazy_query) <- c("lazy_later_query", "lazy_query")
    expect_null(sql_own_query(data), info = label)
  }

  # Where a query holds the layer, from its outermost layer inwards.
  places <- list(
    list("conversions"), list("nested_union"),
    list("summary", "x"), list("nested_union", "x", "x"),
    list("nested_union", "x", "unions", "table", 1L, "lazy_query"),
    list("semi_join", "x", "y"), list("join", "x", "joins", "table", 1L)
  )
  queries$semi_join <- dplyr::mutate(
    dplyr::semi_join(queries$source, queries$projection, by = "v"), z = 1
  )
  con <- dbplyr::remote_con(queries$source)
  # A query handed to dbplyr whole answers "dbplyr".
  whole <- NULL
  watched <- function(own) {
    force(own)
    function(query, ...) {
      if (identical(query, whole)) "dbplyr" else own(query, ...)
    }
  }
  local_mocked_bindings(
    sql_build = watched(dbplyr::sql_build),
    sql_render = watched(dbplyr::sql_render), .package = "dbplyr"
  )
  handed_whole <- function(query) {
    whole <<- query
    options <- dbplyr::sql_options()
    c(
      identical(sql_render_layers(query, con = con), "dbplyr"),
      identical(sql_build.lazy_margin_layers_query(
        query, con, sql_options = options
      ), "dbplyr")
    )
  }
  add_field <- function(query, place) {
    if (length(place) == 0L) {
      query$later_field <- "later"
    } else {
      query[[place[[1L]]]] <- add_field(query[[place[[1L]]]], place[-1L])
    }
    query
  }
  for (place in places) {
    query <- queries[[place[[1L]]]]$lazy_query
    info <- paste(place, collapse = " ")
    expect_identical(handed_whole(query), c(FALSE, FALSE), info = info)
    query <- add_field(query, place[-1L])
    expect_identical(handed_whole(query), c(TRUE, TRUE), info = info)
  }
})

test_that("a generated layer is the one dbplyr's own verb builds", {
  # A verb quotes its caller's argument in the errors it raises, so the loops
  # below bind the names `R/sql-layers.R` passes.
  expr_sets <- list(
    list(a = rlang::expr(as.character(!!column("a")))),
    list(a = "Total", b = NA), list(a = column("b")),
    list(k = column("a"), l = column("b")),
    # The second reads what the first writes, which takes two layers.
    list(k = column("a"), l = column("k")),
    list(a = NULL), list(..1 = 1L)
  )
  column_sets <- list(
    c("b", "a"), c(q = "a", b = "b"), c(a = "b", b = "a"), c(..1 = "a")
  )
  term_sets <- list(
    list(column("a")),
    list(
      rlang::expr(dplyr::if_else(is.na(!!column("a")), 1L, 0L)),
      rlang::expr(dplyr::desc(!!column("b")))
    )
  )

  data <- sql_layer_table("simulate_dbi")
  queries <- sql_layer_queries(data)[c(
    "source", "conversions", "projection", "filtered", "summary",
    "bare_summary", "windows", "ordered_window", "limited", "distinct", "join",
    "left_join", "right_join", "filtered_join", "nested_union", "literal_sql",
    "dropped"
  )]
  queries$computed_order <- dplyr::arrange(
    dplyr::mutate(data, z = v + 1), z, a
  )
  queries$constant_order <- dplyr::arrange(data, 1L)
  queries$semi_join <- dplyr::semi_join(
    dbplyr::window_order(data, a, dplyr::desc(b)), data, by = "b"
  )
  # A source can hold a name that no layer of dbplyr's own may.
  queries$dotted <- dbplyr::tbl_lazy(
    data.frame(a = "x", b = "y", `..1` = 1L, check.names = FALSE),
    dbplyr::simulate_dbi()
  )
  queries$repeated <- dbplyr::tbl_lazy(
    # jarl-ignore duplicated_arguments: A repeated column name is the input.
    data.frame(a = "x", b = "y", a = "z", check.names = FALSE),
    dbplyr::simulate_dbi()
  )
  queries$grouped <- dplyr::group_by(data, a)
  queries$framed <- dbplyr::window_frame(dbplyr::window_order(data, a), -1, 0)
  queries$constant_summary <- dplyr::summarise(data, b = 1L, .by = a)

  for (label in names(queries)) {
    data <- queries[[label]]
    for (exprs in expr_sets) {
      expect_same(sql_mutate_columns(data, exprs),
                  dplyr::mutate(data, !!!exprs), info = label)
    }
    for (columns in column_sets) {
      expect_same(sql_select_columns(data, columns),
                  dplyr::select(data, dplyr::all_of(columns)), info = label)
    }
    columns <- c(q = "a")
    expect_same(sql_rename_columns(data, columns),
                dplyr::rename(data, dplyr::all_of(columns)), info = label)
    for (terms in term_sets) {
      expect_same(sql_arrange_columns(data, terms),
                  dplyr::arrange(data, !!!terms), info = label)
    }
    leading <- intersect(c("b", "a"), dbplyr::op_vars(data))
    expect_same(sql_lead_columns(data, leading),
                dplyr::relocate(data, dplyr::all_of(leading)), info = label)
    expect_same(sql_filter_constant(data, FALSE), dplyr::filter(data, FALSE),
                info = label)
    expect_same(sql_ungroup(data), dplyr::ungroup(data), info = label)
  }
})

test_that("a summary of columns grouped directly is the one of `group_by()`", {
  data <- sql_layer_table("simulate_dbi")
  queries <- sql_layer_queries(data)[c(
    "source", "conversions", "summary", "ordered_window", "arranged",
    "limited", "left_join", "nested_union"
  )]
  count <- function(data) {
    dplyr::summarise(data, n = dplyr::n(), .groups = "drop")
  }
  columns <- c("b", "a")
  for (label in names(queries)) {
    data <- queries[[label]]
    expect_identical(
      count(sql_group_columns(data, columns)),
      count(dplyr::group_by(data, dplyr::pick(dplyr::all_of(columns)))),
      info = label
    )
  }

  data <- queries$source
  expect_null(sql_group_columns(dplyr::group_by(data, a), "b"))
  expect_null(sql_group_columns(data, "missing"))
  expect_null(sql_group_columns(data, c("a", "a")))
})

test_that("a name is refused where vctrs refuses it", {
  names <- c("a", "..", "...", "...1", "..0", "..1", "..01", "..10", "..1x",
             "..x1", "..+1", ".. 1")
  accepted <- vapply(names, function(name) {
    is.null(rlang::catch_cnd(
      vctrs::vec_as_names(name, repair = "check_unique"), "error"
    ))
  }, logical(1))

  expect_true(any(accepted) && !all(accepted))
  expect_identical(vapply(names, margin_names_unique, logical(1)), accepted)
  for (refused in list(c("a", "a"), c("a", ""), c("a", NA))) {
    expect_false(margin_names_unique(refused))
  }
})

test_that("a name a data mask binds is not read as a column", {
  masked <- union(
    ls(rlang::as_data_mask(list(a = 1L)), all.names = TRUE),
    c(".data", ".__tidyselect__.")
  )
  expect_true(all(c("~", ".env") %in% masked))
  con <- dbplyr::simulate_dbi()
  for (name in c("a", "if", "NULL", "all_of", "..0", "..1", "..x", masked)) {
    symbol <- as.name(name)
    if (sql_plain_column(symbol)) {
      expect_identical(as.character(dbplyr::translate_sql_(list(symbol), con)),
                       as.character(dbplyr::sql_escape_ident(con, name)))
    }
  }

  data <- data.frame(.env = "x", v = 1L)
  expect_error(expand_with_margins(data, .grouping = rollup(.env)),
               "Can't select columns with `.env`", fixed = TRUE)
})

test_that("a data frame helper returns what its dplyr verb returns", {
  plain <- data.frame(
    a = c("x", NA), f = factor(c("l", NA)), o = ordered(c("h", "l")),
    d = as.Date("2024-01-01") + 0:1, v = 1:2
  )
  marked <- structure(plain, note = "kept")
  marked$v <- structure(1:2, label = "labelled")
  # A list-based class vctrs does not read as a vector.
  foreign <- plain
  foreign$o <- structure(list(1, 2), class = "marginplyr_test_column")
  frames <- list(
    base = plain, tibble = dplyr::as_tibble(plain), marked = marked,
    foreign = foreign, empty = plain[0L, ],
    dotted = stats::setNames(plain, c("a", "f", "o", "d", "..1"))
  )
  from <- c("a", "f")
  to <- c("k", "a")

  for (label in names(frames)) {
    data <- frames[[label]]
    expect_same(
      lead_margin_columns(data, c("f", "a")),
      dplyr::relocate(data, dplyr::all_of(c("f", "a"))),
      info = label
    )
    expect_same(
      mutate_known_values(data, list(a = "Total", id = 1L)),
      dplyr::mutate(data, a = "Total", id = 1L),
      info = label
    )
    copies <- list(k = column("a"), l = column("o"))
    expect_same(
      copy_known_columns(data, c("a", "o"), c("k", "l")),
      dplyr::mutate(data, !!!copies),
      info = label
    )
    expect_same(
      rename_known_columns(data, from, to),
      dplyr::rename(data, !!!stats::setNames(from, to)),
      info = label
    )
  }
})

test_that("a data.table that miscounts its rows is left to dplyr", {
  skip_if_suggest_absent("data.table")
  data <- vctrs::new_data_frame(
    list(m = matrix(1:4, 2L), a = c("x", "y")), n = 2L
  )
  # `setDT()` warns that it keeps the matrix as it is.
  suppressWarnings(data.table::setDT(data))
  expect_identical(nrow(data), 4L)
  # A verb quotes its caller's argument in the errors it raises.
  copies <- list(k = column("a"))
  expect_same(copy_known_columns(data, "a", "k"),
              dplyr::mutate(data, !!!copies))
  values <- list(id = 1L)
  expect_same(mutate_known_values(data, values),
              dplyr::mutate(data, !!!values))
})

test_that("a class with its own verbs keeps them", {
  answer <- function(.data, ...) "own"
  for (verb in c("mutate", "select", "rename", "relocate", "arrange", "filter",
                 "ungroup")) {
    assign(verb, getExportedValue("dplyr", verb))
    local_mocked_s3_method(verb, "marginplyr_test_own_verbs", answer)
  }
  own <- function(data) {
    class(data) <- c("marginplyr_test_own_verbs", class(data))
    data
  }

  table <- own(sql_layer_table("simulate_dbi"))
  expect_identical(sql_mutate_columns(table, list(a = "Total")), "own")
  expect_identical(sql_select_columns(table, "a"), "own")
  expect_identical(sql_rename_columns(table, c(q = "a")), "own")
  expect_identical(sql_arrange_columns(table, list(column("a"))), "own")
  expect_identical(sql_filter_constant(table, FALSE), "own")
  expect_identical(sql_ungroup(table), "own")

  # A script's own method stands in the global environment, unregistered.
  script <- "marginplyr_test_script"
  method <- paste0("select.tbl_", script)
  assign(method, answer, envir = globalenv())
  withr::defer(rm(list = method, envir = globalenv()))
  table <- sql_layer_source(dbplyr::simulate_dbi(script), "t")
  expect_identical(sql_select_columns(table, "a"), "own")

  frame <- own(data.frame(a = "x", b = "y"))
  expect_identical(lead_margin_columns(frame, "b"), "own")
  expect_identical(mutate_known_values(frame, list(a = "Total")), "own")
  expect_identical(copy_known_columns(frame, "a", "k"), "own")
  expect_identical(rename_known_columns(frame, "a", "k"), "own")
})

test_that("a lazy table's own `select()` decides its columns", {
  select <- dplyr::select
  local_mocked_s3_method(
    "select", "marginplyr_test_keeps_a", function(.data, ...) {
      class(.data) <- setdiff(class(.data), "marginplyr_test_keeps_a")
      dplyr::relocate(dplyr::select(.data, ..., dplyr::all_of("a")),
                      dplyr::all_of("a"), .after = dplyr::last_col())
    }
  )
  table <- sql_layer_table("simulate_dbi")
  class(table) <- c("marginplyr_test_keeps_a", class(table))

  expect_identical(all_col_names(table), c("b", "v", "w", "a"))
  values <- list(id = 1L)
  expect_identical(
    dbplyr::sql_render(sql_mutate_columns(table, values)),
    dbplyr::sql_render(dplyr::mutate(table, !!!values))
  )
})

test_that("a table of an unknown class is left to dplyr", {
  table <- sql_layer_table("simulate_dbi")
  expect_identical(sql_own_query(table), table$lazy_query)
  class(table) <- c("marginplyr_test_unknown", class(table))
  expect_null(sql_own_query(table))
})

test_that("a connection's table with its own method is left to dplyr", {
  for (verb in c("mutate", "select", "rename", "relocate", "filter", "arrange",
                 "group_by", "ungroup", "summarise", "tbl_vars")) {
    assign(verb, getExportedValue("dplyr", verb))
    own <- paste0("marginplyr_test_own_", verb)
    table <- sql_layer_source(dbplyr::simulate_dbi(own), "t")
    expect_identical(sql_own_query(table), table$lazy_query, info = verb)
    local_mocked_s3_method(verb, paste0("tbl_", own), function(...) "own")
    expect_null(sql_own_query(table), info = verb)
  }
})

test_that("a lazy table's own grouping verbs and names are asked", {
  group_by <- dplyr::group_by
  tbl_vars <- dplyr::tbl_vars
  answer <- function(.data, ...) "own"
  local_mocked_s3_method("group_by", "marginplyr_test_own_groups", answer)
  local_mocked_s3_method(
    "tbl_vars", "marginplyr_test_hides_v",
    function(x) setdiff(NextMethod(), "v")
  )
  own <- function(class) {
    table <- sql_layer_table("simulate_dbi")
    class(table) <- c(class, class(table))
    table
  }

  expect_identical(sql_ungroup(own("marginplyr_test_own_groups")), "own")
  expect_identical(margin_col_names(own("marginplyr_test_hides_v")),
                   c("a", "b", "w"))
  result <- summarize_with_margins(
    own("marginplyr_test_hides_v"), v = sum(w, na.rm = TRUE),
    .grouping = rollup(a)
  )
  expect_identical(dbplyr::op_vars(result), c("a", "v"))
})

sql_render <- dbplyr::sql_render
sql_build <- dbplyr::sql_build

test_that("a table or a layer with its own SQL method keeps it", {
  own <- dbplyr::sql("own")
  local_mocked_s3_method(
    "sql_render", "marginplyr_test_own_sql", function(query, ...) own
  )
  local_mocked_s3_method(
    "sql_build", "marginplyr_test_own_sql", function(op, con, ...) own
  )
  classed <- function(x) {
    class(x) <- c("marginplyr_test_own_sql", class(x))
    x
  }
  data <- sql_layer_table("simulate_dbi")

  expect_identical(sql_render_layers(classed(data)), own)
  query <- dplyr::mutate(data, z = !!column("a"))
  query$lazy_query <- classed(query$lazy_query)
  expect_identical(sql_render_layers(query), dbplyr::sql_render(query))
})

tidyselect_data_proxy <- tidyselect::tidyselect_data_proxy
tidyselect_data_has_predicates <- tidyselect::tidyselect_data_has_predicates

# As sparklyr's `tbl_spark` does, which reads the types from its schema.
test_that("a lazy table that answers its columns' types keeps predicates", {
  local_mocked_s3_method(
    "tidyselect_data_has_predicates", "marginplyr_test_typed",
    function(x) TRUE
  )
  types <- list(a = "", b = "", v = 1L, w = 2)
  local_mocked_s3_method(
    "tidyselect_data_proxy", "marginplyr_test_typed",
    function(x) {
      vars <- dbplyr::op_vars(x)
      columns <- lapply(vars, function(name) types[[name]] %||% NA)
      vctrs::new_data_frame(stats::setNames(columns, vars), n = 1L)
    }
  )
  data <- sql_layer_table("simulate_dbi")
  class(data) <- c("marginplyr_test_typed", class(data))

  plan <- inspect_grouping(
    data, .grouping = rollup(where(is.character)), .format = "list"
  )
  expect_identical(plan$included, list(c("a", "b"), "a", character()))

  result <- summarize_with_margins(
    data, dplyr::across(where(is.numeric), ~ sum(.x, na.rm = TRUE)),
    .grouping = rollup(where(is.character))
  )
  expect_identical(dbplyr::op_vars(result), c("a", "b", "v", "w"))
})

test_that("a lazy table's own proxy, groups and build are asked", {
  group_vars <- dplyr::group_vars
  hides_v <- "marginplyr_test_proxy_hides_v"
  grouped <- "marginplyr_test_answers_groups"
  limited <- "marginplyr_test_builds_limit"
  local_mocked_s3_method("tidyselect_data_proxy", hides_v, function(x) {
    proxy <- NextMethod()
    proxy[setdiff(names(proxy), "v")]
  })
  local_mocked_s3_method("group_vars", grouped, function(x) "a")
  local_mocked_s3_method("sql_build", limited, function(op, con, ...) {
    built <- NextMethod()
    built$limit <- 7
    built
  })
  own <- function(class) {
    table <- sql_layer_table("simulate_dbi")
    class(table) <- c(class, class(table))
    table
  }

  expect_null(sql_own_query(own(hides_v)))
  expect_null(sql_own_query(own(grouped)))
  union <- dplyr::union_all(
    sql_layer_table("simulate_dbi"), dplyr::filter(own(limited), a == "x")
  )
  expect_match(dbplyr::sql_render(union), "LIMIT 7")
  expect_identical(sql_render_layers(union), dbplyr::sql_render(union))
})

sql_query_wrap <- dbplyr::sql_query_wrap

test_that("a connection's own `sql_query_wrap()` is asked at each depth", {
  local_mocked_s3_method(
    "sql_query_wrap", "marginplyr_test_wraps",
    function(con, from, name = NULL, ..., lvl = 0) {
      dbplyr::sql(paste0(NextMethod(), " /* ", lvl, " */"))
    }
  )
  data <- dbplyr::tbl_lazy(
    data.frame(a = "x", v = 1L), dbplyr::simulate_dbi("marginplyr_test_wraps")
  )
  first <- dplyr::filter(data, dplyr::row_number(v) == 1L)
  part <- dplyr::filter(dplyr::mutate(first, n = dplyr::n()), n > 0L)
  query <- dplyr::union_all(
    part, dplyr::filter(part, dplyr::row_number(a) == 1L)
  )
  expect_identical(sql_render_layers(query), dbplyr::sql_render(query))
})

test_that("the quoting an S4 connection inherits is asked", {
  parent <- "MarginplyrTestQuotes"
  child <- "MarginplyrTestInheritsQuotes"
  where <- new.env(parent = asNamespace("DBI"))
  methods::setClass(parent, contains = "DBIConnection", where = where)
  withr::defer(methods::removeClass(parent, where = where))
  methods::setClass(child, contains = parent, where = where)
  withr::defer(methods::removeClass(child, where = where))
  sql_escape_string <- dbplyr::sql_escape_string
  local_mocked_s3_method("sql_escape_string", parent, function(con, x) {
    dbplyr::sql(paste0("~", x, "~"))
  })
  local_mocked_s3_method("dbplyr_edition", parent, function(con) 2L)
  data <- dbplyr::tbl_lazy(
    data.frame(a = "x"), methods::new(methods::getClass(child, where = where))
  )
  query <- dplyr::mutate(data, b = "Total")
  expect_match(dbplyr::sql_render(query), "~Total~")
  expect_identical(sql_render_layers(query), dbplyr::sql_render(query))
})

test_that("a DuckDB probe shares a render only of layers that name columns", {
  data <- sql_layer_table("simulate_dbi")
  plain <- function(data) duckdb_selection_is_plain(data$lazy_query)

  expect_true(plain(dplyr::select(data, b, a)))
  expect_false(plain(dplyr::filter(data, abs(x = v) > 1)))
  expect_false(plain(dplyr::arrange(data, abs(x = v))))
  expect_false(plain(dplyr::mutate(data, r = sum(v))))
})

test_that("a source dbplyr warns about is asked each time", {
  local_dbplyr_conditions()
  data <- sql_layer_source(dbplyr::simulate_mysql(), I("\"a`b\""))
  query <- dplyr::union_all(dplyr::filter(data, v > 1L),
                            dplyr::filter(data, v > 2L))
  own <- sql_layer_outcome(dbplyr::sql_render(query))
  expect_gt(length(own$signals), 2L)
  expect_identical(sql_layer_outcome(sql_render_layers(query)), own)
})

test_that("a union takes its columns' order from a table's own `select()`", {
  select <- dplyr::select
  reverses <- "marginplyr_test_reverses"
  local_mocked_s3_method("select", reverses, function(.data, ...) {
    classes <- class(.data)
    class(.data) <- setdiff(classes, reverses)
    selected <- dplyr::select(.data, ...)
    selected <- dplyr::select(
      selected, dplyr::all_of(rev(colnames(selected)))
    )
    class(selected) <- classes
    selected
  })
  table <- sql_layer_table("simulate_mysql")
  class(table) <- c(reverses, class(table))
  result <- summarize_with_margins(
    table, s = sum(v, na.rm = TRUE), n = dplyr::n(), .grouping = rollup(a)
  )
  expect_identical(dbplyr::op_vars(result), c("n", "s", "a"))
})
