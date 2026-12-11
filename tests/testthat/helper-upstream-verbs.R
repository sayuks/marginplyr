# The upstream verbs a lazy input or a Margin result can meet, held in one
# ledger and checked against what the upstream packages register.
#
# A Margin verb reads an input another package built with its own verbs and
# returns a lazy result that package's verbs are then applied to, so every
# dplyr or tidyr verb method dbplyr, dtplyr, arrow, duckplyr or sf registers is
# a shape marginplyr meets in two directions: A, the upstream verb and then a
# Margin verb; B, a Margin verb and then the upstream verb. Nothing else here
# notices when one of them adds a verb, or dplyr adds a generic they later
# implement (#1962).
#
# What is derived from what. `upstream_verb_generics()` writes, per family, the
# generics that family registers; `upstream_verb_spec()` has one row per generic
# name, saying whether it is a verb returning a table a Margin verb can take
# (`table`, with a probe) or not (`other`); `upstream_verb_refusals()` and
# `upstream_verb_native_failures()` hold the cells that do not agree with their
# reference, each with a reason; `upstream_verb_sources()` holds the inputs no
# verb probe builds. The test files read these and nothing else: one
# `test-upstream-verbs-<family>.R` per family, whose descriptions begin
# `inventory:`, `node classes:` or `behaviour:` so #1963 can tell them apart,
# and `test-upstream-verbs-ledger.R`, which needs no backend.
#
# Sourcing this file evaluates nothing. It needs only
# `helper-optional-backends.R` before it, which is what
# `.github/scripts/ci-helpers.R` sources, so a bare `Rscript` can call
# `upstream_verb_families()` and `upstream_verb_inventory()`. The probes call
# dplyr, tidyr and the backends by `pkg::name` and never attach them, and the
# helpers named `local_duckplyr()` and `duckdb_test_connection()` are reached
# only when a probe is built, never when this file is sourced.
#
# What a verb is. A method registered in the S3 methods table of base, utils,
# generics, dplyr or tidyr for one of a family's classes, whose generic is a
# function of that namespace. A package's own generics are not verbs here:
# sf's `st_*` operations, dbplyr's `op_*` and `sql_*`, duckplyr's
# `as_duckdb_tibble`. The classes never include `tbl`, `data.frame` or
# `tbl_df`, because a generic class brings in whatever any loaded package
# registered for a data frame.
#
# Why the enumeration is the one below. A `NAMESPACE` file undercounts: dbplyr
# registers `filter.tbl_lazy` at load, and dtplyr registers `filter`, its set
# operations and its tidyr methods from `.onLoad()`.
# `utils::methods(class = )` depends on the session, because it reports a method
# only where its generic is visible from the caller. Scanning every loaded
# namespace depends on the session too: duckplyr registers
# `as_duckdb_tibble.tbl_duckdb_connection`, so a DuckDB `tbl` has one more
# generic once duckplyr is loaded in the same process, and a name ending in
# `.<class>` is not always a method of that class (`as_arrow_table.pyarrow.lib`
# ends in `.lib`). Scanning the generic owners is stable given one load
# order: all are loaded before any table is read, because arrow puts
# `union.arrow_dplyr_query` into generics' table from a hook that runs when
# dplyr loads. The enumerator below finds a generic with `exists(mode =
# "function")` rather than testing every binding, which `test-namespace-walk.R`
# reserves for `helper-namespace-walk.R`.
#
# What agreeing means. Rows are sorted and columns matched by name before the
# two sides are compared, and grouping is not compared: dbplyr's `tally()` and
# arrow's `add_count()` return a result grouped differently from dplyr's with
# equal values. A column is compared as a number where it is numeric and as
# text otherwise, and a list column is printed element by element. Column types
# are therefore not compared. A lazy engine types its own results -- DuckDB's
# `count()` returns a double where dplyr returns an integer -- so a type
# comparison would fail a cell for a difference that belongs to the engine and
# not to a Margin verb. What a Margin verb does to a column's type is held by
# the tests of that verb, and this ledger holds what it returns. Row order is
# not compared either, since SQL fixes none.
#
# A cell is held to the local result, or, as a `names` cell, to the set of
# column names alone, with the reason beside it. `names` is for two things and
# nothing else: a verb whose family's method differs from the local method its
# reference runs, on the source table alone, and a verb whose result depends on
# row order or tie-breaking the lazy backend does not fix. A probe whose verb
# depends on row order calls `arrange()` first, and is `local` only where that
# order is total on what the probe receives. In direction A the probe receives
# the source, whose `x` is unique. In direction B the source's rows repeat and
# a missing `g1` sorts first on SQLite and last in R, so such a cell is
# `names` there. The same holds for a verb that breaks ties arbitrarily or
# samples: `slice_sample`, `sample_*`, `slice_min` and `slice_max` with
# `with_ties = FALSE`. Which of the two a cell is follows from this rule and
# never from a run that happened to agree, since a cell on such a verb can
# agree in one run and differ in the next.
#
# The Margin call a probe is paired with. In direction A the Margin dimensions
# are `g1` and `g2` where the probe's result has them, less its grouping
# columns, as `.grouping = rollup(...)`, and the summary is `n = n()`; a probe
# leaves at least one of the two. In direction B the Margin result is built from
# the source with `.grouping = rollup(g1, g2)`, by `summarize_with_margins()`
# with `x = sum(x, na.rm = TRUE)` and `y = max(y, na.rm = TRUE)` and by
# `expand_with_margins()`, so that it keeps the source's columns for the probe
# to read. Direction B is those two verbs; a nesting verb's result has other
# columns and no probe applies to it.
#
# This table sees a class only through the one shape each probe builds. The
# node-class check reads the node classes of the native result of every probe
# and every source, so a class a different argument shape would produce is not
# in it.

# The families, which the test files are named by.
upstream_verb_families <- function() {
  c("sqlite", "duckdb", "dtplyr", "arrow", "duckplyr", "sf")
}

# What each family is: the one package its tests are guarded on, the packages
# loaded before its methods table is read, and the classes it registers for.
# The arrow classes are written out because a bare `Rscript` has to be able to
# source this file without marginplyr; the arrow family's test holds them
# against `arrow_input_classes()`.
upstream_verb_family_spec <- function(family) {
  specs <- list(
    sqlite = list(
      package = "RSQLite", loads = c("RSQLite", "dbplyr"),
      classes = c("tbl_SQLiteConnection", "tbl_dbi", "tbl_sql", "tbl_lazy")
    ),
    duckdb = list(
      package = "duckdb", loads = c("duckdb", "dbplyr"),
      classes = c("tbl_duckdb_connection", "tbl_dbi", "tbl_sql", "tbl_lazy")
    ),
    dtplyr = list(
      package = "dtplyr", loads = "dtplyr", classes = "dtplyr_step"
    ),
    arrow = list(
      package = "arrow", loads = "arrow",
      classes = c(
        "arrow_dplyr_query", "Table", "RecordBatch", "Dataset", "ArrowTabular"
      )
    ),
    duckplyr = list(
      package = "duckplyr", loads = "duckplyr", classes = "duckplyr_df"
    ),
    sf = list(package = "sf", loads = "sf", classes = "sf")
  )
  if (!family %in% names(specs)) {
    stop(sprintf("`%s` is not an upstream verb family.", family))
  }
  specs[[family]]
}

# The namespaces whose generics are verbs.
upstream_verb_owners <- function() {
  c("base", "utils", "generics", "dplyr", "tidyr")
}

# The S3 methods tables of the owners, as
# `list(<owner> = list(methods, generic))`: the names the table holds, and
# whether a name is a function of that namespace. The table is an argument of
# the enumerator below so that its own test can feed it a made-up one. generics
# is reached with `asNamespace()`: dplyr imports it and it is not in
# DESCRIPTION.
upstream_verb_methods_tables <- function(owners = upstream_verb_owners()) {
  tables <- lapply(owners, function(owner) {
    namespace <- asNamespace(owner)
    list(
      methods = ls(namespace[[".__S3MethodsTable__."]], all.names = TRUE),
      generic = function(name) {
        exists(name, envir = namespace, mode = "function", inherits = FALSE)
      }
    )
  })
  stats::setNames(tables, owners)
}

# The generics those tables register for `classes`, one row per generic and
# owner with the classes it is registered for.
upstream_verb_registry <- function(classes,
                                   tables = upstream_verb_methods_tables()) {
  rows <- list()
  for (owner in names(tables)) {
    methods <- tables[[owner]]$methods
    for (class in classes) {
      suffix <- paste0(".", class)
      found <- methods[endsWith(methods, suffix)]
      generic <- substr(found, 1L, nchar(found) - nchar(suffix))
      kept <- vapply(
        generic,
        function(name) nzchar(name) && tables[[owner]]$generic(name),
        logical(1)
      )
      if (any(kept)) {
        rows[[length(rows) + 1L]] <- data.frame(
          generic = generic[kept], owner = owner, class = class
        )
      }
    }
  }
  if (length(rows) == 0L) {
    return(data.frame(
      generic = character(), owner = character(), classes = character()
    ))
  }
  rows <- do.call(rbind, rows)
  keys <- unique(rows[c("generic", "owner")])
  keys$classes <- vapply(seq_len(nrow(keys)), function(i) {
    hit <- rows$generic == keys$generic[[i]] & rows$owner == keys$owner[[i]]
    paste(rows$class[hit], collapse = ", ")
  }, character(1))
  keys <- keys[order(keys$generic), , drop = FALSE]
  rownames(keys) <- NULL
  keys
}

# Loads what the registry of `family` is read from, in the one order that makes
# it stable, and stops when the family's package is absent.
upstream_verb_load_family <- function(family) {
  spec <- upstream_verb_family_spec(family)
  if (!suggest_available(spec$package)) {
    stop(sprintf(
      "The %s family needs {%s}, which is not usable here.",
      family, spec$package
    ), call. = FALSE)
  }
  for (name in c(upstream_verb_owners(), spec$loads)) {
    loadNamespace(name)
  }
  invisible(spec)
}

# What the registry holds that the family's written vector lacks, and what the
# vector holds that the registry lacks. Both are empty when the ledger is
# current. `tables` and `generics` are arguments so that a test can drive
# either side with a made-up value.
upstream_verb_inventory <- function(family, generics = NULL, tables = NULL) {
  spec <- upstream_verb_load_family(family)
  if (is.null(generics)) {
    generics <- upstream_verb_generics()[[family]]
  }
  if (is.null(tables)) {
    tables <- upstream_verb_methods_tables()
  }
  inventory <- upstream_verb_inventory_of(
    upstream_verb_registry(spec$classes, tables), generics
  )
  inventory$package <- spec$package
  inventory$version <- as.character(utils::packageVersion(spec$package))
  inventory
}

# The comparison `upstream_verb_inventory()` makes, over a registry already
# read, so that a test can hand it one made up.
upstream_verb_inventory_of <- function(registry, generics) {
  list(
    unlisted = registry[!registry$generic %in% generics, , drop = FALSE],
    stale = setdiff(generics, registry$generic),
    registered = registry$generic
  )
}

# The failure text for a generic the registry holds and the vector lacks: the
# generic, the namespace that owns it, its formals, the two remedies, and the
# version of the family's package that is installed, which is the one the
# vectors may not describe.
upstream_verb_unlisted_message <- function(inventory) {
  unlisted <- inventory$unlisted
  if (nrow(unlisted) == 0L) {
    return(character())
  }
  vapply(seq_len(nrow(unlisted)), function(i) {
    owner <- unlisted$owner[[i]]
    generic <- unlisted$generic[[i]]
    formals_text <- paste(
      names(formals(get(generic, envir = asNamespace(owner)))),
      collapse = ", "
    )
    sprintf(
      paste0(
        "`%s(%s)` from {%s} is registered for %s and the ledger has no row ",
        "for it%s. Add a `table` row to `upstream_verb_spec()` with a probe, ",
        "or an `other` row, and name it in `upstream_verb_generics()`."
      ),
      generic, formals_text, owner, unlisted$classes[[i]],
      upstream_verb_installed(inventory)
    )
  }, character(1))
}

# The installed package and version a failure should name, as a clause.
upstream_verb_installed <- function(inventory) {
  if (is.null(inventory$package)) {
    return("")
  }
  sprintf(
    " (installed: {%s} %s, which the written vectors may not describe)",
    inventory$package, inventory$version
  )
}

# The failure text for a name the vector holds and the registry lacks.
upstream_verb_stale_message <- function(inventory) {
  vapply(inventory$stale, function(generic) {
    sprintf(
      paste0(
        "`%s` is named in `upstream_verb_generics()` and nothing is ",
        "registered for it%s. Remove it, with its row if no family names it."
      ),
      generic, upstream_verb_installed(inventory)
    )
  }, character(1), USE.NAMES = FALSE)
}

# What each family registers, written out so that a verb added upstream is a
# failure here and not a silence.
upstream_verb_generics <- function() {
  list(
    sqlite = c(
      "$", "add_count", "anti_join", "arrange", "as.data.frame", "auto_copy",
      "collapse", "collect", "complete", "compute", "count", "cross_join",
      "dim", "dimnames", "distinct", "do", "expand", "explain", "fill",
      "filter", "filter_out", "full_join", "group_by",
      "group_by_drop_default", "group_size", "group_vars", "groups", "head",
      "inner_join", "intersect", "left_join", "mutate", "n_groups", "names",
      "pivot_longer", "pivot_wider", "print", "pull", "reframe", "relocate",
      "rename", "rename_with", "replace_na", "right_join", "rows_append",
      "rows_delete", "rows_insert", "rows_patch", "rows_update",
      "rows_upsert", "same_src", "select", "semi_join", "setdiff",
      "show_query", "slice", "slice_head", "slice_max", "slice_min",
      "slice_sample", "slice_tail", "summarise", "tail", "tally", "tbl_vars",
      "transmute", "ungroup", "union", "union_all"
    ),
    duckdb = c(
      "$", "add_count", "anti_join", "arrange", "as.data.frame", "auto_copy",
      "collapse", "collect", "complete", "compute", "count", "cross_join",
      "dim", "dimnames", "distinct", "do", "expand", "explain", "fill",
      "filter", "filter_out", "full_join", "group_by",
      "group_by_drop_default", "group_size", "group_vars", "groups", "head",
      "inner_join", "intersect", "left_join", "mutate", "n_groups", "names",
      "pivot_longer", "pivot_wider", "print", "pull", "reframe", "relocate",
      "rename", "rename_with", "replace_na", "right_join", "rows_append",
      "rows_delete", "rows_insert", "rows_patch", "rows_update",
      "rows_upsert", "same_src", "select", "semi_join", "setdiff",
      "show_query", "slice", "slice_head", "slice_max", "slice_min",
      "slice_sample", "slice_tail", "summarise", "tail", "tally", "tbl_vars",
      "transmute", "ungroup", "union", "union_all"
    ),
    dtplyr = c(
      "add_count", "anti_join", "arrange", "as.data.frame", "auto_copy",
      "collect", "complete", "compute", "count", "dim", "distinct", "do",
      "drop_na", "expand", "fill", "filter", "full_join", "group_by",
      "group_map", "group_modify", "group_size", "group_vars", "groups",
      "head", "inner_join", "intersect", "left_join", "mutate", "n_groups",
      "nest", "pivot_longer", "pivot_wider", "print", "pull", "reframe",
      "relocate", "rename", "rename_with", "replace_na", "right_join",
      "same_src", "sample_frac", "sample_n", "select", "semi_join",
      "separate", "setdiff", "show_query", "slice", "slice_head", "slice_max",
      "slice_min", "slice_sample", "slice_tail", "summarise", "tail", "tally",
      "tbl_vars", "transmute", "ungroup", "union", "union_all", "unique",
      "unite"
    ),
    arrow = c(
      "[", "[[", "[[<-", "$", "$<-", "anti_join", "arrange", "as.data.frame",
      "as.list", "c", "cbind", "collapse", "collect", "compute", "count",
      "dim", "dimnames", "distinct", "explain", "filter", "filter_out",
      "full_join", "group_by", "group_by_drop_default", "group_vars",
      "groups", "head", "inner_join", "left_join", "length", "mutate",
      "names", "names<-", "print", "pull", "rbind", "relocate", "rename",
      "rename_with", "right_join", "row.names", "select", "semi_join",
      "show_query", "slice_head", "slice_max", "slice_min", "slice_sample",
      "slice_tail", "summarise", "tail", "tally", "tbl_vars", "transmute",
      "ungroup", "union", "union_all", "unique"
    ),
    duckplyr = c(
      "add_count", "anti_join", "arrange", "as.data.frame", "auto_copy",
      "collect", "compute", "count", "cross_join", "distinct", "do",
      "explain", "filter", "filter_out", "full_join", "group_by",
      "group_indices", "group_keys", "group_map", "group_modify",
      "group_nest", "group_size", "group_split", "group_trim", "group_vars",
      "head", "inner_join", "intersect", "left_join", "mutate", "n_groups",
      "nest_by", "nest_join", "pull", "reframe", "relocate", "rename",
      "rename_with", "right_join", "rows_append", "rows_delete",
      "rows_insert", "rows_patch", "rows_update", "rows_upsert", "rowwise",
      "select", "semi_join", "setdiff", "setequal", "slice", "slice_head",
      "slice_sample", "slice_tail", "summarise", "symdiff", "transmute",
      "ungroup", "union", "union_all"
    ),
    sf = c(
      "[", "[[<-", "[<-", "$<-", "anti_join", "arrange", "as.data.frame",
      "cbind", "count", "distinct", "dplyr_reconstruct", "drop_na",
      "duplicated", "filter", "full_join", "gather", "group_by",
      "group_split", "inner_join", "left_join", "merge", "mutate", "nest",
      "pivot_longer", "pivot_wider", "plot", "print", "rbind", "rename",
      "rename_with", "right_join", "rowwise", "sample_frac", "sample_n",
      "select", "semi_join", "separate", "separate_rows", "slice", "spread",
      "summarise", "transform", "transmute", "ungroup", "unite", "unnest"
    )
  )
}

# The source table and a second table to join. `x` is unique in the source,
# which is what makes an `arrange(x)` total there; `g1` has a missing value,
# which is what makes a Margin result's rows repeat and sort differently on
# SQLite and in R.
upstream_verb_data <- function() {
  list(
    src = data.frame(
      g1 = c("a", "a", "b", "b", "b", NA),
      g2 = c("x", "y", "x", "y", "y", "x"),
      x = c(1, 2, 3, 4, 5, 6),
      y = c(10L, 20L, 30L, 40L, 50L, 60L),
      stringsAsFactors = FALSE
    ),
    oth = data.frame(
      g1 = c("a", "b", "c"), z = c(100, 200, 300), stringsAsFactors = FALSE
    )
  )
}

# A family's way of holding a table: `make(data, name)` returns the family's
# lazy input for `data`, and `connection` is the DBI connection of a SQL family
# and `NULL` for another. SQL families copy into one connection that closes with
# `env`; the sf family adds a point geometry to the source and leaves a table
# with no `x` plain, as a join partner is.
local_upstream_verb_family <- function(family, env = parent.frame()) {
  connection <- NULL
  make <- switch(family,
    sqlite = {
      connection <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
      withr::defer(DBI::dbDisconnect(connection), envir = env)
      function(data, name) {
        dplyr::copy_to(connection, data, name, overwrite = TRUE)
      }
    },
    duckdb = {
      connection <- duckdb_test_connection()
      withr::defer(DBI::dbDisconnect(connection, shutdown = TRUE), envir = env)
      function(data, name) {
        dplyr::copy_to(connection, data, name, overwrite = TRUE)
      }
    },
    # dtplyr reads the `desc()` it generates for `slice_max()` from the frame
    # `lazy_dt()` was called in, so the call fails where dplyr is not attached
    # and succeeds where it is. Binding it here gives one answer in both.
    dtplyr = function(data, name) {
      # nolint next: object_usage_linter. Read by name from this frame.
      desc <- dplyr::desc
      dtplyr::lazy_dt(data.table::as.data.table(data))
    },
    arrow = function(data, name) arrow::arrow_table(data),
    duckplyr = {
      local_duckplyr(env)
      function(data, name) duckplyr::as_duckdb_tibble(data)
    },
    sf = function(data, name) {
      if (!"x" %in% names(data)) {
        return(data)
      }
      sf::st_as_sf(
        transform(data, lon = data$x, lat = data$x), coords = c("lon", "lat")
      )
    },
    stop(sprintf("`%s` is not an upstream verb family.", family))
  )
  list(make = make, connection = connection)
}

# One probe per `table` generic: a function of the source, a second table to
# join, and a table of the source's own shape, returning a table. Columns are
# spelled `.data$name`, or as a character vector where a verb selects, so that
# package lintr passes without a global-variable suppression.
upstream_verb_probes <- function() {
  list(
    add_count = function(d, o, s) dplyr::add_count(d, g1 = .data$g1),
    anti_join = function(d, o, s) dplyr::anti_join(d, o, by = "g1"),
    arrange = function(d, o, s) dplyr::arrange(d, dplyr::desc(.data$x)),
    cbind = function(d, o, s) cbind(d, w = 1L),
    collapse = function(d, o, s) dplyr::collapse(d),
    complete = function(d, o, s) {
      tidyr::complete(d, g1 = .data$g1, g2 = .data$g2)
    },
    count = function(d, o, s) dplyr::count(d, g1 = .data$g1, g2 = .data$g2),
    cross_join = function(d, o, s) dplyr::cross_join(d, dplyr::select(o, "z")),
    distinct = function(d, o, s) {
      dplyr::distinct(d, g1 = .data$g1, g2 = .data$g2)
    },
    drop_na = function(d, o, s) tidyr::drop_na(d, "g1"),
    expand = function(d, o, s) tidyr::expand(d, g1 = .data$g1, g2 = .data$g2),
    fill = function(d, o, s) tidyr::fill(dplyr::arrange(d, .data$x), "x"),
    filter = function(d, o, s) dplyr::filter(d, .data$x > 1),
    filter_out = function(d, o, s) dplyr::filter_out(d, .data$x > 4),
    full_join = function(d, o, s) dplyr::full_join(d, o, by = "g1"),
    gather = function(d, o, s) tidyr::gather(d, "k", "v", "x", "y"),
    group_by = function(d, o, s) dplyr::group_by(d, g2 = .data$g2),
    group_keys = function(d, o, s) {
      dplyr::group_keys(dplyr::group_by(d, g2 = .data$g2))
    },
    group_modify = function(d, o, s) {
      dplyr::group_modify(
        dplyr::group_by(d, g2 = .data$g2), head, n = 2L
      )
    },
    group_nest = function(d, o, s) dplyr::group_nest(d, g2 = .data$g2),
    group_trim = function(d, o, s) {
      dplyr::group_trim(dplyr::group_by(d, g2 = .data$g2))
    },
    head = function(d, o, s) utils::head(dplyr::arrange(d, .data$x), 4L),
    inner_join = function(d, o, s) dplyr::inner_join(d, o, by = "g1"),
    intersect = function(d, o, s) dplyr::intersect(d, s),
    left_join = function(d, o, s) dplyr::left_join(d, o, by = "g1"),
    merge = function(d, o, s) merge(d, o, by = "g1"),
    mutate = function(d, o, s) dplyr::mutate(d, w = .data$x * 2),
    nest = function(d, o, s) tidyr::nest(d, data = c("x", "y")),
    # `nest_by()` leaves only its grouping columns and the nested data, so `g2`
    # is added back as a column for a Margin verb to reach.
    nest_by = function(d, o, s) {
      dplyr::mutate(dplyr::nest_by(d, g1 = .data$g1), g2 = "k")
    },
    nest_join = function(d, o, s) dplyr::nest_join(d, o, by = "g1"),
    pivot_longer = function(d, o, s) {
      tidyr::pivot_longer(
        dplyr::mutate(d, y = .data$y * 1), c("x", "y"),
        names_to = "k", values_to = "v"
      )
    },
    pivot_wider = function(d, o, s) {
      tidyr::pivot_wider(
        dplyr::select(d, "g1", "g2", "x"),
        names_from = "g2", values_from = "x", values_fn = sum
      )
    },
    rbind = function(d, o, s) rbind(d, s),
    reframe = function(d, o, s) {
      dplyr::reframe(d, x = sum(.data$x, na.rm = TRUE), .by = c("g1", "g2"))
    },
    relocate = function(d, o, s) dplyr::relocate(d, "x"),
    rename = function(d, o, s) dplyr::rename(d, xx = "x"),
    rename_with = function(d, o, s) {
      dplyr::rename_with(d, toupper, .cols = dplyr::all_of(c("x", "y")))
    },
    replace_na = function(d, o, s) tidyr::replace_na(d, list(g1 = "zz")),
    right_join = function(d, o, s) dplyr::right_join(d, o, by = "g1"),
    rows_append = function(d, o, s) dplyr::rows_append(d, s),
    rows_delete = function(d, o, s) {
      dplyr::rows_delete(
        d, dplyr::select(s, "x"), by = "x", unmatched = "ignore"
      )
    },
    rows_insert = function(d, o, s) {
      dplyr::rows_insert(
        d, dplyr::mutate(s, x = .data$x + 100), by = "x", conflict = "ignore"
      )
    },
    rows_patch = function(d, o, s) {
      dplyr::rows_patch(
        d, dplyr::mutate(s, y = 0L), by = "x", unmatched = "ignore"
      )
    },
    rows_update = function(d, o, s) {
      dplyr::rows_update(
        d, dplyr::mutate(s, y = 0L), by = "x", unmatched = "ignore"
      )
    },
    rows_upsert = function(d, o, s) {
      dplyr::rows_upsert(d, dplyr::mutate(s, y = 0L), by = "x")
    },
    rowwise = function(d, o, s) dplyr::rowwise(d),
    sample_frac = function(d, o, s) dplyr::sample_frac(d, 1),
    sample_n = function(d, o, s) dplyr::sample_n(d, 6L),
    select = function(d, o, s) dplyr::select(d, "g1", "g2", "x"),
    semi_join = function(d, o, s) dplyr::semi_join(d, o, by = "g1"),
    separate = function(d, o, s) {
      tidyr::separate(
        dplyr::mutate(d, s = paste0(.data$g2, "-", .data$g2)), "s",
        c("s1", "s2"), sep = "-"
      )
    },
    separate_rows = function(d, o, s) {
      tidyr::separate_rows(
        dplyr::mutate(d, s = paste0(.data$g2, ",", .data$g2)), "s", sep = ","
      )
    },
    setdiff = function(d, o, s) dplyr::setdiff(d, s),
    slice = function(d, o, s) dplyr::slice(dplyr::arrange(d, .data$x), 1:3),
    slice_head = function(d, o, s) {
      dplyr::slice_head(dplyr::arrange(d, .data$x), n = 3L)
    },
    slice_max = function(d, o, s) dplyr::slice_max(d, .data$x, n = 3L),
    slice_min = function(d, o, s) dplyr::slice_min(d, .data$x, n = 3L),
    slice_sample = function(d, o, s) dplyr::slice_sample(d, n = 6L),
    slice_tail = function(d, o, s) {
      dplyr::slice_tail(dplyr::arrange(d, .data$x), n = 3L)
    },
    spread = function(d, o, s) {
      tidyr::spread(
        dplyr::distinct(dplyr::transmute(
          d, g1 = paste0(.data$g1, .data$x), g2 = .data$g2, x = .data$x
        )),
        "g2", "x"
      )
    },
    summarise = function(d, o, s) {
      dplyr::summarise(
        d, x = sum(.data$x, na.rm = TRUE), y = max(.data$y, na.rm = TRUE),
        .by = dplyr::all_of(c("g1", "g2"))
      )
    },
    symdiff = function(d, o, s) dplyr::symdiff(d, s),
    tail = function(d, o, s) utils::tail(dplyr::arrange(d, .data$x), 2L),
    tally = function(d, o, s) {
      dplyr::tally(dplyr::group_by(d, g1 = .data$g1, g2 = .data$g2))
    },
    transform = function(d, o, s) transform(d, w = d$x * 2),
    transmute = function(d, o, s) {
      dplyr::transmute(
        d, g1 = .data$g1, g2 = .data$g2, x = .data$x, y = .data$y + 1L
      )
    },
    ungroup = function(d, o, s) dplyr::ungroup(d),
    union = function(d, o, s) dplyr::union(d, s),
    union_all = function(d, o, s) dplyr::union_all(d, s),
    unique = function(d, o, s) unique(d),
    unite = function(d, o, s) tidyr::unite(d, "u", "g1", "g2", remove = FALSE),
    unnest = function(d, o, s) {
      tidyr::unnest(tidyr::nest(d, data = c("x", "y")), "data")
    }
  )
}

# The probes a family cannot run as written, keyed by generic and then family.
# A family's probe is the default unless this names one, and each is here for a
# reason the probe itself cannot show:
#
# - arrow refuses `slice_min()` and `slice_max()` with the default ties, so its
#   probes keep one row per tie;
# - sf's `nest()` and `unnest()` need the geometry column inside the nested
#   frame, and `summarise(.by = )` needs a geometry summary. Each override
#   selects the geometry with `any_of()`, so that it also runs on the
#   `st_drop_geometry()` frame the sf reference is computed on.
upstream_verb_probe_overrides <- function() {
  list(
    slice_max = list(arrow = function(d, o, s) {
      dplyr::slice_max(d, .data$x, n = 3L, with_ties = FALSE)
    }),
    slice_min = list(arrow = function(d, o, s) {
      dplyr::slice_min(d, .data$x, n = 3L, with_ties = FALSE)
    }),
    nest = list(sf = function(d, o, s) {
      tidyr::nest(d, data = dplyr::any_of(c("x", "y", "geometry")))
    }),
    unnest = list(sf = function(d, o, s) {
      tidyr::unnest(
        tidyr::nest(d, data = dplyr::any_of(c("x", "y", "geometry"))), "data"
      )
    }),
    summarise = list(sf = function(d, o, s) {
      dplyr::summarise(
        d, x = sum(.data$x, na.rm = TRUE), y = max(.data$y, na.rm = TRUE),
        dplyr::across(dplyr::any_of("geometry"), sf::st_union),
        .by = dplyr::all_of(c("g1", "g2"))
      )
    })
  )
}

# The probe `generic` runs as for `family`.
upstream_verb_probe <- function(generic, family) {
  override <- upstream_verb_probe_overrides()[[generic]][[family]]
  if (!is.null(override)) {
    return(override)
  }
  upstream_verb_probes()[[generic]]
}

# The classes of every query node below `x`: a dtplyr step and its parents, a
# dbplyr `lazy_query` and every query nested in it. Read from the object, not
# from a scan of the packages' sources: a scan of dbplyr for `lazy_*_query` did
# not find `lazy_base_values_query`, the class `dbplyr::copy_inline()` makes,
# and `dtplyr_step_modify` (`group_modify()`) is named nowhere in `R/`.
upstream_verb_node_classes <- function(x) {
  found <- character()
  walk <- function(node) {
    if (inherits(node, c("lazy_query", "dtplyr_step"))) {
      found <<- c(found, class(node)[[1]])
    }
    if (is.environment(node) || !is.list(node)) {
      return(invisible(NULL))
    }
    for (child in unclass(node)) {
      walk(child)
    }
    invisible(NULL)
  }
  node <- if (inherits(x, "tbl_lazy")) x$lazy_query else x
  walk(node)
  sort(unique(found))
}

# A table as plain text-or-number columns sorted by row, so that two sides are
# comparable by value: see "What agreeing means" above. The geometry column is
# dropped at any depth, which is how an sf result is compared with its
# `st_drop_geometry()` reference.
upstream_verb_normalise <- function(x) {
  drop_geometry <- function(table) {
    if (inherits(table, "sf")) {
      table <- sf::st_drop_geometry(table)
    }
    table <- as.data.frame(table, stringsAsFactors = FALSE)
    table[setdiff(names(table), "geometry")]
  }
  flat <- function(table) {
    table <- drop_geometry(table)
    nested <- vapply(table, is.list, logical(1))
    table[nested] <- lapply(table[nested], function(column) {
      vapply(column, function(cell) {
        cell <- flat(cell)
        if (ncol(cell) == 0L || nrow(cell) == 0L) {
          return("")
        }
        cell <- cell[do.call(order, unname(as.list(cell))), , drop = FALSE]
        paste(
          utils::capture.output(print(cell, row.names = FALSE)), collapse = "|"
        )
      }, character(1))
    })
    table[] <- lapply(table, function(column) {
      if (is.numeric(column) || inherits(column, "integer64")) {
        as.numeric(column)
      } else {
        as.character(column)
      }
    })
    table <- table[, sort(names(table)), drop = FALSE]
    if (ncol(table) > 0L) {
      table <- table[
        do.call(order, c(unname(as.list(table)), list(na.last = TRUE))), ,
        drop = FALSE
      ]
    }
    rownames(table) <- NULL
    table
  }
  flat(dplyr::collect(x))
}

# Whether two normalised sides agree by value, and by column names alone.
upstream_verb_compare <- function(got, reference) {
  list(
    values = isTRUE(all.equal(got, reference, check.attributes = FALSE)),
    names = identical(sort(names(got)), sort(names(reference)))
  )
}

# The result of `code`, or the condition it raised, without its warnings.
upstream_verb_attempt <- function(code) {
  tryCatch(
    list(ok = TRUE, value = suppressWarnings(suppressMessages(code))),
    error = function(condition) list(ok = FALSE, condition = condition)
  )
}

# What a failed attempt said, which is what a ledger fragment is matched
# against.
upstream_verb_message <- function(attempt) {
  conditionMessage(attempt$condition)
}

# The four Margin verbs, each over the Margin dimensions `keys`, in
# direction A.
upstream_verb_margin_verbs <- function() {
  list(
    summarize_with_margins = function(d, keys) {
      summarize_with_margins(
        d, n = dplyr::n(), .grouping = rollup(dplyr::all_of(keys))
      )
    },
    expand_with_margins = function(d, keys) {
      expand_with_margins(d, .grouping = rollup(dplyr::all_of(keys)))
    },
    nest_with_margins = function(d, keys) {
      nest_with_margins(d, .grouping = rollup(dplyr::all_of(keys)))
    },
    nest_by_with_margins = function(d, keys) {
      nest_by_with_margins(d, .grouping = rollup(dplyr::all_of(keys)))
    }
  )
}

# The two Margin results direction B builds from the source, which keep its
# columns for a probe to read.
upstream_verb_margin_results <- function() {
  list(
    summarize_with_margins = function(d) {
      summarize_with_margins(
        d,
        x = sum(.data$x, na.rm = TRUE), y = max(.data$y, na.rm = TRUE),
        .grouping = rollup(dplyr::all_of(c("g1", "g2")))
      )
    },
    expand_with_margins = function(d) {
      expand_with_margins(d, .grouping = rollup(dplyr::all_of(c("g1", "g2"))))
    }
  )
}

# Every cell of `family`'s behaviour matrix: for each `table` generic it
# registers, the probe run natively, then direction A for the Margin verbs
# and direction B for the Margin results, each compared with its reference. One
# element per cell, with `status` one of `agree`, `differs`,
# `refused` (a Package condition), `native-fails` (the probe's own error),
# `margin-fails` (any other error), `reference-fails` or `unreadable` (a result
# that could not be normalised for comparison), and `names_agree` for a cell
# held to column names alone. A `spec` row's `omit` names the directions to
# leave out for a family.
upstream_verb_outcomes <- function(family, generics, spec,
                                   env = parent.frame()) {
  make <- local_upstream_verb_family(family, env)$make
  data <- upstream_verb_data()
  is_sf <- identical(family, "sf")
  plain <- function(table) {
    if (is_sf && inherits(table, "sf")) sf::st_drop_geometry(table) else table
  }
  native_input <- list(
    src = make(data$src, "src"), oth = make(data$oth, "oth"),
    same = make(data$src[c(1L, 3L), ], "same")
  )
  local_input <- list(
    src = data$src, oth = data$oth, same = data$src[c(1L, 3L), ]
  )
  margin_verbs <- upstream_verb_margin_verbs()
  margin_results <- upstream_verb_margin_results()
  recorded <- new.env(parent = emptyenv())
  recorded$cells <- list()
  # A lazy backend can build a verb and refuse it only when it collects, so a
  # probe counts as having failed natively when its own result cannot be read.
  force_native <- function(result) {
    dplyr::collect(result)
    result
  }
  add <- function(...) {
    recorded$cells[[length(recorded$cells) + 1L]] <- list(family = family, ...)
  }
  classify <- function(attempt, reference, generic, direction, margin) {
    if (!attempt$ok) {
      status <- if (inherits(attempt$condition, "marginplyr_error")) {
        "refused"
      } else {
        "margin-fails"
      }
      return(add(
        generic = generic, direction = direction, margin = margin,
        status = status, message = upstream_verb_message(attempt)
      ))
    }
    if (!reference$ok) {
      return(add(
        generic = generic, direction = direction, margin = margin,
        status = "reference-fails", message = upstream_verb_message(reference)
      ))
    }
    got <- upstream_verb_attempt(upstream_verb_normalise(attempt$value))
    ref <- upstream_verb_attempt(upstream_verb_normalise(reference$value))
    if (!got$ok || !ref$ok) {
      failed <- if (!got$ok) got else ref
      return(add(
        generic = generic, direction = direction, margin = margin,
        status = "unreadable", message = upstream_verb_message(failed)
      ))
    }
    compared <- upstream_verb_compare(got$value, ref$value)
    add(
      generic = generic, direction = direction, margin = margin,
      status = if (compared$values) "agree" else "differs",
      names_agree = compared$names, message = ""
    )
  }
  for (generic in intersect(generics, names(spec))) {
    row <- spec[[generic]]
    if (!identical(row$kind, "table")) {
      next
    }
    probe <- upstream_verb_probe(generic, family)
    omit <- vapply(row$omit, function(cell) {
      if (identical(cell$family, family)) cell$direction else ""
    }, character(1))
    # Direction A.
    if (!"A" %in% omit) {
      native <- upstream_verb_attempt(force_native(
        probe(native_input$src, native_input$oth, native_input$same)
      ))
      if (!native$ok) {
        add(
          generic = generic, direction = "A", margin = NA_character_,
          status = "native-fails", message = upstream_verb_message(native)
        )
      } else {
        reference_result <- if (is_sf) {
          upstream_verb_attempt(probe(
            plain(native_input$src), plain(native_input$oth),
            plain(native_input$same)
          ))
        } else {
          upstream_verb_attempt(dplyr::collect(native$value))
        }
        keys <- NULL
        if (reference_result$ok) {
          grouped <- tryCatch(
            dplyr::group_vars(native$value),
            error = function(condition) character()
          )
          keys <- setdiff(
            intersect(c("g1", "g2"), names(reference_result$value)), grouped
          )
        }
        for (margin in names(margin_verbs)) {
          call <- margin_verbs[[margin]]
          if (is.null(keys) || length(keys) == 0L) {
            add(
              generic = generic, direction = "A", margin = margin,
              status = "reference-fails",
              message = "The probe's result has no Margin dimension."
            )
            next
          }
          got <- upstream_verb_attempt(call(native$value, keys))
          reference <- if (reference_result$ok) {
            upstream_verb_attempt(call(reference_result$value, keys))
          } else {
            reference_result
          }
          classify(got, reference, generic, "A", margin)
        }
      }
    }
    # Direction B.
    if (!"B" %in% omit) {
      for (margin in names(margin_results)) {
        result <- upstream_verb_attempt(
          margin_results[[margin]](native_input$src)
        )
        if (!result$ok) {
          add(
            generic = generic, direction = "B", margin = margin,
            status = if (inherits(result$condition, "marginplyr_error")) {
              "refused"
            } else {
              "margin-fails"
            },
            message = upstream_verb_message(result)
          )
          next
        }
        got <- upstream_verb_attempt(force_native(
          probe(result$value, native_input$oth, native_input$same)
        ))
        if (!got$ok) {
          control <- upstream_verb_attempt(force_native(probe(
            dplyr::summarise(
              native_input$src,
              x = sum(.data$x, na.rm = TRUE), y = max(.data$y, na.rm = TRUE),
              .by = dplyr::all_of(c("g1", "g2"))
            ),
            native_input$oth, native_input$same
          )))
          add(
            generic = generic, direction = "B", margin = margin,
            status = "native-fails", message = upstream_verb_message(got),
            control = if (control$ok) {
              NA_character_
            } else {
              upstream_verb_message(control)
            }
          )
          next
        }
        reference_result <- if (is_sf) {
          reference_margin <- upstream_verb_attempt(
            margin_results[[margin]](plain(native_input$src))
          )
          if (reference_margin$ok) {
            upstream_verb_attempt(probe(
              reference_margin$value, plain(native_input$oth),
              plain(native_input$same)
            ))
          } else {
            reference_margin
          }
        } else {
          upstream_verb_attempt(probe(
            dplyr::collect(result$value), local_input$oth, local_input$same
          ))
        }
        classify(got, reference_result, generic, "B", margin)
      }
    }
  }
  recorded$cells
}

# The generics that return no table a Margin verb can take: extraction and
# replacement operators, what returns its input for a side effect, what ends
# the lazy pipeline (`print`, `show_query`, `explain`, `dim`, `pull`,
# `collect`, `compute`, `as.data.frame`, `do`, `setequal`, `group_split`), and
# what answers a question about the table.
upstream_verb_other_generics <- function() {
  c(
    "$", "$<-", "[", "[<-", "[[", "[[<-", "names<-",
    "as.data.frame", "as.list", "c", "collect", "compute", "do",
    "dplyr_reconstruct", "duplicated", "explain", "group_split", "plot",
    "print", "pull", "setequal", "show_query",
    "auto_copy", "dim", "dimnames", "group_by_drop_default", "group_indices",
    "group_map", "group_size", "group_vars", "groups", "length", "n_groups",
    "names", "row.names", "same_src", "tbl_vars"
  )
}

# One row per generic name: `kind`, and for a `table` its `probe`, the
# `overrides` that replace it for a family, the cells held to column `names`
# alone, and the directions it leaves `omit`ted for a family, each with its
# reason. The two cell lists are read from the tables below so that a reason
# sits beside the cell it explains.
upstream_verb_spec <- function() {
  probes <- upstream_verb_probes()
  overrides <- upstream_verb_probe_overrides()
  names_cells <- upstream_verb_names_cells()
  omissions <- upstream_verb_omissions()
  cells_of <- function(table, generic) {
    rows <- table[table$generic == generic, , drop = FALSE]
    lapply(seq_len(nrow(rows)), function(i) as.list(rows[i, ]))
  }
  table_rows <- lapply(names(probes), function(generic) {
    list(
      kind = "table", probe = probes[[generic]],
      overrides = overrides[[generic]],
      names = cells_of(names_cells, generic),
      omit = cells_of(omissions, generic)
    )
  })
  names(table_rows) <- names(probes)
  other_rows <- lapply(upstream_verb_other_generics(), function(generic) {
    list(kind = "other")
  })
  names(other_rows) <- upstream_verb_other_generics()
  c(table_rows, other_rows)
}

# The cells held to column names alone, which is for two things and nothing
# else (see "What agreeing means"): a verb whose family's method differs from
# the local method its reference runs, on the source table alone, and a verb
# whose rows depend on an order or a tie-break the lazy backend does not fix.
# One row is one family and one direction.
upstream_verb_names_cells <- function() {
  ordered <- c(
    "head", "tail", "slice", "slice_head", "slice_tail", "slice_min",
    "slice_max", "slice_sample", "sample_n", "sample_frac", "fill",
    "group_modify"
  )
  registered <- upstream_verb_generics()
  rows <- do.call(rbind, lapply(names(registered), function(family) {
    generic <- intersect(ordered, registered[[family]])
    data.frame(
      generic = generic, family = family, direction = "B",
      reason = paste0(
        "Its rows depend on an order or a tie-break the backend does not ",
        "fix, and the Margin result's rows repeat, so only the columns are ",
        "held."
      )
    )
  }))
  rbind(rows, data.frame(
    generic = c("complete", "complete", "pivot_wider", "pivot_wider",
                "pivot_wider"),
    family = c("sqlite", "duckdb", "dtplyr", "sf", "sf"),
    direction = c("B", "B", "B", "A", "B"),
    reason = c(
      rep(paste0(
        "dbplyr's `complete()` treats a missing key differently from ",
        "tidyr's on the source table alone, and direction B's reference runs ",
        "the verb locally on a Margin result whose `g1` has a missing value."
      ), 2L),
      paste0(
        "dtplyr's `pivot_wider()` differs from tidyr's on the source table ",
        "alone."
      ),
      rep(paste0(
        "sf's `pivot_wider()` keeps the geometry column among its ",
        "identifying columns, so it returns one row per distinct point where ",
        "the `st_drop_geometry()` reference returns one per `g1`."
      ), 2L)
    )
  ))
}

# The cells a family cannot run, each with the reason.
upstream_verb_omissions <- function() {
  data.frame(
    generic = c("cbind", "rbind"),
    family = "arrow",
    direction = "B",
    reason = paste0(
      "arrow registers `cbind()` and `rbind()` for a `Table` and not for the ",
      "`arrow_dplyr_query` a Margin verb returns, so in direction B they ",
      "dispatch to base and return a matrix."
    ),
    stringsAsFactors = FALSE
  )
}

# What a Margin verb refuses, as `family`, `generic` (`*` for every generic of
# the family), `direction`, the Margin verbs it applies to (`*` for all), the
# smallest stable fragment of the Package condition, and the reason, such as
# dtplyr's metadata gate or the nesting verbs' refusal of a lazy SQL or Arrow
# input.
upstream_verb_refusals <- function() {
  gate <- paste0(
    "`dtplyr_metadata_safe_step()` admits the step classes it can prove and ",
    "refuses every other, so the Margin verb's column metadata is not read ",
    "from a step it cannot prove (ADRs 0020 and 0029)."
  )
  dtplyr_generics <- c(
    "summarise", "reframe", "count", "tally", "add_count", "tail", "complete",
    "expand", "replace_na", "pivot_longer", "pivot_wider", "separate", "unite",
    "nest", "group_modify", "fill"
  )
  nesting <- function(family, input) {
    data.frame(
      family = family, generic = "*", direction = "A",
      margins = "nest_with_margins,nest_by_with_margins",
      fragment = "must be one of the following classes",
      reason = paste0("The nesting verbs refuse ", input, ", as documented."),
      stringsAsFactors = FALSE
    )
  }
  rowwise <- function(family, generics) {
    data.frame(
      family = family, generic = generics, direction = "A", margins = "*",
      fragment = "`rowwise()` input is not supported",
      reason = "A Margin verb refuses a rowwise data frame, as documented.",
      stringsAsFactors = FALSE
    )
  }
  rbind(
    data.frame(
      family = "dtplyr", generic = dtplyr_generics, direction = "A",
      margins = "*", fragment = "Can't safely determine column metadata",
      reason = gate, stringsAsFactors = FALSE
    ),
    nesting("sqlite", "a lazy SQL input"),
    nesting("duckdb", "a lazy SQL input"),
    nesting("arrow", "a lazy Arrow input"),
    rowwise("duckplyr", c("rowwise", "nest_by")),
    rowwise("sf", "rowwise")
  )
}

# What the upstream verb itself does on a backend, as `family`, `generic`,
# `direction`, a fragment of the upstream error and the reason. In direction A
# the error is the probe's own, with no Margin verb involved. In direction B it
# is the upstream's error on the Margin result, and the control, the same verb
# over a native aggregation of the source, must fail with the same fragment.
upstream_verb_native_failures <- function() {
  unsupported <- function(family, generics) {
    rows <- expand.grid(
      generic = generics, direction = c("A", "B"), stringsAsFactors = FALSE
    )
    data.frame(
      family = family, generic = rows$generic, direction = rows$direction,
      fragment = "is not supported on database backends",
      reason = "dbplyr does not translate this verb to SQL.",
      stringsAsFactors = FALSE
    )
  }
  unsupported_verbs <- c(
    "reframe", "tail", "slice", "slice_head", "slice_tail"
  )
  rbind(
    unsupported("sqlite", unsupported_verbs),
    unsupported("duckdb", unsupported_verbs),
    data.frame(
      family = "arrow", generic = "slice_sample", direction = "B",
      fragment = "slice_sample() with `n` when the query has joins",
      reason = paste0(
        "arrow cannot sample by `n` over a query with joins or ",
        "aggregation, which a Margin result is."
      ),
      stringsAsFactors = FALSE
    )
  )
}

# The node classes of every probe's and every source's native result, before
# any Margin verb, as a written set per family. A class not in it fails
# naming it: decide it in `dtplyr_metadata_safe_step()` or the SQL adapters.
upstream_verb_node_class_sets <- function() {
  sql <- c(
    "lazy_base_remote_query", "lazy_base_values_query",
    "lazy_multi_join_query", "lazy_rf_join_query", "lazy_select_query",
    "lazy_semi_join_query", "lazy_set_op_query", "lazy_union_query"
  )
  list(
    sqlite = sql, duckdb = sql,
    dtplyr = c(
      "dtplyr_step_call", "dtplyr_step_first", "dtplyr_step_group",
      "dtplyr_step_join", "dtplyr_step_modify", "dtplyr_step_mutate",
      "dtplyr_step_set", "dtplyr_step_subset"
    )
  )
}

# The verbs whose native duckplyr result is no longer a `duckplyr_df`, so that
# the cells they reach see a plain data frame on both sides. The family's test
# holds the set, which is how a duckplyr that starts keeping the class is
# noticed. `ungroup` is probed on an ungrouped frame, which keeps the class.
upstream_verb_plain_results <- function() {
  c(
    "group_by", "group_keys", "group_modify", "group_nest", "group_trim",
    "nest_by", "reframe", "rowwise"
  )
}

# Inputs no verb probe builds, each run through the Margin verbs as a
# probe's result is. `families` are the ones it exists for; `build` takes the
# context `local_upstream_verb_family()` returns and the source table.
upstream_verb_sources <- function() {
  list(
    copy_inline = list(
      families = c("sqlite", "duckdb"),
      build = function(context, data) {
        dbplyr::copy_inline(context$connection, data)
      }
    )
  )
}

# The cells of `upstream_verb_sources()` that exist for `family`, in the shape
# `upstream_verb_outcomes()` returns, each run through the Margin verbs
# against the same call on its collected self.
upstream_verb_source_outcomes <- function(family, env = parent.frame()) {
  context <- local_upstream_verb_family(family, env)
  data <- upstream_verb_data()
  margin_verbs <- upstream_verb_margin_verbs()
  cells <- list()
  for (source in names(upstream_verb_sources())) {
    entry <- upstream_verb_sources()[[source]]
    if (!family %in% entry$families) {
      next
    }
    lazy <- entry$build(context, data$src)
    local <- dplyr::collect(lazy)
    for (margin in names(margin_verbs)) {
      got <- upstream_verb_attempt(margin_verbs[[margin]](lazy, c("g1", "g2")))
      reference <- upstream_verb_attempt(
        margin_verbs[[margin]](local, c("g1", "g2"))
      )
      status <- if (!got$ok && inherits(got$condition, "marginplyr_error")) {
        "refused"
      } else if (!got$ok) {
        "margin-fails"
      } else if (!reference$ok) {
        "reference-fails"
      } else if (isTRUE(upstream_verb_compare(
        upstream_verb_normalise(got$value),
        upstream_verb_normalise(reference$value)
      )$values)) {
        "agree"
      } else {
        "differs"
      }
      cells[[length(cells) + 1L]] <- list(
        family = family, generic = source, direction = "A", margin = margin,
        status = status,
        message = if (!got$ok) upstream_verb_message(got) else ""
      )
    }
  }
  cells
}

# Every node class of the native result of each `table` probe `family` runs,
# and of each of its sources, before any Margin verb.
upstream_verb_family_nodes <- function(family, generics, spec,
                                       env = parent.frame()) {
  context <- local_upstream_verb_family(family, env)
  make <- context$make
  data <- upstream_verb_data()
  found <- character()
  for (generic in intersect(generics, names(spec))) {
    if (!identical(spec[[generic]]$kind, "table")) {
      next
    }
    result <- upstream_verb_attempt(upstream_verb_probe(generic, family)(
      make(data$src, "src"), make(data$oth, "oth"),
      make(data$src[c(1L, 3L), ], "same")
    ))
    if (result$ok) {
      found <- c(found, upstream_verb_node_classes(result$value))
    }
  }
  for (entry in upstream_verb_sources()) {
    if (family %in% entry$families) {
      found <- c(
        found, upstream_verb_node_classes(entry$build(context, data$src))
      )
    }
  }
  sort(unique(found))
}

# What is wrong with the node classes a family produced against its written
# set: a class the set lacks, which the message says to decide, and a class the
# set holds that nothing produced.
upstream_verb_node_problems <- function(found, written) {
  c(
    vapply(setdiff(found, written), function(class) {
      sprintf(
        paste0(
          "`%s` is a node class no written set holds. Decide it in ",
          "`dtplyr_metadata_safe_step()` or the SQL adapters, then add it to ",
          "`upstream_verb_node_class_sets()`."
        ),
        class
      )
    }, character(1), USE.NAMES = FALSE),
    vapply(setdiff(written, found), function(class) {
      sprintf(
        paste0(
          "`%s` is in the written node classes and no probe or source ",
          "produced it."
        ),
        class
      )
    }, character(1), USE.NAMES = FALSE)
  )
}

# Whether a ledger row applies to a cell: the family, the generic (`*` is every
# one) and the direction are equal, and the cell's Margin verb is among the
# row's (`*` is every one).
upstream_verb_row_applies <- function(row, cell) {
  margins <- if (is.null(row$margins)) "*" else row$margins
  identical(row$family, cell$family) &&
    (identical(row$generic, "*") || identical(row$generic, cell$generic)) &&
    identical(row$direction, cell$direction) &&
    (identical(margins, "*") ||
       (!is.na(cell$margin) &&
          cell$margin %in% strsplit(margins, ",", fixed = TRUE)[[1]]))
}

# The rows of a ledger table that apply to `cell`.
upstream_verb_rows_for <- function(table, cell) {
  keep <- vapply(seq_len(nrow(table)), function(i) {
    upstream_verb_row_applies(as.list(table[i, ]), cell)
  }, logical(1))
  table[keep, , drop = FALSE]
}

# What is wrong with `cells` against the ledger, one sentence per problem, and
# `character()` when nothing is. A cell must agree with its reference, be
# refused exactly as a refusal row lists, or fail natively exactly as a
# native-failure row lists, and nothing listed may have stopped happening. A
# row that applies to no cell is a failure too: it is a typo or it is stale.
upstream_verb_judge <- function(cells, refusals = upstream_verb_refusals(),
                                native = upstream_verb_native_failures(),
                                names_cells = upstream_verb_names_cells()) {
  found <- new.env(parent = emptyenv())
  found$problems <- character()
  note <- function(...) found$problems <- c(found$problems, sprintf(...))
  label <- function(cell) {
    sprintf(
      "%s `%s` in direction %s%s", cell$family, cell$generic, cell$direction,
      if (is.na(cell$margin)) "" else paste0(" under ", cell$margin)
    )
  }
  mentions <- function(text, fragment) {
    !is.null(text) && !is.na(text) && grepl(fragment, text, fixed = TRUE)
  }
  used <- list(refusals = integer(), native = integer())
  for (cell in cells) {
    native_rows <- upstream_verb_rows_for(native, cell)
    refusal_rows <- upstream_verb_rows_for(refusals, cell)
    if (nrow(native_rows) > 0L) {
      used$native <- c(used$native, rownames(native_rows))
    }
    if (nrow(refusal_rows) > 0L) {
      used$refusals <- c(used$refusals, rownames(refusal_rows))
    }
    status <- cell$status
    if (identical(status, "native-fails")) {
      listed <- nrow(native_rows) > 0L && any(vapply(
        native_rows$fragment, mentions, logical(1), text = cell$message
      ))
      if (!listed) {
        note("%s fails natively and the ledger does not list it: %s",
             label(cell), cell$message)
      } else if (identical(cell$direction, "B") && !any(vapply(
        native_rows$fragment, mentions, logical(1), text = cell$control
      ))) {
        note(
          paste0(
            "%s fails on a Margin result, and its control over a native ",
            "aggregation does not fail with the listed fragment."
          ),
          label(cell)
        )
      }
      next
    }
    if (nrow(native_rows) > 0L) {
      note("%s is listed as a native failure and now returns.", label(cell))
    }
    if (identical(status, "refused")) {
      listed <- nrow(refusal_rows) > 0L && any(vapply(
        refusal_rows$fragment, mentions, logical(1), text = cell$message
      ))
      if (!listed) {
        note("%s is refused and the ledger does not list it: %s",
             label(cell), cell$message)
      }
      next
    }
    if (nrow(refusal_rows) > 0L) {
      note("%s is listed as a refusal and no longer refuses (%s).",
           label(cell), status)
      next
    }
    if (identical(status, "agree")) {
      next
    }
    if (identical(status, "differs")) {
      held <- names_cells$family == cell$family &
        names_cells$generic == cell$generic &
        names_cells$direction == cell$direction
      if (any(held) && isTRUE(cell$names_agree)) {
        next
      }
      note("%s differs from its reference%s.", label(cell),
           if (any(held)) " in its column names" else "")
      next
    }
    note("%s could not be compared (%s): %s", label(cell), status, cell$message)
  }
  # A row that applied to nothing.
  unused <- function(table, kind, seen) {
    stale <- setdiff(rownames(table), seen)
    vapply(stale, function(i) {
      sprintf(
        "A %s row for %s `%s` in direction %s applies to no cell.",
        kind, table[i, "family"], table[i, "generic"], table[i, "direction"]
      )
    }, character(1), USE.NAMES = FALSE)
  }
  families <- unique(vapply(cells, function(cell) cell$family, character(1)))
  mine <- function(table) table[table$family %in% families, , drop = FALSE]
  c(
    found$problems,
    unused(mine(refusals), "refusal", used$refusals),
    unused(mine(native), "native-failure", used$native)
  )
}

# The text of every problem `upstream_verb_unlisted_message()` or the judge
# reports, so that a test states its failure through one expectation.
upstream_verb_report <- function(problems) {
  if (length(problems) == 0L) {
    return(character())
  }
  paste0("\n- ", problems)
}

# What the judge says about `cells` once the ledger is edited in the four ways
# that must each make it fail: a refusal row removed, a native-failure row
# removed, a refusal row added for a call that returns, and a native-failure
# row added for one. An element is `NULL` where the family has no row of that
# kind to remove.
upstream_verb_ledger_edits <- function(cells, family) {
  refusals <- upstream_verb_refusals()
  native <- upstream_verb_native_failures()
  returns <- data.frame(
    family = family, generic = "filter", direction = "A", margins = "*",
    fragment = "made up", reason = "made up", stringsAsFactors = FALSE
  )
  first <- function(table) which(table$family == family)[1]
  list(
    refusal_removed = if (!is.na(first(refusals))) {
      upstream_verb_judge(cells, refusals = refusals[-first(refusals), ])
    },
    native_removed = if (!is.na(first(native))) {
      upstream_verb_judge(cells, native = native[-first(native), ])
    },
    refusal_added = upstream_verb_judge(
      cells, refusals = rbind(refusals, returns)
    ),
    native_added = upstream_verb_judge(
      cells, native = rbind(native, returns[names(native)])
    )
  )
}
