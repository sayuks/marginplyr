# The Margin label a caller wrote, as the shape the rest of the operation
# reads: `NULL`, an unnamed character scalar, or a named list of per-dimension
# plain character scalars or `NULL`. A named character vector is converted
# to that list here, so the named spellings are one downstream (ADR 0012).
normalize_margin_label <- function(.margin_label) {
  if (is.null(.margin_label)) {
    return(NULL)
  }
  # An unnamed list is not the list form: its elements name no dimension, and
  # a caller who meant one label wrote the scalar. Bare, because a one-row
  # data frame is otherwise a named list whose columns pass as labels.
  is_label_list <- rlang::is_bare_list(.margin_label) &&
    !is.null(names(.margin_label))
  if (!is_label_list &&
        (!is.character(.margin_label) ||
           rlang::is_character(.margin_label, n = 0L))) {
    if (is.atomic(.margin_label) && length(.margin_label) > 0L &&
          all(is.na(.margin_label))) {
      abort_marginplyr(c(
        paste0(
          "{.arg .margin_label} must be {.code NULL}, an unnamed character ",
          "scalar, or a named character vector or list."
        ),
        i = paste0(
          "Use {.code NA_character_} or {.code NULL} for a typed-missing ",
          "label."
        )
      ))
    }
    abort_marginplyr(paste0(
      "{.arg .margin_label} must be {.code NULL}, an unnamed character ",
      "scalar, or a named character vector or list."
    ))
  }
  label_names <- names(unclass(.margin_label))
  if (!is_label_list) {
    attributes(.margin_label) <- NULL
  }
  if (is.null(label_names)) {
    if (length(.margin_label) != 1L) {
      abort_marginplyr(paste0(
        "An unnamed {.arg .margin_label} must be a character vector of ",
        "length 1."
      ))
    }
    return(.margin_label)
  }
  if (anyNA(label_names)) {
    abort_marginplyr("{.arg .margin_label} names must not be missing.")
  }
  if (!all(nzchar(label_names))) {
    abort_marginplyr("{.arg .margin_label} names must not be empty.")
  }
  if (anyDuplicated(label_names)) {
    abort_marginplyr("{.arg .margin_label} names must not be duplicated.")
  }
  if (is_label_list) {
    validate_margin_label_elements(.margin_label)
    return(lapply(.margin_label, function(label) {
      attributes(label) <- NULL
      label
    }))
  }
  stats::setNames(as.list(.margin_label), label_names)
}

# Each element of a named-list `.margin_label` is one dimension's label, so it
# is what an unnamed scalar may be, plus the `NULL` the list exists to carry.
validate_margin_label_elements <- function(.margin_label) {
  bad <- vapply(
    .margin_label,
    function(label) {
      !is.null(label) && !rlang::is_character(label, n = 1L)
    },
    logical(1)
  )
  if (!any(bad)) {
    return(invisible(NULL))
  }
  # Read only from the cli template below, which codetools cannot see.
  # nolint start: object_usage_linter.
  bad_names <- names(.margin_label)[bad]
  # nolint end
  abort_marginplyr(c(
    paste0(
      "{.arg .margin_label} list elements must each be {.code NULL} or a ",
      "character scalar:"
    ),
    i = "{.var {bad_names}}."
  ))
}

resolve_margin_labels <- function(.margin_label, dimensions) {
  stopifnot(is.character(dimensions))

  if (is.null(.margin_label)) {
    return(stats::setNames(rep(list(NULL), length(dimensions)), dimensions))
  }
  if (is.null(names(.margin_label))) {
    return(stats::setNames(
      rep(as.list(.margin_label), length(dimensions)),
      dimensions
    ))
  }

  labels <- as.list(.margin_label[match(dimensions, names(.margin_label))])
  stats::setNames(labels, dimensions)
}

# `fixed` is the plan's `fixed_keys()` record.
validate_margin_label_names <- function(.margin_label, dimensions, fixed) {
  if (is.null(.margin_label) || is.null(names(.margin_label))) {
    return(invisible(NULL))
  }

  label_names <- names(.margin_label)
  # Each refusal below names whichever names it is refusing, and each carries
  # them in an `i` bullet rather than in its main line, per
  # ADR 0023's condition 2: how many of them arrive is the caller's decision.
  fixed_names <- intersect(label_names, fixed$columns)
  if (length(fixed_names) > 0L) {
    if (fixed$from_groups) {
      abort_marginplyr(c(
        paste0(
          "{.arg .margin_label} must not name fixed grouping ",
          "{cli::qty(length(fixed_names))}column{?s} of {.arg .data}:"
        ),
        i = "{.var {fixed_names}}."
      ))
    }
    abort_marginplyr(c(
      paste0(
        "{.arg .margin_label} must not name fixed {.arg .by} ",
        "{cli::qty(length(fixed_names))}column{?s}:"
      ),
      i = "{.var {fixed_names}}."
    ))
  }
  unknown_names <- setdiff(label_names, dimensions)
  if (length(unknown_names) > 0L) {
    abort_marginplyr(c(
      paste0(
        "{.arg .margin_label} has unknown dimension ",
        "{cli::qty(length(unknown_names))}name{?s}:"
      ),
      i = "{.var {unknown_names}}."
    ))
  }
  missing_names <- setdiff(dimensions, label_names)
  if (length(missing_names) > 0L) {
    abort_marginplyr(c(
      "{.arg .margin_label} must name every Margin dimension.",
      i = "Missing {.var {missing_names}}."
    ))
  }
  invisible(NULL)
}

is_missing_margin_label <- function(label) {
  is.null(label) || is.na(label)
}

# The Margin dimensions whose label is a value rather than either spelling of a
# missing label, in the order `margin_labels` holds them.
labelled_margin_dimensions <- function(margin_labels) {
  names(Filter(
    function(label) !is_missing_margin_label(label), margin_labels
  ))
}

# One column's Margin label, and `NULL` for a column that has none.
# `factor_info` names the factor columns crossing the branch union while
# `margin_labels` is keyed to the Margin dimensions alone, so every read that
# iterates the former reaches a name the latter does not hold (#415), where
# `[[` raises a subscript error rather than answering that it is unlabelled.
margin_label_of <- function(margin_labels, col) {
  if (!col %in% names(margin_labels)) {
    return(NULL)
  }
  margin_labels[[col]]
}

# Whether a one-row omitted prototype has only missing components. Packed
# rows recurse through their columns; arrays test data components because a
# class equality proxy may recurse or expose non-missing dimension labels.
margin_prototype_is_missing <- function(x) {
  if (is.data.frame(x)) {
    return(all(vapply(x, margin_prototype_is_missing, logical(1))))
  }
  if (is.array(x) && is.list(x)) {
    # List cells use NULL missingness without an array class's equality proxy.
    return(all(vapply(x, is.null, logical(1))))
  }
  if (is.array(x) || is.factor(x)) {
    return(all(is.na(x)))
  }
  vctrs::vec_detect_missing(x)[[1L]]
}

validate_margin_label <- function(.data,
                                  dimensions,
                                  omitted,
                                  backend,
                                  fixed,
                                  .margin_label,
                                  margin_labels,
                                  .check_margin_label,
                                  column_info,
                                  on_observed_collision) {
  stopifnot(is.function(on_observed_collision))
  validate_margin_label_names(
    .margin_label,
    dimensions = dimensions,
    fixed = fixed
  )

  if (length(dimensions) == 0L) {
    return(invisible(NULL))
  }

  geometries <- column_info$geometries
  labelled_geometries <- geometries[!vapply(
    margin_labels[geometries], is_missing_margin_label, logical(1)
  )]

  if (backend$kind %in% c("local", "dtplyr")) {
    missing_dimensions <- omitted[vapply(
      margin_labels[omitted], is_missing_margin_label, logical(1)
    )]
    unsupported <- missing_dimensions[!vapply(
      column_info$prototypes[missing_dimensions],
      margin_prototype_is_missing,
      logical(1)
    )]
    if (length(unsupported) > 0L) {
      unsupported_geometries <- intersect(unsupported, geometries)
      if (length(labelled_geometries) > 0L) {
        others <- setdiff(unsupported, unsupported_geometries)
        omitted_geometries <- intersect(geometries, omitted)
        held_geometries <- setdiff(labelled_geometries, omitted)
        if (length(others) > 0L && length(omitted_geometries) > 0L &&
              length(held_geometries) > 0L) {
          abort_marginplyr(c(
            "{.arg .margin_label} cannot be represented for:",
            i = paste0(
              "{.var {union(others, ",
              "union(labelled_geometries, omitted_geometries))}}."
            ),
            i = paste0(
              "A grouping set omits {.var {omitted_geometries}}: for each, ",
              "group by its text in a new column, for example from ",
              "{.code sf::st_as_text()}, or remove it from {.arg .grouping}."
            ),
            i = paste0(
              "Every grouping set holds {.var {held_geometries}}: give such ",
              "a column a typed-missing label, {.code NULL} or ",
              "{.code NA_character_}, or move it to {.arg .by}, or to the ",
              "groups of a grouped {.arg .data}."
            ),
            i = paste0(
              "Give {.var {others}} a supported non-missing label, or ",
              "change the grouping."
            )
          ))
        }
        if (length(others) > 0L && length(omitted_geometries) > 0L) {
          abort_marginplyr(c(
            "{.arg .margin_label} cannot be represented for:",
            i = paste0(
              "{.var {union(others, ",
              "union(labelled_geometries, omitted_geometries))}}."
            ),
            i = paste0(
              "A grouping set omits {.var {omitted_geometries}}: for each, ",
              "group by its text in a new column, for example from ",
              "{.code sf::st_as_text()}, or remove it from {.arg .grouping}."
            ),
            i = paste0(
              "Give {.var {others}} a supported non-missing label, or ",
              "change the grouping."
            )
          ))
        }
        if (length(others) > 0L) {
          abort_marginplyr(c(
            "{.arg .margin_label} cannot be represented for:",
            i = "{.var {union(others, held_geometries)}}.",
            i = paste0(
              "Every grouping set holds {.var {held_geometries}}: give such ",
              "a column a typed-missing label, {.code NULL} or ",
              "{.code NA_character_}, or move it to {.arg .by}, or to the ",
              "groups of a grouped {.arg .data}."
            ),
            i = paste0(
              "Give {.var {others}} a supported non-missing label, or ",
              "change the grouping."
            )
          ))
        }
        unsupported <- others
      } else if (length(unsupported_geometries) > 0L) {
        # A geometry takes no non-missing label either, so only the other
        # columns' remedy offers one. A new column, because sf refuses text
        # in place of its active geometry.
        others <- setdiff(unsupported, unsupported_geometries)
        if (length(others) > 0L) {
          abort_marginplyr(c(
            "A typed-missing {.arg .margin_label} cannot be represented for:",
            i = "{.var {unsupported}}.",
            i = paste0(
              "A grouping set omits {.var {unsupported_geometries}}: for ",
              "each, group by its text in a new column, for example from ",
              "{.code sf::st_as_text()}, or remove it from {.arg .grouping}."
            ),
            i = paste0(
              "Give {.var {others}} a supported non-missing label, or ",
              "change the grouping."
            )
          ))
        }
        abort_marginplyr(c(
          "A typed-missing {.arg .margin_label} cannot be represented for:",
          i = "{.var {unsupported_geometries}}.",
          i = paste0(
            "A grouping set omits {.var {unsupported_geometries}}: for ",
            "each, group by its text in a new column, for example from ",
            "{.code sf::st_as_text()}, or remove it from {.arg .grouping}."
          )
        ))
      }
      if (length(unsupported) > 0L) {
        abort_marginplyr(c(
          "A typed-missing {.arg .margin_label} cannot be represented for:",
          i = "{.var {unsupported}}.",
          i = "Choose a supported non-missing label or change the grouping."
        ))
      }
    }
  }

  packed <- column_info$packed
  labelled_packed <- packed[!vapply(
    margin_labels[packed], is_missing_margin_label, logical(1)
  )]
  if (length(labelled_packed) > 0L) {
    abort_marginplyr(c(
      paste0(
        "A non-missing {.arg .margin_label} cannot label packed ",
        "Margin dimensions:"
      ),
      i = "{.var {labelled_packed}}.",
      i = paste0(
        "Use {.code NULL} or {.code NA_character_} for a typed-missing ",
        "label, or unpack the dimension into separate columns."
      )
    ))
  }

  arrays <- column_info$arrays
  labelled_arrays <- arrays[!vapply(
    margin_labels[arrays], is_missing_margin_label, logical(1)
  )]
  if (length(labelled_arrays) > 0L) {
    abort_marginplyr(c(
      paste0(
        "A non-missing {.arg .margin_label} cannot label matrix or array ",
        "Margin dimensions:"
      ),
      i = "{.var {labelled_arrays}}.",
      i = paste0(
        "A non-missing scalar label cannot represent a matrix or array key. ",
        "Use {.code NULL} or {.code NA_character_} for a typed-missing ",
        "label, or split the key into separate columns."
      )
    ))
  }

  lists <- column_info$lists
  labelled_lists <- lists[!vapply(
    margin_labels[lists], is_missing_margin_label, logical(1)
  )]
  if (length(labelled_lists) > 0L) {
    abort_marginplyr(c(
      paste0(
        "A non-missing {.arg .margin_label} cannot label list-column ",
        "Margin dimensions:"
      ),
      i = "{.var {labelled_lists}}.",
      i = paste0(
        "A non-missing scalar label cannot represent a list key. ",
        "Use {.code NULL} or {.code NA_character_} for a typed-missing ",
        "label, or split the key into separate columns."
      )
    ))
  }

  if (length(labelled_geometries) > 0L) {
    omitted_geometries <- intersect(geometries, omitted)
    held_geometries <- setdiff(labelled_geometries, omitted)
    if (length(omitted_geometries) > 0L && length(held_geometries) > 0L) {
      abort_marginplyr(c(
        paste0(
          "{.arg .margin_label} cannot label geometry ",
          "Margin dimensions:"
        ),
        i = "{.var {union(labelled_geometries, omitted_geometries)}}.",
        i = paste0(
          "A grouping set omits {.var {omitted_geometries}}: for each, group ",
          "by its text in a new column, for example from ",
          "{.code sf::st_as_text()}, or remove it from {.arg .grouping}."
        ),
        i = paste0(
          "Every grouping set holds {.var {held_geometries}}: give such a ",
          "column a typed-missing label, {.code NULL} or ",
          "{.code NA_character_}, or move it to {.arg .by}, or to the groups ",
          "of a grouped {.arg .data}."
        )
      ))
    }
    if (length(omitted_geometries) > 0L) {
      abort_marginplyr(c(
        paste0(
          "{.arg .margin_label} cannot label geometry ",
          "Margin dimensions:"
        ),
        i = "{.var {omitted_geometries}}.",
        i = paste0(
          "A grouping set omits {.var {omitted_geometries}}: for each, group ",
          "by its text in a new column, for example from ",
          "{.code sf::st_as_text()}, or remove it from {.arg .grouping}."
        )
      ))
    }
    abort_marginplyr(c(
      paste0(
        "A non-missing {.arg .margin_label} cannot label geometry ",
        "Margin dimensions:"
      ),
      i = "{.var {labelled_geometries}}.",
      i = paste0(
        "Every grouping set holds {.var {labelled_geometries}}: give such a ",
        "column a typed-missing label, {.code NULL} or ",
        "{.code NA_character_}, or move it to {.arg .by}, or to the groups ",
        "of a grouped {.arg .data}."
      )
    ))
  }

  factor_info <- column_info$factors
  na_label_cols <- names(Filter(
    function(label) !is.null(label) && is.na(label),
    margin_labels
  ))
  if (length(na_label_cols) > 0L && length(factor_info) > 0L) {
    na_level_cols <- Filter(
      function(x) {
        x$col %in% na_label_cols && x$has_na_in_level
      },
      factor_info
    )
    na_level_cols <- vapply(na_level_cols, function(x) x$col, character(1))
    if (length(na_level_cols) > 0L) {
      abort_marginplyr(c(
        paste0(
          "{.code NA_character_} is already a factor level in grouping ",
          "{cli::qty(length(na_level_cols))}column{?s}:"
        ),
        i = "{.var {na_level_cols}}.",
        # The list spelling, because a bare `NULL` is the whole of
        # `.margin_label` and so is not one dimension's answer (ADR 0012).
        i = paste0(
          "Use {.code NULL} in a named-list {.arg .margin_label} for a ",
          "typed-missing Margin label while preserving the NA level."
        )
      ))
    }
  }

  # A declared collision is read off the levels ADR 0002 already acquired, so
  # finding it sends no query and nothing had to be asked for (ADR 0020). It
  # sits above the gate for the reason the NA-level check above it does.
  check_declared_label_collision(
    margin_labels = margin_labels,
    factor_info = factor_info
  )

  if (!.check_margin_label) {
    return(invisible(NULL))
  }

  check_observed_label_collision(
    .data,
    margin_labels = margin_labels,
    factor_info = factor_info,
    on_collision = on_observed_collision
  )
}

check_declared_label_collision <- function(margin_labels,
                                           factor_info = list()) {
  stopifnot(is.character(names(margin_labels)), !anyNA(names(margin_labels)))

  if (length(factor_info) == 0L) {
    return(invisible(NULL))
  }

  declared <- vapply(
    factor_info,
    function(info) {
      label <- margin_label_of(margin_labels, info$col)
      !is_missing_margin_label(label) && label %in% info$levels
    },
    logical(1)
  )
  names(declared) <- vapply(factor_info, function(info) info$col, character(1))
  if (!any(declared)) {
    return(invisible(NULL))
  }

  abort_margin_label_collision(
    margin_labels,
    declared,
    on_collision = abort_declared_label_collision
  )
}

check_observed_label_collision <- function(data,
                                           margin_labels,
                                           factor_info = list(),
                                           on_collision =
                                             abort_observed_label_collision) {
  col_names <- names(margin_labels)
  stopifnot(is.character(col_names), !anyNA(col_names))

  factor_cols <- vapply(factor_info, function(info) info$col, character(1))
  # A factor dimension states its values in its levels, and a label equal to
  # one of them was rejected above, so reading its column could only find a
  # value the levels do not contain. A typed-missing label is not a collision
  # (ADR 0012), so neither spelling of one selects a column either.
  read_cols <- Filter(
    function(col) {
      !is_missing_margin_label(margin_labels[[col]]) && !(col %in% factor_cols)
    },
    col_names
  )
  # No column left to read is no query, rather than a query selecting nothing:
  # a lazy input is not contacted to aggregate a set of constants.
  if (length(read_cols) == 0L) {
    return(invisible(NULL))
  }
  # A lazy table with no `collect()` method -- `dbplyr::tbl_lazy()` over a
  # `dbplyr::simulate_*()` connection -- cannot be sent the read. Whether one
  # dispatches is asked of the class, which sends no query.
  if (inherits(data, "tbl_lazy") &&
        !dispatches_dplyr_generic(data, "collect")) {
    abort_marginplyr(c(
      paste0(
        "Can't check Margin labels against the grouping columns, because ",
        "this input can't execute a query."
      ),
      i = paste0(
        "A table built with {.fun dbplyr::tbl_lazy}, such as one on a ",
        "{.code dbplyr::simulate_*()} connection, has no ",
        "{.fun dplyr::collect} method."
      ),
      i = paste0(
        "Set {.code .check_margin_label = FALSE}, or use a table on a live ",
        "connection."
      )
    ))
  }

  aliases <- character()
  query <- NULL
  if (is.data.frame(data)) {
    # Read the stored columns used by branch mutation. A subclass's
    # as_tibble() can supply presentation values in their place.
    data <- vctrs::new_data_frame(unclass(data)[read_cols], n = nrow(data))
    query <- count_bare_labels(data, margin_labels)
  } else {
    if (inherits(data, "tbl_sql") &&
          inherits(dbplyr::remote_con(data), "SQLiteConnection") &&
          length(sqlite_boolean_columns(read_cols)) > 0L) {
      # Bind the input's Boolean-word columns by position before projecting or
      # aggregating them.
      aliases <- sqlite_boolean_query_aliases(data)
      data <- sqlite_boolean_input_relation(data, aliases)
    }
    selected <- sqlite_boolean_names(read_cols, aliases)
    # The count is a grand summary, which neither backend accepts over an
    # inherited ordering (#1585). Arrow cannot project away a column named
    # twice among its sort keys, so its ordering goes before the projection.
    data <- drop_unlimited_arrow_order(data)
    data <- if (inherits(data, "tbl_lazy")) {
      sql_select_columns(data, selected)
    } else {
      dplyr::select(.data = data, dplyr::all_of(selected))
    }
    data <- drop_unlimited_sql_order(data)
  }
  # A lazy SQL or Arrow count is named apart from the columns, because an output
  # that carries a column's name is bound ahead of a later count whose call
  # head or `.data` pronoun that name matches.
  outputs <- if (is.data.frame(data) || inherits(data, "dtplyr_step")) {
    NULL
  } else {
    new_margin_internal_names(
      length(read_cols),
      used_names = c(read_cols, names(margin_labels)),
      prefix = "..marginplyr_label_count_"
    )
  }
  query <- query %||% margin_safe_column_reads(
    data, read_cols, function(source, safe_name) {
      checks <- lapply(
        read_cols,
        function(col) {
          margin_label <- margin_labels[[col]]
          # SQL translation resolves `.env` as a pronoun even via `.data`;
          # dtplyr needs the pronoun to read `T` and `F` as columns.
          column <- if (inherits(source, "tbl_sql") && col == ".env") {
            dbplyr::ident(col)
          } else {
            rlang::data_sym(sqlite_boolean_names(safe_name(col), aliases))
          }
          is_dtplyr <- inherits(source, "dtplyr_step")
          conversion <- if (is.data.frame(source) || is_dtplyr) {
            rlang::call2(
              marginplyr_private_call("margin_display_character"), column
            )
          } else {
            rlang::expr(as.character(!!column))
          }
          if (is_dtplyr) {
            # Bind generated lookups while leaving upstream expressions alone.
            matches <- deferred_export_call(
              "base", "==", conversion, margin_label
            )
            return(deferred_export_call("base", "sum", matches, na.rm = TRUE))
          }
          condition <- rlang::expr(!!conversion == !!margin_label)
          rlang::expr(
            sum(
              dplyr::if_else(
                !!condition,
                1L,
                0L,
                missing = 0L
              ),
              na.rm = TRUE
            )
          )
        }
      )
      names(checks) <- outputs %||% vapply(
        read_cols, safe_name, character(1), USE.NAMES = FALSE
      )
      if (inherits(source, arrow_input_classes())) {
        arrow_splice_call(quote(dplyr::summarize), source, checks)
      } else {
        dplyr::summarize(source, !!!checks)
      }
    }
  )
  if (inherits(query, "tbl_lazy")) {
    query <- sql_mark_layers(query)
  }
  found <- with_sent_query(
    "observed_label_collision", query, dplyr::collect(query)
  )
  read_outputs <- outputs %||% read_cols
  found <- vapply(
    seq_along(read_cols),
    function(i) {
      nrow(found) > 0L && isTRUE(found[[read_outputs[[i]]]][[1L]] > 0)
    },
    logical(1)
  )
  names(found) <- read_cols

  if (!any(found)) {
    return(invisible(NULL))
  }

  abort_margin_label_collision(
    margin_labels,
    found,
    on_collision = on_collision
  )
}

# How many values of each column of the data frame `data` its label in
# `margin_labels` equals, or NULL where converting a column can signal, so that
# a summary reports which column did.
count_bare_labels <- function(data, margin_labels) {
  bare <- vapply(data, function(column) {
    is.atomic(column) && is.null(attributes(column))
  }, logical(1))
  if (all(bare)) {
    vctrs::new_data_frame(Map(function(column, label) {
      sum(as.character(column) == label, na.rm = TRUE)
    }, data, margin_labels[names(data)]), n = 1L)
  }
}

# The columns a collision was found in and the labels that collided with them,
# which is what each refusal below names. Each caller hands in the refusal that
# speaks for its own kind rather than a word naming that kind -- the shape
# `R/grouping-plan.R`'s two renaming refusals take, since a discriminator this
# function would only translate back into a call is one neither caller needs to
# compute.
abort_margin_label_collision <- function(margin_labels, found, on_collision) {
  stopifnot(is.logical(found), any(found), is.function(on_collision))

  bad_cols <- names(found)[found]
  bad_labels <- vapply(
    margin_labels[bad_cols],
    identity,
    character(1),
    USE.NAMES = FALSE
  )
  on_collision(bad_cols, bad_labels)
}

# Two arms in each refusal below, rather than one template with two
# branches inside it. ADR 0023's third amendment was written about this
# refusal and is authoritative for what the arms differ by and for why a
# branch on a count is still inside its `{?}` rule.
#
# What the shape costs is every element the arms share, written out in each:
# the bullet carrying the columns and the noun `column{?s}` inflects once per
# arm, and each remedy twice.
#
# `.check_margin_label = FALSE` is offered only where it is a remedy. It turns
# off the read, and a declared collision is not found by reading, so naming it
# here would send a caller to an argument that changes nothing.
abort_declared_label_collision <- function(bad_cols, bad_labels) {
  if (length(unique(bad_labels)) == 1L) {
    abort_marginplyr(c(
      paste0(
        "{.val {unique(bad_labels)}} is already a factor level in grouping ",
        "{cli::qty(length(bad_cols))}column{?s}:"
      ),
      i = "{.var {bad_cols}}.",
      i = "Choose another {.arg .margin_label}."
    ))
  }
  abort_marginplyr(c(
    paste0(
      "Margin labels are already factor levels in grouping ",
      "{cli::qty(length(bad_cols))}column{?s}:"
    ),
    i = "{.var {bad_cols}}.",
    i = "Choose another {.arg .margin_label}."
  ))
}

abort_observed_label_collision <- function(bad_cols, bad_labels) {
  if (length(unique(bad_labels)) == 1L) {
    abort_marginplyr(c(
      paste0(
        "{.val {unique(bad_labels)}} is already present in grouping ",
        "{cli::qty(length(bad_cols))}column{?s}:"
      ),
      i = "{.var {bad_cols}}.",
      i = "Choose another {.arg .margin_label}.",
      i = paste0(
        "Set {.code .check_margin_label = FALSE} only if you retain ",
        "{.arg .id} to distinguish source and Margin rows."
      )
    ))
  }
  abort_marginplyr(c(
    paste0(
      "Margin labels are already present in grouping ",
      "{cli::qty(length(bad_cols))}column{?s}:"
    ),
    i = "{.var {bad_cols}}.",
    i = "Choose another {.arg .margin_label}.",
    i = paste0(
      "Set {.code .check_margin_label = FALSE} only if you retain ",
      "{.arg .id} to distinguish source and Margin rows."
    )
  ))
}

# The refusal `summarize_with_margins()` hands in: its summaries can also carry
# `grouping_bit()` or `grouping_id()`, which no other verb offers.
abort_summary_label_collision <- function(bad_cols, bad_labels) {
  if (length(unique(bad_labels)) == 1L) {
    abort_marginplyr(c(
      paste0(
        "{.val {unique(bad_labels)}} is already present in grouping ",
        "{cli::qty(length(bad_cols))}column{?s}:"
      ),
      i = "{.var {bad_cols}}.",
      i = "Choose another {.arg .margin_label}.",
      i = paste0(
        "Set {.code .check_margin_label = FALSE} only if you retain ",
        "{.arg .id}, {.fun grouping_bit}, or {.fun grouping_id} to ",
        "distinguish source and Margin rows."
      )
    ))
  }
  abort_marginplyr(c(
    paste0(
      "Margin labels are already present in grouping ",
      "{cli::qty(length(bad_cols))}column{?s}:"
    ),
    i = "{.var {bad_cols}}.",
    i = "Choose another {.arg .margin_label}.",
    i = paste0(
      "Set {.code .check_margin_label = FALSE} only if you retain ",
      "{.arg .id}, {.fun grouping_bit}, or {.fun grouping_id} to distinguish ",
      "source and Margin rows."
    )
  ))
}

# Refuse generated label mutations that Arrow would evaluate by collecting.
# The caller supplies named expressions for one prepared grouping-set branch.
# Arrow's mutate cannot bind another output after one named `.data`; the
# outputs are independent, so on Arrow that one is written last (#1916).
mutate_margin_labels <- function(.data, expressions) {
  if (inherits(.data, arrow_input_classes())) {
    expressions <- c(
      expressions[names(expressions) != ".data"],
      expressions[names(expressions) == ".data"]
    )
  }
  result <- watch_for_absorption(
    .data,
    function(cnd) abort_absorbed_margin_labels(),
    function() {
      if (inherits(.data, arrow_input_classes())) {
        arrow_splice_call(quote(dplyr::mutate), .data, expressions)
      } else if (inherits(.data, "tbl_lazy")) {
        sql_mutate_columns(.data, expressions)
      } else if (is.data.frame(.data)) {
        mutate_known_values(.data, expressions)
      } else {
        dplyr::mutate(.data, !!!expressions)
      }
    }
  )
  # As in summarize_margin_branch(), a local result catches a missed warning
  # (ADR 0025). The handler above is what prevents the read itself.
  if (inherits(.data, arrow_input_classes()) && is.data.frame(result)) {
    abort_absorbed_margin_labels()
  }
  result
}

# Run `verb(data, !!!values)` over an Arrow input. When Arrow absorbs the call
# it re-evaluates the one it recovered in its own frame, where a local name
# such as `values` is unbound or a caller's object of that name (#1917). `!!!`
# stays in the call with the list as its operand, so dplyr still splices it,
# while the call holds the values. Quasiquoting the whole call would instead
# meet a name `.data` in `values` with the verb's `.data` formal.
arrow_splice_call <- function(verb, data, values) {
  eval(rlang::call2(
    verb,
    .data = quote(data),
    call("!", call("!", call("!", values)))
  ))
}

# Generated transformations have no caller summary argument to blame.
abort_absorbed_margin_labels <- function() {
  abort_marginplyr(c(
    paste0(
      "Arrow cannot evaluate this Margin label transformation, so Arrow ",
      "would read the whole input to compute it."
    ),
    i = "Collect the Arrow input first, then call the Margin verb again.",
    i = paste0(
      "Collection changes the default of {.arg .check_margin_label} from ",
      "{.code FALSE} to {.code TRUE}; set it explicitly when ",
      "re-running this call."
    ),
    i = "Select the columns you need before collecting."
  ))
}

# Plain character displays for scalar R dimensions under a non-missing label.
margin_display_character <- function(x, preserve_factor_names = TRUE) {
  # Empty hms conversion can return logical(0); the display owns its type.
  result <- as.vector(as.character(x), mode = "character")
  # Conversion changes display values, not native branch element names.
  if (!is.factor(x) || preserve_factor_names) names(result) <- names(x)
  # `as.character()` drops the variable label evaluation gave the column. A
  # label the schema captured replaces this one afterwards; this one survives
  # where the zero-row schema has none, as after arithmetic (ADR 0042).
  label <- margin_variable_labels(list(x))
  if (length(label) > 0L) attr(result, "label") <- label[[1L]]
  result
}

# A non-missing Margin label the length of `x`, carrying the variable label
# evaluation gave `x`, for a dtplyr branch that omits `x` (ADR 0042).
margin_label_fill <- function(label, x) {
  result <- rep(label, length(x))
  evaluated <- margin_variable_labels(list(x))
  if (length(evaluated) > 0L) attr(result, "label") <- evaluated[[1L]]
  result
}

# One grouping-set branch after label conversion. The caller supplies a
# validated plan, per-dimension labels, and typed column metadata.
# `evaluated_label_columns` names the dimensions whose non-missing Margin label
# fill on a dtplyr step carries the variable label evaluation gives the omitted
# column; only expansion sets it.
label_margin_branch <- function(.data,
                                plan,
                                grouping_set,
                                margin_labels,
                                prototypes = list(),
                                factor_info = list(),
                                evaluated_label_columns = character()) {
  included <- intersect(plan$dimensions, grouping_set)
  omitted <- setdiff(plan$dimensions, grouping_set)
  # Native union casts a factor to character when another set replaces it
  # with a string. That cast drops names; a factor-only composition does not.
  factor_cast_columns <- if (nrow(plan$grouping_masks) > 1L) {
    plan$dimensions[colSums(plan$grouping_masks) > 0L]
  } else {
    character()
  }

  labelled_included <- Filter(
    function(col) !is_missing_margin_label(margin_labels[[col]]),
    included
  )
  sentinels <- margin_factor_sentinels(factor_info, margin_labels)
  # Columns whose Margin label is missing and which cross the union as
  # character anyway, because it would otherwise drop their declared NA level
  # (`encodes_missing_label_factor()`). Empty on every other backend, and the
  # set is read from the whole plan rather than from this branch so that both
  # arms below put the column in the same encoding.
  missing_label_encoded <- vapply(
    Filter(
      function(info) {
        encodes_missing_label_factor(
          info,
          margin_label_of(margin_labels, info$col)
        )
      },
      factor_info
    ),
    function(info) info$col,
    character(1)
  )
  # A column `factor_info` names that is not a dimension is one the verb
  # carries -- a fixed `.by` key, one it passes through, or one it folds into a
  # cell -- so it is in every branch rather than in the ones that include it,
  # and it is never labelled: only the encoded arm above can select it (#415,
  # #421).
  encoded_factors <- Filter(
    function(info) {
      present <- !(info$col %in% plan$dimensions) || info$col %in% included
      present &&
        (info$col %in% missing_label_encoded ||
           (info$col %in% labelled_included &&
              isTRUE(info$preserve_missing_value)))
    },
    factor_info
  )
  encoded_factor_cols <- character()
  if (length(encoded_factors) > 0L) {
    encoded_factor_cols <- vapply(
      encoded_factors,
      function(info) info$col,
      character(1)
    )
    .data <- margin_safe_column_reads(
      .data, encoded_factor_cols,
      function(source, safe_name) {
        encoded_exprs <- lapply(encoded_factors, function(info) {
          col <- info$col
          # dtplyr defers this helper lookup; bind its namespace accessor.
          rlang::call2(
            marginplyr_private_call("encode_factor_for_margin"),
            margin_column_pronoun(safe_name(col)),
            missing_sentinel = sentinels[[col]],
            preserve_missing_value = TRUE,
            preserve_element_names =
              is_missing_margin_label(margin_label_of(margin_labels, col)) ||
              !(col %in% factor_cast_columns)
          )
        })
        names(encoded_exprs) <- unname(vapply(
          encoded_factor_cols, safe_name, character(1)
        ))
        mutate_margin_labels(source, encoded_exprs)
      }
    )
  }
  labelled_as_character <- setdiff(
    labelled_included,
    encoded_factor_cols
  )
  if (length(labelled_as_character) > 0L) {
    .data <- margin_safe_column_reads(
      .data, labelled_as_character,
      function(source, safe_name) {
        safe_columns <- unname(vapply(
          labelled_as_character, safe_name, character(1)
        ))
        # `across()` resolves these names as pronouns when a source column is
        # named `.data` or `.env`; the generated lookup must name the column.
        conversions <- lapply(labelled_as_character, function(original_col) {
          col <- safe_name(original_col)
          if (is.data.frame(source) || inherits(source, "dtplyr_step")) {
            return(rlang::call2(
              marginplyr_private_call("margin_display_character"),
              margin_column_pronoun(col),
              preserve_factor_names = !(original_col %in% factor_cast_columns)
            ))
          }
          rlang::expr(as.character(!!margin_column_pronoun(col)))
        })
        names(conversions) <- safe_columns
        mutate_margin_labels(source, conversions)
      }
    )
  }
  # dtplyr renders a scalar overwrite as data.table `:=`, which recycles the
  # value and coerces it to the column's own type rather than replacing the
  # column. The omitted branch then reaches `funion()` as the ordered factor or
  # the integer it started as, holding the `NA` a character label coerced to,
  # while the included branches are character (#427). A full-size value
  # replaces the column. Every labelled dimension takes it rather than only the
  # ones that are not character already, for which it replaces the column with
  # itself.
  dtplyr_full_size_label <- inherits(.data, "dtplyr_step")
  if (length(omitted) > 0L) {
    # A summary branch can need n(), which dtplyr translates to data.table's
    # .N. Hide a fixed column of that name until the label has been assigned.
    label_reads <- unique(c(omitted, if (dtplyr_full_size_label) ".N"))
    .data <- margin_safe_column_reads(
      .data, label_reads,
      function(source, safe_name) {
        dtplyr_columns <- if (dtplyr_full_size_label) {
          margin_col_names(source)
        } else {
          character()
        }
        values <- lapply(omitted, function(col) {
          # Expansion carries the omitted dimension, so its length avoids
          # dtplyr's `n()` translation to `.N` when the input also names that
          # column. A summary branch may have removed the dimension.
          source_col <- safe_name(col)
          branch_size <- if (source_col %in% dtplyr_columns) {
            deferred_export_call(
              "base", "length", margin_column_pronoun(source_col)
            )
          } else {
            rlang::expr(dplyr::n())
          }
          label <- margin_labels[[col]]
          if (!is_missing_margin_label(label)) {
            if (dtplyr_full_size_label && col %in% evaluated_label_columns &&
                  source_col %in% dtplyr_columns) {
              # The union keeps its first branch's attributes, so a first
              # branch omitting `col` would otherwise decide its label (#1906).
              return(rlang::call2(
                marginplyr_private_call("margin_label_fill"),
                label, margin_column_pronoun(source_col)
              ))
            }
            if (dtplyr_full_size_label) {
              return(deferred_export_call("base", "rep", label, branch_size))
            }
            return(label)
          }
          if (col %in% missing_label_encoded) {
            # The typed missing this margin row carries, spelled as the
            # included branches spell one (ADR 0012).
            return(deferred_export_call(
              "base", "rep", sentinels[[col]], branch_size
            ))
          }
          value <- prototypes[[col]]
          if (dtplyr_full_size_label && is.list(value) &&
                is.null(dim(value))) {
            # dtplyr resolves a bound symbol without parsing its list value.
            # Keep it distinct from columns so it reads this prototype.
            prototype_name <- new_margin_internal_names(
              1L, dtplyr_columns, prefix = "..marginplyr_label_"
            )
            return(rlang::new_quosure(
              deferred_export_call(
                "vctrs", "vec_init", rlang::sym(prototype_name), branch_size
              ),
              env = rlang::env(
                rlang::base_env(),
                !!!rlang::set_names(list(value), prototype_name)
              )
            ))
          }
          if (is.null(value)) NA else value
        })
        names(values) <- vapply(
          omitted, safe_name, character(1), USE.NAMES = FALSE
        )
        mutate_margin_labels(source, values)
      }
    )
  }

  leading <- c(plan$by, plan$dimensions)
  if (inherits(.data, "tbl_lazy")) {
    return(sql_lead_columns(.data, leading))
  }
  columns <- margin_col_names(.data)
  ordered <- if (is.data.frame(.data)) {
    frame_columns(.data, unique(c(leading, columns)))
  }
  # dtplyr can turn a pure reorder into a projection that evaluates specials.
  ordered %||% margin_safe_column_reads(
    .data, columns,
    function(source, safe_name) {
      keys <- vapply(leading, safe_name, character(1), USE.NAMES = FALSE)
      reorder_margin_columns(source, keys)
    }
  )
}
