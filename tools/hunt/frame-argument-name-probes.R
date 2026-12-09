# Probes for `regression-sweep.R`: an unnamed argument of a frame
# constructor, nested in a summary of a local input (#1972). The constructors
# are `tibble::tibble()`, `dplyr::tibble()`, `tibble()`, `dplyr::data_frame()`
# and `data.frame()`, crossed with inner forms of a vector, a matrix, an array,
# a list, a date-time and a frame, unnamed and named in the summary, and the
# input's class. `data.frame()` is also called with `check.names`,
# `stringsAsFactors` and `fix.empty.names`, the last also spelled other than as
# a literal, and `tibble::tibble()` with `.name_repair`.
#
# Each case is two probes: a `margins` probe, `summarize_with_margins()` with
# `grouping_set(h)` within `g`, the grouped input's own group and `.by = g`
# otherwise, and a `native` probe, plain dplyr's `summarise(.by = c(g, h))` of
# the same expression, the reference the `margins` probe is read against; it
# is the same on both builds.
suppressMessages(library(dplyr))
Sys.setenv(DUCKPLYR_FALLBACK_COLLECT = "0")
options(
  duckdb.home = file.path(tempdir(), "duckplyr-home"),
  duckdb.allow_extensions = FALSE
)

df <- data.frame(
  g = c(1, 1, 1, 2, 2, 2), h = c("a", "a", "b", "b", "b", "a"),
  v = 1:6, w = c(2, 1, 4, 3, 6, 7)
)
range_frame <- function(x) data.frame(lo = min(x[[1L]]), hi = max(x[[1L]]))
fe_true <- TRUE
fe_false <- FALSE
..marginplyr_frame_argument_3 <- 5
# A class whose `as.data.frame()` method is registered outside base and gives
# two named columns.
registerS3method("as.data.frame", "marginplyr_probe_pair", function(x, ...) {
  data.frame(lo = unclass(x), hi = unclass(x) + 1)
})

inputs <- list(
  data.frame = function() df,
  tibble = function() tibble::as_tibble(df),
  grouped = function() dplyr::group_by(df, g),
  data.table = function() data.table::as.data.table(df),
  duckplyr = function() duckplyr::as_duckdb_tibble(df)
)
constructors <- list(
  tibble_tibble = quote(tibble::tibble), dplyr_tibble = quote(dplyr::tibble),
  tibble = quote(tibble), dplyr_data_frame = quote(dplyr::data_frame),
  data.frame = quote(data.frame)
)
inner <- list(
  c_across = quote(sum(dplyr::c_across(c(v, w)))),
  if_any = quote(any(dplyr::if_any(c(v, w), ~ .x > 3))),
  if_all = quote(any(dplyr::if_all(c(v, w), ~ .x > 3))),
  across_ncol = quote(ncol(dplyr::across(v, sum))),
  pick_nrow = quote(nrow(dplyr::pick(v, w))),
  pick_frame = quote(range_frame(dplyr::pick(v))),
  c_across_frame = quote(range_frame(dplyr::c_across(v))),
  cbind_two = quote(cbind(sum(dplyr::c_across(v)), 1)),
  cbind_one = quote(cbind(sum(dplyr::c_across(v)))),
  cbind_named = quote(cbind(a = sum(dplyr::c_across(v)))),
  array = quote(array(sum(dplyr::c_across(v)), c(1, 1, 1))),
  matrix = quote(matrix(sum(dplyr::c_across(v)), 1, 2)),
  transpose = quote(t(sum(dplyr::c_across(v)))),
  asis = quote(I(sum(dplyr::c_across(v)))),
  list = quote(list(sum(dplyr::c_across(v)))),
  asis_list = quote(I(list(sum(dplyr::c_across(v))))),
  identity = quote(identity(sum(dplyr::c_across(v)))),
  numeric = quote(as.numeric(sum(dplyr::c_across(v)))),
  plus = quote(sum(dplyr::c_across(v)) + 1),
  factor = quote(factor(sum(dplyr::c_across(v)))),
  posixlt = quote(as.POSIXlt(
    sum(dplyr::c_across(v)), origin = "1970-01-01", tz = "UTC"
  )),
  date = quote(as.Date(sum(dplyr::c_across(v)))),
  date_subclass = quote(structure(
    sum(dplyr::c_across(v)), class = c("other", "Date")
  )),
  vctr = quote(vctrs::new_vctr(sum(dplyr::c_across(v)))),
  cbind_if_any = quote(cbind(any(dplyr::if_any(c(v, w), ~ .x > 3)))),
  cbind_across = quote(cbind(ncol(dplyr::across(v, sum)))),
  plain = quote(sum(v))
)

shapes <- list()
for (constructor in names(constructors)) {
  head <- constructors[[constructor]]
  for (form in names(inner)) {
    shapes[[paste(constructor, form, sep = ":")]] <-
      rlang::call2(head, inner[[form]])
  }
  shapes[[paste(constructor, "two", sep = ":")]] <- rlang::call2(
    head, quote(sum(dplyr::c_across(v))), quote(sum(dplyr::c_across(w)))
  )
  shapes[[paste(constructor, "mixed", sep = ":")]] <- rlang::call2(
    head, s = quote(sum(v)), quote(sum(dplyr::c_across(w)))
  )
}
check_names <- c("c_across", "cbind_two", "cbind_one", "asis", "list",
                 "posixlt")
for (form in check_names) {
  shapes[[paste("data.frame_check_names", form, sep = ":")]] <-
    rlang::call2(quote(data.frame), inner[[form]], check.names = FALSE)
}
shapes <- c(shapes, list(
  "data.frame:factors_paste" = quote(data.frame(
    paste(sum(dplyr::c_across(v))), stringsAsFactors = TRUE
  )),
  "data.frame:factors_character" = quote(data.frame(
    as.character(sum(dplyr::c_across(v))), stringsAsFactors = TRUE
  )),
  "data.frame:fix_empty" = quote(data.frame(
    sum(dplyr::c_across(v)), fix.empty.names = FALSE
  )),
  "data.frame:fix_empty_check_names" = quote(data.frame(
    sum(dplyr::c_across(v)), fix.empty.names = FALSE, check.names = FALSE
  )),
  "data.frame:fix_empty_T" = bquote(data.frame(
    sum(dplyr::c_across(v)), fix.empty.names = .(as.name("T"))
  )),
  "data.frame:fix_empty_variable_true" = quote(data.frame(
    sum(dplyr::c_across(v)), fix.empty.names = fe_true
  )),
  "data.frame:fix_empty_variable_false" = quote(data.frame(
    sum(dplyr::c_across(v)), fix.empty.names = fe_false
  )),
  "data.frame:fix_empty_negated" = quote(data.frame(
    sum(dplyr::c_across(v)), fix.empty.names = !fe_false
  )),
  "data.frame:fix_empty_one" = quote(data.frame(
    sum(dplyr::c_across(v)), fix.empty.names = 1
  )),
  "data.frame:fix_empty_na" = quote(data.frame(
    sum(dplyr::c_across(v)), fix.empty.names = NA
  )),
  "data.frame:fix_empty_two_T" = bquote(data.frame(
    sum(dplyr::c_across(v)), sum(dplyr::c_across(w)),
    fix.empty.names = .(as.name("T"))
  )),
  "data.frame:fix_empty_two_variable_false" = quote(data.frame(
    sum(dplyr::c_across(v)), sum(dplyr::c_across(w)),
    fix.empty.names = fe_false
  )),
  "data.frame:fix_empty_matrix_T" = bquote(data.frame(
    cbind(sum(dplyr::c_across(v)), 1), fix.empty.names = .(as.name("T"))
  )),
  "tibble_tibble:universal" = quote(tibble::tibble(
    sum(dplyr::c_across(v)), .name_repair = "universal"
  )),
  "tibble_tibble:minimal" = quote(tibble::tibble(
    sum(dplyr::c_across(v)), .name_repair = "minimal"
  )),
  "tibble_tibble:duplicate" = quote(tibble::tibble(
    sum(dplyr::c_across(v)), `sum(dplyr::c_across(v))` = 1,
    .name_repair = "unique"
  )),
  "data.frame:ftable" = quote(data.frame(
    ftable(table(sum(dplyr::c_across(v))))
  )),
  "data.frame:registered_pair" = quote(data.frame(
    structure(sum(dplyr::c_across(v)), class = "marginplyr_probe_pair")
  )),
  "data.frame:three_alike" = quote(data.frame(
    sum(dplyr::c_across(v)), sum(dplyr::c_across(v)), sum(dplyr::c_across(v))
  )),
  "data.frame:frame_beside_T" = bquote(data.frame(
    data.frame(a = 1), sum(dplyr::c_across(v)),
    fix.empty.names = .(as.name("T"))
  )),
  "data.frame:internal_name" = quote(data.frame(
    ..marginplyr_key_1 = sum(v), sum(dplyr::c_across(w))
  )),
  "data.frame:fresh_beside_row_names" = quote(data.frame(
    sum(dplyr::c_across(v)), ..marginplyr_frame_argument_3, row.names = NULL
  )),
  "data.frame:long_sibling" = rlang::call2(
    quote(data.frame), quote(sum(dplyr::c_across(v))),
    rlang::call2(quote(nchar), strrep("x", 10001L))
  ),
  "data.frame:brace" = quote(data.frame({
    sum(dplyr::c_across(v))
  })),
  "data.frame:I_sibling" = quote(data.frame(
    sum(dplyr::c_across(v)), I(sum(w))
  ))
))

# A result's names, with the named output's inner names after them, and its
# columns with the rows ordered by `g` and `h`, a frame column as its columns
# unnamed and without row names.
result_shape <- function(result, output) {
  inner_names <- if (nzchar(output)) paste0("$", names(result[[output]]))
  rows <- as.data.frame(dplyr::ungroup(dplyr::collect(result)))
  rows <- rows[order(rows$g, rows$h), , drop = FALSE]
  values <- lapply(rows, function(column) {
    if (!is.data.frame(column)) {
      return(column)
    }
    unname(lapply(as.list(column), function(part) {
      kept <- attributes(part)
      kept$row.names <- NULL
      attributes(part) <- kept
      part
    }))
  })
  list(names = c(names(result), inner_names), values = unname(values))
}

# A probe evaluates its arguments when it runs, after the loops have moved on,
# so it holds its own forced copies.
probe_of <- function(input, dots, native) {
  force(input)
  force(dots)
  force(native)
  function() {
    data <- input()
    result <- if (native) {
      rlang::inject(summarise(ungroup(data), !!!dots, .by = !!quote(c(g, h))))
    } else if (inherits(data, "grouped_df")) {
      rlang::inject(summarize_with_margins(
        data, !!!dots, .grouping = !!quote(grouping_set(h))
      ))
    } else {
      rlang::inject(summarize_with_margins(
        data, !!!dots, .by = !!quote(g),
        .grouping = !!quote(grouping_set(h))
      ))
    }
    result_shape(result, utils::tail(names(dots), 1L))
  }
}

probes <- list()
for (input in names(inputs)) {
  for (shape in names(shapes)) {
    for (output in c("", "out")) {
      dots <- rlang::set_names(list(shapes[[shape]]), output)
      case <- paste(input, shape, if (nzchar(output)) "named" else "unnamed",
                    sep = ":")
      probes[[paste("margins", case, sep = ":")]] <-
        probe_of(inputs[[input]], dots, native = FALSE)
      probes[[paste("native", case, sep = ":")]] <-
        probe_of(inputs[[input]], dots, native = TRUE)
    }
  }
}

# What a `data.frame()` call does besides naming, read against native the same
# way: the order the first group evaluates its arguments and
# `fix.empty.names` in, and the message of an error or warning one of them
# raises, the warning's from its `Caused by` line, since dplyr's first line
# names the verb.
events <- new.env()
note <- function(label, value) {
  events$seen <- c(events$seen, label)
  value
}
behaviours <- list(
  order = quote(data.frame(
    note("argument", sum(dplyr::c_across(v))), note("later", 1),
    fix.empty.names = note("option", TRUE)
  )),
  error_argument = quote(data.frame(sum(dplyr::c_across(v)) + stop("boom"))),
  error_option = quote(data.frame(
    sum(dplyr::c_across(v)), fix.empty.names = stop("option")
  )),
  error_both = quote(data.frame(
    sum(dplyr::c_across(v)), stop("later"), fix.empty.names = stop("option")
  )),
  error_option_type = quote(data.frame(
    sum(dplyr::c_across(v)), fix.empty.names = "a"
  )),
  warning_argument = quote(data.frame(sum(dplyr::c_across(v)) + {
    warning("boom")
    0
  }))
)
behaviour_of <- function(input, dots, native) {
  run <- probe_of(input, dots, native)
  function() {
    events$seen <- character()
    cnd <- tryCatch(
      withCallingHandlers(run(), warning = function(cnd) stop(cnd)),
      error = identity
    )
    message <- if (inherits(cnd, "condition")) {
      sub("^.*?\nCaused by", "Caused by", rlang::cnd_message(cnd))
    }
    list(events = utils::head(events$seen, 3L), message = message)
  }
}
for (input in names(inputs)) {
  for (shape in names(behaviours)) {
    for (output in c("", "out")) {
      dots <- rlang::set_names(list(behaviours[[shape]]), output)
      case <- paste(input, "behaviour", shape,
                    if (nzchar(output)) "named" else "unnamed", sep = ":")
      probes[[paste("margins", case, sep = ":")]] <-
        behaviour_of(inputs[[input]], dots, native = FALSE)
      probes[[paste("native", case, sep = ":")]] <-
        behaviour_of(inputs[[input]], dots, native = TRUE)
    }
  }
}

# Arguments reading, at evaluation or as a symbol, a name a rewritten
# argument's spelling gives: an input column of that name, and an earlier
# summary's output.
label <- "sum(dplyr::c_across(v))"
label_df <- df
label_df[[label]] <- -df$v * 10
label_inputs <- list(
  data.frame = function() label_df,
  tibble = function() tibble::as_tibble(label_df),
  grouped = function() dplyr::group_by(label_df, g),
  data.table = function() data.table::as.data.table(label_df)
)
reads <- list(
  pick = rlang::exprs(data.frame(
    sum(dplyr::c_across(v)), n = sum(dplyr::pick(dplyr::all_of(label))[[1L]])
  )),
  pick_everything = rlang::exprs(data.frame(
    sum(dplyr::c_across(v)), n = sum(dplyr::pick(dplyr::everything())[[label]])
  )),
  get_earlier = rlang::exprs(
    `sum(dplyr::c_across(v))` = 100,
    data.frame(sum(dplyr::c_across(v)), n = get(label))
  ),
  sibling_symbol = rlang::exprs(data.frame(
    sum(dplyr::c_across(v)), sum(`sum(dplyr::c_across(v))`)
  )),
  nested_symbol = rlang::exprs(data.frame(
    sum(dplyr::c_across(v)), sum(dplyr::c_across(`sum(dplyr::c_across(v))`))
  ))
)
for (input in names(label_inputs)) {
  for (shape in names(reads)) {
    for (output in c("", "out")) {
      dots <- reads[[shape]]
      names(dots)[[length(dots)]] <- output
      case <- paste(input, "reads", shape,
                    if (nzchar(output)) "named" else "unnamed", sep = ":")
      probes[[paste("margins", case, sep = ":")]] <-
        probe_of(label_inputs[[input]], dots, native = FALSE)
      probes[[paste("native", case, sep = ":")]] <-
        probe_of(label_inputs[[input]], dots, native = TRUE)
    }
  }
}
