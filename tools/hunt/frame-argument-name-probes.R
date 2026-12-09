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
# is the same on both builds. A probe returns the result's names, with a named
# output's inner names after them, and its columns with the rows ordered by `g`
# and `h`, so a case agrees with native when its two probes are `identical()`.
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
    result_shape(result, names(dots))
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
