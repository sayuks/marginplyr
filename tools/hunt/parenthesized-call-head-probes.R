# Probes for `regression-sweep.R`: a summary whose call head the caller wrote
# parenthesized, `(base::as.integer)(2.7)` or a selection helper's
# `(dplyr::if_any)(...)` (#2024), beside the parenthesized shapes earlier
# decisions fixed (#1970, #1582, #1602, #1826), on DuckDB, SQLite, a local
# data frame, dtplyr and Arrow. The other cases are calls a read of the head or
# of the spelled names could misread or retain (#2160).
#
# `rows` is the collected Margin rows of one adapter: `rollup` is
# `rollup(g)` on the default adapter, `portable` the same call with `.id` and
# `.duplicates = "keep"`, and `by` `.by = g` alone. A `native` probe stops
# unless that call agrees with `dplyr::summarise()` on the same input at each
# grain, both returning the same rows or both failing, so an agreement shows
# as a repair or not at all.
suppressMessages(library(dplyr))

data <- data.frame(g = c("a", "a", "b"), v = c(1, 2, 4), w = c(10, 20, 40))
duck <- DBI::dbConnect(duckdb::duckdb())
lite <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
DBI::dbWriteTable(duck, "d", data)
DBI::dbWriteTable(lite, "d", data)

inputs <- list(
  duckdb = function() tbl(duck, "d"),
  sqlite = function() tbl(lite, "d"),
  local = function() data,
  dtplyr = function() dtplyr::lazy_dt(data),
  arrow = function() arrow::arrow_table(data)
)

# Each case is the summary's arguments.
`%>%` <- magrittr::`%>%`
case <- function(..., native = TRUE) {
  list(dots = rlang::quos(...), native = native)
}
cases <- list(
  as_integer = case(s = sum(v, na.rm = TRUE) + (base::as.integer)(2.7)),
  round = case(s = sum(v, na.rm = TRUE) + (base::round)(2.5)),
  max = case(s = sum(v, na.rm = TRUE) + (base::max)(1, 2)),
  trunc = case(s = sum(v, na.rm = TRUE) * (base::trunc)(-2.5)),
  internal = case(s = sum(v, na.rm = TRUE) + (base:::as.integer)(2.7)),
  doubled = case(s = sum(v, na.rm = TRUE) + ((base::as.integer))(2.7)),
  share = case(
    s = sum(v, na.rm = TRUE) + (base::as.integer)(2.7),
    sh = share_of_total(s), native = FALSE
  ),
  sum_head = case(s = (base::sum)(v, na.rm = TRUE)),
  n_head = case(s = (dplyr::n)()),
  bare_round = case(s = sum(v, na.rm = TRUE) + (round)(2.5)),
  unparenthesized = case(s = sum(v, na.rm = TRUE) + base::as.integer(2.7)),
  literal_head = case(s = (function(x) sum(x, na.rm = TRUE))(v)),
  infix_sub = case(s = sum(w, na.rm = TRUE) - (sum(v, na.rm = TRUE) - 1)),
  infix_and = case(s = sum(if_else(g == "a" & (v > 1 | w > 30), w, 0),
                           na.rm = TRUE)),
  # Magrittr `%>%` is required here to probe parenthesized pipe RHS syntax.
  # nolint start: pipe_consistency_linter.
  pipe_exported = case(s = v %>% (base::sum)),
  pipe_literal = case(s = v %>% (function(x) sum(x))),
  # nolint end
  across_head = case((dplyr::across)(c(v, w), ~ sum(.x, na.rm = TRUE))),
  across_fns_list = case(across(c(v, w), (list(a = ~ sum(.x, na.rm = TRUE))))),
  across_fns_qualified = case(across(c(v, w), (base::sum),
                                     .names = "s_{.col}")),
  across_lambda_head = case(across(
    c(v, w), ~ sum(.x, na.rm = TRUE) + (base::as.integer)(2.7)
  )),
  grouping_id_head = case(
    s = sum(v, na.rm = TRUE) + (marginplyr::grouping_id)(), native = FALSE
  ),
  share_head = case(
    s = sum(v, na.rm = TRUE), sh = (marginplyr::share_of_total)(s),
    native = FALSE
  ),
  pick_head = case(s = nrow((dplyr::pick)(v))),
  bare_pick_head = case(s = nrow((pick)(v))),
  if_any_head = case(s = sum((dplyr::if_any)(c(v, w), ~ .x > 1))),
  bare_if_any_head = case(s = sum((if_any)(c(v, w), ~ .x > 1))),
  if_all_head = case(s = sum((dplyr::if_all)(c(v, w), ~ .x > 1))),
  bare_if_all_head = case(s = sum((if_all)(c(v, w), ~ .x > 1))),
  pick_column_head = case(s = sum((dplyr::pick)(v)$v)),
  bare_pick_column_head = case(s = sum((pick)(v)$v)),
  doubled_if_any_head = case(s = sum(((dplyr::if_any))(c(v, w), ~ .x > 1))),
  lambda_if_any_head = case(across(
    c(v, w), ~ sum((dplyr::if_any)(c(v, w), ~ .x > 1))
  )),
  if_else_if_all_head = case(
    s = sum(if_else((dplyr::if_all)(c(v, w), ~ .x > 1), 1, 0))
  ),
  c_across_head = case(s = sum((dplyr::c_across)(c(v, w)))),
  bare_across_head = case((across)(c(v, w), ~ sum(.x, na.rm = TRUE))),
  nested_across_head = case(n = ncol((across)(c(v, w), sum))),
  share_if_any_head = case(
    s = sum((dplyr::if_any)(c(v, w), ~ .x > 1)), sh = share_of_total(s),
    native = FALSE
  ),
  grouping_id_pick_head = case(
    s = nrow((dplyr::pick)(v)) + grouping_id(), native = FALSE
  ),
  n_distinct_head = case(s = (dplyr::n_distinct)(v)),
  first_head = case(s = (dplyr::first)(v)),
  cur_group_id_head = case(s = (dplyr::cur_group_id)()),
  row_number_head = case(s = max((dplyr::row_number)())),
  inline_share = case(
    sh = share_of_total(sum(v, na.rm = TRUE) + (base::as.integer)(2.7)),
    native = FALSE
  ),
  beside_grouping_id = case(
    s = sum(v, na.rm = TRUE) + (base::as.integer)(2.7) + grouping_id(),
    native = FALSE
  ),
  beside_key = case(s = paste0(g, (base::as.integer)(2.7)), native = FALSE),
  default_group_id = case(
    s = (function(x = cur_group_id()) x)(), native = FALSE
  ),
  default_group_id_str2lang = case(
    s = (function(x = eval(str2lang("cur_group_id()"))) x)(), native = FALSE
  ),
  default_group_id_str2expression = case(
    s = (function(x = eval(str2expression("cur_group_id()"))) x)(),
    native = FALSE
  ),
  default_group_id_parse = case(
    s = (function(x = eval(parse(text = "cur_group_id()"))) x)(),
    native = FALSE
  ),
  default_group_rows_str2lang = case(
    s = sum((function(x = eval(str2lang("cur_group_rows()"))) x)()),
    native = FALSE
  ),
  body_group_id_str2lang = case(
    s = (function(x) eval(str2lang("cur_group_id()")))(), native = FALSE
  ),
  default_across_str2lang = case(
    s = ncol((function(x = eval(str2lang("across(c(v, w), sum)"))) x)()),
    native = FALSE
  ),
  escaped_share = case(
    t = sum(v),
    s = !!as.call(list(as.name("<U+0073>hare_of_total"), quote(t))),
    native = FALSE
  ),
  escaped_group_id = case(
    s = !!as.call(list(as.name("<U+0063>ur_group_id"))), native = FALSE
  ),
  list_formals_group_id = case(
    s = !!as.call(list(
      as.name("function"), list(x = quote(cur_group_id())), quote(x)
    )),
    native = FALSE
  )
)

# Rows with the Grand total last and the groups in order.
ordered <- function(rows) {
  rows <- as.data.frame(collect(rows))
  rows$set <- NULL
  rows <- rows[order(rows$g == "Total", rows$g), , drop = FALSE]
  rownames(rows) <- NULL
  rows
}

margin <- function(input, dots, mode) {
  # `g` is an NSE column name evaluated by `summarize_with_margins()`.
  # nolint start: object_usage_linter.
  switch(
    mode,
    rollup = summarize_with_margins(input, !!!dots, .grouping = rollup(g),
                                    .sort = "last"),
    portable = summarize_with_margins(input, !!!dots, .grouping = rollup(g),
                                      .sort = "last", .id = "set",
                                      .duplicates = "keep"),
    by = summarize_with_margins(input, !!!dots, .by = g)
  )
  # nolint end
}

# `dplyr::summarise()` by `g`, and with the grand total the other two modes
# return beside it.
native_rows <- function(input, dots) {
  # `g` is an NSE column name evaluated by `dplyr::summarise()`.
  # nolint next: object_usage_linter.
  by <- outcome(ordered(summarise(input, !!!dots, .by = g)))
  both <- outcome({
    if (inherits(by, "error")) stop(by)
    grand <- as.data.frame(collect(summarise(input, !!!dots)))
    ordered(rbind(by, cbind(g = "Total", grand)))
  })
  list(rollup = both, portable = both, by = by)
}

outcome <- function(code) {
  tryCatch(code, error = function(cnd) cnd)
}

# One case on one input in every mode, beside one run of `native_rows()`.
case_group <- function(input, name) {
  force(input)
  force(name)
  dots <- cases[[name]]$dots
  native <- cases[[name]]$native
  modes <- c("rollup", "portable", "by")
  rows <- lapply(modes, function(mode) {
    function(state) {
      if (inherits(state$rows[[mode]], "error")) stop(state$rows[[mode]])
      state$rows[[mode]]
    }
  })
  names(rows) <- paste(input, name, modes, "rows", sep = "|")
  agree <- lapply(modes, function(mode) {
    function(state) {
      actual <- state$rows[[mode]]
      expected <- state$native[[mode]]
      agree <- if (inherits(expected, "error")) {
        inherits(actual, "error")
      } else {
        !inherits(actual, "error") && isTRUE(all.equal(actual, expected))
      }
      if (!agree) {
        stop("differs from dplyr::summarise()", call. = FALSE)
      }
      TRUE
    }
  })
  names(agree) <- paste(input, name, modes, "native", sep = "|")
  list(
    setup = function() {
      built <- lapply(rlang::set_names(modes), function(mode) {
        outcome(margin(inputs[[input]](), dots, mode))
      })
      list(
        rows = lapply(built, function(result) {
          if (inherits(result, "error")) result else outcome(ordered(result))
        }),
        native = if (native) native_rows(inputs[[input]](), dots)
      )
    },
    outputs = c(rows, if (native) agree)
  )
}

probe_groups <- list()
for (input in names(inputs)) {
  for (name in names(cases)) {
    probe_groups <- c(probe_groups, list(case_group(input, name)))
  }
}

probes <- list()
for (part in c("head", "argument")) {
  probes[[paste("local", "edited", part, sep = "|")]] <- local({
    part <- part
    function() {
      # The edits below write into the call, which `quote()` alone would take
      # from this function's body, shared by both parts.
      call <- rlang::duplicate(quote(identity(max(v))))
      margin(data, rlang::quos(s = !!call), "rollup")
      if (part == "head") {
        rlang::node_poke_car(call, quote(cur_group_id))
        rlang::node_poke_cdr(call, NULL)
      } else {
        rlang::node_poke_car(rlang::node_cdr(call), quote(cur_group_id()))
      }
      ordered(margin(data, rlang::quos(s = !!call), "rollup"))
    }
  })
}

holders <- list(
  list = function(held) rlang::expr(length(!!list(held))),
  pairlist = function(held) rlang::expr(length(!!pairlist(held))),
  attribute = function(held) structure(quote(identity(1)), held = held),
  srcref = function(held) structure(quote(identity(1)), srcref = held),
  srcfile = function(held) structure(quote(identity(1)), srcfile = held),
  whole_srcref = function(held) {
    structure(quote(identity(1)), wholeSrcref = held)
  },
  srcref_class = function(held) {
    rlang::expr(length(!!structure(1:3, class = "srcref", held = held)))
  }
)
for (holder in names(holders)) {
  probes[[paste("local", "released", holder, sep = "|")]] <- local({
    build <- holders[[holder]]
    function() {
      released <- FALSE
      local({
        held <- new.env()
        # jarl-ignore implicit_assignment: The finalizer records the release.
        reg.finalizer(held, function(env) released <<- TRUE)
        margin(data, rlang::quos(s = !!build(held)), "rollup")
      })
      for (pass in 1:3) gc()
      stopifnot(released)
      released
    }
  })
}

edits <- list(
  argument = function(call, held) {
    rlang::node_poke_car(rlang::node_cdr(call), held)
  },
  attribute = function(call, held) data.table::setattr(call, "held", held)
)
for (edit in names(edits)) {
  for (again in c(FALSE, TRUE)) {
    part <- if (again) "read_again" else "left"
    probes[[paste("local", "released", edit, part, sep = "|")]] <- local({
      poke <- edits[[edit]]
      again <- again
      function() {
        released <- FALSE
        local({
          held <- new.env()
          # jarl-ignore implicit_assignment: The finalizer records the release.
          reg.finalizer(held, function(env) released <<- TRUE)
          call <- rlang::call2("identity", quote(max(v)))
          margin(data, rlang::quos(s = !!call), "rollup")
          poke(call, held)
          if (again) outcome(margin(data, rlang::quos(s = !!call), "rollup"))
        })
        for (pass in 1:3) gc()
        stopifnot(released)
        released
      }
    })
  }
}
