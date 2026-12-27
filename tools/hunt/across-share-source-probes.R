# Probes for `regression-sweep.R`: what the `.fns` of an `across()` reads on
# dtplyr where a share is taken from it (#2179, #2197).
#
# A `share:` probe is a Margin call on a dtplyr step. The probes of the same
# name are its twins: `margins:` without the share, `native:` dtplyr's own
# `summarise()` at each grouping set's keys, bound, and `local:` the same call
# on the data frame. Every one returns the source summaries alone.
suppressMessages(library(dplyr))
options(lifecycle_verbosity = "quiet")

# In the `special` place the summarized column has a name data.table gives its
# own meaning.
frame <- data.frame(
  g = c("a", "a", "b"), h = c("p", "q", "p"), k = c(10, 20, 30),
  w = c(1, 3, 1), v = c(1, 2, 4)
)

lambdas <- c(
  pronoun = "~ sum(.data$.x)", bare = "~ sum(.x)", dot = "~ sum(.)",
  scaled = "~ sum(.data$.x) * 2", column = "~ sum(.x * w)",
  column_pronoun = "~ sum(.data$.x * .data$w)", shared = "~ sum(.x) * k[1]",
  caller = "~ sum(.x) * m", field = "~ sum(.data$.x) * o$k",
  whole = "~ .data$w", whole_bare = "~ w", whole_caller = "~ m",
  constant = "~ 1", count = "~ n()", dt_count = "~ .N",
  index = "~ sum(.data[['w']])", env = "~ sum(.data$.x) * .env$m",
  key = "~ nchar(max(.data$g))", key_bare = "~ nchar(max(g))",
  key_rows = "~ .data$.x + nchar(.data$g)", key_text = "~ max(.data$g)",
  bit = "~ sum(.data$.x) + marginplyr::grouping_bit(g)",
  literal = "~ sum(sapply(.data$.x, function(z) z * 2))",
  two_sided = "y ~ sum(.data$.x)",
  nested = "~ sum(.x) * nrow(filter(data.frame(z = c(3, 200)), z < m))"
)
heads <- c(written = "%f", paren = "(%f)", double = "((%f))")

entries <- c(
  times = "times(k)", times_paren = "(times(k))", times_head = "(times)(k)",
  times_column = "times(w)", times_caller = "times(m)", times_two = "times(2)",
  times_key = "times(nchar(g))", times_unbound = "times(nosuch)",
  times_pronoun = "times(.data$k)", times_bit =
    "times(marginplyr::grouping_bit(g) + 1)",
  times_quosure = "times(!!rlang::quo(m))", times_injected = "times(!!m)",
  times_qualified = "helpers$times(k)", late = "late(k)",
  literal = "function(x) sum(x * w)",
  literal_paren = "(function(x) sum(x * w))",
  literal_shared = "(function(x) sum(x) * k[1])",
  identity_literal = "identity(function(x) sum(x * w))",
  identity_shared = "identity(function(x) sum(x) * k[1])",
  identity_caller = "identity(function(x) sum(x) * m)",
  identity_pronoun = "identity(function(x) sum(x * .data$w))",
  identity_bit = "identity(function(x) sum(x) + marginplyr::grouping_bit(g))",
  identity_key = "identity(function(x) sum(x) + nchar(max(g)))",
  identity_key_rows = "identity(function(x) x + nchar(g))",
  braces = "{ function(x) sum(x * w) }",
  braces_local = "{ z <- 3; function(x) sum(x) * z }",
  condition = "if (TRUE) function(x) sum(x) * k[1] else sum",
  identity_lambda = "identity(~ sum(.x * w))",
  identity_lambda_pronoun = "identity(~ sum(.data$.x))",
  as_function = "rlang::as_function(~ sum(.x) * k[1])",
  made_lambda = "lambda()", made_lambda_column = "lambda(k)",
  held_lambda = "(held)",
  name = "sum", name_paren = "(sum)", own = "own", own_paren = "(own)",
  qualified = "base::sum", qualified_paren = "(base::sum)",
  identity_name = "identity(sum)", match_fun = "match.fun('sum')",
  dplyr_name = "dplyr::n_distinct", dplyr_paren = "(dplyr::n_distinct)",
  partial = "purrr::partial(weighted.mean, w = w)",
  partial_constant = "purrr::partial(sum, 1)",
  partial_injected = "purrr::partial(sum, !!m)",
  compose = "purrr::compose(sum, abs)", vectorize = "Vectorize(sum)",
  field = "o$f", index = "o[['f']]", string = "'sum'",
  identity_string = "identity('sum')", quoted = "quote(sum)",
  quosure = "!!rlang::quo(sum)", quosure_call = "!!rlang::quo(times(k))",
  composed = "purrr::compose(function(x) sum(x * w), abs)",
  partial_literal = "purrr::partial(function(x, n) sum(x * w) * n, n = 2)",
  wrapped_literal = "local({ function(x) sum(x * w) })",
  wrapped_lambda = "purrr::compose(~ sum(.x * w), abs)",
  returned_literal = "(function(n) function(x) sum(x * w) * n)(2)",
  composed_get = "purrr::compose(function(x) sum(x * get('w')), abs)",
  composed_mget =
    "purrr::compose(function(x) sum(x * mget('w', inherits = TRUE)[[1]]), abs)",
  composed_eval =
    "purrr::compose(function(x) sum(x * eval(str2lang('w'))), abs)",
  identity_get = "identity(function(x) sum(x * get('w')))",
  chosen_get = "chosen(times(k), function(x) sum(x * get('w')))",
  made_with_get = "make(k, function(x) sum(x) * get(paste0('m')))",
  made_with_literal = "make(k, function(x) sum(x))",
  made_with_formula = "fit(v ~ w, k)",
  chosen_literal = "chosen(function(x) sum(x), function(x) max(x * w))",
  made_subset =
    "make(k, function(x) sum(subset(data.frame(v = x), v > 1)$v))",
  made_subset_lambda =
    "make(k, rlang::as_function(~ sum(subset(data.frame(v = .x), v > 1)$v)))",
  made_model = paste0(
    "make(k, function(x) sum(x) * ",
    "length(coef(lm(w ~ 1, data = data.frame(w = x)))))"
  ),
  made_formula = "make(k, function(x) sum(x) * length(all.vars(~ v + w)))",
  made_reads_column = "make(k, function(x) sum(x * w))",
  nested_lambda =
    "identity(~ sum(.x) * nrow(filter(data.frame(z = c(3, 200)), z < m)))",
  nested_literal =
    "function(x) sum(x) * nrow(filter(data.frame(z = c(3, 200)), z < m))",
  nested_literal_paren =
    "(function(x) sum(x) * nrow(filter(data.frame(z = c(3, 200)), z < m)))",
  object = "!!own", object_made = "!!times(2)", formula_object = "!!held"
)
places <- c(
  bare = "across(v, %f%a)", list = "across(v, list(a = %f)%a)",
  unlisted = "across(v, list(a = %f)%a, .names = '{.col}_a')",
  paren_list = "across(v, (list(a = %f))%a)",
  twice = "across(v, list(a = %f, b = %f)%a)",
  other = "across(v, list(b = max, a = %f)%a)",
  special = "across(.BY, list(a = %f)%a)"
)
# The summary the share is taken from.
sources <- c(
  bare = "v", list = "v_a", unlisted = "v_a", paren_list = "v_a",
  twice = "v_a", other = "v_b",
  special = ".BY_a"
)
forwards <- c(
  no = "", named = ", na.rm = TRUE", column = ", w[1]",
  key = ", nchar(max(g))", key_rows = ", nchar(g)"
)
tails <- c(
  by = ".by = g", rollup = ".grouping = marginplyr::rollup(g)",
  by_rollup = ".by = g, .grouping = marginplyr::rollup(h)"
)
sets_of <- list(
  by = list("g"), rollup = list("g", character()),
  by_rollup = list(c("g", "h"), "g")
)

grid <- function(...) expand.grid(..., stringsAsFactors = FALSE)
cells <- rbind(
  grid(fn = names(lambdas), head = names(heads),
       place = c("bare", "list", "unlisted"), forward = "no",
       binding = c("caller", "apart"), tail = "rollup"),
  grid(fn = names(lambdas), head = "paren", place = c("bare", "list"),
       forward = "no", binding = "unbound", tail = "rollup"),
  grid(fn = "nested", head = names(heads),
       place = c("bare", "list", "paren_list"), forward = "no",
       binding = "other", tail = "rollup"),
  grid(fn = c("nested_lambda", "nested_literal", "nested_literal_paren"),
       head = "entry", place = c("list", "paren_list"), forward = "no",
       binding = "other", tail = "rollup"),
  grid(fn = names(lambdas), head = "paren", place = "bare",
       forward = "no", binding = "caller", tail = c("by", "by_rollup")),
  grid(fn = names(lambdas), head = "paren", place = "bare",
       forward = "named", binding = "caller", tail = "rollup"),
  grid(fn = names(entries), head = "entry", place = c("list", "unlisted"),
       forward = "no", binding = c("caller", "apart"), tail = "rollup"),
  grid(fn = names(entries), head = "entry", place = "list",
       forward = "no", binding = "unbound", tail = "rollup"),
  grid(fn = names(entries), head = "entry", place = c("twice", "other"),
       forward = "no", binding = "caller", tail = "rollup"),
  grid(fn = names(entries), head = "entry", place = "list",
       forward = "no", binding = "caller", tail = "by_rollup"),
  grid(fn = names(entries), head = "entry", place = "special",
       forward = "no", binding = "caller", tail = "rollup"),
  grid(fn = names(lambdas), head = c("written", "paren"), place = "special",
       forward = "no", binding = "caller", tail = "rollup"),
  grid(fn = names(entries), head = "entry", place = "list",
       forward = names(forwards)[-1L], binding = "caller", tail = "rollup")
)
cells <- cells[cells$head != "double" |
                 cells$binding == "caller" & cells$place == "bare", ]

fill <- function(text, mark, value) gsub(mark, value, text, fixed = TRUE)
cell_text <- function(cell) {
  fn <- if (cell$head == "entry") {
    entries[[cell$fn]]
  } else {
    fill(heads[[cell$head]], "%f", lambdas[[cell$fn]])
  }
  fill(fill(places[[cell$place]], "%f", fn), "%a", forwards[[cell$forward]])
}

caller_frame <- function(cell) {
  env <- new.env(parent = globalenv())
  env$times <- function(k) {
    force(k)
    function(x, ...) sum(x, ...) * k[1]
  }
  env$late <- function(k) function(x, ...) sum(x, ...) * k[1]
  env$lambda <- function(k = 1) {
    force(k)
    ~ sum(.x) * k[1]
  }
  env$make <- function(k, f) {
    force(k)
    force(f)
    function(x) f(x) * k[1]
  }
  env$fit <- function(formula, k) env$times(k)
  env$chosen <- function(first, second) first
  env$own <- function(x, ...) sum(x, ...)
  env$held <- eval(quote(~ sum(.x)), env)
  env$helpers <- list(times = env$times)
  env$o <- list(f = sum, k = 7)
  env$m <- 100
  if (cell$binding != "unbound") {
    env$k <- 2
    env$w <- 5
  }
  data <- if (cell$place == "special") {
    stats::setNames(frame, sub("^v$", ".BY", names(frame)))
  } else {
    frame
  }
  env$local_frame <- data
  made_in <- if (cell$binding %in% c("apart", "other")) {
    new.env(parent = globalenv())
  } else {
    env
  }
  made_in$data <- data
  if (cell$binding == "other") made_in$m <- 1000
  env$step <- eval(quote(dtplyr::lazy_dt(data)), made_in)
  env
}
result <- function(x, keys) {
  x <- as.data.frame(x)
  x <- x[c(keys, setdiff(names(x), c(keys, "p")))]
  x <- x[do.call(order, unname(lapply(x, as.character))), , drop = FALSE]
  rownames(x) <- NULL
  x
}
probe <- function(cell, kind) {
  force(cell)
  force(kind)
  function() {
    env <- caller_frame(cell)
    run <- function(text) {
      as.data.frame(suppressWarnings(collect(eval(parse(text = text), env))))
    }
    sets <- sets_of[[cell$tail]]
    keys <- unique(unlist(sets))
    if (kind != "native") {
      share <- if (kind != "margins") {
        sprintf(", p = marginplyr::share_of_total(%s)", sources[[cell$place]])
      }
      return(result(run(paste0(
        "marginplyr::summarize_with_margins(",
        if (kind == "local") "local_frame" else "step", ", ", cell_text(cell),
        share, ", ", tails[[cell$tail]],
        ", .margin_label = '(all)')"
      )), keys))
    }
    result(bind_rows(lapply(sets, function(set) {
      by <- if (length(set)) sprintf(", .by = c(%s)", toString(set))
      out <- run(paste0("dplyr::summarise(step, ", cell_text(cell), by, ")"))
      for (key in setdiff(keys, set)) out[[key]] <- "(all)"
      out
    })), keys)
  }
}

ids <- apply(cells[c("fn", "head", "place", "forward", "binding", "tail")], 1,
             function(cell) paste(trimws(cell), collapse = ":"))
rows <- lapply(seq_len(nrow(cells)), function(j) as.list(cells[j, ]))
kinds <- c("share", "margins", "native", "local")
probes <- unlist(lapply(kinds, function(kind) {
  stats::setNames(lapply(rows, probe, kind = kind), paste0(kind, ":", ids))
}))
