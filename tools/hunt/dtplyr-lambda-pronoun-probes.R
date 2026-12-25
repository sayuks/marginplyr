# Probes for `regression-sweep.R`: what the caller's `.x` or `.` means in an
# `across()` function or an argument it forwards, where marginplyr writes the
# function into a `~` lambda for dtplyr (#2129).
#
# An `m:` probe is a Margin call. Its oracle is the `n:` probe of the same
# name, native dtplyr at each grouping set's keys, bound; or, for a call with a
# share, the `l:` probe, the same call on the local data frame, unless a
# `function` literal outside `list()` reads a column there (#2141). `compare`
# reads two builds, so agreement with the oracle is read off one `run` output,
# by pairing its `m:` names with its `n:` and `l:` names.
suppressMessages(library(dplyr))

frame <- function(key) {
  d <- data.frame(
    g = c("a", "a", "b"), h = c("p", "q", "p"), v = c(1, 2, 4),
    i = c(1L, 2L, 4L)
  )
  names(d)[1] <- key
  d
}

# `%r` is what the function returns.
fns <- c(
  plain = "\\(x, k) %r",
  nested = "\\(x, k) { n <- sum(sapply(1:3, \\(.x) .x)); %r }",
  nested_dot = "\\(x, k) { n <- sum(sapply(1:3, \\(.) .)); %r }",
  tilde = "\\(x, k) { n <- sum(purrr::map_dbl(1:3, ~ .x)); %r }",
  tilde_dot = "\\(x, k) { n <- sum(purrr::map_dbl(1:3, ~ .)); %r }",
  pipe = "\\(x, k) { n <- x %>% sum(., 1); %r }",
  formal_x = "\\(.x, k) { x <- .x; n <- 1; %r }",
  formal_dot = "\\(., k) { x <- .; n <- 1; %r }",
  formal_key = "\\(x, .x) { k <- .x; n <- 1; %r }",
  assign = "\\(x, k) { .x <- 5; n <- .x; %r }",
  field = "\\(x, k) { n <- list(.x = 7)$.x; %r }",
  quoted = "\\(x, k) { n <- nchar(deparse(quote(.x + .))); %r }",
  subst = "\\(x, k) { n <- nchar(deparse(substitute(x))); %r }",
  default = "\\(x, k, .x = 3) { n <- .x; %r }"
)
returns <- c(
  num = "sum(x) + nchar(max(k))",
  numn = paste(
    "sum(x) + nchar(max(k)) +",
    "(if (exists('n', inherits = FALSE)) n else 0)"
  ),
  text = "paste0(max(k), if (exists('n', inherits = FALSE)) n)",
  rows = "paste0(k, max(x))"
)
# `%k` is the key.
args <- c(
  key = "%k", first = "first(%k)", first_list = "first(list(%k))[1]",
  first_list_raw = "first(list(%k))", nested = "sapply(%k, \\(.x) .x)",
  nested_max = "max(sapply(%k, \\(.) .))", const = "'zz'", col = "i",
  bare_x = ".x", key_and_x = "paste0(max(%k), .x)",
  key_and_dot = "paste0(max(%k), nrow(.))",
  key_and_dot_piped = "paste0(max(%k), nrow(.) %>% sum(1))",
  key_and_dot_paren_piped = "paste0(max(%k), (.) %>% nrow())",
  key_and_dot_case = "paste0(max(%k), max(case_when(v > 0 ~ nrow(.))))"
)
# `%f` is the function, `%n` the name of its second formal and `%a` the
# forwarded argument.
places <- c(
  bare = "across(v, %f, %n%a)",
  object = "across(v, !!(%f), %n%a)",
  list = "across(v, list(a = %f), %n%a)",
  two = "across(c(v, i), list(a = %f, b = %f), %n%a)",
  names = "across(v, %f, %n%a, .names = '{.col}_a')",
  named_fn = "across(v, paste0, %a)"
)
tails <- c(
  rollup = ".by = `%K`, .grouping = rollup(h)",
  dim = ".grouping = rollup(`%K`)"
)
grouping_sets_of <- function(key, tail) {
  switch(
    tail, rollup = list(c(key, "h"), key), dim = list(key, character())
  )
}

cells <- expand.grid(
  f = names(fns), r = names(returns), a = names(args), p = names(places),
  t = names(tails), s = c(FALSE, TRUE), k = c("g", ".x"),
  b = c("unbound", "bound"), stringsAsFactors = FALSE
)
dropped <- with(cells, list(
  # A share needs one number per group, and a local data frame has no `.`.
  s & (r %in% c("text", "rows") | p == "named_fn" | grepl("^key_and_dot", a)),
  p == "named_fn" & (f != "plain" | r != "num"),
  k == ".x" & !(f %in% c("plain", "nested", "formal_key") &
                  r %in% c("num", "rows") & b == "unbound"),
  p %in% c("two", "names") & r == "numn",
  f %in% c("nested_dot", "tilde_dot", "formal_dot", "assign", "field",
           "quoted", "default") &
    (t != "rollup" | !p %in% c("bare", "list") | !a %in% c("key", "const")),
  p %in% c("object", "two", "names") &
    !(a %in% c("key", "nested_max") &
        f %in% c("plain", "nested", "pipe", "formal_key")),
  b == "bound" &
    !(p %in% c("bare", "object", "list", "named_fn") & t == "rollup" &
        r %in% c("num", "rows"))
))
cells <- cells[!Reduce(`|`, dropped), ]

cell_text <- function(cell, native = FALSE) {
  fill <- function(text, mark, value) gsub(mark, value, text, fixed = TRUE)
  key <- if (cell$k == "g") "g" else "`.x`"
  # Native dtplyr drops the `.names` of a bare literal and keeps that of one in
  # a `list()`.
  place <- places[[cell$p]]
  if (native && cell$p == "names") place <- fill(place, "%f", "list(a = %f)")
  text <- fill(
    place, "%f", fill(fns[[cell$f]], "%r", returns[[cell$r]])
  )
  text <- fill(text, "%n", if (cell$f == "formal_key") ".x = " else "k = ")
  text <- fill(text, "%a", fill(args[[cell$a]], "%k", key))
  if (cell$s) {
    source <- if (cell$p %in% c("bare", "object")) "v" else "v_a"
    text <- paste0(text, ", p = share_of_total(", source, ")")
  }
  text
}

sorted <- function(x) {
  x <- as.data.frame(collect(x))
  x[] <- lapply(x, function(column) {
    if (!is.list(column)) return(column)
    vapply(column, function(e) paste(deparse(e), collapse = ""), "")
  })
  x <- x[do.call(order, unname(lapply(x, as.character))), , drop = FALSE]
  rownames(x) <- NULL
  x
}

probe <- function(cell, how = c("margin", "native", "local")) {
  how <- match.arg(how)
  text <- cell_text(cell, how == "native")
  function() {
    input <- dtplyr::lazy_dt(frame(cell$k))
    if (how == "local") input <- as_tibble(input)
    env <- new.env(parent = globalenv())
    env$input <- input
    if (cell$b == "bound") env$.x <- 100
    for (name in c("rollup", "share_of_total", "summarize_with_margins")) {
      env[[name]] <- getExportedValue("marginplyr", name)
    }
    run <- function(call) suppressWarnings(eval(parse(text = call), env))
    if (how == "native") {
      sets <- grouping_sets_of(cell$k, cell$t)
      out <- lapply(sets, function(set) {
        by <- if (length(set)) {
          sprintf(", .by = c(%s)", toString(sprintf("`%s`", set)))
        }
        result <- as.data.frame(run(
          paste0("dplyr::summarise(input, ", text, by, ")")
        ))
        for (missing in setdiff(unlist(sets), set)) {
          result[[missing]] <- "(all)"
        }
        result
      })
      return(sorted(bind_rows(out)))
    }
    sorted(run(paste0(
      "summarize_with_margins(input, ", text, ", ",
      gsub("%K", cell$k, tails[[cell$t]], fixed = TRUE),
      ", .margin_label = '(all)')"
    )))
  }
}

ids <- apply(cells, 1, function(cell) paste(trimws(cell), collapse = "|"))
rows <- lapply(seq_len(nrow(cells)), function(j) as.list(cells[j, ]))
probes <- c(
  stats::setNames(lapply(rows, probe), paste0("m:", ids)),
  stats::setNames(
    lapply(rows[!cells$s], probe, how = "native"),
    paste0("n:", ids[!cells$s])
  ),
  stats::setNames(
    lapply(rows[cells$s], probe, how = "local"), paste0("l:", ids[cells$s])
  )
)

# The index is injected, because `enquos()` evaluates a written one itself.
index_probe <- function(index, native) {
  force(index)
  force(native)
  function() {
    env <- new.env(parent = globalenv())
    env$.x <- "i"
    env$nm <- "i"
    env$input <- dtplyr::lazy_dt(frame("g"))
    dot <- bquote(across(
      v, \(x, k, n) paste0(max(k), sum(n)), k = g, n = .(index)
    ))
    env$summarize_with_margins <- marginplyr::summarize_with_margins
    verb <- if (native) {
      quote(dplyr::summarise)
    } else {
      quote(summarize_with_margins)
    }
    sorted(eval(bquote(.(verb)(input, !!quote(.(dot)), .by = g)), env))
  }
}
indexes <- list(
  data_index = quote(.data[[.x]]), other_index = quote(.data[[nm]]),
  data_index_and_x = quote(.data[[.x]] * nchar(.x))
)
probes <- c(
  probes,
  stats::setNames(
    lapply(indexes, index_probe, native = FALSE), paste0("m:", names(indexes))
  ),
  stats::setNames(
    lapply(indexes, index_probe, native = TRUE), paste0("n:", names(indexes))
  )
)

frame_calls <- list(
  share_n_distinct = "across(v, n_distinct)",
  share_n_distinct_ns = "across(v, dplyr::n_distinct)",
  share_n_distinct_list = "across(v, list(a = n_distinct))",
  share_subset2 = "across(v, `[[`, 1)",
  share_subset2_string = "across(v, list(a = '[['), 1)",
  share_object_x = "across(v, !!function(x, k) sum(x) + k, k = .x)",
  share_object_control = "across(v, !!function(x) sum(x))",
  share_sum_control = "across(v, sum)",
  key_n_distinct = "across(v, n_distinct, g)",
  dot_case_when = paste(
    "across(v, \\(x, k, n) paste0(max(k), n), k = g,",
    "n = case_when(nrow(.) > 1 ~ 'x', TRUE ~ 'y'))"
  ),
  dot_case_when_length = paste(
    "across(v, \\(x, k, n) paste0(max(k), n), k = g,",
    "n = case_when(length(.) > 0 ~ 'x', TRUE ~ 'y'))"
  ),
  dot_pipe_lhs = paste(
    "across(v, \\(x, k, n) paste0(max(k), n), k = g,",
    "n = nrow(.) %>% as.character())"
  ),
  dot_control = "across(v, \\(x, k, n) paste0(max(k), n), k = g, n = nrow(.))",
  literal_x = "across(v, \\(x, k) paste0(max(k), .x), k = g)",
  forwarded_x = "across(v, \\(x, k, n) paste0(max(k), n), k = g, n = .x)",
  first_list_local = paste(
    "across(v, \\(x, k) paste0(max(unlist(k)), sep), k = first(list(g)))"
  ),
  first_rev_local =
    "across(v, \\(x, k) paste0(max(k), sep), k = first(rev(g)))",
  first_list_column = paste(
    "across(v, \\(x, k) paste0(max(unlist(k)), h[1]), k = first(list(g)))"
  ),
  called_formal_x =
    "across(v, \\(x, k, f) paste0(max(k), f(x), .x), k = g, f = sum)",
  called_formal_column =
    "across(v, \\(x, k, f) paste0(max(k), f(x), h[1]), k = g, f = sum)",
  called_formal_local =
    "across(v, \\(x, k, f) paste0(max(k), f(x), sep), k = g, f = sum)",
  called_default_x =
    "across(v, \\(x, k, f = sum) paste0(max(k), f(x), .x), k = g)",
  called_field_x =
    "across(v, \\(x, k) paste0(max(k), list(z = \\() 1)$z(), .x), k = g)",
  called_namespace_x = paste(
    "across(v, \\(x, k)",
    "paste0(max(k), purrr::map_dbl(1, \\(z) z), .x), k = g)"
  ),
  called_local_control = paste(
    "across(v, \\(x, k) { f <- function(y) sum(y);",
    "paste0(max(k), f(x), .x) }, k = g)"
  ),
  share_called_formal_x = "across(v, \\(x, f) f(x) * .x, f = sum)",
  share_pipe_x = "across(v, \\(x) x %>% sum(., .x))",
  share_list_x = "across(v, list(a = \\(x) sum(x, .x)))",
  share_column_x = "across(v, \\(x) sum(x, .x, i))",
  share_eval_x = "across(v, \\(x) sum(x, .x, eval(quote(1))))",
  key_pipe_x = "across(v, \\(x, k) max(k) %>% paste0(., sum(.x)), k = g)",
  key_pipe_h = "across(v, \\(x, k) max(k) %>% paste0(., h[1]), k = g)",
  key_eval_x =
    "across(v, \\(x, k) paste0(max(k), sum(.x), eval(quote(1))), k = g)",
  key_get_x = "across(v, \\(x, k) paste0(max(k), sum(.x), get('T')), k = g)",
  key_local_x = paste(
    "across(v, \\(x, k) { for (j in 1:2) w <- j;",
    "paste0(max(k), sum(.x), w) }, k = g)"
  ),
  key_formula_x = paste(
    "across(v, \\(x, k) paste0(max(k), sum(.x),",
    "purrr::map2_dbl(1, 1, ~ .y)), k = g)"
  ),
  key_n_distinct_x = "across(v, n_distinct, paste0(max(g), .x))",
  key_n_distinct_ns_x = "across(v, dplyr::n_distinct, paste0(max(g), .x))",
  key_n_distinct_list_x =
    "across(v, list(a = n_distinct), paste0(max(g), .x))",
  key_subset2_x = "across(v, `[[`, nchar(max(g)) * .x / 100)",
  key_n_distinct_const_control = "across(v, n_distinct, paste0(max(g), 100))",
  share_n_distinct_x = "across(v, n_distinct, .x)",
  share_subset2_x = "across(v, `[[`, .x / 100)",
  key_sum_x_control = "across(v, \\(x, k) paste0(max(k), sum(.x)), k = g)",
  share_subset2_object_x = "across(v, !!`[[`, .x / 100)",
  share_subset2_object_list_x = "across(v, list(a = !!`[[`), .x / 100)",
  share_subset2_object_control = "across(v, !!`[[`, 1)",
  share_sum_object_x_control = "across(v, !!sum, .x)",
  share_default_x = "across(v, \\(x, q = .x) sum(x) + q)",
  share_default_list_x = "across(v, list(a = \\(x, q = .x) sum(x) + q))",
  share_default_nested_x = "across(v, \\(x) sum(x) + (\\(q = .x) q)())",
  share_called_x = "across(v, \\(x) sum(x) + .x(1))",
  share_called_list_x = "across(v, list(a = \\(x) sum(x) + .x(1)))",
  key_called_x_control = "across(v, \\(x, k) paste0(max(k), .x(1)), k = g)",
  share_default_control = "across(v, \\(x, q = 100) sum(x) + q)",
  key_default_x_control =
    "across(v, \\(x, k, q = .x) paste0(max(k), q), k = g)",
  key_default_eval_x = paste(
    "across(v, \\(x, k, q = .x)",
    "paste0(max(k), q, eval(quote(1))), k = g)"
  ),
  share_dot = "across(v, \\(x) sum(x) * (. / 10))",
  share_dot_list = "across(v, list(a = \\(x) sum(x) * (. / 10)))",
  share_dot_default = "across(v, \\(x, q = (. / 10)) sum(x) * q)",
  share_dot_and_x = "across(v, \\(x) sum(x) * (. / 10) * .x)",
  key_dot_eval =
    "across(v, \\(x, k) paste0(max(k), . / 10, eval(quote(1))), k = g)",
  key_dot_local = paste(
    "across(v, \\(x, k) { for (j in 1:2) w <- j;",
    "paste0(max(k), . / 10, w) }, k = g)"
  ),
  key_dot_control = "across(v, \\(x, k) paste0(max(k), . / 10), k = g)",
  share_symbol_x = "across(v, \\(x) sum(x) + nchar(rlang::as_label(.x)))",
  share_symbol_list_x =
    "across(v, list(a = \\(x) sum(x) + nchar(rlang::as_label(.x))))",
  share_quosure_x = "across(v, \\(x) sum(x) + nchar(rlang::quo_text(.x)))",
  key_symbol_eval_x = paste(
    "across(v, \\(x, k)",
    "paste0(max(k), rlang::as_label(.x), eval(quote(1))), k = g)"
  ),
  key_default_step =
    "across(v, \\(x, k, q = step_only) paste0(max(k), sum(x) * q), k = g)",
  key_default_step_function = paste(
    "across(v, \\(x, k, q = step_function(x))",
    "paste0(max(k), q), k = g)"
  ),
  key_default_get =
    "across(v, \\(x, k, q = length(get('g'))) paste0(max(k), q), k = g)",
  key_default_column =
    "across(v, \\(x, k, q = sum(v)) paste0(max(k), q), k = g)",
  key_default_nested_column =
    "across(v, \\(x, k) paste0(max(k), (\\(q = sum(v)) q)()), k = g)",
  key_default_caller_control =
    "across(v, \\(x, k, q = h) paste0(max(k), q[1]), k = g)",
  key_body_step_control =
    "across(v, \\(x, k) paste0(max(k), sum(x) * step_only), k = g)",
  key_body_get_control =
    "across(v, \\(x, k) paste0(max(k), length(get('g'))), k = g)",
  key_symbol_x_control =
    "across(v, \\(x, k) paste0(max(k), rlang::as_label(.x)), k = g)",
  first_rev_for = paste(
    "across(v, \\(x, k) { for (j in 1:2) w <- j;",
    "paste0(max(k), sep, w) }, k = first(rev(g)))"
  ),
  first_rev_eval = paste(
    "across(v, \\(x, k) paste0(max(k), sep, eval(quote(1))),",
    "k = first(rev(g)))"
  ),
  first_rev_with = paste(
    "across(v, \\(x, k) paste0(max(k), with(list(q = 1), paste0(q, sep))),",
    "k = first(rev(g)))"
  ),
  first_rev_subset = paste(
    "across(v, \\(x, k) paste0(max(k), sep,",
    "nrow(subset(data.frame(z = 1:3), z > 1))), k = first(rev(g)))"
  ),
  first_rev_get =
    "across(v, \\(x, k) paste0(max(k), get('sep')), k = first(rev(g)))",
  first_list_eval = paste(
    "across(v, \\(x, k) paste0(max(unlist(k)), sep, eval(quote(1))),",
    "k = first(list(g)))"
  ),
  first_rev_column = paste(
    "across(v, \\(x, k) { for (j in 1:2) w <- j;",
    "paste0(max(k), h[1], w) }, k = first(rev(g)))"
  ),
  first_rev_plain_control =
    "across(v, \\(x, k) paste0(max(k), sum(x)), k = first(rev(g)))",
  nullary_built = paste(
    "across(v, !!call('function', as.pairlist(alist(x = , k = )),",
    "call('paste0', quote(max(k)), as.call(list(call('function', NULL, 1))))),",
    "k = g)"
  ),
  key_no_formal_step_function =
    "across(v, \\(x, k) paste0(max(k), (\\() step_function(x))()), k = g)",
  key_no_formal_step =
    "across(v, \\(x, k) paste0(max(k), (\\() sum(x) * step_only)()), k = g)",
  key_no_formal_column =
    "across(v, \\(x, k) paste0(max(k), (\\() sum(v))()), k = g)",
  key_no_formal_caller_control =
    "across(v, \\(x, k) paste0(max(k), (\\() h[1])()), k = g)",
  key_one_formal_step_control =
    "across(v, \\(x, k) paste0(max(k), (\\(z) step_function(x))(1)), k = g)",
  first_n_distinct = "across(v, n_distinct, first(rev(paste0(g, sep))))",
  first_n_distinct_ns =
    "across(v, dplyr::n_distinct, first(rev(paste0(g, sep))))",
  first_n_distinct_list =
    "across(v, list(a = n_distinct), last(rev(paste0(g, sep))))",
  first_n_distinct_index = "across(v, n_distinct, first(rev(.data[['g']])))",
  first_n_distinct_quosure =
    "across(v, n_distinct, first(rev(!!rlang::quo(g))))",
  first_subset2 = "across(v, `[[`, first(nchar(g) * nchar(sep)))",
  first_subset2_string =
    "across(v, list(a = '[['), first(nchar(g) * nchar(sep)))",
  first_n_distinct_control = "across(v, n_distinct, first(rev(g)))",
  first_n_distinct_object_control =
    "across(v, !!n_distinct, first(rev(paste0(g, sep))))",
  first_subset2_control = "across(v, `[[`, first(nchar(g)))",
  row_coalesce = "across(v, coalesce, first(rev(i)))",
  row_coalesce_ns = "across(v, dplyr::coalesce, first(rev(i)))",
  row_coalesce_list = "across(v, list(a = coalesce), first(rev(i)))",
  row_replace_na = "across(v, tidyr::replace_na, first(rev(i)))",
  row_glue = "across(v, glue::glue, first(rev(i)))",
  row_coalesce_double_control =
    "across(v, coalesce, first(as.numeric(i)))",
  shadow_max = "across(v, max, first(rev(g)))",
  shadow_max_list = "across(v, list(a = max), first(rev(g)))",
  shadow_max_string = "across(v, list(a = 'max'), last(rev(g)))",
  shadow_n_distinct = "across(v, n_distinct, first(rev(g)))",
  shadow_n_distinct_x = "across(v, n_distinct, paste0(max(g), .x))",
  share_shadow_n_distinct_x = "across(v, n_distinct, .x)",
  shadow_max_key_control = "across(v, max, max(g))",
  shadow_max_ns_control = "across(v, base::max, first(rev(g)))",
  shadow_column_max = "across(v, max, first(rev(g)))",
  shadow_column_n_distinct_x = "across(v, n_distinct, paste0(max(g), .x))",
  key_paren_quoted = paste(
    "across(v, \\(x, k, n) paste0(max(k), rlang::expr_text(n)), k = g,",
    "n = quote((mean)(v)))"
  ),
  key_paren_substituted = paste(
    "across(v, \\(x, k, n) paste0(max(k), rlang::expr_text(substitute(n))),",
    "k = g, n = (mean)(v))"
  ),
  key_paren_formula = paste(
    "across(v, \\(x, k, n) paste0(max(k), rlang::expr_text(n)), k = g,",
    "n = ~ (mean)(v))"
  ),
  key_data_quoted = paste(
    "across(v, \\(x, k, n) paste0(max(k), n), k = g,",
    "n = rlang::expr_text(list(quote(.data$v))[[1]]))"
  ),
  key_paren_control =
    "across(v, \\(x, k, n) paste0(max(k), n), k = g, n = (mean)(v))",
  key_do_call_step_function = paste(
    "across(v, \\(x, k) paste0(max(k), do.call('step_function', list(x))),",
    "k = g)"
  ),
  key_sapply_step_function = paste(
    "across(v, \\(x, k) paste0(max(k), sum(sapply(x, 'step_function'))),",
    "k = g)"
  ),
  key_do_call_control =
    "across(v, \\(x, k) paste0(max(k), do.call('sum', list(x))), k = g)",
  earlier_name = paste(
    "i = max(i), across(v, \\(x, k, n) paste0(max(k), sum(n)),",
    "k = g, n = i)"
  ),
  earlier_across = paste(
    "across(i, sum), across(v, \\(x, k, n) paste0(max(k), sum(n)),",
    "k = g, n = i)"
  ),
  earlier_name_control =
    "i = max(i), across(v, \\(x, k) paste0(max(k), sum(x)), k = g)",
  row_case_match = "across(v, case_match, 1 ~ i, 2 ~ 7L, .default = i)",
  row_case_match_ns =
    "across(v, dplyr::case_match, c(1, 2) ~ i, .default = 0L)",
  row_case_match_list =
    "across(v, list(a = case_match), 1 ~ i, .default = 0L)",
  row_case_match_first =
    "across(v, case_match, 1 ~ first(rev(i)), .default = 0L)",
  row_case_match_control = paste(
    "across(v, \\(x, k) case_match(x, 1 ~ k, .default = 0L), k = i)"
  ),
  data_expr_beside = paste(
    "w = rlang::expr_text(list(rlang::expr(.data$v))[[1]]),",
    "across(v, \\(x, k) max(k), k = g)"
  ),
  data_bquote_beside = paste(
    "w = rlang::expr_text(list(bquote(.data$v))[[1]]),",
    "across(v, \\(x, k) max(k), k = g)"
  ),
  data_formula_beside = paste(
    "w = rlang::expr_text(rlang::f_rhs(list(~ .data$v)[[1]])),",
    "across(v, \\(x, k) max(k), k = g)"
  ),
  share_data_expr_beside = paste(
    "w = rlang::expr_text(list(rlang::expr(.data$v))[[1]]),",
    "across(v, list(a = sum))"
  ),
  data_quote_beside_control = paste(
    "w = rlang::expr_text(list(quote(.data$v))[[1]]),",
    "across(v, \\(x, k) max(k), k = g)"
  ),
  first_paren_name = "across(v, (caller_max), first(rev(g)))",
  first_paren_name_twice = "across(v, ((caller_max)), last(rev(g)))",
  first_paren_name_list = "across(v, (caller_max), first(list(g)))",
  first_paren_name_other_control = "across(v, (caller_max), first(rev(i)), 1)",
  first_paren_shadowed = "across(v, (step_function), first(rev(g)))",
  first_paren_first_control = "across(v, (caller_max), first(g))",
  first_paren_max_control = "across(v, (max), first(rev(g)))",
  first_paren_ns_control = "across(v, (base::max), first(rev(g)))",
  key_paren_x = "across(v, (.x), g)",
  key_paren_x_twice = "across(v, ((.x)), g)",
  key_paren_x_max = "across(v, (.x), max(g))",
  key_paren_dot = "across(v, (.), g)",
  share_paren_x = "across(v, (.x))",
  share_paren_x_twice = "across(v, ((.x)))",
  share_paren_x_argument = "across(v, (.x), 'zz')",
  share_paren_dot = "across(v, (.))",
  first_paren_x_control = "across(v, (.x), first(rev(g)))",
  first_paren_dot_control = "across(v, (.), first(rev(g)))",
  paren_x_control = "across(v, (.x))"
)
# The input is made in another frame than the call, so a name only the caller
# binds is not found from the step's own environment.
frame_probe <- function(text, share, by, shadow,
                        how = c("margin", "oracle")) {
  how <- match.arg(how)
  force(by)
  force(shadow)
  function() {
    step_env <- list2env(
      list(step_only = 10, step_function = function(x) sum(x) * 10)
    )
    if (shadow == "frame") {
      step_env$max <- 5
      step_env$n_distinct <- 5
    }
    step_env$data <- frame("g")
    if (shadow == "column") {
      step_env$data$max <- 5
      step_env$data$n_distinct <- 5
    }
    input <- eval(quote(dtplyr::lazy_dt(data)), step_env)
    if (share && how == "oracle") input <- as_tibble(input)
    env <- list2env(
      list(
        input = input, .x = 100, sep = "-", h = "caller", caller_max = max
      ),
      parent = globalenv()
    )
    if (grepl(".x(1)", text, fixed = TRUE)) env$.x <- function(z) z + 99
    if (grepl("(step_function)", text, fixed = TRUE)) {
      env$step_function <- function(x, k) paste0(max(k), sum(x))
    }
    if (grepl("v, \\(+\\.x?\\)", text)) {
      env$.x <- env$. <- function(x, k = "") sum(x) + nchar(max(k))
    }
    if (grepl(". / 10)", text, fixed = TRUE) ||
          grepl(". / 10,", text, fixed = TRUE)) env$. <- 20
    if (grepl("as_label(.x)", text, fixed = TRUE)) env$.x <- quote(v)
    if (grepl("quo_text(.x)", text, fixed = TRUE)) {
      env$.x <- rlang::new_quosure(quote(v))
    }
    source <- if (grepl("list(", text, fixed = TRUE)) "v_a" else "v"
    call <- if (share) {
      paste0(
        "marginplyr::summarize_with_margins(input, ", text,
        ", p = marginplyr::share_of_total(", source, "), .by = ", by, ")"
      )
    } else if (how == "oracle") {
      paste0("dplyr::summarise(input, ", text, ", .by = ", by, ")")
    } else {
      paste0(
        "marginplyr::summarize_with_margins(input, ", text, ", .by = ", by, ")"
      )
    }
    sorted(suppressWarnings(eval(parse(text = call), env)))
  }
}
frame_share <- startsWith(names(frame_calls), "share_")
frame_by <- ifelse(startsWith(names(frame_calls), "row_"), "i", "g")
# Where a value that is not a function takes the name of one the call uses.
frame_shadow <- ifelse(
  grepl("shadow_column_", names(frame_calls)), "column",
  ifelse(grepl("shadow_", names(frame_calls)), "frame", "none")
)
probes <- c(
  probes,
  stats::setNames(
    Map(frame_probe, frame_calls, frame_share, frame_by, frame_shadow),
    paste0("m:frame|", names(frame_calls))
  ),
  stats::setNames(
    Map(
      frame_probe, frame_calls, frame_share, frame_by, frame_shadow,
      how = "oracle"
    ),
    paste0(ifelse(frame_share, "l:", "n:"), "frame|", names(frame_calls))
  )
)

global_calls <- list(
  index = list("i", "across(v, %f, k = g, n = !!quote(.data[[.x]]))"),
  index_list =
    list("i", "across(v, list(a = %f), k = g, n = !!quote(.data[[.x]]))"),
  index_nested =
    list("i", "across(v, %f, k = g, n = !!quote(max(.data[[.x]])))"),
  index_name_control =
    list("i", "across(v, %f, k = g, n = !!quote(.data[['i']]))"),
  nested = list(100, "across(v, \\(x, k) max(k), k = sapply(g, \\(.x) .x))"),
  nested_list = list(
    100, "across(v, list(a = \\(x, k) max(k)), k = sapply(g, \\(.x) .x))"
  ),
  nested_tilde =
    list(100, "across(v, %f, k = g, n = purrr::map_dbl(1, ~ .x))"),
  forwarded_control = list(100, "across(v, %f, k = g, n = .x)"),
  local_control =
    list(100, "across(v, %f, k = g, n = local({ .x <- 9; .x }))"),
  n_distinct_quosure = list(
    100, "across(v, n_distinct, !!rlang::quo(paste0(max(g), .x)))"
  ),
  subset2_quosure = list(
    100, "across(v, `[[`, !!rlang::quo(nchar(max(g)) * .x / 100))"
  ),
  n_distinct_control = list(100, "across(v, n_distinct, paste0(max(g), .x))"),
  dot_global = list(100, "across(v, %f, k = g, n = ncol(.) + .x)"),
  sd_global = list(100, "across(v, %f, k = g, n = ncol(.SD) + .x)"),
  dot_function = list(100, "across(v, %f, k = g, n = sum(sapply(., max)))"),
  dot_beside_global = list(100, paste(
    "across(v, \\(x, k, n, m) paste0(max(k), ncol(n), m), k = g,",
    "n = ., m = .x)"
  )),
  dot_earlier = list(100, paste(
    "i = 1, across(v, \\(x, k, n, m) paste0(max(k), ncol(n), sum(m)),",
    "k = g, n = ., m = i)"
  )),
  dot_and_x = list(100, "across(v, %f, k = g, n = nrow(.) * .x)"),
  dot_and_x_list =
    list(100, "across(v, list(a = %f), k = g, n = nrow(.) * .x)"),
  dot_beside_x = list(100, paste(
    "across(v, \\(x, k, n, m) paste0(max(k), n, m), k = g,",
    "n = nrow(.), m = .x)"
  )),
  dot_lapply = list(100, "across(v, %f, k = g, n = unlist(lapply(., max)))"),
  dot_global_control = list(100, "across(v, %f, k = g, n = nrow(.))"),
  dot_control = list(100, "across(v, %f, k = g, n = ncol(.))"),
  earlier_control = list(100, "i = 1, across(v, %f, k = g, n = i)")
)
# The caller is the global environment, where dtplyr writes `...x` for a bound
# `.x`.
global_probe <- function(call, native) {
  force(call)
  force(native)
  function() {
    text <- gsub(
      "%f", "\\(x, k, n) paste0(max(k), sum(n))", call[[2]], fixed = TRUE
    )
    assign(".x", call[[1]], envir = globalenv())
    on.exit(rm(".x", envir = globalenv()))
    verb <- if (native) "dplyr::summarise" else
      "marginplyr::summarize_with_margins"
    sorted(eval(
      parse(text = paste0(
        verb, "(dtplyr::lazy_dt(data.frame(g = c('a', 'a', 'b'), ",
        "v = c(1, 2, 4), i = c(1L, 2L, 4L))), ", text, ", .by = g)"
      )),
      globalenv()
    ))
  }
}
probes <- c(
  probes,
  stats::setNames(
    lapply(global_calls, global_probe, native = FALSE),
    paste0("m:global|", names(global_calls))
  ),
  stats::setNames(
    lapply(global_calls, global_probe, native = TRUE),
    paste0("n:global|", names(global_calls))
  )
)

named_calls <- list(
  sum = "across(v, sum, first(rev(i)))",
  sum_list = "across(v, list(a = sum), last(rev(i)))",
  sum_string = "across(v, list(a = 'sum'), first(rev(i)))",
  mean = "across(v, mean, first(rev(i)))",
  n_distinct = "across(v, n_distinct, first(rev(i)))",
  n_distinct_x = "across(v, n_distinct, paste0(max(i), .x))",
  share_n_distinct_x = "across(v, n_distinct, .x)",
  min_control = "across(v, min, first(rev(i)))",
  sum_ns_control = "across(v, base::sum, first(rev(i)))",
  n_distinct_max_control = "across(v, n_distinct, max(i))",
  share_sum_control = "across(v, sum)"
)
named_probe <- function(text, share, how = c("margin", "oracle")) {
  how <- match.arg(how)
  force(text)
  force(share)
  function() {
    data <- cbind(frame("g"), sum = c(7, 8, 9), n_distinct = 1:3)
    step_env <- list2env(list(data = data, mean = 5))
    input <- eval(quote(dtplyr::lazy_dt(data)), step_env)
    if (share && how == "oracle") input <- as_tibble(input)
    env <- list2env(list(input = input, .x = 100), parent = globalenv())
    verb <- if (how == "oracle" && !share) "dplyr::summarise" else
      "marginplyr::summarize_with_margins"
    share_text <- if (share) ", p = marginplyr::share_of_total(v)"
    sorted(suppressWarnings(eval(
      parse(text = paste0(verb, "(input, ", text, share_text, ", .by = i)")),
      env
    )))
  }
}
named_share <- startsWith(names(named_calls), "share_")
probes <- c(
  probes,
  stats::setNames(
    Map(named_probe, named_calls, named_share),
    paste0("m:named|", names(named_calls))
  ),
  stats::setNames(
    Map(named_probe, named_calls, named_share, how = "oracle"),
    paste0(ifelse(named_share, "l:", "n:"), "named|", names(named_calls))
  )
)

argument_calls <- list(
  if_any = list("sum(if_any(v, ~ .x > 1))"),
  if_all = list("sum(if_all(c(v, i), ~ .x > 1))"),
  if_any_dot = list("sum(if_any(v, ~ . > 1))"),
  if_any_bound_control = list("sum(if_any(v, ~ .x > 1))", .x = 100),
  if_any_function = list("sum(if_any(v, \\(.x) .x > 1))"),
  if_any_function_dot = list("sum(if_any(v, \\(.) . > 1))"),
  if_any_control = list("sum(if_any(v, \\(z) z > 1))"),
  case_when_if_any =
    list("sum(case_when(if_any(v, ~ .x > 1) ~ 1, TRUE ~ 0))"),
  across = list("sum(across(v, ~ .x + 1))"),
  across_function = list("sum(across(c(v, i), \\(.x) .x + 1))"),
  across_function_bound =
    list("sum(across(c(v, i), \\(.x) .x + 1))", .x = 100),
  across_control = list("sum(across(v, \\(z) z + 1))"),
  share_if_any = list("sum(if_any(v, ~ .x > 1))"),
  share_across_function = list("sum(across(v, \\(.x) .x + 1))"),
  share_across_function_bound =
    list("sum(across(v, \\(.x) .x + 1))", .x = 100),
  share_across_control = list("sum(across(v, \\(z) z + 1))"),
  n_distinct_dot = list("n_distinct(.)", . = c(5, 5, 5)),
  n_distinct_dot_ns = list("dplyr::n_distinct(.)", . = c(5, 5, 5)),
  n_distinct_dot_nested = list("n_distinct(c(., 6))", . = c(5, 5, 5)),
  share_n_distinct_dot = list("n_distinct(.)", . = c(5, 5, 5)),
  n_distinct_x_control = list("n_distinct(.x)", .x = c(5, 5, 5)),
  quoted_paren = list("deparse(quote((sum)(v)))"),
  quoted_paren_class = list("class(quote((f)(z))[[1]])"),
  paren_not_function =
    list("tryCatch((max)(v), error = \\(e) 'none')", max = 5),
  quoted_data = list("deparse(list(quote(.data$v))[[1]])"),
  quoted_control = list("deparse(quote(sum(v)))")
)
argument_probe <- function(call, share, how = c("margin", "oracle")) {
  how <- match.arg(how)
  force(call)
  force(share)
  function() {
    env <- list2env(c(call[-1], list(data = frame("g"))), parent = globalenv())
    input <- eval(quote(dtplyr::lazy_dt(data)), env)
    if (share && how == "oracle") input <- as_tibble(input)
    env$input <- input
    verb <- if (how == "oracle" && !share) "dplyr::summarise" else
      "marginplyr::summarize_with_margins"
    text <- if (share) {
      paste0(
        "across(v, \\(x, n) sum(x) + n, n = %s), ",
        "p = marginplyr::share_of_total(v)"
      )
    } else {
      "across(v, \\(x, k, n) paste0(base::max(k), n), k = g, n = %s)"
    }
    sorted(suppressWarnings(eval(
      parse(text = paste0(verb, "(input, ", sprintf(text, call[[1]]),
                          ", .by = g)")),
      env
    )))
  }
}
argument_share <- startsWith(names(argument_calls), "share_")
probes <- c(
  probes,
  stats::setNames(
    Map(argument_probe, argument_calls, argument_share),
    paste0("m:argument|", names(argument_calls))
  ),
  stats::setNames(
    Map(argument_probe, argument_calls, argument_share, how = "oracle"),
    paste0(
      ifelse(argument_share, "l:", "n:"), "argument|", names(argument_calls)
    )
  )
)

beside_calls <- list(
  earlier = paste(
    "i = sum(v) * 10,",
    "across(v, \\(x, k, n) paste0(max(k), sum(n)), k = g, n = i)"
  ),
  earlier_unbound = paste(
    "total = sum(v),",
    "across(v, \\(x, k, n) paste0(max(k), n), k = g, n = total)"
  ),
  earlier_named =
    "i = sum(v) * 10, across(v, max, nchar(max(g)) + max(i))",
  earlier_same_across =
    "across(c(v, i), \\(x, k, n) paste0(max(k), sum(n)), k = g, n = v)",
  earlier_two_across = paste(
    "across(v, \\(x, k) paste0(max(k), sum(x)), k = g),",
    "across(i, \\(x, k, n) paste0(max(k), sum(n)), k = g, n = v * 2)"
  ),
  later_control = paste(
    "across(v, \\(x, k, n) paste0(max(k), sum(n)), k = g, n = i),",
    "i = sum(i) * 10"
  ),
  function_name_control = paste(
    "sum = sum(v),",
    "across(v, \\(x, k, n) paste0(max(k), n), k = g, n = sum(i))"
  ),
  expr_data = paste(
    "w = deparse(list(rlang::expr(.data$v))[[1]]),",
    "across(v, \\(x, k) max(k), k = g)"
  ),
  bquote_data = paste(
    "w = deparse(list(bquote(.data$v))[[1]]),",
    "across(v, \\(x, k) max(k), k = g)"
  ),
  formula_data = paste(
    "w = deparse(list(~ .data$v)[[1]]),",
    "across(v, \\(x, k) max(k), k = g)"
  ),
  quote_data_control = paste(
    "w = deparse(list(quote(.data$v))[[1]]),",
    "across(v, \\(x, k) max(k), k = g)"
  )
)
beside_probe <- function(text, verb) {
  force(text)
  force(verb)
  function() {
    env <- list2env(
      list(input = dtplyr::lazy_dt(frame("g"))), parent = globalenv()
    )
    sorted(eval(
      parse(text = paste0(verb, "(input, ", text, ", .by = g)")), env
    ))
  }
}
probes <- c(
  probes,
  stats::setNames(
    lapply(beside_calls, beside_probe, "marginplyr::summarize_with_margins"),
    paste0("m:beside|", names(beside_calls))
  ),
  stats::setNames(
    lapply(beside_calls, beside_probe, "dplyr::summarise"),
    paste0("n:beside|", names(beside_calls))
  )
)

arm_calls <- list(
  match_dot = "across(v, case_match, 1 ~ g * nrow(.), .default = 7)",
  match_dot_ns = "across(v, dplyr::case_match, 1 ~ g * nrow(.), .default = 7)",
  match_dot_list =
    "across(v, list(a = case_match), 1 ~ g * nrow(.), .default = 7)",
  match_dot_key_beside =
    "across(v, case_match, 1 ~ nrow(.) + 0, .default = g)",
  recode_dot = "across(v, recode_values, 1 ~ g * nrow(.), default = 7)",
  replace_dot = "across(v, replace_values, 1 ~ g * nrow(.))",
  nested_recode_dot = paste(
    "across(v, \\(x, k) k,",
    "k = max(recode_values(v, 1 ~ g * nrow(.), default = 7)))"
  ),
  nested_replace_when_dot = paste(
    "across(v, \\(x, k) k,",
    "k = max(replace_when(v, v > 0 ~ g * nrow(.))))"
  ),
  match_control = "across(v, case_match, 1 ~ g, .default = 7)",
  nested_match_dot_control = paste(
    "across(v, \\(x, k) k,",
    "k = max(case_match(v, 1 ~ g * nrow(.), .default = 7)))"
  ),
  lambda_dot_control =
    "across(v, \\(x, k) k, k = max(purrr::map_dbl(g, ~ . + 1)))"
)
arm_probe <- function(text, verb) {
  force(text)
  force(verb)
  function() {
    env <- list2env(
      list(input = dtplyr::lazy_dt(data.frame(g = c(1.5, 2.5), v = c(1, 4)))),
      parent = globalenv()
    )
    sorted(eval(
      parse(text = paste0(verb, "(input, ", text, ", .by = g)")), env
    ))
  }
}
probes <- c(
  probes,
  stats::setNames(
    lapply(arm_calls, arm_probe, "marginplyr::summarize_with_margins"),
    paste0("m:arm|", names(arm_calls))
  ),
  stats::setNames(
    lapply(arm_calls, arm_probe, "dplyr::summarise"),
    paste0("n:arm|", names(arm_calls))
  )
)

dot_calls <- list(
  sum = list("across(v, \\(x, k, n) sum(n), k = g, n = .)", 1),
  sum_inside = list("across(v, \\(x, k, n) sum(n), k = g, n = sum(.))", 1),
  sum_list = list("across(v, list(a = \\(x, k, n) sum(n)), k = g, n = .)", 1),
  sum_text = list("across(v, \\(x, k, n) sum(n), k = g, n = .)", "a"),
  max_text = list("across(v, \\(x, k, n) max(n), k = g, n = max(.))", "a"),
  length = list("across(v, \\(x, k, n) length(n), k = g, n = .)", "a"),
  names = list("across(v, \\(x, k, n) toString(names(n)), k = g, n = .)", "a"),
  nrow_control = list("across(v, \\(x, k, n) n, k = g, n = nrow(.))", "a"),
  name_control = list("across(v, \\(x, k, n) sum(n), k = g, n = v)", "a"),
  read_expr = list(paste(
    "across(v, \\(x, k, n) toString(deparse(n)), k = g,",
    "n = rlang::expr(.SD))"
  ), "a"),
  read_expr_dot = list(paste(
    "across(v, \\(x, k, n) toString(deparse(n)), k = g,",
    "n = rlang::expr(nrow(.)))"
  ), "a"),
  read_bquote = list(paste(
    "across(v, \\(x, k, n) toString(deparse(n)), k = g,",
    "n = bquote(nrow(.SD)))"
  ), "a"),
  read_formula = list(paste(
    "across(v, \\(x, k, n) toString(deparse(n)), k = g,",
    "n = list(~ .SD)[[1]])"
  ), "a"),
  read_body = list(paste(
    "across(v, \\(x, k, n) toString(deparse(n)), k = g,",
    "n = body(\\(z) nrow(.SD)))"
  ), "a"),
  read_alist = list(paste(
    "across(v, \\(x, k, n) toString(deparse(n)), k = g,",
    "n = alist(.SD)[[1]])"
  ), "a"),
  read_exprs = list(paste(
    "across(v, \\(x, k, n) toString(deparse(n)), k = g,",
    "n = rlang::exprs(.SD)[[1]])"
  ), "a"),
  read_expression = list(paste(
    "across(v, \\(x, k, n) toString(deparse(n)), k = g,",
    "n = expression(.SD)[[1]])"
  ), "a"),
  read_quote_control = list(paste(
    "across(v, \\(x, k, n) toString(deparse(n)), k = g,",
    "n = quote(nrow(.SD)))"
  ), "a"),
  written_sd = list(paste(
    "across(v, \\(x, k, n) deparse(substitute(n)), k = g,",
    "n = .SD)"
  ), "a"),
  written_sd_nrow = list(paste(
    "across(v, \\(x, k, n) deparse(substitute(n)), k = g,",
    "n = nrow(.SD))"
  ), "a"),
  written_dot = list(paste(
    "across(v, \\(x, k, n) deparse(substitute(n)), k = g,",
    "n = .)"
  ), "a"),
  written_dot_nrow = list(paste(
    "across(v, \\(x, k, n) deparse(substitute(n)), k = g,",
    "n = nrow(.))"
  ), "a"),
  written_control = list(paste(
    "across(v, \\(x, k, n) deparse(substitute(n)), k = g,",
    "n = sum(v))"
  ), "a")
)
dot_probe <- function(call, verb) {
  force(call)
  force(verb)
  function() {
    key <- if (is.numeric(call[[2]])) c(1, 1, 2) else c("a", "a", "b")
    env <- list2env(
      list(input = dtplyr::lazy_dt(data.frame(g = key, v = c(1, 2, 4)))),
      parent = globalenv()
    )
    sorted(eval(
      parse(text = paste0(verb, "(input, ", call[[1]], ", .by = g)")), env
    ))
  }
}
probes <- c(
  probes,
  stats::setNames(
    lapply(dot_calls, dot_probe, "marginplyr::summarize_with_margins"),
    paste0("m:dot|", names(dot_calls))
  ),
  stats::setNames(
    lapply(dot_calls, dot_probe, "dplyr::summarise"),
    paste0("n:dot|", names(dot_calls))
  )
)

sd_calls <- list(
  sd_formal =
    "across(v, \\(x, k, n) n, k = g, n = max(sapply(1, \\(.SD) .SD)))",
  sd_local = "across(v, \\(x, k, n) n, k = g, n = local({.SD <- 5; .SD}))",
  sd_field = "across(v, \\(x, k, n) n, k = g, n = list(.SD = 5)$.SD)",
  dot_expr =
    "across(v, \\(x, k, n) n, k = g, n = deparse(rlang::expr(.)))",
  dot_bquote = "across(v, \\(x, k, n) n, k = g, n = deparse(bquote(.)))",
  dot_get = paste(
    "across(v, \\(x, k, n) n, k = g,",
    "n = ncol(.) + sum(get('v', inherits = FALSE)))"
  ),
  dot_mget = paste(
    "across(v, \\(x, k, n) n, k = g,",
    "n = ncol(.) + sum(unlist(mget('v'))))"
  ),
  dot_exists = paste(
    "across(v, \\(x, k, n) n, k = g,",
    "n = ncol(.) + exists('v', inherits = FALSE))"
  ),
  dot_get_control =
    "across(v, \\(x, k, n) n, k = g, n = ncol(.) + sum(get('v')))",
  sd_control = "across(v, \\(x, k, n) n, k = g, n = ncol(.SD))",
  dot_control = "across(v, \\(x, k, n) n, k = g, n = ncol(.))",
  dot_nested_control =
    "across(v, \\(x, k, n) n, k = g, n = max(sapply(1:2, \\(z) ncol(.))))",
  dot_quote_control =
    "across(v, \\(x, k, n) n, k = g, n = deparse(quote(.)))",
  abort_message = paste(
    "across(v, \\(x, k) { eval(1); paste(max(k), .x,",
    "tryCatch(rlang::abort('mine'), error = conditionMessage)) }, k = g)"
  ),
  no_abort_control =
    "across(v, \\(x, k) { eval(1); paste(max(k), .x) }, k = g)"
)
sd_share_calls <- list(
  abort = "\\(x) tryCatch(rlang::abort('mine'), error = %h)",
  abort_control = "\\(x) tryCatch(stop('mine'), error = %h)"
)
sd_share_calls <- lapply(sd_share_calls, function(call) {
  handler <- "\\(e) if (conditionMessage(e) == 'mine') .x else 0"
  paste0(
    "across(v, ", sub("%h", handler, call, fixed = TRUE),
    "), p = share_of_total(v)"
  )
})
sd_probe <- function(text, verb, local = FALSE) {
  force(text)
  force(verb)
  force(local)
  function() {
    input <- data.frame(g = c("a", "a", "b"), v = c(1, 2, 4))
    if (!local) input <- dtplyr::lazy_dt(input)
    env <- list2env(list(input = input, .x = 5), parent = globalenv())
    sorted(eval(
      parse(text = paste0(verb, "(input, ", text, ", .by = g)")), env
    ))
  }
}
probes <- c(
  probes,
  stats::setNames(
    lapply(
      c(sd_calls, sd_share_calls), sd_probe,
      "marginplyr::summarize_with_margins"
    ),
    paste0("m:sd|", names(c(sd_calls, sd_share_calls)))
  ),
  stats::setNames(
    lapply(sd_calls, sd_probe, "dplyr::summarise"),
    paste0("n:sd|", names(sd_calls))
  ),
  stats::setNames(
    lapply(
      sd_share_calls, sd_probe, "marginplyr::summarize_with_margins", TRUE
    ),
    paste0("l:sd|", names(sd_share_calls))
  )
)
