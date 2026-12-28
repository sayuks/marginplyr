# Probes for `regression-sweep.R`: a dplyr or tidyr verb nested in a summary on
# a dtplyr step, whose arguments read the caller's variables (#2196). A
# `margins` probe is the Margin verb's result; its `native` twin binds native
# dtplyr's `summarise()` of each grouping set, and its `here` twin is the
# Margin verb's result where `lazy_dt()` is called beside the summary.
suppressMessages(library(dplyr))
`%!>%` <- magrittr::`%!>%`
# magrittr fixes the name.
`%T>%` <- magrittr::`%T>%` # nolint: object_name_linter.
`%$%` <- magrittr::`%$%`

home <- environment()
d <- data.frame(
  g = c("a", "a", "a", "b", "b"), h = c("p", "q", "q", "p", "p"),
  v = c(1, 2, 4, 8, 3), i = c(5, 3, 1, 2, 2)
)

groupings <- list(by = list("g"), rollup = list(c("g", "h"), "g", NULL))

callers <- list(
  k = 3, lookup = data.frame(aa = 1:4, v = c(1, 2, 3, 9)), cols = "aa",
  above = function(x) x > 3, cfg = list(min = 3), w0 = 2, nm = "v",
  nmk = "aa", rhs = data.frame(aa = c(2L, 3L), z = 5:6), i = 50, h = "zz",
  g = "b", .N = 77, .SD = 5, T = 0, shift = 3, print = 2, f = mean,
  `odd name` = 3, nothing = NULL, call = quote(v > 3), .x = 9, .y = 2,
  times = function(k) {
    force(k)
    function(x) x * k
  },
  over = function(k) {
    force(k)
    function(x) x > k
  },
  kit = list(f = function(x) x * 3, cols = "v", names = "{.col}_caller"),
  column = function() "v"
)
makers <- list(
  k = 1, lookup = data.frame(aa = c(4L, 4L, 4L), v = 7), cols = "v",
  above = function(x) x > 1, cfg = list(min = 1), w0 = 1, nm = "i",
  nmk = "v", rhs = data.frame(aa = 4L, z = 1L), shift = 1, print = 1, f = max,
  `odd name` = 1, nothing = 1, call = quote(v > 1), .x = 0, .y = 1,
  times = function(k) {
    force(k)
    function(x) x * k * 100
  },
  over = function(k) {
    force(k)
    function(x) x < k
  },
  kit = list(f = function(x) x * 100, cols = "i", names = "{.col}_maker"),
  column = function() "i"
)
modes <- list(
  same = function() {
    env <- rlang::env(home, !!!callers)
    list(caller = env, maker = env)
  },
  both = function() {
    list(caller = rlang::env(home, !!!callers),
         maker = rlang::env(home, !!!makers))
  },
  caller = function() {
    list(caller = rlang::env(home, !!!callers), maker = rlang::env(home))
  },
  maker = function() {
    list(caller = rlang::env(home), maker = rlang::env(home, !!!makers))
  },
  clash = function() {
    list(caller = rlang::env(home, !!!callers, aa = 100),
         maker = rlang::env(home, !!!makers, aa = 0))
  },
  parent = function() {
    outer <- rlang::env(home, !!!callers)
    list(caller = rlang::env(outer, k = 2), maker = rlang::env(home))
  }
)

sorted <- function(x) {
  x <- as.data.frame(x)
  x <- x[do.call(order, unname(lapply(x, as.character))), , drop = FALSE]
  rownames(x) <- NULL
  x
}
label_keys <- function(x, keys, held) {
  x <- as.data.frame(x)
  for (key in keys) {
    x[[key]] <- if (key %in% held) as.character(x[[key]]) else "Total"
  }
  x[c(keys, setdiff(names(x), keys))]
}
quosures <- function(dots, env) {
  lapply(dots, function(dot) {
    if (is.function(dot)) dot <- dot(env)
    rlang::new_quosure(dot, env = env)
  })
}
margins <- function(dots, grouping, mode, here = FALSE) {
  envs <- modes[[mode]]()
  if (here) envs$maker <- envs$caller
  step <- eval(quote(dtplyr::lazy_dt(d)), envs$maker)
  keys <- unique(unlist(groupings[[grouping]]))
  dots <- quosures(dots, envs$caller)
  out <- collect(if (grouping == "by") {
    marginplyr::summarize_with_margins(step, !!!dots, .by = "g")
  } else {
    marginplyr::summarize_with_margins(
      step, !!!dots,
      # Columns.
      .grouping = marginplyr::rollup(g, h) # nolint: object_usage_linter.
    )
  })
  sorted(label_keys(out, keys, keys))
}
native <- function(dots, grouping, mode) {
  envs <- modes[[mode]]()
  step <- eval(quote(dtplyr::lazy_dt(d)), envs$maker)
  keys <- unique(unlist(groupings[[grouping]]))
  sorted(do.call(rbind, lapply(groupings[[grouping]], function(held) {
    grouped <- if (length(held)) group_by(step, across(all_of(held))) else step
    label_keys(collect(ungroup(
      summarise(grouped, !!!quosures(dots, envs$caller))
    )), keys, held)
  })))
}

probes <- list()
triple <- function(name, dots, native_dots = dots, mode = names(modes),
                   grouping = names(groupings)) {
  force(dots)
  force(native_dots)
  for (one in grouping) for (other in mode) local({
    grouping <- one
    mode <- other
    label <- paste(name, mode, grouping, sep = ":")
    probes[[paste0("margins:", label)]] <<- function() {
      margins(dots, grouping, mode)
    }
    probes[[paste0("native:", label)]] <<- function() {
      native(native_dots, grouping, mode)
    }
    if (mode != "same") {
      probes[[paste0("here:", label)]] <<- function() {
        margins(dots, grouping, mode, here = TRUE)
      }
    }
  })
}
fill <- function(shape, ...) do.call(substitute, list(shape, list(...)))

# magrittr fixes the pipes' names, and their infix spellings are under test.
# nolint start: pipe_consistency_linter.
shapes <- alist(
  sd = nrow(filter(.SD, v > k)),
  sd_data = nrow(filter(.SD, .data$v > k)),
  sd_index = nrow(filter(.SD, .data[[nm]] > k)),
  env = nrow(filter(.SD, v > .env$k)),
  env_index = nrow(filter(.SD, v > .env[["k"]])),
  env_and_bare = nrow(filter(.SD, v > .env$k, v > k)),
  lookup = nrow(filter(lookup, aa > 2)),
  lookup_k = nrow(filter(lookup, aa >= k)),
  lookup_shared = nrow(filter(lookup, v > 2)),
  lookup_outer = nrow(filter(lookup, aa > max(i))),
  lookup_key = nrow(filter(lookup, g[1] == "a")),
  subset = nrow(subset(lookup, k >= 2)),
  named = nrow(filter(aa > 2, .data = lookup)),
  head = nrow(filter(.SD, above(v))),
  passed = nrow(filter(.SD, vapply(v, above, NA))),
  both_uses = nrow(filter(.SD, above(v), is.function(above))),
  dollar = nrow(filter(.SD, v > cfg$min)),
  dollar_input = nrow(filter(cfg$data, aa > 1)),
  index = nrow(filter(.SD, v > cfg[["min"]])),
  distinct = nrow(filter(.SD, v > n_distinct(k))),
  glue = nrow(filter(.SD, nchar(glue::glue("{k}")) == 1)),
  any = nrow(filter(lookup, if_any(all_of(cols), ~ .x > 2))),
  any_k = nrow(filter(lookup, if_any(everything(), ~ .x > k))),
  across = sum(unlist(mutate(lookup, across(all_of(cols), ~ .x * k)))),
  across_named = ncol(mutate(lookup, across(aa, f, .names = "{.col}_{nm}"))),
  across_fn = sum(unlist(summarise(lookup, across(everything(), f)))),
  pick = ncol(mutate(lookup, z = ncol(pick(all_of(cols))))),
  list_literal = sum(pull(
    mutate(.SD, across(v, list(a = function(x) x * k))), v_a
  )),
  list_literal_second = sum(pull(
    mutate(.SD, across(v, list(b = ~ .x, a = function(x) x * k))), v_a
  )),
  list_literal_summarise = pull(
    summarise(.SD, across(v, list(a = function(x) sum(x) * k))), v_a
  ),
  list_literal_any = nrow(filter(.SD, if_any(v, list(function(x) x > k)))),
  list_literal_select = sum(pull(
    mutate(select(.SD, v), across(v, list(a = function(x) x * k))), v_a
  )),
  list_name = sum(pull(mutate(.SD, across(v, list(a = f))), v_a)),
  name = sum(pull(mutate(.SD, across(v, f)), v)),
  name_pick = sum(pull(mutate(pick(v), across(v, f)), v)),
  list_literal_pick = sum(pull(
    mutate(pick(v), across(v, list(a = function(x) x * k))), v_a
  )),
  list_lambda = sum(pull(mutate(.SD, across(v, list(a = ~ .x * k))), v_a)),
  factory = sum(pull(mutate(.SD, across(v, times(k))), v)),
  factory_any = nrow(filter(.SD, if_any(v, over(k)))),
  factory_all = nrow(filter(.SD, if_all(v, over(k)))),
  factory_field = sum(pull(mutate(.SD, across(v, kit$f)), v)),
  factory_partial = sum(pull(
    mutate(.SD, across(v, purrr::partial(`*`, k))), v
  )),
  cols_field = nrow(filter(
    .SD, if_any(all_of(kit$cols), function(x) x > 2)
  )),
  cols_call = nrow(filter(
    .SD, if_any(all_of(column()), function(x) x > 2)
  )),
  cols_name = nrow(filter(.SD, if_any(all_of(nm), function(x) x > 2))),
  names_field = toString(names(
    mutate(.SD, across(v, sum, .names = kit$names))
  )),
  bare_literal = sum(pull(mutate(.SD, across(v, function(x) x * k)), v)),
  n_mask = nrow(filter(lookup, n() > k)),
  n_sd = nrow(filter(lookup, aa > .N)),
  table_column = data.table::as.data.table(lookup)[
    TRUE, nrow(filter(.SD, aa > min(i)))
  ],
  table_column_by = sum(data.table::as.data.table(lookup)[
    TRUE, nrow(filter(.SD, aa > min(i))), by = aa
  ]),
  table_formal = sum(vapply(1:2, function(k) {
    data.table::as.data.table(lookup)[TRUE, nrow(filter(.SD, aa > k))]
  }, 1L)),
  table_caller = data.table::as.data.table(lookup)[
    TRUE, nrow(filter(.SD, aa > k))
  ],
  sd_rows = nrow(filter(lookup, aa > nrow(.SD))),
  by_key = nrow(filter(lookup, .BY[[1L]] == "a")),
  true = nrow(
    # jarl-ignore true_false_symbol: The symbol is the case.
    filter(lookup, aa > 1 & T) # nolint: T_and_F_symbol_linter.
  ),
  wrapper = nrow(filter(lookup, aa > shift)),
  printed = nrow(filter(lookup, aa > print)),
  held = nrow(filter(lookup, h == "zz")),
  held_sd = nrow(filter(.SD, i < k)),
  mutate = sum(pull(mutate(lookup, z = aa * k), z)),
  mutate_then = nrow(filter(mutate(lookup, k = aa), k > 2)),
  mutate_own = sum(pull(mutate(lookup, k = aa, z = k * 2), z)),
  arrange = pull(arrange(lookup, desc(aa * k)), aa)[1],
  slice = nrow(slice(lookup, seq_len(w0))),
  slice_max = nrow(slice_max(lookup, aa, n = w0)),
  select = ncol(select(lookup, all_of(cols))),
  rename = names(rename(lookup, zz = all_of(cols)))[1],
  summarise = pull(summarise(lookup, z = sum(aa) * k), z),
  summarise_by = nrow(summarise(lookup, z = k, .by = aa)),
  count = nrow(count(lookup, aa > k)),
  distinct_verb = nrow(distinct(lookup, aa > k)),
  uncount = nrow(tidyr::uncount(lookup, aa + w0)),
  unnest = nrow(tidyr::unnest(tibble(aa = list(1:3)), all_of(cols))),
  join = nrow(filter(inner_join(lookup, rhs, by = "aa"), z > k)),
  twice = nrow(filter(filter(lookup, aa > 1), aa < k)),
  inner = nrow(filter(lookup, aa > nrow(filter(rhs, z > k + 2)))),
  column = nrow(filter(data.frame(k = 1:5), k > 3)),
  column_lookup = nrow(filter(data.frame(lookup = 1:5), lookup > w0)),
  made = nrow(filter(data.frame(aa = 1:9), aa > k)),
  row_index = nrow(filter(lookup[1:3, ], aa >= k)),
  odd_name = nrow(filter(.SD, v > `odd name`)),
  null_value = nrow(filter(lookup, is.null(nothing))),
  language_value = nrow(filter(.SD, eval(call))),
  pronoun_argument = nrow(filter(lookup, aa > .y)),
  made_v = nrow(filter(data.frame(x = v), x > k)),
  dot = nrow(filter(., v > k)),
  dot_owned = nrow(filter(lookup, aa > nrow(.))),
  pick_input = nrow(filter(pick(v), v > k)),
  assign = {
    # jarl-ignore implicit_assignment: The assignment is the case.
    z <- nrow(filter(kept <- lookup, aa > 2))
    z + nrow(kept)
  },
  assigned = {
    k <- 2
    nrow(filter(lookup, aa > k))
  },
  local = local({
    k <- 2
    nrow(filter(lookup, aa > k))
  }),
  literal = sum(vapply(1:2, function(k) nrow(filter(lookup, aa > k)), 1L)),
  literal_free = sum(vapply(1:2, function(y) nrow(filter(lookup, aa > k)), 1L)),
  literal_default = (function(y = nrow(filter(lookup, aa > k))) y)(),
  # data.table fixes the name.
  literal_sd = sum(vapply(1:2, function(.SD) { # nolint: object_name_linter.
    nrow(filter(lookup, aa > k))
  }, 1L)),
  lambda = sum(purrr::map_int(1:2, ~ nrow(filter(lookup, aa > .x + k - 2)))),
  inner_literal = nrow(filter(lookup, vapply(aa, function(k) k > 2, NA))),
  inner_literal_free = nrow(filter(lookup, vapply(aa, function(y) y > k, NA))),
  inner_quote = nrow(filter(lookup, eval(quote(aa > k)))),
  inner_get = nrow(filter(.SD, v > get("k"))),
  lazy = nrow(collect(filter(dtplyr::lazy_dt(lookup), aa > k))),
  pipe = lookup %>% filter(aa > k - 1) %>% nrow(),
  pipe_eager = lookup %!>% filter(aa > k - 1) %!>% nrow(),
  pipe_tee = nrow(lookup %T>% filter(aa > k)),
  pipe_expose = nrow(filter(lookup, aa > 2)) %>% `+`(k),
  pipe_exposed = lookup %$% nrow(filter(data.frame(x = aa), x > k)),
  pipe_native = lookup |> filter(aa > k - 1) |> nrow(),
  pipe_written = lookup %>% filter(., aa > k - 1) %>% nrow(),
  pipe_dot = lookup %>% filter(aa > nrow(.) - k) %>% nrow(),
  pipe_late = lookup %>% head(k) %>% filter(aa > 1) %>% nrow(),
  pipe_sequence = (. %>% filter(aa > k - 1) %>% nrow())(lookup),
  pipe_sd = .SD %>% filter(v > k) %>% nrow(),
  pipe_column = data.frame(k = 1:5) %>% filter(k > 3) %>% nrow(),
  plain = sum(v > k),
  plain_head = sum(above(v)),
  plain_dollar = sum(v > cfg$min),
  minus = n() - nrow(filter(.SD, v > k)),
  condition = if (n() > 1) nrow(filter(lookup, aa >= k)) else 0L
)
for (shape in names(shapes)) {
  triple(paste0("shape:", shape), list(w = shapes[[shape]]))
}

injected <- list(
  value = function(env) {
    rlang::expr(nrow(filter(.SD, v > !!get0("k", env, ifnotfound = 9))))
  },
  frame = function(env) {
    rlang::expr(nrow(filter(!!lookup_of(env), aa > k)))
  },
  quosure = function(env) {
    rlang::expr(nrow(filter(.SD, !!rlang::new_quosure(quote(v > k), env))))
  },
  quosure_env = function(env) {
    other <- rlang::new_quosure(quote(v > k), rlang::env(home, k = 2))
    rlang::expr(nrow(filter(.SD, !!other)))
  },
  quosure_shared = function(env) {
    other <- rlang::new_quosure(quote(aa > k), rlang::env(home, k = 1))
    rlang::expr(nrow(filter(lookup, !!other, aa < k + 1)))
  },
  quosure_input = function(env) {
    other <- rlang::new_quosure(quote(lookup), rlang::env(home, lookup = d))
    rlang::expr(nrow(filter(!!other, v > k)))
  },
  quosure_verb = function(env) {
    other <- rlang::new_quosure(
      quote(nrow(filter(lookup, aa > k))),
      rlang::env(home, k = 1, lookup = data.frame(aa = 1:9))
    )
    rlang::expr(!!other + k)
  },
  verb_function = function(env) {
    rlang::expr(nrow((!!dplyr::filter)(lookup, aa > k)))
  },
  object = function(env) {
    rlang::expr(nrow(filter(.SD, (!!function(x, y) x > y)(v, k))))
  },
  symbol = function(env) {
    rlang::expr(nrow(filter(.SD, v > !!rlang::sym("k"))))
  }
)
lookup_of <- function(env) {
  get0("lookup", env, ifnotfound = data.frame(aa = 1:3))
}
for (shape in names(injected)) {
  triple(paste0("injected:", shape), list(w = injected[[shape]]))
}

verbs <- alist(
  sd = nrow(filter(.SD, v > k)),
  lookup = nrow(filter(lookup, aa >= k)),
  pipe = lookup %>% filter(aa >= k) %>% nrow(),
  dot = nrow(filter(., v > k))
)
places <- list(
  across = quote(across(v, ~ X)),
  across_x = quote(across(v, ~ X + .x[1])),
  across_list = quote(across(v, list(a = ~ X, b = max))),
  across_literal = quote(across(v, function(z) X)),
  across_list_literal = quote(across(v, list(a = function(z) X))),
  across_call = quote(across(v, identity(~ X))),
  across_braces = quote(across(v, {
    ~ X
  })),
  across_condition = quote(across(
    v,
    # jarl-ignore if_always_true: The literal condition is the input.
    if (TRUE) ~ X
  )),
  across_paren = quote(across(v, (~ X))),
  across_call_literal = quote(across(v, identity(function(z) X))),
  across_forwarded = quote(across(v, function(z, n) n, n = X)),
  across_forwarded_key = quote(
    across(v, function(z, k, n) paste(n, k[1]), k = g, n = X)
  ),
  across_formal = quote(across(v, list(a = function(k) X))),
  across_helper = quote(across(v, ~ if_any(c(v, i), ~ .x > X))),
  if_any = quote(sum(if_any(c(v, i), ~ .x > X))),
  case_when = quote(case_when(n() > 2 ~ X, TRUE ~ 0L)),
  braces = quote({
    n <- X
    n + 1
  }),
  key = quote(paste(g[1], X)),
  list_column = quote(list(X)),
  inner = quote(nrow(filter(lookup, aa > X))),
  expose = quote(lookup %$% {
    X
  })
)
for (place in names(places)) for (verb in names(verbs)) {
  dots <- list(fill(places[[place]], X = verbs[[verb]]))
  if (!startsWith(place, "across")) names(dots) <- "w"
  triple(paste("place", place, verb, sep = ":"), dots,
         mode = c("same", "both", "caller"))
}

for (verb in names(verbs)) {
  expr <- verbs[[verb]]
  beside <- list(
    source = list(w = expr, p = quote(marginplyr::share_of_total(w))),
    parent = list(w = expr, p = quote(marginplyr::share_of_parent(w))),
    beside = list(w = expr, s = quote(sum(v)),
                  p = quote(marginplyr::share_of_total(s))),
    across = list(fill(quote(across(v, ~ X)), X = expr),
                  p = quote(marginplyr::share_of_total(v))),
    helper = list(w = expr, p = quote(marginplyr::grouping_bit(g))),
    earlier = list(w = expr, x = fill(quote(X + w), X = expr))
  )
  for (what in names(beside)) for (mode in c("same", "both", "caller")) local({
    name <- paste("beside", what, verb, mode, "rollup", sep = ":")
    written <- beside[[what]]
    one <- mode
    probes[[paste0("margins:", name)]] <<- function() {
      out <- margins(written, "rollup", one)
      out[setdiff(names(out), "p")]
    }
    probes[[paste0("native:", name)]] <<- function() {
      native(written[setdiff(seq_along(written),
                             which(names(written) == "p"))], "rollup", one)
    }
  })
}

timing <- function(summarize) {
  force(summarize)
  function(change) {
    env <- rlang::env(home, !!!callers)
    step <- eval(quote(dtplyr::lazy_dt(d)), rlang::env(home))
    out <- summarize(step, rlang::new_quosure(
      quote(nrow(filter(.SD, v > k))), env
    ))
    change(env)
    sorted(collect(out))
  }
}
for (side in c("margins", "native")) local({
  summarize <- if (side == "margins") {
    function(step, dot) {
      marginplyr::summarize_with_margins(step, w = !!dot, .by = g)
    }
  } else {
    function(step, dot) summarise(step, w = !!dot, .by = g)
  }
  run <- timing(summarize)
  probes[[paste0(side, ":time:reassigned")]] <<- function() {
    # jarl-ignore implicit_assignment: The function reassigns the variable.
    run(function(env) env$k <- 1)
  }
  probes[[paste0(side, ":time:removed")]] <<- function() {
    run(function(env) rm("k", envir = env))
  }
  probes[[paste0(side, ":time:reassigned_same")]] <<- function() {
    env <- rlang::env(home, !!!callers)
    step <- eval(quote(dtplyr::lazy_dt(d)), env)
    out <- summarize(step, rlang::new_quosure(
      quote(nrow(filter(.SD, v > k))), env
    ))
    env$k <- 1
    sorted(collect(out))
  }
  probes[[paste0(side, ":time:loop")]] <<- function() {
    step <- dtplyr::lazy_dt(d)
    out <- list()
    for (k in 1:3) {
      out[[k]] <- summarize(step, quo(nrow(filter(.SD, v > k))))
    }
    lapply(out, function(one) sorted(collect(one)))
  }
  probes[[paste0(side, ":time:two_frames")]] <<- function() {
    step <- dtplyr::lazy_dt(d)
    one <- function(x, k) summarize(x, quo(nrow(filter(.SD, v > k))))
    sorted(bind_rows(collect(one(step, 1)), collect(one(step, 3))))
  }
  probes[[paste0(side, ":time:later_step")]] <<- function() {
    step <- dtplyr::lazy_dt(d)
    one <- function(x, k) summarize(x, quo(nrow(filter(.SD, v > k))))
    sorted(collect(mutate(one(step, 3), z = exists("k", inherits = FALSE))))
  }
  probes[[paste0(side, ":time:promise")]] <<- function() {
    step <- dtplyr::lazy_dt(d)
    one <- function(x, k) summarize(x, quo(nrow(filter(.SD, v > k))))
    sorted(collect(one(step, 1 + 2)))
  }
  probes[[paste0(side, ":time:failing_promise")]] <<- function() {
    step <- dtplyr::lazy_dt(d)
    one <- function(x, k) {
      summarize(x, quo(nrow(filter(data.frame(k = 1:5), k > 3))))
    }
    sorted(collect(one(step, stop("no value"))))
  }
  probes[[paste0(side, ":time:missing_read")]] <<- function() {
    k <- 1
    step <- dtplyr::lazy_dt(d)
    one <- function(x, k) summarize(x, quo(nrow(filter(.SD, v > k))))
    sorted(collect(one(step)))
  }
  probes[[paste0(side, ":time:dots_same")]] <<- function() {
    one <- function(d, ...) {
      step <- dtplyr::lazy_dt(d)
      summarize(step, quo(nrow(filter(.SD, ...))))
    }
    sorted(collect(one(d, v > 2)))
  }
  probes[[paste0(side, ":time:missing_argument")]] <<- function() {
    step <- dtplyr::lazy_dt(d)
    one <- function(x, k) {
      summarize(x, quo(nrow(filter(data.frame(k = 1:5), k > 3))))
    }
    sorted(collect(one(step)))
  }
  probes[[paste0(side, ":time:counter")]] <<- function() {
    k <- 1
    up <- function(x) {
      k <<- k + 1
      x
    }
    step <- dtplyr::lazy_dt(d)
    sorted(collect(summarize(step, quo(nrow(filter(up(.SD), v > k))))))
  }
  probes[[paste0(side, ":time:assigned_outside")]] <<- function() {
    k <- 1
    step <- dtplyr::lazy_dt(d)
    collect(summarize(step, quo(nrow(filter(.SD, {
      k <<- k + 1
      v > k
    })))))
    k
  }
  probes[[paste0(side, ":time:global")]] <<- function() {
    assign("k_probe", 3, envir = globalenv())
    on.exit(rm("k_probe", envir = globalenv()))
    step <- eval(quote(dtplyr::lazy_dt(d)), rlang::env(home, k_probe = 1))
    out <- summarize(step, rlang::new_quosure(
      quote(nrow(filter(.SD, v > k_probe))), globalenv()
    ))
    sorted(collect(out))
  }
})

modes$hidden <- function() {
  outer <- rlang::env(home, !!!callers, up = function(x, k) x * k)
  list(caller = rlang::env(outer, times = 5, over = 5, up = 5),
       maker = rlang::env(home, !!!makers, up = function(x, k) x * k * 100))
}
modes$hidden_caller <- function() {
  list(caller = modes$hidden()$caller, maker = rlang::env(home))
}
hidden <- alist(
  factory = sum(pull(mutate(.SD, across(v, times(k))), v)),
  factory_entry = sum(pull(mutate(.SD, across(v, list(a = times(k)))), v_a)),
  factory_any = nrow(filter(.SD, if_any(v, over(k)))),
  factory_all = nrow(filter(.SD, if_all(v, over(k)))),
  lambda = sum(pull(mutate(.SD, across(v, ~ up(.x, k))), v)),
  literal = sum(pull(mutate(.SD, across(v, function(x) up(x, k))), v)),
  literal_entry = sum(pull(
    mutate(.SD, across(v, list(a = function(x) up(x, k)))), v_a
  )),
  frame = sum(pull(mutate(lookup, across(aa, ~ up(.x, k))), aa)),
  both_uses = sum(pull(mutate(lookup, across(aa, ~ up(.x, up))), aa)),
  outside = sum(pull(mutate(.SD, z = up(v, k)), z)),
  value = nrow(filter(.SD, v < up))
)
for (shape in names(hidden)) {
  triple(paste0("hidden:", shape), list(w = hidden[[shape]]),
         mode = c("hidden", "hidden_caller"))
}

outside <- alist(
  count = nrow(filter(.SD, {
    k <<- k + 1
    v < k
  })),
  literal = nrow(filter(.SD, vapply(v, function(z) {
    k <<- k + 1
    z < k
  }, NA))),
  input = nrow(filter({
    w0 <<- w0 + 1
    lookup
  }, aa > w0 - 2)),
  frame = nrow(filter(lookup, {
    k <<- k + length(v)
    aa < k - 4
  })),
  part = nrow(filter(.SD, {
    w0[[1]] <<- length(v) + max(w0)
    v < w0
  })),
  uncount = nrow(tidyr::uncount(lookup, {
    w0 <<- w0 + 1
    rep(w0, n())
  })),
  field = length(filter(.SD, {
    k <<- k + 1
    v < k
  })$v),
  formal = nrow(filter(lookup, vapply(aa, function(k) {
    # The assignment is the case.
    (function() k <<- k + 1)() # nolint: assignment_linter.
    k > 3
  }, NA))),
  default = nrow(filter(.SD, vapply(v, function(z, m = {
    k <<- k + 1
    k
  }) {
    z > m && z > k
  }, NA))),
  in_input = nrow(filter(filter(.SD, {
    k <<- k + 1
    TRUE
  }), v > k)),
  round_input = nrow(filter(filter(.SD, v > k), {
    k <<- k + 1
    TRUE
  })),
  in_argument = nrow(filter(.SD, v > nrow(filter(lookup, {
    k <<- k + 1
    aa > k
  })))),
  round_argument = nrow(filter(.SD, v > nrow(filter(lookup, aa > k)), {
    k <<- k + 1
    TRUE
  })),
  local = nrow(filter(.SD, vapply(v, function(z) {
    total <- 0
    lapply(1:2, function(j) {
      total <<- total + j
    })
    z > total - 3 + k
  }, NA))),
  local_frame = nrow(filter(lookup, {
    caught <- FALSE
    tryCatch(stop("x"), error = function(cnd) {
      caught <<- TRUE
    })
    caught & aa >= k
  })),
  local_part = nrow(filter(lookup, {
    kept <- list()
    lapply(1:2, function(j) {
      kept[[j]] <<- j
    })
    aa > length(kept) - 2 + k
  })),
  local_formal = nrow(filter(lookup, vapply(aa, function(total) {
    lapply(1, function(j) {
      total <<- total + j
    })
    total > k + 1
  }, NA))),
  local_input = sum(pull(mutate(filter(lookup, {
    caught <- FALSE
    lapply(1, function(j) {
      caught <<- TRUE
    })
    caught
  }), z = aa * k), z)),
  local_count = nrow(filter(.SD, {
    count <- 0
    lapply(1:2, function(j) {
      count <<- count + j
    })
    v > count - 3 + k
  })),
  locked = nrow(filter(.SD, {
    count <<- 5
    v > k
  }))
)
outside <- c(outside, list(
  quosure = function(env) {
    one <- rlang::new_quosure(quote({
      k <<- k + 1
      TRUE
    }), env)
    rlang::expr(nrow(filter(.SD, !!one, v > k)))
  },
  quosure_apart = function(env) {
    one <- rlang::new_quosure(quote({
      w0 <<- w0 + 1
      TRUE
    }), env)
    rlang::expr(nrow(filter(.SD, !!one, v > k)))
  },
  local_quosure = function(env) {
    one <- rlang::new_quosure(quote({
      caught <- FALSE
      lapply(1, function(j) {
        caught <<- TRUE
      })
      caught
    }), env)
    rlang::expr(nrow(filter(lookup, !!one, aa >= k)))
  }
))
for (shape in names(outside)) {
  triple(paste0("outside:", shape), list(w = outside[[shape]]),
         mode = c("same", "both", "caller"))
}
modes$counted <- function() {
  list(caller = rlang::env(home, !!!callers, count = 0),
       maker = rlang::env(home, !!!makers))
}
triple("outside:local_count", list(w = outside$local_count), mode = "counted")
# nolint end
