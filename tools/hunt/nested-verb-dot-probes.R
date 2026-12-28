# Probes for `regression-sweep.R`: a dplyr verb nested in a summary on a dtplyr
# step, whose input reads `.` or `pick()` (#2157). A `margins` probe is the
# Margin verb's result; its `native` twin binds native dtplyr's `summarise()`
# of each grouping set, without the outputs dtplyr has no counterpart for. In a
# shape, `X` stands for the input or the verb that `fill()` puts there.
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
other <- data.frame(aa = 1:4, v = c(1, 2, 3, 9))

groupings <- list(
  by = list(quote(list(.by = g)), list("g")),
  rollup = list(
    quote(list(.grouping = marginplyr::rollup(g, h))),
    list(c("g", "h"), "g", NULL)
  )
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
margins <- function(dots, grouping, env = home, step = NULL) {
  if (is.null(step)) step <- eval(quote(dtplyr::lazy_dt(d)), env)
  dots <- lapply(dots, rlang::new_quosure, env = env)
  keys <- unique(unlist(groupings[[grouping]][[2L]]))
  out <- collect(rlang::inject(marginplyr::summarize_with_margins(
    step, !!!dots, !!!as.list(groupings[[grouping]][[1L]])[-1L]
  )))
  sorted(label_keys(out, keys, keys))
}
native <- function(dots, grouping, env = home, step = NULL) {
  if (is.null(step)) step <- eval(quote(dtplyr::lazy_dt(d)), env)
  dots <- lapply(dots, rlang::new_quosure, env = env)
  keys <- unique(unlist(groupings[[grouping]][[2L]]))
  sorted(do.call(rbind, lapply(groupings[[grouping]][[2L]], function(held) {
    grouped <- if (length(held)) group_by(step, across(all_of(held))) else step
    label_keys(collect(ungroup(summarise(grouped, !!!dots))), keys, held)
  })))
}

probes <- list()
pair <- function(name, dots, native_dots = dots, grouping = names(groupings),
                 env = function() home) {
  force(dots)
  force(native_dots)
  force(env)
  for (one in grouping) local({
    grouping <- one
    probes[[paste("margins", name, grouping, sep = ":")]] <<- function() {
      margins(dots, grouping, env())
    }
    probes[[paste("native", name, grouping, sep = ":")]] <<- function() {
      native(native_dots, grouping, env())
    }
  })
}
fill <- function(shape, ...) do.call(substitute, list(shape, list(...)))

# magrittr fixes the pipes' names, and their infix spellings are under test.
# nolint start: pipe_consistency_linter.
inputs <- list(
  dot = quote(.),
  sd = quote(.SD),
  frame = quote(as.data.frame(.)),
  braces = quote({
    .
  }),
  head = quote(head(., 2)),
  head_n = quote(head(., n() - 1)),
  subset = quote(subset(., v > 1)),
  bind = quote(bind_rows(., other)),
  join = quote(inner_join(., other, by = "v")),
  verb = quote(filter(., v > 1)),
  piped = quote(. %>% head(2)),
  piped_frame = quote(as.data.frame(.) %>% head(2)),
  exposed = quote(. %$% data.frame(v = v)),
  exposed_frame = quote(as.data.frame(.) %$% data.frame(v = v)),
  conditional = quote(if (n() > 1) . else head(., 1)),
  pick = quote(pick(v, i)),
  pick_all = quote(pick(everything())),
  dollar = quote(list(a = .)$a),
  in_body = quote((function(z) z)(.)),
  rebound = quote((function(.) .)(other)),
  other = quote(other),
  other_column = quote(data.frame(v = v)),
  indexed = quote(.[seq_len(1), ])
)
operations <- list(
  filter = quote(nrow(filter(X, v > 1))),
  filter_n = quote(nrow(filter(X, n() > 2))),
  filter_mean = quote(nrow(filter(X, v > mean(v)))),
  filter_row = quote(nrow(filter(X, row_number() == 1))),
  filter_any = quote(nrow(filter(X, if_any(everything(), ~ .x > 3)))),
  filter_any_v = quote(nrow(filter(X, if_any(v, ~ .x > 3)))),
  filter_all = quote(nrow(filter(X, if_all(c(v, i), ~ . > 1)))),
  filter_named = quote(nrow(filter(v > 1, .data = X))),
  filter_dot_literal = quote(nrow(filter(X, vapply(v, function(.) . > 1, NA)))),
  filter_owned_dot = quote(nrow(filter(X, v > nrow(.)))),
  filter_by = quote(nrow(filter(X, v == max(v), .by = i))),
  filter_native_pipe = quote(X |> filter(v > 1) |> nrow()),
  filter_pipe = quote(X %>% filter(v > 1) %>% nrow()),
  filter_pipe_any = quote(
    X %>% filter(v > 1, if_any(everything(), ~ .x > 3)) %>% nrow()
  ),
  filter_pipe_written = quote(X %>% filter(., v > 1) %>% nrow()),
  filter_pipe_eager = quote(X %!>% filter(v > 1) %!>% nrow()),
  filter_pipe_tee = quote(nrow(X %T>% filter(v > 1))),
  filter_pipe_late = quote(X %>% head(3) %>% filter(v > 1) %>% nrow()),
  filter_pipe_dot = quote(
    X %>% filter(v > 1) %>% head(nrow(.) - 1L) %>% nrow()
  ),
  pull_filter = quote(sum(pull(filter(X, v > 1), v))),
  slice = quote(nrow(slice(X, 1))),
  slice_max = quote(sum(pull(slice_max(X, v, n = 1), v))),
  arrange = quote(paste(pull(arrange(X, desc(v)), v), collapse = " ")),
  mutate = quote(sum(pull(mutate(X, z = v * 2), z))),
  mutate_across = quote(sum(pull(mutate(X, across(v, ~ .x * 2)), v))),
  mutate_all = quote(ncol(mutate(X, across(everything(), as.character)))),
  mutate_row_filter = quote(
    sum(pull(mutate(filter(X, v > 1), z = row_number()), z))
  ),
  mutate_if_else = quote(sum(pull(mutate(X, z = if_else(v > 1, 1, 0)), z))),
  mutate_case = quote(sum(pull(mutate(X, z = case_when(
    v > 1 ~ 1, TRUE ~ 0
  )), z))),
  select = quote(ncol(select(X, v))),
  summarise = quote(pull(summarise(X, z = max(v)), z)),
  summarise_by = quote(nrow(summarise(X, z = sum(v), .by = i))),
  summarise_across = quote(sum(unlist(summarise(X, across(c(v, i), max))))),
  count = quote(nrow(count(X, v))),
  distinct = quote(nrow(distinct(X, i))),
  group_split = quote(length(group_split(X, i))),
  uncount = quote(nrow(tidyr::uncount(X, i))),
  own_pick = quote(nrow(filter(X, ncol(pick(everything())) > 1))),
  held_key = quote(nrow(filter(X, g == "a"))),
  held_key_after = quote(nrow(filter(filter(X, v > 1), g == "a"))),
  held_key_value = quote(nrow(reframe(X, z = g))),
  dollar = quote(sum(filter(X, v > 1)$v)),
  index = quote(sum(filter(X, v > 1)[["v"]])),
  plain = quote(nrow(subset(X, v > 1)))
)
for (operation in names(operations)) for (input in names(inputs)) {
  pair(
    paste("cross", operation, input, sep = ":"),
    list(w = fill(operations[[operation]], X = inputs[[input]]))
  )
}

places <- list(
  minus = quote(n() - X),
  braces = quote({
    n <- X
    n + 1
  }),
  condition = quote(if (n() > 2) X else 0L),
  case_when = quote(case_when(n() > 2 ~ X, TRUE ~ 0L)),
  literal = quote(sum(vapply(1:2, function(z) X, 1L))),
  literal_dot = quote(sum(vapply(list(other), function(.) X, 1L))),
  lambda = quote(sum(vapply(list(other), rlang::as_function(~ X), 1L))),
  purrr = quote(sum(purrr::map_int(list(other), ~ X))),
  applied = quote((function(z) z)(X)),
  local = quote(local({
    . <- other
    X
  })),
  assigned = quote({
    . <- other
    X
  }),
  with = quote(with(list(. = other), X)),
  pipe_right = quote(other %>% head(X) %>% nrow()),
  pipe_braces = quote(other %>% {
    X
  }),
  sequence = quote((. %>% {
    X
  })(other)),
  quoted = quote(length(all.names(quote(X)))),
  list_column = quote(list(X)),
  inner = quote(nrow(filter(other, aa > X))),
  in_across = quote(across(v, ~ X)),
  in_across_list = quote(across(v, list(a = ~ X, b = max))),
  in_across_literal = quote(across(v, function(z) X)),
  in_across_list_literal = quote(across(v, list(a = function(z) X))),
  in_across_formal = quote(across(v, list(a = function(.) sum(.) + X))),
  forwarded = quote(across(v, function(z, n) n, n = X)),
  forwarded_key = quote(across(v, function(z, k, n) n, k = g, n = X)),
  forwarded_literal = quote(across(v, function(z, f) f(1), f = function(z) X)),
  literal_dot_parens = quote(
    sum(vapply(list(other), (function(.) X), 1L))
  )
)
verbs <- list(
  dot = quote(nrow(filter(., v > 1))),
  frame = quote(nrow(filter(as.data.frame(.), v > 1))),
  any = quote(nrow(filter(., if_any(everything(), ~ .x > 3)))),
  pipe = quote(filter(., v > 1) %>% nrow()),
  led = quote(as.data.frame(.) %>% filter(v > 1) %>% nrow()),
  sequence = quote(. %>% filter(v > 1) %>% nrow()),
  sd = quote(nrow(filter(.SD, v > 1))),
  pick = quote(nrow(filter(pick(v), v > 1))),
  other = quote(nrow(filter(other, aa > 1)))
)
for (place in names(places)) for (verb in names(verbs)) {
  dots <- list(fill(places[[place]], X = verbs[[verb]]))
  if (!grepl("across|forwarded", place)) names(dots) <- "w"
  pair(paste("place", place, verb, sep = ":"), dots)
}

callers <- list(
  dot = function() rlang::env(home, . = data.frame(v = rep(9, 4))),
  dot_list = function() rlang::env(home, . = list(d = other)),
  threshold = function() rlang::env(home, k = 2),
  column = function() rlang::env(home, v = 0, i = 0)
)
caller_shapes <- c(verbs, list(
  field = quote(nrow(filter(.$d, aa > 1))),
  threshold = quote(nrow(filter(., v > k))),
  threshold_env = quote(nrow(filter(., v > !!quote(k)))),
  column = quote(nrow(filter(data.frame(. = 1:3), . > 1))),
  owned = quote(nrow(filter(other, aa > nrow(.)))),
  unevaluated = quote(length(quote(filter(., v > 1))))
))
for (caller in names(callers)) for (shape in names(caller_shapes)) {
  pair(paste("caller", caller, shape, sep = ":"),
       list(w = caller_shapes[[shape]]), env = callers[[caller]])
}

for (verb in names(verbs)) {
  expr <- verbs[[verb]]
  beside <- list(
    source = list(
      list(w = expr, p = quote(marginplyr::share_of_total(w))), list(w = expr)
    ),
    parent = list(
      list(w = expr, p = quote(marginplyr::share_of_parent(w))), list(w = expr)
    ),
    beside = list(
      list(
        w = expr, s = quote(sum(v)), p = quote(marginplyr::share_of_total(s))
      ),
      list(w = expr, s = quote(sum(v)))
    ),
    across = list(
      list(fill(quote(across(v, function(z, n) n, n = X)), X = expr),
           p = quote(marginplyr::share_of_total(v))),
      list(fill(quote(across(v, function(z, n) n, n = X)), X = expr))
    ),
    helper = list(
      list(w = expr, p = quote(marginplyr::grouping_bit(g))), list(w = expr)
    )
  )
  for (what in names(beside)) local({
    name <- paste("beside", what, verb, sep = ":")
    written <- beside[[what]][[1L]]
    twin <- beside[[what]][[2L]]
    probes[[paste0("margins:", name)]] <<- function() {
      out <- margins(written, "rollup")
      out[setdiff(names(out), "p")]
    }
    probes[[paste0("native:", name)]] <<- function() native(twin, "rollup")
  })
}
probes[["margins:helper:input"]] <- function() {
  margins(list(w = quote(nrow(filter(
    head(., 3 - marginplyr::grouping_bit(g)), v > 1
  )))), "rollup")
}
probes[["margins:helper:owned"]] <- function() {
  margins(
    list(w = quote(nrow(filter(., v > marginplyr::grouping_bit(g))))), "rollup"
  )
}
elsewhere <- function() rlang::env(home, k = 2, frame = other)
owned_verbs <- list(
  count = quote(nrow(filter(X, v > nrow(filter(frame, aa > k))))),
  pull = quote(nrow(filter(X, v %in% pull(filter(frame, aa > k), v)))),
  literal = quote(nrow(filter(X, v > nrow(filter(frame, aa > 2))))),
  mutate = quote(sum(pull(mutate(X, z = nrow(filter(frame, aa > k))), z))),
  pipe = quote(nrow(filter(X, v %in% (frame %>% filter(aa > k) %>% pull(v))))),
  piped = quote(X %>% filter(v > nrow(filter(frame, aa > k))) %>% nrow()),
  any = quote(nrow(filter(X, v > nrow(filter(
    frame, if_any(everything(), ~ .x > k)
  ))))),
  lambda = quote(nrow(filter(X, v > sum(vapply(
    list(frame), function(.) nrow(filter(., aa > k)), 1L
  ))))),
  written = quote(nrow(filter(X, v %in% (
    frame %>% filter(., aa > k) %>% pull(v)
  )))),
  threshold = quote(nrow(filter(X, v > k)))
)
for (shape in names(owned_verbs)) for (input in c("pick", "frame", "sd")) {
  for (one in names(groupings)) local({
    name <- paste("elsewhere", shape, input, one, sep = ":")
    dots <- list(w = fill(owned_verbs[[shape]], X = inputs[[input]]))
    grouping <- one
    probes[[paste0("margins:", name)]] <<- function() {
      margins(dots, grouping, elsewhere(), dtplyr::lazy_dt(d))
    }
    probes[[paste0("native:", name)]] <<- function() {
      native(dots, grouping, elsewhere(), dtplyr::lazy_dt(d))
    }
  })
}
for (shape in names(owned_verbs)) for (one in names(groupings)) local({
  name <- paste("shadowed", shape, one, sep = ":")
  dots <- list(w = fill(owned_verbs[[shape]], X = inputs[["pick"]]))
  grouping <- one
  step <- eval(
    quote(dtplyr::lazy_dt(d)), rlang::env(home, k = 0, frame = other[1:3, ])
  )
  probes[[paste0("margins:", name)]] <<- function() {
    margins(dots, grouping, elsewhere(), step)
  }
  probes[[paste0("native:", name)]] <<- function() {
    native(dots, grouping, elsewhere(), step)
  }
})
formulas <- list(
  right = quote(nrow(filter(model.frame(v ~ ., data = other), v > 1))),
  left = quote(nrow(filter(aggregate(. ~ v, data = other, FUN = sum), v > 1))),
  model = quote(nrow(filter(
    data.frame(z = residuals(lm(v ~ ., data = other))), z > 0
  ))),
  data = quote(nrow(filter(model.frame(v ~ i, data = .), v > 1))),
  case_when = quote(nrow(filter(
    head(other, case_when(n() > 2 ~ nrow(.), n() <= 2 ~ 1L)), v > 1
  ))),
  replace_when = quote(nrow(filter(
    head(other, replace_when(1L, n() > 2 ~ nrow(.))), v > 1
  ))),
  case_when_parens = quote(nrow(filter(
    head(other, (case_when(n() > 2 ~ nrow(.), n() <= 2 ~ 1L))), v > 1
  ))),
  case_when_head_parens = quote(nrow(filter(
    head(other, (case_when)(n() > 2 ~ nrow(.), n() <= 2 ~ 1L)), v > 1
  ))),
  distinct_head_parens = quote(nrow(filter(
    data.frame(z = (n_distinct)(.)), z > 0
  )))
)
for (shape in names(formulas)) {
  pair(paste("formula", shape, sep = ":"), list(w = formulas[[shape]]))
}
written_verbs <- list(
  dollar = quote(nrow(filter(X, v > filter(
    frame, if_any(everything(), ~ .x > 2)
  )$aa[1]))),
  dollar_named = quote(nrow(filter(X, v > filter(
    frame, if_any(aa, ~ .x > 2)
  )$aa[1]))),
  dollar_mutate = quote(nrow(filter(X, v > mutate(
    frame, across(everything(), ~ .x * 2)
  )$aa[1]))),
  dollar_own = quote(sum(pull(mutate(X, z = v, q = pick(z)$z), q))),
  dollar_piped = quote(
    X %>%
      filter(v > filter(frame, if_any(everything(), ~ .x > 2))$aa[1]) %>%
      nrow()
  ),
  index = quote(nrow(filter(X, v > filter(
    frame, if_any(everything(), ~ .x > 2)
  )[["aa"]][1]))),
  head = quote(nrow(filter(X, v > (function(z) {
    nrow(filter(z, if_any(everything(), ~ .x > 2)))
  })(frame)))),
  fns = quote(sum(pull(mutate(X, across(v, function(x) {
    x + nrow(filter(frame, if_any(everything(), ~ .x > 3)))
  })), v))),
  fns_list = quote(sum(pull(mutate(X, across(v, list(z = function(x) {
    x + nrow(filter(frame, if_any(everything(), ~ .x > 3)))
  }))), v_z))),
  fns_if_any = quote(nrow(filter(X, if_any(v, function(x) {
    x > nrow(filter(frame, if_any(everything(), ~ .x > 3)))
  })))),
  dollar_count = quote(nrow(filter(X, v > filter(frame, aa > k)$aa[1]))),
  distinct = quote(nrow(filter(X, v > n_distinct(pull(filter(
    frame, if_any(everything(), ~ .x > 2)
  ), aa)) - 1))),
  distinct_qualified = quote(nrow(filter(X, v > dplyr::n_distinct(pull(filter(
    frame, if_any(aa, ~ .x > 2)
  ), aa)) - 1))),
  glued = quote(nrow(filter(X, v > nchar(glue::glue(
    "{n}", n = nrow(filter(frame, if_any(everything(), ~ .x > 2)))
  ))))),
  forwarded = quote(sum(pull(mutate(X, across(
    v, function(x, n) x + n, n = nrow(filter(frame, aa > k))
  )), v))),
  fns_lambda = quote(sum(pull(mutate(X, across(
    v, ~ .x + nrow(filter(frame, aa > k))
  )), v))),
  cols = quote(sum(unlist(summarise(X, across(
    all_of(names(filter(frame, if_any(everything(), ~ .x > 2)))[2]), max
  ))))),
  cols_any = quote(nrow(filter(X, if_any(
    any_of(names(summarise(frame, across(everything(), max)))), ~ .x > 2
  )))),
  cols_pick = quote(ncol(mutate(X, z = ncol(pick(
    any_of(names(summarise(frame, across(everything(), max))))
  ))))),
  names = quote(ncol(mutate(X, across(v, max, .names = paste0(
    "{.col}", nrow(filter(frame, if_any(everything(), ~ .x > 2)))
  ))))),
  default = quote(nrow(filter(X, v > vapply(
    1, function(z, m = nrow(filter(other, if_any(aa, ~ .x > 2)))) m, 1L
  ) - 2L))),
  object = rlang::inject(quote(nrow(filter(X, v > (!!function(x) x)(
    nrow(filter(frame, if_any(everything(), ~ .x > 2)))
  ) - 2L)))),
  object_named = rlang::inject(quote(nrow(filter(X, v > (!!sum)(
    ncol(pick(everything()))
  ) - 1L)))),
  object_first = rlang::inject(quote(nrow(filter(X, v > (!!dplyr::first)(c(
    1, nrow(filter(frame, if_any(everything(), ~ .x > 2)))
  ))[1])))),
  object_last = rlang::inject(quote(nrow(filter(X, v > (!!dplyr::last)(c(
    1, nrow(filter(frame, if_any(everything(), ~ .x > 2)))
  ))[1])))),
  object_head = rlang::inject(quote(nrow(filter(X, v > (!!utils::head)(c(
    1, nrow(filter(frame, if_any(everything(), ~ .x > 2)))
  ))[1])))),
  object_tail = rlang::inject(quote(nrow(filter(X, v > (!!utils::tail)(c(
    1, nrow(filter(frame, if_any(everything(), ~ .x > 2)))
  ))[1])))),
  object_median = rlang::inject(quote(nrow(filter(X, v > (!!stats::median)(c(
    1, nrow(filter(frame, if_any(everything(), ~ .x > 2)))
  ))[1])))),
  object_var = rlang::inject(quote(nrow(filter(X, v > (!!stats::var)(c(
    1, nrow(filter(frame, if_any(everything(), ~ .x > 2)))
  ))[1])))),
  object_sd = rlang::inject(quote(nrow(filter(X, v > (!!stats::sd)(c(
    1, nrow(filter(frame, if_any(everything(), ~ .x > 2)))
  ))[1])))),
  dollar_parens = quote(nrow(filter(X, v > (filter(
    frame, if_any(everything(), ~ .x > 2)
  )$aa)[1]))),
  index_parens = quote(nrow(filter(X, v > (filter(
    frame, if_any(everything(), ~ .x > 2)
  )[["aa"]])[1]))),
  distinct_parens = quote(nrow(filter(X, v > (n_distinct(pull(filter(
    frame, if_any(everything(), ~ .x > 2)
  ), aa))) - 1)))
)
for (shape in names(written_verbs)) for (input in c("pick", "frame", "sd")) {
  pair(
    paste("written", shape, input, sep = ":"),
    list(w = fill(written_verbs[[shape]], X = inputs[[input]])),
    env = elsewhere
  )
}
summary_operands <- list(
  dollar = quote(sum(filter(., if_any(everything(), ~ .x > 1))$aa)),
  index = quote(sum(filter(., if_any(everything(), ~ .x > 1))[["aa"]])),
  column = quote(sum(filter(., aa > 1)$aa)),
  distinct = quote(n_distinct(pull(filter(
    ., if_any(everything(), ~ .x > 1)
  ), aa))),
  function_object = rlang::expr((!!nrow)(filter(
    ., if_any(everything(), ~ .x > 1)
  ))),
  object_input = rlang::expr(nrow(filter(
    (!!utils::head)(., 2), if_any(everything(), ~ .x > 1)
  ))),
  cols = quote(sum(unlist(across(
    all_of(names(filter(., if_any(everything(), ~ .x > 1)))[2]), sum
  )))),
  names = quote(sum(unlist(across(
    v, sum, .names = names(filter(., if_any(everything(), ~ .x > 1)))[1]
  )))),
  default = quote(sapply(
    1, function(z, m = nrow(filter(., if_any(everything(), ~ .x > 1)))) m
  )),
  distinct_column = quote(n_distinct(pull(filter(., aa > 1), aa))),
  distinct_input = quote(nrow(filter(data.frame(aa = n_distinct(.)), aa > 1))),
  glued = quote(nchar(glue::glue("{n}", n = nrow(filter(
    ., if_any(everything(), ~ .x > 1)
  ))))),
  head = quote((function(z) {
    nrow(filter(., if_any(everything(), ~ .x > 1)))
  })(1)),
  dollar_parens = quote(
    sum((filter(., if_any(everything(), ~ .x > 1))$aa))
  ),
  index_parens = quote(
    sum((filter(., if_any(everything(), ~ .x > 1))[["aa"]]))
  ),
  distinct_parens = quote((n_distinct(pull(filter(
    ., if_any(everything(), ~ .x > 1)
  ), aa))))
)
for (shape in names(summary_operands)) {
  pair(paste("operand", shape, sep = ":"), list(w = summary_operands[[shape]]),
       env = function() rlang::env(home, . = other))
}
assigned_inputs <- list(
  braces = quote({
    . <- other
    .
  }),
  equals = quote({
    . = other
    head(., 3)
  }),
  local = quote(local({
    . <- other
    head(., 3)
  })),
  loop = quote({
    for (. in list(other)) z <- .
    z
  }),
  other_name = quote({
    z <- .
    z
  })
)
for (shape in names(assigned_inputs)) {
  for (operation in c("filter", "slice", "mutate", "filter_pipe")) {
    pair(
      paste("assigned", shape, operation, sep = ":"),
      list(w = fill(operations[[operation]], X = assigned_inputs[[shape]]))
    )
  }
}
assigned_parts <- list(
  names = quote({
    names(.) <- c("a", "v")
    .
  }),
  index = quote({
    .[1, "v"] <- 0
    .
  }),
  dollar = quote({
    .$z <- 1
    .
  }),
  local = quote(local({
    names(.) <- c("a", "v")
    .
  })),
  literal = quote(do.call(function() {
    . <- head(., 1)
    .
  }, list()))
)
for (shape in names(assigned_parts)) for (operation in c("filter", "mutate")) {
  pair(
    paste("assigned_part", shape, operation, sep = ":"),
    list(w = fill(operations[[operation]], X = assigned_parts[[shape]])),
    env = function() rlang::env(home, . = other)
  )
}
chosen <- data.frame(name = c("v", "q"), size = c(3, 0))
evaluated_verbs <- list(
  cols = quote(sum(pull(mutate(X, across(
    all_of(pull(filter(chosen, if_any(size, ~ .x > 2)), name)), ~ .x * 2
  )), v))),
  cols_everything = quote(sum(pull(mutate(X, across(
    all_of(pull(filter(chosen, if_any(everything(), ~ .x == 3)), name)),
    ~ .x * 2
  )), v))),
  cols_plain = quote(sum(pull(mutate(X, across(
    all_of(pull(filter(chosen, size > 2), name)), ~ .x * 2
  )), v))),
  cols_if_any = quote(nrow(filter(X, if_any(
    all_of(pull(filter(chosen, if_any(size, ~ .x > 2)), name)), ~ .x > 1
  )))),
  cols_piped = quote(
    X %>%
      filter(if_any(
        all_of(pull(filter(chosen, if_any(size, ~ .x > 2)), name)), ~ .x > 1
      )) %>%
      nrow()
  ),
  cols_pick = quote(ncol(mutate(X, z = pick(
    all_of(pull(filter(chosen, if_any(size, ~ .x > 2)), name))
  )))),
  names = quote(ncol(mutate(X, across(
    v, ~ .x, .names = pull(filter(chosen, if_any(size, ~ .x > 2)), name)
  )))),
  default = quote(nrow(filter(X, v > sapply(
    1, function(z, m = nrow(filter(frame, if_any(aa, ~ .x > 2)))) m
  )))),
  default_everything = quote(nrow(filter(X, v > sapply(
    1, function(z, m = nrow(filter(frame, if_any(everything(), ~ .x > 3)))) m
  ))))
)
for (shape in names(evaluated_verbs)) for (input in c("pick", "frame", "sd")) {
  pair(
    paste("evaluated", shape, input, sep = ":"),
    list(w = fill(evaluated_verbs[[shape]], X = inputs[[input]])),
    env = elsewhere
  )
}
scoped_assignments <- list(
  local_dollar = quote(local({
    . <- other
    .[.$v > 1, ]
  })),
  local_index = quote(local({
    . <- other
    .[["v"]] <- .[["v"]] * 2
    .
  })),
  local_part = quote(local({
    . <- other
    .$z <- 1
    .
  })),
  local_distinct = quote(local({
    . <- other
    data.frame(v = n_distinct(.))
  })),
  literal_dollar = quote(do.call(function() {
    . <- other
    .[.$v > 1, ]
  }, list())),
  local_get = quote(local({
    . <- other
    get(".")
  })),
  local_called = quote(local({
    . <- function(x) other
    .(1)
  })),
  local_glue = quote(local({
    . <- 3
    data.frame(v = nchar(glue::glue("{.}xx")))
  })),
  local_plain = quote(local({
    . <- other
    .
  })),
  local_group = quote(local({
    . <- as.data.frame(.)
    .
  })),
  super_literal = quote({
    f <- function() . <<- other
    f()
    .
  }),
  compound_names = quote({
    names(.) %<>% rev()
    .
  }),
  assign_dollar = quote(local({
    assign(".", other)
    .[.$v > 1, ]
  })),
  assign_braces = quote({
    assign(".", other)
    .[.$v > 1, ]
  }),
  assign_named = quote(local({
    assign(value = other, x = ".")
    .[.$v > 1, ]
  })),
  assign_plain = quote(local({
    assign(".", other)
    .
  })),
  assign_other = quote(local({
    assign("z", .)
    z
  })),
  delayed_dollar = quote(local({
    delayedAssign(".", other)
    .[.$v > 1, ]
  })),
  local_parens = quote(local({
    (. <- other)
    .[.$v > 1, ]
  })),
  assign_parens = quote(local({
    (assign(".", other))
    .[.$v > 1, ]
  })),
  assign_head_parens = quote(local({
    (assign)(".", other)
    .[.$v > 1, ]
  }))
)
caught_picks <- list(
  fns = quote(across(v, function(z) {
    nrow(filter(X, if_any(everything(), ~ .x > 2)))
  })),
  fns_list = quote(across(v, list(a = function(z) {
    nrow(filter(X, if_any(everything(), ~ .x > 2)))
  }))),
  head = quote((function(z) {
    nrow(filter(X, if_any(everything(), ~ .x > 2)))
  })(1)),
  dollar = quote(length(filter(X, if_any(everything(), ~ .x > 2))$aa)),
  distinct = quote(n_distinct(pull(
    filter(X, if_any(everything(), ~ .x > 2)), aa
  )))
)
for (shape in names(caught_picks)) {
  dots <- list(fill(
    caught_picks[[shape]],
    X = quote(tryCatch(pick(v), error = function(e) other))
  ))
  if (!grepl("fns", shape)) names(dots) <- "w"
  pair(paste("caught_pick", shape, sep = ":"), dots)
}
for (shape in names(scoped_assignments)) {
  for (operation in c("filter", "mutate")) for (caller in c("none", "dot")) {
    if (caller == "none" && grepl("super|compound", shape)) next
    pair(
      paste("assigned_scope", shape, operation, caller, sep = ":"),
      list(w = fill(operations[[operation]], X = scoped_assignments[[shape]])),
      env = if (caller == "dot") {
        function() rlang::env(home, . = other, `%<>%` = magrittr::`%<>%`)
      } else {
        function() rlang::env(home)
      }
    )
  }
}
parenthesized <- list(
  default = quote(nrow(filter(X, v > vapply(
    1, (function(z, m = nrow(filter(frame, if_any(aa, ~ .x > 2)))) m), 1L
  ) - 2L))),
  fns = quote(sum(pull(mutate(X, across(v, (function(x) {
    x + nrow(filter(frame, if_any(everything(), ~ .x > 3)))
  }))), v)))
)
for (shape in names(parenthesized)) for (input in c("pick", "frame")) {
  pair(
    paste("parenthesized", shape, input, sep = ":"),
    list(w = fill(parenthesized[[shape]], X = inputs[[input]])),
    env = elsewhere
  )
}
parenthesized_bindings <- list(
  lambda = quote(sum(purrr::map_int(
    list(other), (~ nrow(filter(., v > 1)))
  ))),
  formal_input = quote(nrow(filter(
    do.call((function(.) .), list(other)), v > 1
  ))),
  pipe_input = quote(nrow(filter((other %>% head(nrow(.))), v > 1))),
  assigned_plain = quote(nrow(filter(local({
    (. <- other)
    .
  }), v > 1)))
)
for (shape in names(parenthesized_bindings)) {
  pair(
    paste("parenthesized", "bound", shape, sep = ":"),
    list(w = parenthesized_bindings[[shape]])
  )
}
string_targets <- list(
  dollar = quote(nrow(filter(local({
    "." <- other
    .[.$v > 1, ]
  }), v > 1))),
  plain = quote(nrow(filter(local({
    "." <- other
    .
  }), v > 1)))
)
for (shape in names(string_targets)) {
  pair(
    paste("assigned_string", shape, sep = ":"),
    list(w = string_targets[[shape]])
  )
}
arms <- list(
  written = quote(recode_values(1, 1 ~ nrow(.))),
  replace_when = quote(replace_when(9, (TRUE ~ nrow(.)))),
  recode_values = quote(recode_values(1, (1 ~ nrow(.)))),
  replace_values = quote(replace_values(1, (1 ~ nrow(.)))),
  case_when = quote(case_when((n() > 0 ~ nrow(.)))),
  case_match = quote(case_match(1, (1 ~ nrow(.)))),
  model = quote(nrow(model.frame((v ~ .), data = other)))
)
for (shape in names(arms)) for (operation in c("filter", "filter_pipe")) {
  for (caller in c("none", "dot")) pair(
    paste("parenthesized", "arm", shape, operation, caller, sep = ":"),
    list(w = fill(
      operations[[operation]], X = call("head", quote(other), arms[[shape]])
    )),
    env = if (caller == "dot") {
      function() rlang::env(home, . = data.frame(v = rep(9, 3)))
    } else {
      function() home
    }
  )
}
lambda_bodies <- list(
  if_any = quote(nrow(filter(X, if_any(v, ~ if_any(everything(), ~ .x > 1))))),
  if_all = quote(nrow(filter(X, if_all(v, ~ if_all(everything(), ~ .x > 3))))),
  literal = quote(nrow(filter(X, if_any(
    v, ~ if_any(everything(), function(z) z > 1)
  )))),
  listed = quote(nrow(filter(X, if_any(
    v, list(~ if_any(everything(), ~ .x > 1))
  )))),
  across = quote(sum(unlist(mutate(X, across(
    v, ~ across(everything(), max)
  ))))),
  mutate = quote(sum(pull(mutate(X, across(
    v, ~ if_any(everything(), ~ .x > 1)
  )), v))),
  piped = quote(
    X %>% filter(if_any(v, ~ if_any(everything(), ~ .x > 1))) %>% nrow()
  ),
  owned = quote(nrow(filter(X, v > nrow(filter(
    frame, if_any(v, ~ if_any(everything(), ~ .x > 2))
  ))))),
  created = quote(nrow(filter(mutate(X, q = 100), if_any(
    v, ~ if_any(everything(), ~ .x > 50)
  )))),
  filtered = quote(nrow(filter(X, if_any(v, ~ if_any(
    everything(), ~ .x > nrow(filter(frame, if_any(everything(), ~ .x > 5)))
  ))))),
  pick = quote(sum(unlist(mutate(X, across(v, ~ pick(everything())))))),
  parens = quote(nrow(filter(mutate(X, q = 100), if_any(
    v, ~ (if_any(everything(), function(z) z > 50))
  )))),
  nested = quote(nrow(filter(X, if_any(
    v, ~ any(if_any(v, function(z) z > 1))
  ))))
)
lambda_inputs <- c(
  list(
    pick_v = quote(pick(v)), frame_v = quote(select(as.data.frame(.), v))
  ),
  inputs[c("pick", "dot")]
)
for (shape in names(lambda_bodies)) {
  for (input in names(lambda_inputs)) {
    pair(
      paste("lambda_body", shape, input, sep = ":"),
      list(w = fill(lambda_bodies[[shape]], X = lambda_inputs[[input]])),
      env = elsewhere
    )
  }
}
helper_calls <- list(
  head_any = quote(nrow(filter(X, (if_any)(everything(), ~ .x > 1)))),
  head_all = quote(nrow(filter(X, (if_all)(everything(), ~ .x > 1)))),
  head_qualified = quote(
    nrow(filter(X, (dplyr::if_any)(everything(), ~ .x > 1)))
  ),
  head_internal = str2lang(
    "nrow(filter(X, dplyr:::if_any(everything(), ~ .x > 1)))"
  ),
  head_across = quote(sum(pull(mutate(
    X, (across)(everything(), ~ .x * 2)
  ), v))),
  head_pick = quote(sum(pull(mutate(X, z = ncol((pick)(everything()))), z))),
  head_created = quote(nrow(filter(
    mutate(X, zz = 7), (if_any)(zz, ~ .x > 6)
  ))),
  head_piped = quote(
    X %>% filter((if_any)(everything(), ~ .x > 1)) %>% nrow()
  ),
  head_literal = quote(nrow(filter(X, (if_any)(v, function(z) {
    z > ncol(pick(everything()))
  })))),
  whole = quote(nrow(filter(X, (if_any(everything(), ~ .x > 1))))),
  body_lambda = quote(nrow(filter(X, if_any(
    v, ~ if_any(v, ~ .x > ncol(pick(everything())))
  )))),
  body_literal = quote(nrow(filter(X, if_any(
    v, ~ if_any(v, function(z) z > ncol(pick(everything())))
  )))),
  body_across = quote(sum(unlist(summarise(X, across(
    v, ~ across(v, ~ sum(.x) + ncol(pick(everything())))
  )))))
)
for (shape in names(helper_calls)) for (input in names(lambda_inputs)) {
  pair(
    paste("helper_call", shape, input, sep = ":"),
    list(w = fill(helper_calls[[shape]], X = lambda_inputs[[input]]))
  )
}
name_templates <- list(
  shared = quote(sum(unlist(mutate(
    X, across(v, list(a = ~ .x + 1, b = abs), .names = "z")
  )))),
  created = quote(sum(pull(mutate(
    X, q = 1, across(v, list(a = function(x) x + q), .names = "z")
  ), z))),
  summarised = quote(sum(unlist(summarise(
    X, q = 1, across(v, list(a = function(x) sum(x + q)), .names = "{.col}")
  )))),
  piped = quote(
    X %>%
      mutate(q = 1, across(v, list(a = function(x) x + q), .names = "z")) %>%
      pull(z) %>%
      sum()
  ),
  owned = quote(sum(pull(mutate(X, z = sum(pull(mutate(
    other, across(v, list(a = function(x) x + aa), .names = "y")
  ), y))), z))),
  bare = quote(sum(unlist(mutate(
    X, across(v, function(x) x + 1, .names = "z")
  )))),
  lambda = quote(sum(pull(mutate(
    X, across(v, list(a = ~ .x + 1), .names = "{.fn}_{.col}")
  ), a_v))),
  renamed = quote(sum(pull(mutate(
    X, across(c(k = v), abs, .names = "{.col}_n")
  ), k_n)))
)
for (shape in names(name_templates)) for (input in names(lambda_inputs)) {
  pair(
    paste("name_template", shape, input, sep = ":"),
    list(w = fill(name_templates[[shape]], X = lambda_inputs[[input]]))
  )
}
scoped_templates <- list(
  shadowed = list(w = quote(sum(pull(mutate(
    pick(v), across(v, list(a = function(x) x + k), .names = "z")
  ), z)))),
  forwarded = list(quote(across(
    v, function(x, n) n, n = sum(unlist(mutate(
      pick(v), across(v, function(x) x + 1, .names = "z")
    )))
  )))
)
for (shape in names(scoped_templates)) for (one in names(groupings)) local({
  name <- paste("name_template", "scoped", shape, one, sep = ":")
  dots <- scoped_templates[[shape]]
  grouping <- one
  step <- eval(quote(dtplyr::lazy_dt(d)), rlang::env(home, k = 0))
  probes[[paste0("margins:", name)]] <<- function() {
    margins(dots, grouping, elsewhere(), step)
  }
  probes[[paste0("native:", name)]] <<- function() {
    native(dots, grouping, elsewhere(), step)
  }
})
refused_entries <- list(
  literal = quote(sum(unlist(mutate(X, across(v, list(
    a = (function(x) x + k)
  )))))),
  literal_second = quote(sum(unlist(mutate(X, across(v, list(
    b = max, a = (function(x) x + k)
  )))))),
  list_literal = quote(sum(unlist(mutate(X, across(v, (list(
    a = function(x) x + k
  ))))))),
  list_lambda = quote(sum(unlist(mutate(X, across(v, (list(
    a = ~ .x + k
  ))))))),
  unparenthesized = quote(sum(unlist(mutate(X, across(v, list(
    a = function(x) x + k
  ))))))
)
entry_inputs <- list(pick = inputs$pick, sd = quote(select(.SD, v)))
for (shape in names(refused_entries)) for (input in names(entry_inputs)) {
  for (one in names(groupings)) local({
    name <- paste("refused_entry", shape, input, one, sep = ":")
    dots <- list(w = fill(refused_entries[[shape]], X = entry_inputs[[input]]))
    grouping <- one
    step <- eval(quote(dtplyr::lazy_dt(d)), rlang::env(home, k = 0))
    probes[[paste0("margins:", name)]] <<- function() {
      margins(dots, grouping, elsewhere(), step)
    }
    probes[[paste0("native:", name)]] <<- function() {
      native(dots, grouping, elsewhere(), step)
    }
  })
}
# nolint end
