# Probes for `regression-sweep.R`: a call nested in a summary on a dtplyr step
# that evaluates its arguments beside a data frame made from `.SD`, and reads a
# grouping key there (#2219). A `margins` probe is the Margin verb's result; its
# `native` twin binds native dtplyr's `summarise()` of each grouping set. In a
# summary, `D` stands for the data the call reads and `K` for the key's first
# value.
suppressMessages(library(dplyr))
`%$%` <- magrittr::`%$%`
`%<>%` <- magrittr::`%<>%`
`%!>%` <- magrittr::`%!>%`
# magrittr fixes the name.
# nolint next: object_name_linter.
`%T>%` <- magrittr::`%T>%`

quo <- rlang::quo
home <- environment()
nm <- "g"
k <- 1
frame <- function(type = "character") {
  g <- c("a", "a", "a", "b", "b")
  data.frame(
    g = switch(
      type, character = g, factor = factor(g), integer = match(g, letters),
      number = match(g, letters) + 0.5, logical = g == "a",
      date = as.Date("2026-01-01") + match(g, letters)
    ),
    h = c("p", "q", "q", "p", "p"), v = c(1, 2, 4, 8, 3), i = c(5, 3, 1, 2, 2)
  )
}
inputs <- list(
  lazy = function(d) dtplyr::lazy_dt(d),
  key_by = function(d) dtplyr::lazy_dt(d, key_by = "h"),
  mutated = function(d) mutate(dtplyr::lazy_dt(d), z = .data$v * 2),
  filtered = function(d) filter(dtplyr::lazy_dt(d), .data$v < 8),
  empty = function(d) filter(dtplyr::lazy_dt(d), .data$v > 100)
)
groupings <- list(
  by = list(quote(list(.by = g)), list("g")),
  by_two = list(quote(list(.by = c(g, h))), list(c("g", "h"))),
  rollup = list(
    quote(list(.grouping = marginplyr::rollup(g, h))),
    list(c("g", "h"), "g", NULL)
  ),
  cube = list(
    quote(list(.grouping = marginplyr::cube(g, h))),
    list(c("g", "h"), "g", "h", NULL)
  ),
  mixed = list(
    quote(list(.by = h, .grouping = marginplyr::rollup(g))),
    list(c("h", "g"), "h")
  ),
  grouped = list(quote(list()), list("g"))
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
    x[[key]] <- if (key %in% held) {
      as.character(x[[key]])
    } else {
      rep("Total", nrow(x))
    }
  }
  x[c(keys, setdiff(names(x), keys))]
}
summary_of <- function(text, env = home) {
  # `!!` in `text` is injected here, as a caller's own would be.
  rlang::eval_bare(call("quo", str2lang(text)), env)
}
margins <- function(step, text, grouping, env = home) {
  # `g` is a column of `step`.
  # nolint next: object_usage_linter.
  if (grouping == "grouped") step <- group_by(step, g)
  keys <- unique(unlist(groupings[[grouping]][[2L]]))
  out <- collect(rlang::inject(marginplyr::summarize_with_margins(
    step, w = !!summary_of(text, env),
    !!!as.list(groupings[[grouping]][[1L]])[-1L]
  )))
  sorted(label_keys(ungroup(out), keys, keys))
}
native <- function(step, text, grouping, env = home) {
  sets <- groupings[[grouping]][[2L]]
  keys <- unique(unlist(sets))
  sorted(do.call(rbind, lapply(sets, function(held) {
    grouped <- if (length(held)) group_by(step, across(all_of(held))) else step
    out <- collect(ungroup(summarise(grouped, w = !!summary_of(text, env))))
    label_keys(out, keys, held)
  })))
}

probes <- list()
pair <- function(name, text, grouping, input = "lazy", type = "character",
                 env = home) {
  force(text)
  force(grouping)
  force(input)
  force(type)
  force(env)
  # `regression-sweep.R` reads the file's own `probes`.
  # nolint start: assignment_linter.
  probes[[paste0("margins:", name)]] <<- function() {
    margins(inputs[[input]](frame(type)), text, grouping, env)
  }
  probes[[paste0("native:", name)]] <<- function() {
    native(inputs[[input]](frame(type)), text, grouping, env)
  }
  # nolint end
}

data <- c(
  whole = ".SD", filter = "filter(.SD, v > 1)", none = "filter(.SD, v > 100)",
  dot = "filter(., v > 1)", bracket = ".SD[v > 1]",
  subset = "subset(.SD, v > 1)", head = "utils::head(.SD, 1)",
  mutated = "filter(mutate(.SD, z = v * 2), z > 2)",
  piped = ".SD %>% filter(v > 1)", got = "filter(get('.SD'), v > 1)",
  grown = "bind_rows(.SD, .SD)",
  joined = "left_join(.SD, data.frame(v = c(1, 1, 2), j = 1:3), by = 'v')",
  own = "mutate(filter(.SD, v > 1), g = K)",
  eager = ". %!>% filter(v > 1)"
)
verbs <- c(
  filter = "nrow(filter(D, g == K))",
  filter_pronoun = "nrow(filter(D, .data$g == K))",
  filter_index = "nrow(filter(D, .data[['g']] == K))",
  filter_name = "nrow(filter(D, .data[[nm]] == K))",
  filter_get = "nrow(filter(D, get('g') == K))",
  filter_quosure = "nrow(filter(D, !!rlang::quo(g == K)))",
  filter_quosure_pronoun = "nrow(filter(D, !!rlang::quo(.data$g == K)))",
  reframe = "nrow(reframe(D, z = paste(g, v)))",
  filter_by = "nrow(filter(D, g == K, .by = v))",
  filter_grouped = "nrow(filter(group_by(D, i), g == K))",
  filter_caller = "nrow(filter(D, g == K, v > k))",
  filter_piped = "nrow(D %>% filter(g == K))",
  filter_dplyr = "nrow(dplyr::filter(D, g == K))",
  mutate = "paste(mutate(D, z = paste0(g, v))$z, collapse = ' ')",
  mutate_across = paste0(
    "paste(mutate(D, across(v, ~ paste0(.x, g)))$v, collapse = ' ')"
  ),
  summarise = "paste(summarise(D, z = paste0(max(as.character(g)), sum(v)))$z)",
  summarise_by = "sum(summarise(D, z = sum(v[g == K]), .by = i)$z)",
  arrange = "paste(arrange(D, g, desc(v))$v, collapse = ' ')",
  slice = "nrow(slice(D, which(g == K)))",
  slice_max = "nrow(slice_max(D, paste(g, v)))",
  uncount = "nrow(tidyr::uncount(D, nchar(as.character(g))))",
  expand = "nrow(tidyr::expand(D, z = v[g == K]))",
  expand_piped = "nrow(D %>% tidyr::expand(z = v[g == K]))",
  expand_nesting = "nrow(tidyr::expand(D, tidyr::nesting(v, g)))",
  expand_text = "nrow(tidyr::expand(D, z = paste(g, v)))",
  complete = "nrow(tidyr::complete(D, v = v[g == K]))",
  count = "nrow(count(D, z = paste(g, v)))",
  subset_base = "nrow(subset(D, g == K))",
  bracket = "nrow(D[g == K])",
  with = "sum(with(D, v * nchar(as.character(g))))",
  with_piped = "D %>% with(sum(v * nchar(as.character(g))))",
  exposed = "D %$% sum(v * nchar(as.character(g)))",
  within = "sum(within(D, z <- v * nchar(as.character(g)))$z)",
  transform = "sum(transform(D, z = v * nchar(as.character(g)))$z)",
  length = "sum(mutate(D, z = length(g))$z)",
  size = "nrow(filter(D, length(g) == 1))",
  order = "sum(mutate(D, z = order(v, g))$z)",
  order_bracket = "nrow(D[order(v, g)])",
  tapply = "length(with(D, tapply(v, g, sum)))",
  function_formal = "(function(g) nrow(filter(D, g == K)))(K)",
  local_name = "local({ g <- K; nrow(filter(D, g == K)) })",
  assigned = "{ kept <- D; sum(kept$v) + nrow(filter(kept, g == K)) }",
  split = "sum(sapply(split(D, D$v), function(p) nrow(filter(p, g == K))))",
  inner = "nrow(filter(D, v > nrow(filter(D, g == K, v > 3))))",
  beside = "nrow(filter(D, g == K)) + length(g)",
  other_data = "sum(.SD$v) + nrow(filter(data.frame(q = 1:3), g == K))",
  select = "ncol(select(D, g))", count_key = "nrow(count(D, g))",
  distinct = "nrow(distinct(D, g))", dollar = "length(D$g)"
)
spell <- function(verb, input, key = "'a'") {
  gsub("\\bK\\b", key, gsub("\\bD\\b", data[[input]], verbs[[verb]]))
}
for (verb in names(verbs)) {
  for (input in names(data)) for (grouping in c("by", "rollup")) {
    pair(paste("shape", verb, input, grouping, sep = ":"),
         spell(verb, input), grouping)
  }
  for (grouping in setdiff(names(groupings), c("by", "rollup"))) {
    pair(paste("grouping", verb, grouping, sep = ":"),
         spell(verb, "filter"), grouping)
  }
  for (input in names(inputs)[-1L]) {
    pair(paste("input", verb, input, sep = ":"), spell(verb, "filter"),
         "rollup", input = input)
  }
}
for (verb in c("filter", "filter_pronoun", "mutate", "with", "bracket")) {
  keys <- c(factor = "'a'", integer = "1L", number = "1.5", logical = "TRUE",
            date = "as.Date('2026-01-02')")
  for (type in names(keys)) {
    pair(paste("type", verb, type, sep = ":"),
         spell(verb, "filter", keys[[type]]), "rollup", type = type)
  }
}

nearer <- c(
  env = "nrow(filter(D, .data$g == .env$g))",
  quosure_env = "nrow(filter(D, !!rlang::quo(.data$g == .env$g)))",
  env_index = "nrow(filter(D, .data$g == .env[['g']]))",
  env_name = "nrow(filter(D, .data$g == .env[[nm]]))",
  env_alone = "nrow(filter(D, .env$g == 'a'))",
  env_element = "sum(filter(D, .env$g == 'a')$v)",
  env_element_both = "sum(filter(D, .data$g == .env$g)$v)",
  env_literal = "(function(x) nrow(filter(D, .env$g == x)))('a')",
  env_argument = paste0(
    "sum(sapply('b', function(g) nrow(filter(D, .data$g == .env$g))))"
  ),
  env_input = "nrow(filter(filter(D, .env$g == 'a'), v > 1))",
  env_label = "names(mutate(D, .env$g == 'a'))[2]",
  quosure_env_alone = "nrow(filter(D, !!rlang::quo(.env$g == 'a')))",
  quosure_formal = paste0(
    "(function(g) nrow(filter(D, !!rlang::quo(.data$g == 'b'))))('a')"
  ),
  quosure_locked = paste0(
    "(function(x) { g <- 'a'; lockBinding('g', environment()); ",
    "nrow(filter(D, !!rlang::quo(g == 'a'))) })(1)"
  ),
  quosure_unlocked = paste0(
    "(function(x) { g <- 'a'; nrow(filter(D, !!rlang::quo(g == 'a'))) })(1)"
  ),
  quosure_element = "sum(filter(D, !!rlang::quo(g == 'a'))$v)",
  quosure_element_bracket = "sum(D[!!rlang::quo(g == 'a')]$v)",
  quosure_element_subset = "sum(subset(D, !!rlang::quo(g == 'a'))$v)",
  quosure_literal = paste0(
    "(function(d) nrow(filter(d, !!rlang::quo(g == 'a'))))(D)"
  ),
  quosure_distinct = "n_distinct(filter(D, !!rlang::quo(g == 'a'))$v)",
  quosure_call = "nrow(filter(D, !!rlang::quo(g == 'a')))",
  quosure_vector = paste0(
    "nrow(filter(with(D, data.frame(v = v[!!rlang::quo(g == 'a')])), v > 0))"
  ),
  quosure_vector_pronoun = paste0(
    "nrow(filter(with(D, data.frame(v = v[!!rlang::quo(.data$g == 'a')])), ",
    "v > 0))"
  ),
  quosure_vector_exposed = paste0(
    "nrow(filter((D %$% data.frame(v = v[!!rlang::quo(.data$g == 'a')])), ",
    "v > 0))"
  ),
  quosure_vector_verb = paste0(
    "sum(pull(summarise(D, z = sum(v[!!rlang::quo(g == 'a')])), z))"
  ),
  dots = "(function(...) nrow(filter(..., g == 'a')))(D)",
  dots_condition = "(function(...) nrow(filter(..., g == 'a')))(D, v < 3)",
  dots_subset = "(function(...) nrow(subset(..., g == 'a')))(D)",
  dots_named = "(function(...) nrow(filter(..., g == 'a')))(v < 3, .data = D)",
  formal = "(function(g) nrow(filter(D, .data$g == 'b')))('a')",
  formal_env = "(function(g) nrow(filter(D, .data$g == .env$g)))('a')",
  formal_other = "(function(x) nrow(filter(D, .data$g == x)))('a')",
  local_env = "local({ g <- 'a'; nrow(filter(D, .data$g == .env$g)) })",
  assigned = "{ g <- 'b'; nrow(filter(D, .data$g == 'b')) }",
  assigned_literal = paste0(
    "(function(x) { g <- 'b'; nrow(filter(D, .data$g == 'b')) })(1)"
  ),
  assigned_by_name = paste0(
    "(function(x) { assign('g', 'b'); sum(filter(D, .data$g == 'b')$v) })(1)"
  ),
  assigned_delayed = paste0(
    "(function(x) { delayedAssign('g', 'b'); ",
    "sum(filter(D, .data$g == 'b')$v) })(1)"
  ),
  assigned_pipe = paste0(
    "(function(x) { g %<>% (function(y) 'b'); ",
    "sum(filter(D, .data$g == 'b')$v) })(1)"
  ),
  assigned_arrow = paste0(
    "(function(x) { g <- 'b'; sum(filter(D, .data$g == 'b')$v) })(1)"
  ),
  assigned_other = paste0(
    "(function(x) { assign('z', 'b'); sum(filter(D, .data$g == 'b')$v) })(1)"
  ),
  written = "{ kept <- D; kept[g == 'a', 'v'] <- 0; sum(kept$v) }",
  written_outer = paste0(
    "{ kept <- D; lapply(1, function(i) kept[g == 'a', 'v'] <<- 0); ",
    "sum(kept$v) }"
  ),
  written_element = paste0(
    "{ kept <- list(d = D); kept$d[g == 'a', 'v'] <- 0; sum(kept$d$v) }"
  ),
  written_index = paste0(
    "local({ seen <- 0; ",
    "at <- function() { seen <<- seen + 1; (seen - 1) %/% 2 %% 2 + 1 }; ",
    "kept <- list(D, D); kept[[at()]][g == 'a', 'v'] <- 0; ",
    "100 * sum(kept[[1]]$v) + sum(kept[[2]]$v) })"
  ),
  written_index_count = paste0(
    "local({ seen <- 0; at <- function() { seen <<- seen + 1; 1 }; ",
    "kept <- list(D); kept[[at()]][g == 'a', 'v'] <- 0; seen })"
  ),
  written_index_name = paste0(
    "local({ at <- 1; kept <- list(D); kept[[at]][g == 'a', 'v'] <- 0; ",
    "sum(kept[[1]]$v) })"
  ),
  written_index_call = paste0(
    "local({ kept <- list(d = D); kept[[paste0('d')]][g == 'a', 'v'] <- 0; ",
    "sum(kept$d$v) })"
  ),
  written_pipe = "{ kept <- D; kept[g == 'a', 'v'] %<>% `*`(0); sum(kept$v) }",
  written_chain = paste0(
    "{ kept <- D; kept[g == 'a', 'v'] %<>% `*`(0) %>% abs(); sum(kept$v) }"
  ),
  written_call = "sum(`[<-`(D, g == 'a', 'v', value = 0)$v)",
  written_value = "{ kept <- D; kept[1, 'v'] <- length(g); sum(kept$v) }",
  written_nested = paste0(
    "{ kept <- D; kept[nrow(filter(kept, .data$g == 'a')) > 0, 'v'] <- 0; ",
    "sum(kept$v) }"
  ),
  written_order = "{ kept <- D; kept[order(v, g), 'v'] <- 0; sum(kept$v) }",
  written_which = "{ kept <- D; kept[which(g == 'a'), 'v'] <- 0; sum(kept$v) }",
  written_vector = "{ kept <- D; kept$v[g == 'a'] <- 0; sum(kept$v) }",
  written_repeated = paste0(
    "{ kept <- D; kept[rep_len(g, nrow(kept)) == 'a', 'v'] <- 0; ",
    "sum(kept$v) }"
  ),
  written_rows = "{ kept <- D; kept[g == 'a', ]$v <- 0; sum(kept$v) }",
  written_rows_element = paste0(
    "{ kept <- list(d = D); kept$d[g == 'a', ]$v <- 0; sum(kept$d$v) }"
  ),
  written_rows_outer = paste0(
    "{ kept <- D; lapply(1, function(i) kept[g == 'a', ]$v <<- 0); ",
    "sum(kept$v) }"
  ),
  written_rows_pipe = paste0(
    "{ kept <- D; kept[g != 'z', ]$v %<>% `*`(0); sum(kept$v) }"
  ),
  written_rows_function = paste0(
    "{ kept <- D; is.na(kept[g != 'z', ]$v) <- 1; sum(is.na(kept$v)) }"
  ),
  written_at_env = paste0(
    "local({ x <- 1:6; x[[nrow(filter(D, .env$g == 'a')) + 1]] <- 9L; ",
    "sum(x * 1:6) })"
  ),
  written_at_quosure = paste0(
    "local({ x <- 1:6; ",
    "x[[nrow(filter(D, !!rlang::quo(g == 'a'))) + 1]] <- 9L; ",
    "sum(x * 1:6) })"
  ),
  written_at_pronoun = paste0(
    "local({ x <- 1:6; x[[nrow(filter(D, .data$g == 'a')) + 1]] <- 9L; ",
    "sum(x * 1:6) })"
  ),
  written_at_name = paste0(
    "local({ x <- 1:6; x[[nrow(filter(D, g == 'a')) + 1]] <- 9L; ",
    "sum(x * 1:6) })"
  ),
  written_at_element = paste0(
    "local({ x <- lapply(1:6, function(i) list(z = i)); ",
    "x[[nrow(filter(D, .env$g == 'a')) + 1]]$z <- 9L; ",
    "sum(unlist(x) * 1:6) })"
  ),
  written_at_pipe = paste0(
    "local({ x <- 1:6; x[[nrow(filter(D, .env$g == 'a')) + 1]] %<>% `+`(9L); ",
    "sum(x * 1:6) })"
  ),
  written_at_bracket = paste0(
    "local({ x <- 1:6; x[nrow(filter(D, .env$g == 'a')) + 1] <- 9L; ",
    "sum(x * 1:6) })"
  ),
  unique = "uniqueN(pull(filter(D, g == 'a'), v))",
  unique_pronoun = "uniqueN(pull(filter(D, .data$g == 'a'), v))",
  unique_index = "uniqueN(pull(filter(D, .data[['g']] == 'a'), v))",
  unique_name = "uniqueN(pull(filter(D, .data[[nm]] == 'a'), v))",
  unique_env = "uniqueN(pull(filter(D, .env$g == 'a'), v))",
  unique_env_name = "uniqueN(pull(filter(D, .env[[nm]] == 'a'), v))",
  unique_quosure = "uniqueN(pull(filter(D, !!rlang::quo(g == 'a')), v))",
  unique_quosure_pronoun = paste0(
    "uniqueN(pull(filter(D, !!rlang::quo(.data$g == 'a')), v))"
  ),
  unique_namespace = paste0(
    "data.table::uniqueN(pull(filter(D, .data$g == 'a'), v))"
  ),
  unique_namespace_quosure = paste0(
    "data.table::uniqueN(pull(filter(D, !!rlang::quo(g == 'a')), v))"
  ),
  unique_piped = "uniqueN(D %>% filter(.data$g == 'a') %>% pull(v))",
  unique_inside = "nrow(filter(D, uniqueN(.data$g) == 1))",
  unique_inside_env = paste0(
    "nrow(filter(D, uniqueN(v[rep_len(.env$g == 'a', length(v))]) > 0))"
  ),
  unique_inside_quosure = paste0(
    "nrow(filter(D, uniqueN(v[rep_len(!!rlang::quo(g == 'a'), ",
    "length(v))]) > 0))"
  ),
  distinct_pronoun = "n_distinct(pull(filter(D, .data$g == 'a'), v))",
  distinct_env = "n_distinct(pull(filter(D, .env$g == 'a'), v))",
  distinct_quosure = "n_distinct(pull(filter(D, !!rlang::quo(g == 'a')), v))",
  distinct_inside = "nrow(filter(D, n_distinct(.data$g) == 1))"
)
leading <- c(
  filter = "nrow(. P filter(g == 'a'))",
  filter_pronoun = "nrow(. P filter(.data$g == 'a'))",
  filter_env = "nrow(. P filter(.data$g == .env$g))",
  filter_quosure = "nrow(. P filter(!!rlang::quo(g == 'a')))",
  filter_braces = "nrow(. P {filter(., g == 'a')})",
  slice = "nrow(. P slice(which(g == 'a')))",
  mutate = "ncol(. P mutate(z = length(g)))",
  length = "sum(. P mutate(z = length(g)) %!>% pull(z))",
  expand = "nrow(. P tidyr::expand(z = v[g == 'a']))",
  subset = "nrow(. P subset(g == 'a'))",
  with = "sum(unlist(. P with(v[g == 'a'])))",
  bracket = "nrow(. P `[`(g == 'a', ))",
  bound = "nrow((function(.) . P filter(g == 'a'))(.SD))"
)
caller <- rlang::env(home, g = "a")
inputs$caller <- rlang::set_env(inputs$lazy, caller)
for (shape in names(nearer)) for (input in c("whole", "filter")) {
  for (grouping in c("by", "rollup")) {
    pair(paste("nearer", shape, input, grouping, sep = ":"),
         gsub("\\bD\\b", data[[input]], nearer[[shape]]), grouping,
         input = "caller", env = caller)
  }
}

for (shape in names(leading)) for (pipe in c("%!>%", "%T>%", "%>%")) {
  for (grouping in c("by", "rollup")) {
    pair(paste("leading", shape, pipe, grouping, sep = ":"),
         gsub(" P ", paste0(" ", pipe, " "), leading[[shape]], fixed = TRUE),
         grouping, input = "caller", env = caller)
  }
}

for (verb in c("filter", "filter_pronoun", "mutate", "with", "bracket")) {
  local({
    text <- spell(verb, "filter")
    probes[[paste0("margins:beside:", verb)]] <<- function() {
      out <- collect(marginplyr::summarize_with_margins(
        inputs$lazy(frame()), s = sum(v), p = marginplyr::share_of_total(s),
        b = marginplyr::grouping_bit(g), w = !!summary_of(text),
        .grouping = marginplyr::rollup(g, h)
      ))
      sorted(as.data.frame(out)[c("g", "h", "w")])
    }
    probes[[paste0("native:beside:", verb)]] <<- function() {
      native(inputs$lazy(frame()), text, "rollup")
    }
  })
}
