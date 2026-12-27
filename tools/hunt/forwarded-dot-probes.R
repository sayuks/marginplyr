# Probes for `regression-sweep.R`: a `.` in an argument `across()` forwards
# beside a grouping column on a dtplyr step (#2201). `native` is dtplyr's own
# `summarise()`, `by` is `summarize_with_margins(.by = )` and `rollup` a call
# with two keys. ADR 0044's #1969 amendment departs from `native` where a
# function, a `~` lambda or a pipe binds the `.`. `X` in `forms` stands for the
# argument.
suppressMessages(library(dplyr))
`%!>%` <- magrittr::`%!>%`
# magrittr fixes the name.
`%T>%` <- magrittr::`%T>%` # nolint: object_name_linter.
`%$%` <- magrittr::`%$%`

home <- environment()
d <- data.frame(g = c("a", "a", "b"), h = c("p", "q", "p"), v = c(1, 2, 4))
other <- data.frame(v = 1:4, w = 5:8)
f <- function(z, k, n) n
rows <- function(x) nrow(data.frame(x))

# magrittr fixes the pipes' names, and their infix spellings are under test.
# nolint start: pipe_consistency_linter.
pipes <- c("%>%", "%!>%", "%T>%", "%$%")
piped <- list(
  braces = quote(other %P% {
    rows(.)
  }),
  call = quote(other %P% rows(.)),
  parenthesized = quote((other %P% rows(.))),
  right_parenthesized = quote(other %P% (rows(.))),
  length = quote(length(other %P% c(names(.)))),
  nested_function = quote(other %P% sum(vapply(1:2, function(z) nrow(.), 1L))),
  nested_formal = quote(other %P% sum(vapply(1:2, function(.) . + 1, 1))),
  left_dot = quote(rows(.) %P% c(1, 2)),
  left_and_right = quote(data.frame(z = nrow(.)) %P% rows(.)),
  left_function = quote((function(.) data.frame(v = .))(1:4) %P% rows(.)),
  functional = quote((. %P% rows(.))(other)),
  functional_chain = quote((. %P% head(3) %P% rows(.))(other)),
  chain = quote(other %P% head(3) %P% rows(.)),
  chain_plain = quote(other %>% head(3) %P% rows(.)),
  plain_chain = quote(other %P% data.frame(z = 1:2) %>% rows(.)),
  exposed = quote(other %P% sum(w)),
  verb = quote(other %P% nrow(filter(., v > 1))),
  verb_dot = quote(nrow(filter(., v > 1)) %P% c(2)),
  nested_across = quote(other %P% nrow(mutate(., across(v, ~ sum(.))))),
  inner_pipe = quote(other %P% (. %>% rows())),
  assigned = quote(other %P% {
    . <- 1:2
    length(.)
  }),
  two_sided = quote(other %P% length(all.vars(y ~ .))),
  field = quote(other %P% length(.$w)),
  quoted = quote(length(all.names(quote(other %P% rows(.))))),
  prefix = quote(`%P%`(other, rows(.))),
  named = quote(`%P%`(lhs = other, rhs = rows(.))),
  named_reversed = quote(`%P%`(rhs = rows(.), lhs = other)),
  named_reversed_dot = quote(`%P%`(rhs = rows(.), lhs = data.frame(z = .))),
  named_reversed_parenthesized = quote(
    (`%P%`(rhs = rows(.), lhs = data.frame(z = nrow(.))))
  ),
  qualified = quote((magrittr::`%P%`)(other, rows(.))),
  qualified_bare = quote(magrittr::`%P%`(other, rows(.))),
  beside = quote(rows(.) + (other %P% rows(.)))
)
plain <- list(
  group = quote(rows(.)),
  length = quote(length(.)),
  formal = quote((function(.) rows(.))(other)),
  formal_other = quote((function(z) rows(.))(other)),
  lambda = quote(sum(purrr::map_int(list(other), ~ rows(.)))),
  lambda_x = quote(sum(purrr::map_int(list(other), ~ rows(.x)))),
  formal_x = quote(sum(vapply(1:3, function(.x) .x, 1L))),
  two_sided = quote(length(all.vars(y ~ .))),
  assigned = quote({
    . <- other
    rows(.)
  }),
  assigned_string = quote({
    assign(".", other)
    rows(.)
  }),
  loop = quote({
    for (. in 1:3) NULL
    length(.)
  }),
  with = quote(with(list(. = other), rows(.))),
  native_pipe = quote(other |> rows()),
  across_lambda = quote(sum(unlist(across(v, ~ sum(.))))),
  across_formal = quote(sum(unlist(across(v, function(.) sum(.))))),
  if_any = quote(sum(if_any(v, ~ . > 1))),
  verb = quote(nrow(filter(., v > 1))),
  verb_bound = quote((function(.) nrow(filter(., v > 1)))(other)),
  field = quote(length(.$v)),
  x_free = quote(length(.x))
)
# nolint end
shapes <- plain
for (pipe in pipes) for (shape in names(piped)) {
  text <- gsub("%P%", pipe, deparse1(piped[[shape]], "\n"), fixed = TRUE)
  shapes[[paste(shape, pipe)]] <- str2lang(text)
}

forms <- list(
  name = quote(across(v, f, k = g, n = X)),
  list = quote(across(v, list(a = f), k = g, n = X)),
  literal = quote(across(v, function(z, k, n) n, k = g, n = X)),
  first = quote(across(v, f, k = first(g), n = X)),
  no_key = quote(across(v, f, k = 1, n = X))
)
callers <- list(
  plain = home,
  bound = rlang::env(home, . = 1:7, .x = 1:9)
)
sorted <- function(x) {
  x <- as.data.frame(collect(x))
  x <- x[do.call(order, unname(lapply(x, as.character))), , drop = FALSE]
  rownames(x) <- NULL
  x
}

probes <- list()
for (shape in names(shapes)) for (form in names(forms)) {
  for (caller in names(callers)) local({
    dot <- rlang::new_quosure(
      do.call(substitute, list(forms[[form]], list(X = shapes[[shape]]))),
      callers[[caller]]
    )
    at <- paste(form, caller, shape, sep = ":")
    probes[[paste0("by:", at)]] <<- function() {
      sorted(marginplyr::summarize_with_margins(
        dtplyr::lazy_dt(d), !!dot, .by = g
      ))
    }
    if (caller == "plain") {
      probes[[paste0("rollup:", at)]] <<- function() {
        sorted(marginplyr::summarize_with_margins(
          dtplyr::lazy_dt(d), !!dot, .grouping = marginplyr::rollup(g, h)
        ))
      }
    }
    probes[[paste0("native:", at)]] <<- function() {
      sorted(ungroup(summarise(group_by(dtplyr::lazy_dt(d), g), !!dot)))
    }
  })
}
