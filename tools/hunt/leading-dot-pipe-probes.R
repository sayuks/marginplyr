# Probes for `regression-sweep.R`: a summary on a dtplyr step that pipes `.`
# into a nested verb (#2221). `margins` is `summarize_with_margins()` and
# `native` is dtplyr's own `summarise()` at each grouping set's keys.
suppressMessages({
  library(dplyr)
  library(magrittr)
})

d <- data.frame(g = c("a", "a", "b", "b"), v = c(1, 2, 3, 4))
home <- new.env(parent = globalenv())
home$other <- data.frame(v = c(0, 3, 5, 7, 9))
home$fwd <- function(x, k, n) n
home$fwd_plain <- function(x, n) n
home$d <- d
# data.table evaluates a call where `lazy_dt()` was called.
lazy <- function() evalq(dtplyr::lazy_dt(d), home)

groupings <- list(
  by = list(quote(list(.by = g)), list("g")),
  rollup = list(quote(list(.grouping = rollup(g))), list("g", character()))
)
sorted <- function(x) {
  x <- as.data.frame(x)
  x$g <- if (is.null(x$g)) "Total" else as.character(x$g)
  x <- x[order(x$g), c("g", setdiff(names(x), "g")), drop = FALSE]
  rownames(x) <- NULL
  x
}
margins <- function(dots, grouping) {
  dots <- lapply(dots, rlang::new_quosure, env = home)
  step <- lazy()
  sorted(collect(rlang::inject(marginplyr::summarize_with_margins(
    step, !!!dots, !!!as.list(groupings[[grouping]][[1L]])[-1L]
  ))))
}
native <- function(dots, grouping) {
  dots <- lapply(dots, rlang::new_quosure, env = home)
  sorted(do.call(rbind, lapply(groupings[[grouping]][[2L]], function(held) {
    sorted(collect(ungroup(summarise(
      group_by(lazy(), across(all_of(held))), !!!dots
    ))))
  })))
}

# magrittr fixes the pipes' names, and their infix spellings are under test.
# nolint start: pipe_consistency_linter.
leads <- list(
  dot = quote(.),
  parens = quote((.)),
  magrittr = quote(. %>% head(2)),
  eager = quote(. %!>% head(2)),
  tee = quote(. %T>% head(1)),
  exposed = quote(. %$% data.frame(v = v)),
  mixed = quote(. %>% head(3) %!>% head(2)),
  mixed_late = quote(. %!>% head(3) %>% head(2)),
  chain_parens = quote((. %>% head(2))),
  inside = quote(as.data.frame(. %>% head(2))),
  verb = quote(. %>% mutate(z = v)),
  verb_eager = quote(. %!>% mutate(z = v)),
  other = quote(other)
)
verbs <- list(
  filter = quote(filter(v > 1)),
  written = quote(filter(., v > 1)),
  owned_dot = quote(filter(v > nrow(.))),
  mutate = quote(mutate(across(everything(), as.character))),
  uncount = quote(tidyr::uncount(v)),
  plain = quote(head(1))
)
places <- list(
  rows = quote(list(w = nrow(X))),
  cols = quote(list(w = ncol(X))),
  piped = quote(list(w = X %>% nrow())),
  piped_eager = quote(list(w = X %!>% nrow())),
  share = quote(list(w = nrow(X), p = share_of_total(w))),
  forwarded = quote(list(across(v, fwd, k = g, n = nrow(X)))),
  forwarded_plain = quote(list(across(v, fwd_plain, n = nrow(X)))),
  bound = quote(list(w = {
    h <- X
    nrow(h(other))
  })),
  applied = quote(list(w = nrow(lapply(list(other), X)[[1]]))),
  mapped = quote(list(w = sum(sapply(list(other), X %!>% nrow())))),
  head = quote(list(w = nrow((X)(other)))),
  formal = quote(list(w = (function(.) nrow(X))(other)))
)
# nolint end

fill <- function(shape, ...) do.call(substitute, list(shape, list(...)))
probes <- list()
cells <- expand.grid(
  lead = names(leads), pipe = c("%>%", "%!>%", "%T>%"), verb = names(verbs),
  place = names(places), grouping = names(groupings), stringsAsFactors = FALSE
)
for (i in seq_len(nrow(cells))) local({
  cell <- cells[i, ]
  piped <- call(cell$pipe, leads[[cell$lead]], verbs[[cell$verb]])
  dots <- as.list(fill(places[[cell$place]], X = piped))[-1L]
  name <- paste(unlist(cell), collapse = ":")
  probes[[paste0("margins:", name)]] <<- function() {
    margins(dots, cell$grouping)
  }
  # dplyr has no shares, so a share has no native twin.
  if (cell$place != "share") {
    probes[[paste0("native:", name)]] <<- function() {
      native(dots, cell$grouping)
    }
  }
})
