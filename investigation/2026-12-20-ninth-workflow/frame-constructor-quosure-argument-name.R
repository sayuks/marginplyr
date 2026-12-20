# Investigated SHA: 3f8078f5828f46b4e9d30c3a95eefe6835aae1aa
# Run from the repository root: Rscript <this file>. Prints observed behaviour.
# A quosure injected as a frame-constructor argument is named differently
# from plain dplyr::summarise() (#2110).
Sys.setenv(LANGUAGE = "en")
# An unnamed argument of a recognized frame constructor (`tibble::tibble()`,
# `data.frame()`) that reaches the summary as an injected quosure -- the
# `{{ x }}` a caller's wrapper function writes, or `!!q` -- and holds
# `c_across()`, `if_any()` or a Grouping helper is named from marginplyr's
# rewritten expression rather than from the caller's spelling. The same
# expression written out is named natively (#1972). Values are right; the name
# is `sum(...)` (tibble) or `X.sum...Primitive.......dplyr..c_across...`
# (data.frame), two such arguments collide and the call is refused, and a later
# summary reading dplyr's name fails.
#
# Native control: plain `dplyr::summarise()` of the same call on the same local
# frame with `.by = c(g, h)`, the one grain `.by = g` plus
# `grouping_set(h)` plans. Both receive the same quosure in the same position.
suppressMessages(pkgload::load_all(".", quiet = TRUE))
suppressMessages(library(dplyr))

d <- data.frame(
  g = c(1, 1, 1, 2, 2, 2), h = c("a", "a", "b", "b", "b", "a"),
  v = 1:6, w = c(2, 1, 4, 3, 6, 7)
)

caught <- function(expr) {
  tryCatch(expr, error = function(cnd) {
    paste("ERROR:", gsub("\n", " | ", conditionMessage(cnd)))
  })
}
report <- function(label, native, margins) {
  cat("==", label, "\n")
  cat("  native: ", if (is.character(native)) native else
    paste(names(native), collapse = " | "), "\n")
  cat("  margins:", if (is.character(margins)) margins else
    paste(names(margins), collapse = " | "), "\n")
  if (is.data.frame(native) && is.data.frame(margins)) {
    cat("  values identical (unnamed):",
        identical(unname(as.list(native)), unname(as.list(margins))), "\n")
  }
}

# A caller's wrapper that embraces its argument into a frame constructor.
native_df <- function(data, x) summarise(data, data.frame({{ x }}), .by = c(g, h))
margins_df <- function(data, x) {
  summarize_with_margins(data, data.frame({{ x }}), .by = g,
                         .grouping = grouping_set(h))
}
native_tbl <- function(data, x, y) {
  summarise(data, tibble::tibble({{ x }}, {{ y }}), .by = c(g, h))
}
margins_tbl <- function(data, x, y) {
  summarize_with_margins(data, tibble::tibble({{ x }}, {{ y }}), .by = g,
                         .grouping = grouping_set(h))
}

cat("Expected: margins names equal native names in every case.\n\n")

for (input in list(data.frame = d, tibble = tibble::as_tibble(d))) {
  report(
    paste0("data.frame({{ x }}) with x = sum(c_across(c(v, w))), input ",
           class(input)[[1L]]),
    caught(native_df(input, sum(c_across(c(v, w))))),
    caught(margins_df(input, sum(c_across(c(v, w)))))
  )
}
# Shows the embraced spelling is an ordinary one for data.frame(): a plain
# column read works natively there. In tibble() it does not (tibble evaluates
# the quosure in its own mask), so there only mask-reading helpers reach it.
report(
  "data.frame({{ x }}) with x = sum(v) (no rewrite)",
  caught(native_df(d, sum(v))),
  caught(margins_df(d, sum(v)))
)
report(
  "tibble({{ x }}, {{ y }}) with x = sum(v), y = sum(w): fails natively too",
  caught(native_tbl(d, sum(v), sum(w))),
  caught(margins_tbl(d, sum(v), sum(w)))
)
report(
  "control, written out: data.frame(sum(c_across(c(v, w))))",
  caught(summarise(d, data.frame(sum(c_across(c(v, w)))), .by = c(g, h))),
  caught(summarize_with_margins(d, data.frame(sum(c_across(c(v, w)))),
                                .by = g, .grouping = grouping_set(h)))
)
report(
  "tibble({{ x }}, {{ y }}) with sum(c_across(v)), sum(c_across(w))",
  caught(native_tbl(d, sum(c_across(v)), sum(c_across(w)))),
  caught(margins_tbl(d, sum(c_across(v)), sum(c_across(w))))
)

q <- rlang::quo(sum(c_across(c(v, w))))
report(
  "tibble(!!q) then a summary reading dplyr's name",
  caught(summarise(d, tibble::tibble(!!q),
                   twice = `sum(c_across(c(v, w)))` * 2, .by = c(g, h))),
  caught(summarize_with_margins(d, tibble::tibble(!!q),
                                twice = `sum(c_across(c(v, w)))` * 2,
                                .by = g, .grouping = grouping_set(h)))
)
report(
  "named outer: out = tibble(!!q), inner names",
  caught(summarise(d, out = tibble::tibble(!!q), .by = c(g, h))$out),
  caught(summarize_with_margins(d, out = tibble::tibble(!!q), .by = g,
                                .grouping = grouping_set(h))$out)
)
qa <- rlang::quo(any(if_any(c(v, w), ~ .x > 3)))
report(
  "tibble(!!qa) with if_any()",
  caught(summarise(d, tibble::tibble(!!qa), .by = c(g, h))),
  caught(summarize_with_margins(d, tibble::tibble(!!qa), .by = g,
                                .grouping = grouping_set(h)))
)
# Supporting arm only: a Grouping helper has no native control, so this
# compares two marginplyr spellings. The expectation is #1972's acceptance
# criterion for the written form: one column named 'grouping_bit(h)', 0 on
# detail rows and 1 on margin rows.
qb <- rlang::quo(grouping_bit(h))
cat("== tibble(grouping_bit(h)) under rollup(h), written out vs injected\n")
written <- caught(summarize_with_margins(d, tibble::tibble(grouping_bit(h)),
                                         .by = g, .grouping = rollup(h)))
injected <- caught(summarize_with_margins(d, tibble::tibble(!!qb),
                                          .by = g, .grouping = rollup(h)))
cat("  written: ", paste(names(written), collapse = " | "), "::",
    paste(written[[3L]], collapse = " "), "\n")
cat("  injected:", if (is.character(injected)) injected else
  paste(names(injected), collapse = " | "), "\n")
