# Probes for `regression-sweep.R`: spellings of a top-level `across()`'s `.fns`
# that dtplyr evaluates in the caller's frame, with and without a read of a held
# grouping key (#2178). A probe with the head `paren`, `identity`, `braces`,
# `local` or `held` is read against its `written` one, within one `run` output.
suppressMessages(library(dplyr))
options(lifecycle_verbosity = "quiet")

frame <- function(key) {
  d <- data.frame(
    g = c("a", "a", "b"), h = c("p", "q", "p"), v = c(1, 2, 4), w = c(3, 5, 9)
  )
  names(d)[1] <- key
  d
}
heads <- c(
  written = "%f", paren = "(%f)", identity = "identity(%f)",
  braces = "{ %f }", local = "local(%f)",
  held = "(local({ f <- %f; f }))", quoted = "quote(%f)",
  listed = "(list(%f))", in_list = "list(a = (%f))"
)
lambdas <- c(
  bare = "~ %k", bare_column = "~ .x", key = "~ .data$%k",
  paste = "~ paste0(.data$%k, .data$.x)",
  key_only = "~ paste0(.data$%k, '!')", index = "~ paste0(.data[['%k']], '!')",
  max = "~ paste0(max(.data$%k), sum(.data$.x))", first = "~ first(.data$%k)",
  first_two = "~ paste0(first(.data$%k), .data$.x)", t = "~ t(.data$%k)",
  no_key = "~ sum(.data$.x)", no_key_rows = "~ paste0(.data$.x, '!')",
  other = "~ paste0(.data$h, .data$.x)", other_max = "~ max(.data$h)",
  bare_x = "~ paste0(.data$%k, .x)", bare_key = "~ max(%k)",
  constant = "~ 1", count = "~ n()"
)
functions <- c(
  paste = "paste0", max = "max", literal = "function(x, k) paste0(k, x)",
  reducing = "function(x, k) paste0(max(k), sum(x))",
  ignoring = "function(x, k) paste0(x, '!')",
  label = "function(x, k) deparse(substitute(k))"
)
forwards <- c(
  key = "%k", max = "max(%k)", pasted = "paste0(%k, '!')", other = "h",
  first_list = "first(list(%k))[[1]]", named = "k = %k"
)
tails <- c(
  by = ".by = %k", by_rollup = ".by = %k, .grouping = rollup(h)",
  rollup = ".grouping = rollup(%k)"
)
companions <- c(
  alone = "", sum = "s = sum(w), ",
  share = "s = sum(w), p = share_of_total(s), "
)
run_margin <- function(text, key) {
  env <- new.env(parent = globalenv())
  env$step <- dtplyr::lazy_dt(frame(key))
  as.data.frame(collect(eval(parse(text = text), env)))
}
probe <- function(summary, key, tail, companion) {
  force(key)
  dots <- gsub("%k", key, paste0(companions[[companion]], summary))
  text <- paste0("summarize_with_margins(step, ", dots, ", ",
                 gsub("%k", key, tails[[tail]]), ")")
  function() run_margin(text, key)
}
probes <- list()
for (key in c("g", ".x")) for (tail in names(tails)) {
  for (companion in names(companions)) {
    if (companion == "share" && tail == "by") next
    if (key == ".x" && companion != "alone") next
    if (key == ".x" && tail == "by_rollup") next
    id <- paste(key, tail, companion, sep = ":")
    for (head in names(heads)) for (lambda in names(lambdas)) {
      probes[[paste(id, head, lambda, sep = ":")]] <- probe(paste0(
        "across(v, ", sub("%f", lambdas[[lambda]], heads[[head]], fixed = TRUE),
        ")"
      ), key, tail, companion)
    }
    for (head in setdiff(names(heads), "listed")) for (fn in names(functions)) {
      for (forward in names(forwards)) {
        probes[[paste(id, head, fn, forward, sep = ":")]] <- probe(paste0(
          "across(v, ",
          sub("%f", functions[[fn]], heads[[head]], fixed = TRUE), ", ",
          forwards[[forward]], ")"
        ), key, tail, companion)
      }
    }
  }
}
