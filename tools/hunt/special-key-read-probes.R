# Probes for `regression-sweep.R`: a summary on a dtplyr step whose grouping
# key has a name data.table locks while it evaluates `j` (#2147), read or not
# read by the summary. Each probe runs on the ordinary name `g` too, whose
# result a special name's has to equal once the key is renamed.
suppressMessages(library(dplyr))

sorted <- function(x) {
  x <- as.data.frame(collect(x))
  x <- x[do.call(order, unname(lapply(x, function(column) {
    vapply(column, function(value) paste(format(value), collapse = " "), "")
  }))), , drop = FALSE]
  rownames(x) <- NULL
  x
}
frame <- function(key, values) {
  out <- data.frame(
    g = values, h = c("p", "q", "q", "p"), v = c(1, 2, 4, 8),
    i = c(1L, 2L, 4L, 8L)
  )
  names(out)[[1L]] <- key
  out
}
values <- list(
  character = c("a", "a", "b", "b"), number = c(5, 5, 7, 7),
  factor = factor(c("a", "a", "b", "b"), levels = c("b", "a"))
)

# `K` is the key.
reads <- c(
  max = "x = max(as.character(`K`))",
  length = "x = length(`K`)",
  n_distinct = "x = n_distinct(`K`)",
  dollar = "x = max(as.character(.data$`K`))",
  index = "x = max(as.character(.data[['K']]))",
  index_var = "x = max(as.character(.data[[key_name]]))",
  first = "x = first(`K`)",
  last = "x = last(`K`)",
  first_only = "x = dplyr::first(`K`)",
  subset = "x = `K`[1]",
  unique = "x = length(unique(`K`))",
  unread = "x = sum(v)",
  count = "x = n()",
  row_wise = "x = paste0(`K`, '!')",
  pasted_first = "x = paste0(first(`K`), sum(v))",
  weighted = "x = sum(v[`K` == first(`K`)])",
  two = "x = max(as.character(`K`)), y = length(`K`) + sum(v)",
  later = "x = length(`K`), y = x + 1L",
  unnamed = "length(`K`)",
  quosure = "x = !!rlang::quo(length(`K`))",
  local = "x = local({ z <- `K`; length(z) })",
  local_assign = "x = local({ `K` <- 1:7; length(`K`) })",
  assign = "x = { `K` <- 1:7; length(`K`) }",
  formal = "x = (function(`K`) length(`K`))(1:7)",
  lambda_literal = "x = sum(vapply(v, function(z) z * length(`K`), 1))",
  with_list = "x = with(list(`K` = 1:7), length(`K`))",
  get = "x = length(get('K'))",
  quoted = "x = length(quote(`K`))",
  field = "x = length(list(`K` = 1:7)$`K`)",
  across_lambda = "across(v, ~ sum(.x) + length(`K`))",
  across_literal = "across(v, function(z) sum(z) + length(`K`))",
  across_list = "across(c(v, i), list(a = ~ sum(.x) + length(`K`), b = max))",
  across_dots = "across(v, paste0, first(`K`))",
  across_everything = "across(everything(), ~ length(.x))",
  across_where = "across(where(is.numeric), sum)",
  pick = "x = ncol(pick(everything()))",
  if_any = "x = sum(if_any(v, ~ .x > length(`K`)))",
  sd_columns = "x = ncol(.SD)",
  sd_names = "x = paste(names(.SD), collapse = ' ')",
  count_symbol = "x = .N",
  group_symbol = "x = .GRP",
  row_symbol = "x = sum(.I)",
  by_symbol = "x = length(.BY)",
  helper = "x = grouping_bit(`K`)",
  helper_beside = "x = length(`K`), y = grouping_bit(`K`)",
  helper_in_call = "x = if (grouping_bit(`K`) == 1L) 'all' else first(`K`)",
  helper_id = "x = grouping_id(`K`)",
  helper_unnamed = "grouping_bit(`K`)",
  helper_quosure = "x = grouping_bit(!!rlang::quo(`K`))",
  helper_across = "across(v, ~ sum(.x) + grouping_bit(`K`))",
  helper_share = "x = sum(v), y = share_of_total(x), z = grouping_bit(`K`)",
  share = "x = sum(v), y = share_of_total(x)",
  share_key = "x = length(`K`), y = share_of_total(x)",
  share_parent = "x = sum(v * length(`K`)), y = share_of_parent(x)",
  share_beside = "z = length(`K`), x = sum(v), y = share_of_total(x)",
  share_across = "across(v, ~ sum(.x) + length(`K`)), y = share_of_total(v)"
)
groupings <- c(
  by = ".by = all_of(key_name)",
  rollup = ".grouping = rollup(all_of(key_name))",
  by_rollup = ".by = all_of(key_name), .grouping = rollup(h)",
  cube = ".grouping = cube(all_of(key_name), h), .id = 'set', .sort = 'last'",
  derived = ".grouping = rollup(all_of(key_name))",
  grouped = ""
)
roles <- names(groupings)
keys <- c("g", ".N", ".I", ".SD", ".SDall", ".GRP", ".NGRP", ".BY", ".xSD",
          ".iSD")

run <- function(key_name, value, read, grouping, input = dtplyr::lazy_dt) {
  data <- input(frame(key_name, values[[value]]))
  if (identical(grouping, "grouped")) {
    data <- group_by(data, across(all_of(key_name)))
  }
  if (identical(grouping, "derived")) {
    data <- filter(mutate(data, w = .data$v * 2), .data$w > 2)
  }
  text <- paste(c(
    "marginplyr::summarize_with_margins(data",
    gsub("K", key_name, reads[[read]], fixed = TRUE),
    if (nzchar(groupings[[grouping]])) groupings[[grouping]]
  ), collapse = ", ")
  text <- gsub("(rollup|cube|grouping_bit|grouping_id|share_of_[a-z]+)\\(",
               "marginplyr::\\1(", text)
  sorted(eval(str2lang(paste0(text, ")"))))
}

probes <- list()
for (key in keys) for (read in names(reads)) for (grouping in roles) {
  # `share_of_parent()` takes one pure `rollup()`.
  if (read == "share_parent" && grouping %in% c("by", "cube", "grouped")) next
  # The type of the key is crossed with one grouping only.
  for (value in if (grouping == "rollup") names(values) else "character") {
    local({
      k <- key
      r <- read
      g <- grouping
      v <- value
      probes[[paste(k, r, g, v, sep = ":")]] <<- function() run(k, v, r, g)
    })
  }
}

# Two such keys in one specification.
for (first in keys) for (second in setdiff(keys, first)) {
  local({
    k <- c(first, second)
    probes[[paste("pair", first, second, sep = ":")]] <<- function() {
      data <- frame(k[[1L]], values$character)
      names(data)[[2L]] <- k[[2L]]
      sorted(marginplyr::summarize_with_margins(
        dtplyr::lazy_dt(data),
        x = length(!!as.name(k[[1L]])), y = max(!!as.name(k[[2L]])),
        z = marginplyr::grouping_id(!!!lapply(k, as.name)),
        .grouping = marginplyr::rollup(all_of(k))
      ))
    }
  })
}
