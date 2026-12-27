# Probes for `regression-sweep.R`: a summary on a dtplyr step that reads `.BY`
# (#2192). A `margins` probe is the Margin verb's result; its `native` twin
# binds native dtplyr's `summarise()` of each grouping set.
suppressMessages(library(dplyr))

sorted <- function(x) {
  x <- as.data.frame(x)
  x <- x[do.call(order, unname(lapply(x, function(column) {
    vapply(column, function(value) paste(format(value), collapse = " "), "")
  }))), , drop = FALSE]
  rownames(x) <- NULL
  x
}
frame <- function(key = "g", type = "character") {
  out <- data.frame(
    v = c(1, 2, 4, 8, 16), g = c(1, 2, 2, 3, 3), i = c(10L, 20L, 30L, 40L, 50L),
    h = c("p", "q", "q", "p", "q"), w = c(3, 1, 4, 1, 5)
  )
  out$g <- switch(
    type, number = out$g, integer = as.integer(out$g),
    character = letters[out$g],
    factor = factor(letters[out$g], levels = c("c", "b", "a", "z")),
    factor_na = addNA(factor(c("a", NA, NA, "b", "b"))),
    ordered = factor(letters[out$g], levels = c("c", "b", "a"), ordered = TRUE),
    logical = out$g > 2, date = as.Date("2026-01-01") + out$g,
    datetime = as.POSIXct("2026-01-01", tz = "UTC") + out$g,
    missing = c("a", NA, NA, "b", "b"),
    labelled = structure(letters[out$g], label = "A label"),
    haven = haven::labelled(out$g, c(one = 1, two = 2), "A label")
  )
  names(out)[[2L]] <- key
  out
}
inputs <- list(
  lazy = function(d) dtplyr::lazy_dt(d),
  data_table = function(d) dtplyr::lazy_dt(data.table::as.data.table(d)),
  key_by = function(d) dtplyr::lazy_dt(d, key_by = "h"),
  mutated = function(d) mutate(dtplyr::lazy_dt(d), z = .data$v * 2),
  filtered = function(d) filter(dtplyr::lazy_dt(d), .data$v < 8),
  renamed = function(d) rename(dtplyr::lazy_dt(d), h2 = "w"),
  arranged = function(d) arrange(dtplyr::lazy_dt(d), desc(.data$v)),
  empty = function(d) filter(dtplyr::lazy_dt(d), .data$v > 100),
  by_column = function(d) {
    dtplyr::lazy_dt(setNames(d, sub("^w$", ".BY", names(d))))
  }
)
held <- quote(paste(names(.BY), collapse = " "))
key_name <- "g"

# `K` is the first key.
reads <- c(
  field = "x = .BY$K",
  index = "x = .BY[['K']]",
  index_var = "x = .BY[[key_name]]",
  position = "x = .BY[[1]]",
  last_position = "x = as.character(.BY[[length(.BY)]])",
  names = "x = paste(names(.BY), collapse = ' ')",
  length = "x = length(.BY)",
  is_null = "x = is.null(.BY$K)",
  paste = "x = paste0(.BY$K, '!')",
  max = "x = max(as.character(.BY$K))",
  class = "x = paste(class(.BY$K), collapse = ' ')",
  levels = "x = paste(levels(.BY$K), collapse = ' ')",
  label = "x = paste(attr(.BY$K, 'label'), '')",
  other = "x = paste0(.BY$h, '!')",
  absent = "x = is.null(.BY$v)",
  whole = "x = list(.BY)",
  whole_named = "x = (function(b) paste(names(b), collapse = ' '))(.BY)",
  whole_str = "x = paste(deparse(as.list(.BY)), collapse = '')",
  whole_paste = "x = do.call(paste, .BY)",
  sub = "x = names(.BY['K'])",
  in_names = "x = 'K' %in% names(.BY)",
  with = "x = with(.BY, paste0(K, '!'))",
  lapply = "x = paste(unlist(lapply(.BY, as.character)), collapse = ' ')",
  unlist = "x = paste(names(unlist(lapply(.BY, nchar))), collapse = ' ')",
  get = "x = paste(names(get('.BY')), collapse = ' ')",
  get_field = "x = paste0(get('.BY')$K, '!')",
  get0 = "x = paste(names(get0('.BY')), collapse = ' ')",
  mget = "x = paste(names(mget('.BY')[[1]]), collapse = ' ')",
  eval = "x = eval(quote(paste0(.BY$K, '!')))",
  eval_text = "x = eval(str2lang(\"paste0(.BY$K, '!')\"))",
  eval_held = "x = eval(held)",
  evalq = "x = evalq(paste0(.BY$K, '!'))",
  injected = "x = !!held",
  quosure = "x = !!rlang::quo(paste0(.BY$K, '!'))",
  local = "x = local({ b <- .BY; paste(names(b), collapse = ' ') })",
  braces = "x = { b <- .BY; paste(names(b), collapse = ' ') }",
  literal = "x = (function() paste(names(.BY), collapse = ' '))()",
  nested_literal = paste0(
    "x = sum(sapply(1:2, function(z) z * ('K' %in% names(.BY))))"
  ),
  condition = "x = if (is.null(.BY$K)) 'none' else 'some'",
  filter_rows = "x = sum(v[`K` == .BY$K])",
  unnamed = "paste0(.BY$K, '!')",
  bound = "x = (function(.BY) length(.BY))(1:7)",
  bound_local = "x = local({ .BY <- 1:7; length(.BY) })",
  assigned = "x = { .BY <- 1:7; length(.BY) }",
  fielded = "x = list(.BY = 5)$.BY",
  quoted = "x = length(quote(.BY))",
  exists = "x = exists('.BY')",
  across_lambda = "across(v, ~ paste0(sum(.x), .BY$K))",
  across_literal = "across(v, function(z) sum(z)), x = paste0(.BY$K, '!')",
  across_literal_by = "across(v, function(z) paste(names(.BY), sum(z)))",
  across_list = paste0(
    "across(c(v, i), ",
    "list(a = ~ paste(names(.BY), collapse = ' '), b = max))"
  ),
  across_dots = paste0(
    "across(v, function(z, b) paste(names(b), collapse = ' '), b = .BY)"
  ),
  across_dots_field = "across(v, function(z, b) paste(b, sum(z)), b = .BY$K)",
  across_dots_plain = "across(v, function(z, b) paste(b, sum(z)), .BY$K)",
  across_literal_key = paste0(
    "across(v, function(z, k, b) paste(b, max(k), sum(z)), ",
    "k = `K`, b = names(.BY)[1])"
  ),
  across_evaluated_key = paste0(
    "across(v, identity(function(z, k, b) paste(b, max(k), sum(z))), ",
    "k = `K`, b = names(get('.BY'))[1])"
  ),
  if_any = "x = sum(if_any(v, ~ .x > length(.BY$K)))",
  nested_filter = "x = nrow(filter(.SD, .BY$K == 'b'))",
  nested_mutate = "x = names(mutate(.SD, q = names(.BY)[1]))[1]",
  nested_other = "x = nrow(filter(data.frame(a = 1:3), a > length(.BY$K)))",
  nested_summarise = "x = summarise(.SD, q = paste0(.BY$K, sum(v)))$q",
  nested_dot = "x = nrow(filter(., .BY$K == 'b'))",
  beside_sum = "x = .BY$K, y = sum(v), n = n()",
  beside_first = "y = sum(v), n = n(), x = .BY$K",
  beside_median = "y = median(i), x = .BY$K",
  beside_sd = "x = .BY$K, y = ncol(.SD), z = paste(names(.SD), collapse = ' ')",
  beside_key = "x = .BY$K, y = length(`K`), z = max(as.character(`K`))",
  twice = "x = .BY$K, y = paste(names(.BY), collapse = ' ')",
  size = "x = .N * length(.BY$K)",
  # Reads nothing of `.BY`.
  unread = "x = sum(v)",
  unread_median = "x = median(i)",
  unread_get = "x = sum(get('v'))",
  unread_eval = "x = sum(eval(quote(v)))",
  unread_setting = "x = median(i, na.rm = eval(quote(TRUE)))",
  unread_setting_text = "x = median(i, na.rm = eval(str2lang('TRUE')))",
  unread_mean = "x = mean(eval(quote(v))), y = mean(v)",
  unread_sd = "x = ncol(.SD)",
  # Reads no walk of `j` sees.
  unseen_value = "x = paste(names(f_get('.BY')), collapse = ' ')",
  unseen_frame = "x = f_frame()"
)
f_get <- get
f_frame <- function(frame = parent.frame()) {
  paste(names(get(".BY", envir = frame)), collapse = " ")
}

# The held keys of each set a specification expands to, in the order the plan
# gives them.
groupings <- list(
  by = list(".by = K", list("K")),
  by_two = list(".by = c(K, h)", list(c("K", "h"))),
  by_swapped = list(".by = c(h, K)", list(c("h", "K"))),
  by_rollup = list(".by = h, .grouping = rollup(K)", list(c("h", "K"), "h")),
  by_rollup_key = list(
    ".by = K, .grouping = rollup(h)", list(c("K", "h"), "K")
  ),
  by_cube = list(
    ".by = i, .grouping = cube(K, h)",
    list(c("i", "K", "h"), c("i", "K"), c("i", "h"), "i")
  ),
  rollup = list(".grouping = rollup(K)", list("K", NULL)),
  sets = list(".grouping = grouping_sets(h, K)", list("h", "K")),
  sets_two = list(
    ".grouping = grouping_sets(c(h, K), K)", list(c("h", "K"), "K")
  ),
  sets_swapped = list(
    ".grouping = grouping_sets(K, c(h, K))", list("K", c("K", "h"))
  ),
  sets_three = list(
    ".by = i, .grouping = grouping_sets(c(K, w), c(h, w))",
    list(c("i", "K", "w"), c("i", "w", "h"))
  ),
  sets_repeated = list(
    ".grouping = grouping_sets(K, K), .duplicates = 'keep'", list("K", "K")
  )
)
options_of <- c(
  plain = "", id = ", .id = 'set'", sorted = ", .sort = 'last'",
  first = ", .sort = 'first', .margin_label_position = 'first'",
  unlabelled = ", .margin_label = NULL",
  checked = ", .check_margin_label = TRUE",
  kept = ", .duplicates = 'keep'"
)
verbs <- "(rollup|cube|grouping_sets|share_of_[a-z]+|grouping_[a-z]+)\\("

labelled <- function(x, keys, held) {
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
call_with <- function(head, text, key) {
  text <- gsub("'K'", paste0("'", key, "'"), paste0(head, text), fixed = TRUE)
  text <- gsub("`K`", "K", text, fixed = TRUE)
  text <- gsub("K", paste0("`", key, "`"), text, fixed = TRUE)
  text <- gsub(paste0("(?<!:)\\b", verbs), "marginplyr::\\1(", text,
               perl = TRUE)
  str2lang(text)
}
margins <- function(data, read, grouping, option = "plain", key = "g",
                    grouped = FALSE) {
  # `step` is read by the call `call_with()` writes.
  # nolint next: object_usage_linter.
  step <- if (grouped) group_by(data, across(all_of(key))) else data
  spec <- if (grouped) "" else paste0(", ", groupings[[grouping]][[1L]])
  out <- collect(eval(call_with(
    "marginplyr::summarize_with_margins(step, ",
    paste0(read, spec, options_of[[option]], ")"), key
  )))
  keys <- unique(unlist(groupings[[grouping]][[2L]]))
  keys <- gsub("K", key, keys, fixed = TRUE)
  out <- as.data.frame(ungroup(out))
  for (name in keys) {
    out[[name]] <- as.character(out[[name]])
    if (option == "unlabelled") out[[name]][is.na(out[[name]])] <- "Total"
  }
  out$set <- NULL
  sorted(out[c(keys, setdiff(names(out), keys))])
}
native <- function(data, read, grouping, key = "g") {
  sets <- lapply(groupings[[grouping]][[2L]], function(set) {
    gsub("K", key, set, fixed = TRUE)
  })
  keys <- unique(unlist(sets))
  sorted(do.call(rbind, lapply(sets, function(held_keys) {
    # `step` is read by the call `call_with()` writes.
    # nolint next: object_usage_linter.
    step <- if (length(held_keys)) {
      group_by(data, across(all_of(held_keys)))
    } else {
      data
    }
    labelled(collect(ungroup(eval(call_with(
      "summarise(step, ", paste0(read, ")"), key
    )))), keys, held_keys)
  })))
}

probes <- list()
pair <- function(name, data, read, grouping, option = "plain", key = "g",
                 grouped = FALSE) {
  force(data)
  force(read)
  force(grouping)
  force(option)
  force(key)
  force(grouped)
  stats::setNames(list(
    function() margins(data(), read, grouping, option, key, grouped),
    function() native(data(), read, grouping, key)
  ), paste0(c("margins:", "native:"), name))
}
input_of <- function(input, key = "g", type = "character") {
  force(input)
  force(key)
  force(type)
  function() inputs[[input]](frame(key, type))
}

for (read in names(reads)) {
  for (grouping in setdiff(names(groupings), "sets_repeated")) {
    probes <- c(probes, pair(
      paste("read", read, grouping, sep = ":"),
      input_of("lazy"), reads[[read]], grouping
    ))
  }
  probes <- c(probes, pair(
    paste("read", read, "grouped", sep = ":"),
    input_of("lazy"), reads[[read]], "by", grouped = TRUE
  ))
}
few <- c("position", "names", "paste", "whole", "class",
         "levels", "label", "get", "eval_text", "across_lambda", "across_dots",
         "nested_filter", "beside_sum", "beside_key", "beside_sd")
keys <- c("key", "a b", "..1a", "if", ".x", "v2", "names",
          "é", "get", "eval", ".N", ".I", ".SD", ".SDall", ".GRP", ".NGRP",
          ".BY", ".xSD", ".iSD", "..marginplyr_key_1")
for (read in few) {
  for (key in keys) for (grouping in c("by_rollup", "by_rollup_key")) {
    probes <- c(probes, pair(
      paste("key", key, read, grouping, sep = ":"),
      input_of("lazy", key), reads[[read]], grouping, key = key
    ))
  }
  for (input in names(inputs)) for (grouping in c("by_two", "by_rollup_key")) {
    probes <- c(probes, pair(
      paste("input", input, read, grouping, sep = ":"),
      input_of(input), reads[[read]], grouping
    ))
  }
  for (type in c("number", "integer", "factor", "factor_na", "ordered",
                 "logical", "date", "datetime", "missing", "labelled",
                 "haven")) {
    probes <- c(probes, pair(
      paste("type", type, read, sep = ":"),
      input_of("lazy", type = type), reads[[read]], "by_rollup_key"
    ))
  }
  probes <- c(probes, pair(
    paste("repeated", read, sep = ":"),
    input_of("lazy"), reads[[read]], "sets_repeated"
  ))
  for (option in names(options_of)[-1L]) {
    probes <- c(probes, pair(
      paste("option", option, read, sep = ":"),
      input_of("lazy"), reads[[read]], "by_rollup_key", option
    ))
  }
}

# A share or a Grouping helper beside a summary that reads `.BY`. The outputs
# native dtplyr has no counterpart for are dropped.
beside <- list(
  total = c("s = sum(v), p = share_of_total(s), ", "s = sum(v), "),
  total_plain = c(
    "s = sum(v * 2), p = share_of_total(s), ", "s = sum(v * 2), "
  ),
  parent = c("s = sum(v), p = share_of_parent(s), ", "s = sum(v), "),
  total_across = c(
    "across(v, list(s = sum)), p = share_of_total(v_s), ",
    "across(v, list(s = sum)), "
  ),
  helper = c("p = grouping_bit(h), ", ""),
  helper_id = c("p = grouping_id(h), ", ""),
  of_by = c(
    "s = sum(v) * nchar(.BY$K), p = share_of_total(s), ",
    "s = sum(v) * nchar(.BY$K), "
  ),
  of_across = c(
    paste0("across(v, list(s = function(z, b) sum(z) * nchar(b)), ",
           "b = .BY$K), p = share_of_total(v_s), "),
    "across(v, list(s = function(z, b) sum(z) * nchar(b)), b = .BY$K), "
  ),
  output_name = c(
    "`.BY` = sum(v), p = share_of_total(`.BY`), ", "`.BY` = sum(v), "
  ),
  of_names = c(
    "s = length(.BY$K), p = share_of_parent(s), ", "s = length(.BY$K), "
  )
)
for (what in names(beside)) for (read in few) {
  specials <- if (read %in% c("paste", "position")) c(".BY", "by_column")
  for (key in c("g", specials)) {
    for (after in c(FALSE, TRUE)) local({
      w <- what
      k <- if (key == "by_column") "g" else key
      input <- if (key == "by_column") key else "lazy"
      join <- function(share, text) {
        if (!nzchar(share)) return(text)
        share <- sub(", $", "", share)
        paste(if (after) c(text, share) else c(share, text), collapse = ", ")
      }
      texts <- c(
        join(beside[[w]][[1L]], reads[[read]]),
        join(beside[[w]][[2L]], reads[[read]])
      )
      name <- paste("beside", w, read, key, after, sep = ":")
      probes[[paste0("margins:", name)]] <<- function() {
        out <- margins(input_of(input, k)(), texts[[1L]], "by_rollup_key",
                       key = k)
        sorted(out[setdiff(names(out), "p")])
      }
      probes[[paste0("native:", name)]] <<- function() {
        native(input_of(input, k)(), texts[[2L]], "by_rollup_key", key = k)
      }
    })
  }
}
