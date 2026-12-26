# Probes for `regression-sweep.R`: a summary on a dtplyr step that reads `.SD`
# (#2148). A `margins` probe is the Margin verb's result; its `native` twin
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
frame <- function(key = "g", type = "number") {
  out <- data.frame(
    v = c(1, 2, 4, 8), g = c(5, 5, 7, 7), i = c(10, 20, 30, 40),
    h = c(1, 2, 2, 1), w = c(3, 1, 4, 1)
  )
  out$g <- switch(
    type, number = out$g, integer = as.integer(out$g),
    character = letters[out$g], factor = factor(letters[out$g]),
    logical = out$g > 5, date = as.Date("2026-01-01") + out$g
  )
  names(out)[[2L]] <- key
  out
}
inputs <- list(
  lazy = function(d, held) dtplyr::lazy_dt(d),
  data_table = function(d, held) dtplyr::lazy_dt(data.table::as.data.table(d)),
  key_by = function(d, held) dtplyr::lazy_dt(d, key_by = "h"),
  mutated = function(d, held) mutate(dtplyr::lazy_dt(d), z = .data$v * 2),
  filtered = function(d, held) filter(dtplyr::lazy_dt(d), .data$v < 8),
  selected = function(d, held) {
    select(dtplyr::lazy_dt(d), "i", everything(), -"w")
  },
  renamed = function(d, held) rename(dtplyr::lazy_dt(d), i2 = "i"),
  joined = function(d, held) {
    left_join(dtplyr::lazy_dt(d), dtplyr::lazy_dt(data.frame(
      h = c(1, 2), j = c(100, 200)
    )), by = "h")
  },
  arranged = function(d, held) arrange(dtplyr::lazy_dt(d), desc(.data$v)),
  empty = function(d, held) filter(dtplyr::lazy_dt(d), .data$v > 100),
  only_keys = function(d, held) select(dtplyr::lazy_dt(d), all_of(held)),
  shadowed = function(d, held) {
    dtplyr::lazy_dt(setNames(d, sub("^w$", ".", names(d))))
  },
  special_column = function(d, held) {
    dtplyr::lazy_dt(setNames(d, sub("^w$", ".xSD", names(d))))
  },
  sd_column = function(d, held) {
    dtplyr::lazy_dt(setNames(d, sub("^w$", ".SD", names(d))))
  }
)

# `K` is the first key.
reads <- c(
  sum = "x = sum(.SD)",
  ncol = "x = ncol(.SD)",
  names = "x = paste(names(.SD), collapse = ' ')",
  dot = "x = length(.)",
  dot_sum = "x = sum(.)",
  dot_names = "x = paste(names(.), collapse = ' ')",
  unnamed = "ncol(.SD)",
  held_field = "x = is.null(.SD$K)",
  held_paste = "x = paste0(.SD$K, '!')",
  held_index = "x = 'K' %in% names(.SD)",
  field = "x = sum(.SD$v)",
  bracket = "x = sum(.SD[['v']])",
  sub = "x = .SD[1][['v']]",
  row_sums = "x = sum(rowSums(.SD))",
  lapply = "x = sum(unlist(lapply(.SD, max)))",
  nested_literal = "x = sum(sapply(1:2, function(z) z * ncol(.SD)))",
  local = "x = local({ n <- .SD; ncol(n) })",
  braces = "x = { n <- .SD; ncol(n) }",
  nrow = "x = nrow(.SD)",
  unique = "x = nrow(unique(.SD))",
  list = "x = list(names(.SD))",
  get = "x = ncol(get('.SD'))",
  mget = "x = ncol(mget('.SD')[[1]])",
  get_other = "x = ncol(.SD) + sum(get('v'))",
  eval = "x = ncol(eval(quote(.SD)))",
  eval_text = "x = ncol(eval(str2lang('.SD')))",
  eval_other = "x = ncol(.SD) + sum(eval(str2lang('v')))",
  eval_only = "x = sum(eval(str2lang('v')))",
  eval_beside = "x = ncol(.SD), y = sum(eval(str2lang('v')))",
  eval_first = "y = sum(eval(str2lang('v'))), x = ncol(.SD)",
  eval_other_key = "x = ncol(.SD) + length(unique(eval(str2lang('K'))))",
  eval_key = "x = length(unique(eval(str2lang('K'))))",
  get_key = "x = ncol(.SD) + length(unique(get('K')))",
  key_beside = "x = ncol(.SD), y = as.character(max(as.character(K)))",
  key_inside = "x = ncol(.SD) + length(unique(K))",
  other_beside = "x = ncol(.SD), y = sum(v), z = median(i), n = n()",
  special_beside = "x = ncol(.SD) * .N",
  repeated = "x = ncol(.SD), y = sum(.SD)",
  bound = "x = (function(.SD) length(.SD))(1:7)",
  bound_local = "x = local({ .SD <- 1:7; length(.SD) })",
  fielded = "x = list(.SD = 5)$.SD",
  across_lambda = "across(v, ~ sum(.x) + ncol(.SD))",
  across_literal = "across(v, function(z) sum(z) + 1), x = ncol(.SD)",
  across_list = "across(v, list(a = ~ ncol(.SD), b = max))",
  across_dots = "across(v, weighted.mean, w = .SD$v)",
  across_dots_names = "across(v, function(z, n) length(n), n = .SD)",
  across_key_dots = paste0(
    "across(v, function(z, k, n) length(n) + length(unique(k)), ",
    "k = K, n = .SD)"
  ),
  across_everything = "across(everything(), length), x = ncol(.SD)",
  pick = "x = ncol(pick(any_of(c('v', 'i')))), y = ncol(.SD)",
  quosure = "x = !!rlang::quo(ncol(.SD))",
  unread = "x = sum(v)",
  nested_verb = "x = nrow(filter(.SD, v > 1))",
  nested_names = "x = length(names(mutate(.SD, q = 1)))"
)

# The held keys of each set a specification expands to, in its own spelling.
groupings <- list(
  by = list(".by = K", list("K")),
  by_two = list(".by = c(K, h)", list(c("K", "h"))),
  rollup = list(".grouping = rollup(K)", list("K", NULL)),
  rollup_two = list(".grouping = rollup(K, h)", list(c("K", "h"), "K", NULL)),
  cube = list(
    ".grouping = cube(K, h)", list(c("K", "h"), "K", "h", NULL)
  ),
  by_rollup = list(".by = h, .grouping = rollup(K)", list(c("h", "K"), "h")),
  sets = list(
    ".grouping = grouping_sets(h, K)", list("h", "K")
  )
)
options_of <- c(
  plain = "", id = ", .id = 'set'", sorted = ", .sort = 'last'",
  first = ", .sort = 'first', .margin_label_position = 'first'",
  unlabelled = ", .margin_label = NULL",
  checked = ", .check_margin_label = TRUE"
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
  text <- gsub("K", paste0("`", key, "`"), text, fixed = TRUE)
  text <- gsub(paste0("(?<!:)\\b", verbs), "marginplyr::\\1(", text,
               perl = TRUE)
  str2lang(text)
}
margins <- function(data, read, grouping, option = "plain", key = "g",
                    grouped = FALSE) {
  step <- if (grouped) group_by(data, across(all_of(key))) else data
  spec <- if (grouped) "" else paste0(", ", groupings[[grouping]][[1L]])
  # data.table warns where `.SDcols` is given and nothing in `j` reads `.SD`.
  out <- withCallingHandlers(collect(eval(call_with(
    "marginplyr::summarize_with_margins(step, ",
    paste0(read, spec, options_of[[option]], ")"), key
  ))), warning = function(cnd) {
    if (grepl(".SDcols", conditionMessage(cnd), fixed = TRUE)) {
      stop(conditionMessage(cnd), call. = FALSE)
    }
  })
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
  sorted(do.call(rbind, lapply(sets, function(held) {
    step <- if (length(held)) {
      group_by(data, across(all_of(held)))
    } else {
      data
    }
    labelled(collect(ungroup(eval(call_with(
      "summarise(step, ", paste0(read, ")"), key
    )))), keys, held)
  })))
}

probes <- list()
pair <- function(name, data, read, grouping, option = "plain", key = "g",
                 grouped = FALSE, native_read = read) {
  force(data)
  force(read)
  force(grouping)
  force(option)
  force(key)
  force(grouped)
  force(native_read)
  probes[[paste0("margins:", name)]] <<- function() {
    margins(data(), read, grouping, option, key, grouped)
  }
  probes[[paste0("native:", name)]] <<- function() {
    native(data(), native_read, grouping, key)
  }
}
input_of <- function(input, key = "g", type = "number") {
  force(input)
  force(key)
  force(type)
  function() inputs[[input]](frame(key, type), c(key, "h"))
}

for (read in names(reads)) {
  for (grouping in names(groupings)) {
    pair(paste("read", read, grouping, sep = ":"), input_of("lazy"),
         reads[[read]], grouping)
  }
  pair(paste("read", read, "grouped", sep = ":"), input_of("lazy"),
       reads[[read]], "by", grouped = TRUE)
  # Native dtplyr reads a key named `.BY` where every set holds it or the set
  # is the Grand total.
  for (key in c(".BY", "key", "a b")) {
    pair(paste("key", key, read, sep = ":"), input_of("lazy", key),
         reads[[read]], if (key == ".BY") "rollup" else "by_rollup",
         key = key)
  }
}
few <- c("sum", "ncol", "names", "dot", "get", "eval_text", "key_beside",
         "other_beside", "across_dots", "across_key_dots", "nested_verb")
for (read in few) {
  for (input in names(inputs)) for (grouping in c("rollup_two", "cube")) {
    pair(paste("input", input, read, grouping, sep = ":"), input_of(input),
         reads[[read]], grouping)
  }
  for (type in c("integer", "character", "factor", "logical", "date")) {
    pair(paste("type", type, read, sep = ":"), input_of("lazy", type = type),
         reads[[read]], "rollup")
  }
  for (option in names(options_of)[-1L]) {
    pair(paste("option", option, read, sep = ":"), input_of("lazy"),
         reads[[read]], "rollup_two", option)
  }
}

# A share or a Grouping helper beside a summary that reads `.SD`. The outputs
# native dtplyr has no counterpart for are dropped.
beside <- list(
  total = c("s = sum(v), p = share_of_total(s), ", "s = sum(v), "),
  parent = c("s = sum(v), p = share_of_parent(s), ", "s = sum(v), "),
  total_across = c(
    "across(v, list(s = sum)), p = share_of_total(v_s), ",
    "across(v, list(s = sum)), "
  ),
  helper = c("p = grouping_bit(K), ", ""),
  helper_id = c("p = grouping_id(K), ", ""),
  of_sd = c("s = sum(.SD$v), p = share_of_total(s), ", "s = sum(.SD$v), "),
  of_ncol = c("s = ncol(.SD), p = share_of_parent(s), ", "s = ncol(.SD), "),
  of_eval = c(
    "s = sum(eval(str2lang('v'))), p = share_of_total(s), ", "s = sum(v), "
  )
)
roles <- c("rollup", "rollup_two")
beside_keys <- c("g", ".BY", "special_column", "sd_column")
for (what in names(beside)) for (read in few) {
  for (key in beside_keys) for (grouping in roles) {
    if (grepl("^(helper|total|parent)", what) || key == "g") local({
      w <- what
      r <- read
      k <- if (key %in% names(inputs)) "g" else key
      input <- if (key %in% names(inputs)) key else "lazy"
      gr <- grouping
      name <- paste("beside", w, r, key, gr, sep = ":")
      probes[[paste0("margins:", name)]] <<- function() {
        out <- margins(input_of(input, k)(),
                       paste0(beside[[w]][[1L]], reads[[r]]), gr, key = k)
        sorted(out[setdiff(names(out), "p")])
      }
      probes[[paste0("native:", name)]] <<- function() {
        native(input_of(input, k)(),
               paste0(beside[[w]][[2L]], reads[[r]]), gr, key = k)
      }
    })
  }
}
