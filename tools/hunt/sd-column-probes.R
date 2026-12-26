# Probes for `regression-sweep.R`: a summary on a dtplyr step that reads `.SD`
# (#2148). A `margins` probe is the Margin verb's result; its `native` twin
# binds native dtplyr's `summarise()` of each grouping set. `call_with()`
# writes the key's name for each `K` in a call's text.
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
  eval_column = function(d, held) {
    d$i <- as.integer(d$i)
    d$eval <- 1:4
    filter(dtplyr::lazy_dt(d), .data$v < 8)
  },
  missing_value = function(d, held) {
    dtplyr::lazy_dt(transform(d, v = replace(v, 2L, NA)))
  },
  sd_column = function(d, held) {
    dtplyr::lazy_dt(setNames(d, sub("^w$", ".SD", names(d))))
  },
  quote_bound = function(d, held) {
    quote <- function(ticker) stop("The caller's `quote()` ran.")
    dtplyr::lazy_dt(d)
  },
  brace_bound = function(d, held) {
    `{` <- function(...) stop("The caller's `{` ran.")
    dtplyr::lazy_dt(d)
  }
)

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
  held_split = "x = length(split(.SD, by = 'K'))",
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
  eval_shift = "x = shift(i, ncol(eval(str2lang('.SD')))), y = toString(i)",
  eval_argument = "x = max(v, ncol(eval(str2lang('.SD'))))",
  eval_argument_beside = "x = max(v, ncol(eval(str2lang('.SD')))), y = mean(i)",
  eval_weight = "x = weighted.mean(v, eval(str2lang('.SD'))[[2L]])",
  eval_other = "x = ncol(.SD) + sum(eval(str2lang('v')))",
  eval_only = "x = sum(eval(str2lang('v')))",
  eval_in_sum = "x = sum(v, ncol(eval(str2lang('.SD'))))",
  eval_in_max = "x = max(i, ncol(eval(str2lang('.SD'))) + 40)",
  eval_in_min = "x = min(v, eval(str2lang('-ncol(.SD)')))",
  eval_in_prod = "x = prod(v, ncol(eval(str2lang('.SD'))))",
  eval_constant = "x = max(i, eval(30))",
  eval_na_rm = "x = sum(v, na.rm = eval(TRUE))",
  eval_beside = "x = ncol(.SD), y = sum(eval(str2lang('v')))",
  eval_first = "y = sum(eval(str2lang('v'))), x = ncol(.SD)",
  eval_other_key = "x = ncol(.SD) + length(unique(eval(str2lang('K'))))",
  eval_key = "x = length(unique(eval(str2lang('K'))))",
  get_key = "x = ncol(.SD) + length(unique(get('K')))",
  get0_key = "x = ncol(.SD) + length(unique(get0('K')))",
  base_get_key = "x = ncol(.SD) + length(unique(base::get('K')))",
  exists_key = "x = ncol(.SD) + exists('K')",
  tidy_key = "x = ncol(.SD) + length(unique(rlang::eval_tidy(str2lang('K'))))",
  do_call_key = "x = ncol(.SD) + do.call('n_distinct', list(as.name('K')))",
  caller_key = paste0(
    "x = ncol(.SD) + length(unique(",
    "(function(name) eval.parent(as.name(name)))('K')))"
  ),
  frame_key = paste0(
    "x = ncol(.SD) + length(unique(",
    "(function(name) dynGet(name))('K')))"
  ),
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
  ), list(step = step))), warning = function(cnd) {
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
  # `p` is what `beside` adds without a counterpart in native dtplyr.
  out$set <- out$p <- NULL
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
    ), list(step = step)))), keys, held)
  })))
}

probes <- list()
# `before` is what the `margins` and the `native` summaries hold before `read`.
pair <- function(name, data, read, grouping, option = "plain", key = "g",
                 grouped = FALSE, before = c("", "")) {
  force(data)
  force(option)
  force(key)
  force(grouped)
  force(grouping)
  read <- paste0(before, read)
  out <- list(
    function() margins(data(), read[[1L]], grouping, option, key, grouped),
    function() native(data(), read[[2L]], grouping, key)
  )
  names(out) <- paste0(c("margins:", "native:"), name)
  out
}
input_of <- function(input, key = "g", type = "number") {
  force(input)
  force(key)
  force(type)
  function() inputs[[input]](frame(key, type), c(key, "h"))
}

for (read in names(reads)) {
  for (grouping in names(groupings)) {
    probes <- c(probes, pair(
      paste("read", read, grouping, sep = ":"),
      input_of("lazy"), reads[[read]], grouping
    ))
  }
  probes <- c(probes, pair(
    paste("read", read, "grouped", sep = ":"),
    input_of("lazy"), reads[[read]], "by", grouped = TRUE
  ))
  # Native dtplyr reads a key named `.BY` where every set holds it or the set
  # is the Grand total.
  for (key in c(".BY", "key", "a b")) {
    probes <- c(probes, pair(
      paste("key", key, read, sep = ":"),
      input_of("lazy", key),
      reads[[read]], if (key == ".BY") "rollup" else "by_rollup", key = key
    ))
  }
}
for (grouping in names(groupings)) {
  probes <- c(probes, pair(
    paste("missing_value", grouping, sep = ":"), input_of("missing_value"),
    "x = sum(v, na.rm = ncol(eval(str2lang('.SD'))) > 4L), y = toString(i)",
    grouping
  ))
  for (summaries in c(
    "x = median(i), y = sum(eval)",
    "x = median(i, na.rm = eval(TRUE))",
    "x = max(v, na.rm = eval(TRUE)), y = median(i)",
    "x = sum(eval) + ncol(eval(str2lang('.SD')))"
  )) {
    probes <- c(probes, pair(
      paste("eval_column", summaries, grouping, sep = ":"),
      input_of("eval_column"), summaries, grouping
    ))
  }
}
beside_eval <- c(
  mean = "x = mean(l), y = sum(eval(str2lang('v')))",
  max = "x = max(l), y = sum(eval(str2lang('v')))",
  mean_last = "y = sum(eval(str2lang('v'))), x = mean(l)",
  mean_share = paste0(
    "x = mean(l), s = sum(eval(str2lang('v'))), p = share_of_total(s)"
  ),
  mean_sd = "x = mean(l), y = ncol(.SD)",
  mean_of_sd = "x = mean(.SD$l), y = ncol(.SD)",
  mean_of_eval = "x = mean(eval(str2lang('l'))), y = ncol(.SD)",
  mean_setting = "x = mean(l, na.rm = eval(TRUE))",
  max_setting = "x = max(l, na.rm = eval(TRUE))",
  sum_partial_setting = "x = sum(l, na = eval(TRUE))",
  weighted_setting = "x = weighted.mean(l, w, na.rm = eval(TRUE))",
  mean_column = "x = mean(l), y = sum(eval)",
  max_column = "x = max(l), y = sum(eval)"
)
label_of <- function(summaries, grouping, eval_column) {
  force(summaries)
  force(grouping)
  force(eval_column)
  function() {
    data <- frame()
    data$l <- structure(data$v, label = "L")
    if (eval_column) data$eval <- 1:4
    out <- collect(eval(call_with(
      "marginplyr::summarize_with_margins(step, ",
      paste0(summaries, ", ", groupings[[grouping]][[1L]], ")"), "g"
    ), list(step = dtplyr::lazy_dt(data))))
    list(sorted(out), label = attr(out$x, "label"))
  }
}
for (what in names(beside_eval)) for (grouping in names(groupings)) {
  probes[[paste("label", what, grouping, sep = ":")]] <- label_of(
    beside_eval[[what]], grouping, endsWith(what, "_column")
  )
}

few <- c("sum", "ncol", "names", "dot", "get", "eval_text", "key_beside",
         "other_beside", "across_dots", "across_key_dots", "nested_verb")
for (read in few) {
  for (input in names(inputs)) for (grouping in c("rollup_two", "cube")) {
    probes <- c(probes, pair(
      paste("input", input, read, grouping, sep = ":"),
      input_of(input), reads[[read]], grouping
    ))
  }
  for (type in c("integer", "character", "factor", "logical", "date")) {
    probes <- c(probes, pair(
      paste("type", type, read, sep = ":"),
      input_of("lazy", type = type), reads[[read]], "rollup"
    ))
  }
  for (option in names(options_of)[-1L]) {
    probes <- c(probes, pair(
      paste("option", option, read, sep = ":"),
      input_of("lazy"), reads[[read]], "rollup_two", option
    ))
  }
}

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
for (grouping in c("rollup", "rollup_two")) {
  probes <- c(probes, pair(
    paste("beside", "of_eval_argument", "unread", "g", grouping, sep = ":"),
    input_of("lazy"), reads[["unread"]], grouping,
    before = c(
      "s = max(v, ncol(eval(str2lang('.SD')))), p = share_of_total(s), ",
      "s = max(v, ncol(eval(str2lang('.SD')))), "
    )
  ))
}
for (what in names(beside)) for (read in few) {
  for (grouping in c("rollup", "rollup_two")) {
    for (key in c("g", ".BY", "special_column", "sd_column")) {
      if (!grepl("^(helper|total|parent)", what) && key != "g") next
      input <- if (key %in% names(inputs)) key else "lazy"
      k <- if (key %in% names(inputs)) "g" else key
      probes <- c(probes, pair(
        paste("beside", what, read, key, grouping, sep = ":"),
        input_of(input, k), reads[[read]], grouping, key = k,
        before = beside[[what]]
      ))
    }
  }
}

# The caller's own function, under a name data.table computes itself, reads the
# text of its arguments.
caller_text <- function(name, arguments, grouping) {
  force(arguments)
  force(grouping)
  text <- function(...) {
    paste(vapply(as.list(substitute(list(...)))[-1L], function(argument) {
      paste(deparse(argument), collapse = "")
    }, ""), collapse = ",")
  }
  read <- paste0("x = ", name, "(", arguments, ")")
  input <- function() {
    assign(name, text)
    d <- frame()
    dtplyr::lazy_dt(d)
  }
  pair(paste("caller", name, arguments, grouping, sep = ":"), input, read,
       grouping)
}
for (name in c("first", "last", "max", "median", "min", "prod", "sd", "shift",
               "sum", "var", "weighted.mean", "other")) {
  for (arguments in c(".SD", ".SD$v", "eval(v)", "v, eval(1)")) {
    for (grouping in c("by", "rollup")) {
      probes <- c(probes, caller_text(name, arguments, grouping))
    }
  }
}
