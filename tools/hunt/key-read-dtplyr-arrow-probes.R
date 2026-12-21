# Probes for `regression-sweep.R`: a summary that reads a grouping key, held
# by its grouping set or omitted from it, inside or outside an aggregate, on a
# dtplyr step and on each Arrow input (#1969). Each probe is
# `summarize_with_margins()` on one combination, collected and sorted.
suppressMessages(library(dplyr))

d <- data.frame(
  g = c("a", "a", "b"), h = c("x", "y", "x"), v = c(1, 2, 4),
  i = c(1L, 2L, 4L)
)
d_single <- data.frame(g = c("a", "b"), h = c("x", "x"), v = c(1, 2))
key_name <- "g"
value_name <- "v"

sorted <- function(x) {
  x <- as.data.frame(collect(x))
  # Arrow returns groups in no fixed order, so the row names are dropped too.
  x <- x[do.call(order, unname(as.list(x))), , drop = FALSE]
  rownames(x) <- NULL
  x
}

probes <- list()

# dtplyr ------------------------------------------------------------------

dt_inputs <- list(
  plain = function(data) dtplyr::lazy_dt(data),
  grouped = function(data) group_by(dtplyr::lazy_dt(data), g),
  derived = function(data) mutate(dtplyr::lazy_dt(data), w = v * 2)
)
dt_groupings <- list(
  by = list(.by = quote(g)),
  by_rollup = list(.by = quote(g), .grouping = quote(rollup(h))),
  rollup = list(.grouping = quote(rollup(g, h))),
  cube = list(.grouping = quote(cube(g, h))),
  sets = list(.grouping = quote(grouping_sets(c(g, h), g))),
  group = list(),
  group_rollup = list(.grouping = quote(rollup(h)))
)
dt_summaries <- list(
  paste = rlang::exprs(s = sum(v), x = paste0(g, "!")),
  nchar = rlang::exprs(s = sum(v), x = nchar(g)),
  toupper = rlang::exprs(s = sum(v), x = toupper(g)),
  pronoun = rlang::exprs(s = sum(v), x = paste0(.data$g, "!")),
  pronoun_index = rlang::exprs(s = sum(v), x = paste0(.data[["g"]], "!")),
  first = rlang::exprs(s = sum(v), x = paste0(first(g), "!")),
  max = rlang::exprs(s = sum(v), x = max(g)),
  unique = rlang::exprs(s = sum(v), x = unique(g)),
  index = rlang::exprs(s = sum(v), x = g[1]),
  inside = rlang::exprs(s = sum(v), x = sum(nchar(g))),
  length = rlang::exprs(s = sum(v), x = length(g)),
  expand = rlang::exprs(s = sum(v), extra = 1:2),
  ordinary = rlang::exprs(s = sum(v), x = v),
  median = rlang::exprs(m = median(i)),
  median_max = rlang::exprs(m = median(i), t = max(g)),
  median_paste = rlang::exprs(m = median(i), t = paste0(g, "!")),
  index_var = rlang::exprs(s = sum(v), x = paste0(.data[[key_name]], "!")),
  index_var_other = rlang::exprs(s = sum(v), x = .data[[value_name]]),
  across = rlang::exprs(s = sum(v), across(g, toupper)),
  across_first = rlang::exprs(s = sum(v), across(g, first)),
  across_read = rlang::exprs(across(v, ~ paste0(g, .x))),
  across_reduced = rlang::exprs(across(v, ~ paste0(first(g), sum(.x)))),
  across_dots = rlang::exprs(across(v, paste0, g)),
  across_dots_reduced = rlang::exprs(
    across(v, function(x, k) paste0(first(k), sum(x)), g)
  ),
  across_dots_inner_pronoun_first_reversed = rlang::exprs(
    across(v, function(x, k) {
      paste0(max(k), sum(sapply(x, function(.x) .x * 2)))
    }, first(rev(g)))
  ),
  across_dots_inner_pronoun_first_parenthesized = rlang::exprs(
    across(v, function(x, k) {
      paste0(max(k), sum(sapply(x, function(.x) .x * 2)))
    }, first((g)))
  ),
  across_dots_inner_pronoun_last_paste = rlang::exprs(
    across(v, function(x, k) {
      paste0(max(k), sum(sapply(x, function(.x) .x * 2)))
    }, last(paste0(g, "!")))
  ),
  across_dots_inner_pronoun_first = rlang::exprs(
    across(v, function(x, k) {
      paste0(max(k), sum(sapply(x, function(.x) .x * 2)))
    }, first(g))
  ),
  across_dots_inner_pronoun_max = rlang::exprs(
    across(v, function(x, k) {
      paste0(max(k), sum(sapply(x, function(.x) .x * 2)))
    }, max(g))
  ),
  across_dots_inner_first_reversed = rlang::exprs(
    across(v, function(x, k) {
      paste0(max(k), sum(sapply(x, function(z) z * 2)))
    }, first(rev(g)))
  ),
  across_dots_entry_inner_pronoun_first_reversed = rlang::exprs(
    across(v, list(a = function(x, k) {
      paste0(max(k), sum(sapply(x, function(.x) .x * 2)))
    }, m = max), first(rev(g)))
  ),
  across_dots_first_list_read = rlang::exprs(
    across(v, function(x, k) k, first(list(g)))
  ),
  across_dots_string = rlang::exprs(across(v, "max", g)),
  across_dots_literal = rlang::exprs(across(v, 1L, g)),
  across_paren_reduced = rlang::exprs(
    across(v, (~ paste0(first(g), sum(.x))))
  ),
  across_paren_entry_max = rlang::exprs(across(v, list(p = (~ max(g))))),
  across_paren_entry_read = rlang::exprs(
    across(v, list(p = (~ paste0(g, .x))))
  ),
  across_paren_list_read = rlang::exprs(
    across(v, (list(p = ~ paste0(g, .x))))
  ),
  get = rlang::exprs(s = sum(v), x = paste0(get("g"), "!")),
  eval_name = rlang::exprs(s = sum(v), x = paste0(eval(as.name("g")), "!")),
  sd = rlang::exprs(s = sum(v), x = paste0(.SD$g, "!")),
  unnamed = rlang::exprs(s = sum(v), paste0(g, "!")),
  grouping_bit = rlang::exprs(s = sum(v), b = grouping_bit(g)),
  t = rlang::exprs(s = sum(v), x = t(g)),
  rbind = rlang::exprs(s = sum(v), x = rbind(g)),
  matrix_row = rlang::exprs(s = sum(v), x = matrix(g, nrow = 1)),
  matrix_one = rlang::exprs(s = sum(v), x = matrix(max(g), 1, 1)),
  matrix_constant = rlang::exprs(
    s = sum(v), x = matrix(c(first(g), "z"), nrow = 1)
  ),
  t_other = rlang::exprs(s = sum(v), x = t(v)),
  first_list = rlang::exprs(s = sum(v), x = first(list(g))),
  last_list = rlang::exprs(s = sum(v), x = last(list(g))),
  first_t = rlang::exprs(s = sum(v), x = first(t(g))),
  first_lapply = rlang::exprs(
    s = sum(v), x = first(lapply(v, function(x) paste(g, x)))
  ),
  first_paste = rlang::exprs(s = sum(v), x = first(paste0(g, "!"))),
  first_other_list = rlang::exprs(s = sum(v), x = first(list(v))),
  median_first = rlang::exprs(m = median(i), t = first(g)),
  across_t = rlang::exprs(across(v, ~ t(g))),
  across_first_list = rlang::exprs(across(v, ~ first(list(g)))),
  across_entry_literal = rlang::exprs(
    across(v, list(a = function(x) paste0(max(x), g)))
  ),
  across_entry_literal_return = rlang::exprs(
    across(v, list(a = function(x) {
      if (max(x) > 0) return(paste0(max(x), g))
      "none"
    }))
  ),
  across_entry_literal_reduced = rlang::exprs(
    across(v, list(a = function(x) paste0(max(x), max(g)), m = max))
  ),
  across_entry_literal_pronoun = rlang::exprs(
    across(v, list(a = function(x) {
      paste0(max(g), sum(vapply(x, function(.x) .x * 2, 1)))
    }))
  ),
  across_entry_literal_parenthesized = rlang::exprs(
    across(v, list(a = function(x) {
      max((g))
    }))
  ),
  across_entry_literal_dots = rlang::exprs(
    across(v, list(a = function(x, y) paste0(max(x), g, y), m = max), 2)
  ),
  across_entry_literal_dots_reduced = rlang::exprs(
    across(v, list(a = function(x, y) paste0(max(x), max(g), y), m = max), 2)
  ),
  across_entry_literal_dots_lambda = rlang::exprs(
    across(v, list(a = function(x, y) paste0(max(x), g, y), m = ~ max(.x)), 2)
  ),
  across_entry_literal_formal = rlang::exprs(
    across(v, list(a = function(x, g = "k") paste0(max(x), g)))
  ),
  across_entry_literal_default = rlang::exprs(
    t = max(g), across(v, list(a = function(x, k = g) paste0(max(x), k)))
  ),
  summary_literal_default = rlang::exprs(t = max(g), x = (function(k = g) k)()),
  across_entry_literal_default_unread = rlang::exprs(
    across(v, list(a = function(x, k = g) paste0(x, "!")))
  ),
  summary_literal_default_unread = rlang::exprs(
    s = sum(v), x = (function(y, k = g) y * 2)(v)
  ),
  across_entry_literal_default_chain = rlang::exprs(
    t = max(g),
    across(v, list(a = function(x, k = g, l = k) paste0(max(x), l)))
  ),
  across_entry_literal_default_chain_unread = rlang::exprs(
    across(v, list(a = function(x, k = g, l = k) paste0(x, "!")))
  ),
  summary_literal_default_beside_key = rlang::exprs(
    t = max(g), x = (function(k = g) {
      own <- function(g) g
      own(k)
    })()
  ),
  across_entry_literal_default_supplied = rlang::exprs(
    across(v, list(a = function(x = g) paste0(x, "!")))
  ),
  across_entry_literal_default_supplied_dots = rlang::exprs(
    t = max(g), across(v, list(a = function(x, k = g) paste0(x, k)), 2)
  ),
  summary_literal_default_supplied = rlang::exprs(
    t = max(g), x = (function(y, k = g) paste0(y, k))(v, 2)
  ),
  summary_literal_default_nested_unread = rlang::exprs(
    s = sum(v), x = (function(y, k = g) (function(l = k) y * 2)())(v)
  ),
  summary_literal_default_shadowed = rlang::exprs(
    s = sum(v), x = (function(y, k = g) (function(k) k * 2)(y))(v)
  ),
  summary_literal_default_nested = rlang::exprs(
    t = max(g), x = (function(k = g) (function(l = k) l)())()
  ),
  across_entry_literal_inner_default_unread = rlang::exprs(
    across(v, list(a = function(x) {
      (function(y, k = g) {
        g <- y * 2
        g
      })(x)
    }))
  ),
  across_entry_literal_inner_default_supplied = rlang::exprs(
    across(v, list(a = function(x) {
      (function(y, k = g) {
        g <- paste0(y, k)
        g
      })(x, 2)
    }))
  ),
  across_entry_literal_inner_default_read = rlang::exprs(
    t = max(g), across(v, list(a = function(x) {
      (function(k = g) {
        g <- paste0(k, "!")
        g
      })()
    }))
  ),
  across_entry_literal_inner_body = rlang::exprs(
    across(v, list(a = function(x) (function(y, k = 1) paste0(y, g))(x)))
  ),
  across_entry_literal_names = rlang::exprs(
    across(v, list(a = function(x) paste0(max(x), g)), .names = "m_{.col}")
  ),
  across_entry_literal_names_two = rlang::exprs(
    across(c(v, i), list(m = max, a = function(x) paste0(max(x), g)),
           .names = "{.fn}_{.col}")
  ),
  across_literal = rlang::exprs(across(v, function(x) paste0(max(x), g))),
  across_entry_literal_match_call = rlang::exprs(
    across(v, list(a = function(x) paste(deparse(match.call()$x), max(g))))
  ),
  across_entry_literal_sys_call = rlang::exprs(
    across(v, list(a = function(x) paste(deparse(sys.call()[[2]]), max(g))))
  ),
  across_entry_literal_parent_frame = rlang::exprs(
    across(v, list(a = function(x) paste("v" %in% ls(parent.frame()), max(g))))
  ),
  across_entry_literal_substitute = rlang::exprs(
    across(v, list(a = function(x) paste(deparse(substitute(x)), max(g))))
  ),
  across_entry_literal_match_arg = rlang::exprs(
    across(v, list(a = function(x, y = c("p", "q")) {
      paste(match.arg(y), missing(y), max(g))
    }))
  ),
  across_entry_literal_null_loop = rlang::exprs(
    across(v, list(a = function(x) {
      for (z in NULL) g
      max(x)
    }))
  ),
  across_entry_literal_null_loop_bound = rlang::exprs(
    across(v, list(a = function(x) {
      for (g in NULL) 1
      max(x)
    }))
  ),
  across_entry_literal_empty_loop = rlang::exprs(
    across(v, list(a = function(x) {
      for (z in c()) g
      max(x)
    }))
  ),
  across_null_loop = rlang::exprs(across(v, ~ {
    for (z in NULL) g
    max(.x)
  })),
  summary_null_loop = rlang::exprs(x = {
    for (z in NULL) g
    max(v)
  })
)
for (input in names(dt_inputs)) {
  for (grouping in names(dt_groupings)) {
    for (summary in names(dt_summaries)) {
      for (sort in c("none", "first")) {
        # A grouped input fixes `g`, which `.by` and `.grouping` cannot name.
        if ((input == "grouped") != startsWith(grouping, "group")) {
          next
        }
        local({
          make <- dt_inputs[[input]]
          args <- dt_groupings[[grouping]]
          dots <- dt_summaries[[summary]]
          sort_arg <- sort
          name <- paste("dtplyr", input, grouping, summary,
                        sort, sep = ":")
          probes[[name]] <<- function() {
            call <- rlang::call2(
              quote(marginplyr::summarize_with_margins),
              make(d), !!!dots, !!!args, .sort = sort_arg
            )
            sorted(eval(call))
          }
        })
      }
    }
  }
}
# Every `.fns` form dtplyr's `across()` tells apart, and a parenthesized name,
# alone, in `list()` and in `c()`, given a held key or a constant through `...`,
# for an expanding and a reducing function.
fns_forms <- function(fn) {
  name <- rlang::sym(fn)
  list(
    name = name,
    string = fn,
    lambda = rlang::expr(~ (!!name)(.x, ..1)),
    literal = rlang::expr(function(x, y) (!!name)(x, y)),
    namespaced = rlang::call2("::", quote(base), name),
    object = get(fn, envir = baseenv()),
    parenthesized = rlang::call2("(", name)
  )
}
for (fn in c("paste0", "max")) {
  forms <- fns_forms(fn)
  for (form in names(forms)) {
    for (container in c("bare", "list", "c")) {
      fns <- switch(container,
        bare = forms[[form]],
        list = rlang::call2("list", p = forms[[form]]),
        c = rlang::call2("c", p = forms[[form]])
      )
      for (extra in c("key", "constant")) {
        arg <- if (extra == "key") quote(g) else "!"
        dots <- list(rlang::call2("across", quote(v), fns, arg))
        for (input in c("plain", "grouped")) {
          for (grouping in names(dt_groupings)) {
            if ((input == "grouped") != startsWith(grouping, "group")) {
              next
            }
            local({
              make <- dt_inputs[[input]]
              args <- dt_groupings[[grouping]]
              call_dots <- dots
              name <- paste("dtplyr", input, grouping,
                            paste("fns", fn, form, container, extra, sep = "_"),
                            "none", sep = ":")
              probes[[name]] <<- function() {
                call <- rlang::call2(
                  quote(marginplyr::summarize_with_margins),
                  make(d), !!!call_dots, !!!args
                )
                sorted(eval(call))
              }
            })
          }
        }
      }
    }
  }
}
dt_list_masks <- list(
  with_list = quote(function(x) with(list(a = 2), sum(x * i * a))),
  with_frame = quote(
    function(x) with(data.frame(x = x), stats::weighted.mean(x, i))
  ),
  evalq_list = quote(function(x) evalq(sum(x * i), list(a = 2))),
  evalq_frame = quote(function(x) evalq(sum(x * i), environment())),
  eval_quote = quote(function(x) eval(quote(sum(x * i * a)), list(a = 2))),
  with_held = quote(function(x) with(list(i = 2), sum(x * i))),
  with_held_local = quote(function(x) with(list(i = 2), sum(x * i * k))),
  with_local = quote(function(x) with(list(a = 2), sum(x * k * a))),
  with_named_mask = quote(function(x) with(o, sum(x * i)))
)
for (summary in names(dt_list_masks)) {
  for (caller in c("no_column", "column")) {
    for (grouping in c("by", "rollup", "cube")) {
      local({
        call_env <- rlang::env(
          k = 10, o = list(i = 4),
          !!!if (caller == "column") list(i = 100)
        )
        call <- rlang::call2(
          quote(marginplyr::summarize_with_margins),
          quote(dt_inputs$plain(d)),
          rlang::new_quosure(rlang::call2(
            "across", quote(v), rlang::call2("list", dt_list_masks[[summary]]),
            .names = "s_{.col}"
          ), call_env),
          !!!dt_groupings[[grouping]]
        )
        name <- paste("dtplyr:plain", grouping,
                      paste("list_mask", summary, caller, sep = "_"),
                      "none", sep = ":")
        probes[[name]] <<- function() sorted(eval(call))
      })
    }
  }
}
for (summary in c("paste", "nchar", "pronoun", "first")) {
  local({
    dots <- dt_summaries[[summary]]
    probes[[paste("dtplyr:single", summary, sep = ":")]] <<- function() {
      sorted(marginplyr::summarize_with_margins(
        dtplyr::lazy_dt(d_single), !!!dots, .by = g,
        .grouping = rollup(h)
      ))
    }
  })
}

# Arrow -------------------------------------------------------------------

a <- data.frame(
  k = c(1L, 2L, 1L, 2L, 3L), g = c("a", "b", "a", "b", "b"),
  v = c(1L, 2L, 4L, 8L, 16L)
)
dataset_dir <- tempfile("key-read-ds")
dir.create(dataset_dir)
arrow::write_parquet(a, file.path(dataset_dir, "part.parquet"))
arrow_inputs <- list(
  Table = function() arrow::arrow_table(a),
  RecordBatch = function() arrow::record_batch(a),
  query = function() filter(arrow::arrow_table(a), v > 0L),
  Dataset = function() arrow::open_dataset(dataset_dir)
)
arrow_groupings <- list(
  by = list(.by = quote(k)),
  by_rollup = list(.by = quote(k), .grouping = quote(rollup(g))),
  rollup = list(.grouping = quote(rollup(k, g)), .margin_label = NULL),
  cube = list(.grouping = quote(cube(k, g)), .margin_label = NULL)
)
nm <- "k"
other <- "v"
arrow_summaries <- list(
  bare = rlang::exprs(s = sum(v), x = k - 1L),
  dollar = rlang::exprs(s = sum(v), x = .data$k - 1L),
  index = rlang::exprs(s = sum(v), x = .data[["k"]]),
  index_minus = rlang::exprs(s = sum(v), x = .data[["k"]] - 1L),
  index_var = rlang::exprs(s = sum(v), x = .data[[nm]] - 1L),
  index_cast = rlang::exprs(s = sum(v), x = as.numeric(.data[["k"]])),
  index_ifelse = rlang::exprs(
    s = sum(v), x = ifelse(.data[["k"]] > 1L, 1L, 0L)
  ),
  index_plus_sum = rlang::exprs(s = sum(v) + .data[["k"]]),
  inside = rlang::exprs(s = sum(v), x = sum(.data[["k"]])),
  inside_var = rlang::exprs(s = sum(v), x = max(.data[[nm]])),
  inside_bare = rlang::exprs(s = sum(v), x = max(k)),
  other_index = rlang::exprs(s = sum(v), x = sum(.data[["v"]])),
  other_index_var = rlang::exprs(s = sum(v), x = .data[[other]]),
  dollar_string = rlang::exprs(s = sum(v), x = .data$"k" - 1L),
  index_exact = rlang::exprs(s = sum(v), x = .data[["k", exact = TRUE]] - 1L),
  paren_index = rlang::exprs(s = sum(v), x = (.data)[["k"]] - 1L),
  paren_dollar = rlang::exprs(s = sum(v), x = (.data)$"k" - 1L),
  exact_first = rlang::exprs(s = sum(v), x = .data[[exact = TRUE, "k"]] - 1L),
  get_element = rlang::exprs(s = sum(v), x = getElement(.data, "k") - 1L),
  called = rlang::exprs(s = sum(v), x = (function(d) d[["k"]])(.data) - 1L)
)
for (input in names(arrow_inputs)) {
  for (grouping in names(arrow_groupings)) {
    for (summary in names(arrow_summaries)) {
      local({
        make <- arrow_inputs[[input]]
        args <- arrow_groupings[[grouping]]
        dots <- arrow_summaries[[summary]]
        name <- paste("arrow", input, grouping, summary, sep = ":")
        probes[[name]] <<- function() {
          call <- rlang::call2(
            quote(marginplyr::summarize_with_margins),
            make(), !!!dots, !!!args
          )
          sorted(eval(call))
        }
      })
    }
  }
}

# Spliced indexes ---------------------------------------------------------

# A summary spliced with `!!` where summarize_with_margins() captures it, so a
# pronoun index reaches the package unresolved; alist() keeps it unresolved
# too. Each run binds `index_of()`, and the lazy names in a fresh environment.
probe_env <- environment()
spliced_dots <- function(dots) {
  lapply(dots, function(e) {
    rlang::call2("!", rlang::call2("!", rlang::call2("quote", e)))
  })
}
spliced_env <- function() {
  env <- new.env(parent = probe_env)
  env$index_of <- function(x) x
  delayedAssign("lazy_value", "v", assign.env = env)
  delayedAssign("lazy_key", "g", assign.env = env)
  delayedAssign("lazy_k", "k", assign.env = env)
  env
}
spliced_probe <- function(input, dots, args, wrapper = NULL,
                          caller_data = NULL) {
  # Forced now, while the loops that call this still hold their values.
  force(input)
  force(dots)
  force(args)
  force(wrapper)
  force(caller_data)
  function() {
    env <- spliced_env()
    call <- rlang::call2(
      quote(marginplyr::summarize_with_margins),
      input, !!!spliced_dots(dots), !!!args
    )
    if (is.null(wrapper)) {
      return(sorted(eval(call, env)))
    }
    # A name bound as a wrapper's argument, an unforced promise until read,
    # and a `.data` the caller binds in the frame the summary is captured in.
    body <- if (is.null(caller_data)) {
      call
    } else {
      rlang::call2("{", rlang::call2("<-", quote(.data), caller_data), call)
    }
    run <- rlang::new_function(rlang::pairlist2(nm = ), body, env)
    sorted(run(wrapper))
  }
}
# Built in the frame the summary is captured in, where dtplyr finds a `.data`
# the caller binds.
dt_plain <- quote(dtplyr::lazy_dt(d))
dt_spliced <- list(
  value = alist(x = paste0(.data[[value_name]], "!")),
  value_max = alist(t = max(.data[[value_name]])),
  value_median = alist(m = median(i), t = max(.data[[value_name]])),
  call = alist(x = paste0(.data[[index_of(value_name)]], "!")),
  call_median = alist(
    m = median(i), t = max(.data[[index_of(value_name)]])
  ),
  element = alist(x = paste0(.data[[value_name[[1L]]]], "!")),
  element_median = alist(
    m = median(i), t = max(.data[[value_name[[1L]]]])
  ),
  lazy = alist(x = paste0(.data[[lazy_value]], "!")),
  lazy_median = alist(m = median(i), t = max(.data[[lazy_value]])),
  key = alist(x = paste0(.data[[key_name]], "!")),
  key_element = alist(x = paste0(.data[[key_name[[1L]]]], "!")),
  lazy_key = alist(x = paste0(.data[[lazy_key]], "!"))
)
for (grouping in c("by", "by_rollup")) {
  for (summary in names(dt_spliced)) {
    probes[[paste("dtplyr:plain", grouping, "spliced", summary, sep = ":")]] <-
      spliced_probe(
        dt_plain, dt_spliced[[summary]], dt_groupings[[grouping]]
      )
  }
  for (summary in c("paste", "median")) {
    dots <- switch(summary,
      paste = alist(x = paste0(.data[[nm]], "!")),
      median = alist(m = median(i), t = max(.data[[nm]]))
    )
    for (wrapper in c(key_name, value_name)) {
      probes[[paste(
        "dtplyr:plain", grouping, "spliced",
        paste("wrapper", wrapper, summary, sep = "_"), sep = ":"
      )]] <- spliced_probe(
        dt_plain, dots, dt_groupings[[grouping]], wrapper = wrapper
      )
    }
  }
  # A `.data` the caller binds, which native dtplyr reads these spellings from.
  for (wrapper in c(key_name, value_name)) {
    for (read in c("paren", "exact_first")) {
      dots <- switch(read,
        paren = alist(x = (.data)[[nm]]),
        exact_first = alist(x = .data[[exact = TRUE, nm]])
      )
      probes[[paste(
        "dtplyr:plain", grouping, "caller_data",
        paste(read, wrapper, sep = "_"), sep = ":"
      )]] <- spliced_probe(
        dt_plain, dots, dt_groupings[[grouping]], wrapper = wrapper,
        caller_data = list(g = c("G1", "G2", "G3"), v = c("V1", "V2", "V3"))
      )
    }
  }
  for (summary in c("across_paste", "across_plus", "across_dots",
                    "across_list")) {
    dots <- switch(summary,
      across_paste = alist(across(v, ~ paste0(.x, .data[[nm]]))),
      across_plus = alist(across(v, ~ .x + .data[[nm]])),
      across_dots = alist(across(v, paste0, .data[[nm]])),
      across_list = alist(across(v, list(a = ~ .x + .data[[nm]])))
    )
    for (wrapper in c(key_name, value_name)) {
      probes[[paste(
        "dtplyr:plain", grouping, "spliced",
        paste(summary, wrapper, sep = "_"), sep = ":"
      )]] <- spliced_probe(
        dt_plain, dots, dt_groupings[[grouping]], wrapper = wrapper
      )
    }
  }
}
dt_unattached_inputs <- list(
  plain = quote(dtplyr::lazy_dt(d)),
  grouped = quote(dplyr::group_by(dtplyr::lazy_dt(d), g)),
  derived = quote(dplyr::mutate(dtplyr::lazy_dt(d), w = v * 2))
)
qualified_grouping <- function(args) {
  lapply(args, function(arg) {
    if (rlang::is_call(arg, c("rollup", "cube", "grouping_sets"))) {
      arg[[1L]] <- rlang::call2("::", quote(marginplyr), arg[[1L]])
    }
    arg
  })
}
dt_unattached_reads <- list(
  first = alist(x = first(g)),
  last = alist(x = last(g)),
  first_dollar = alist(x = first(.data$g)),
  last_index = alist(x = last(.data[["g"]])),
  across_first = alist(across(v, ~ first(g))),
  across_list_last = alist(across(v, list(a = ~ last(g)))),
  first_quo = alist(x = first(!!rlang::quo(g))),
  first_index_var = alist(x = first(.data[[nm]])),
  first_list = alist(x = first(list(g))),
  first_parenthesized = alist(x = first((g))),
  median_first = alist(m = stats::median(i), x = first(g)),
  entry_literal_reduced = alist(
    across(v, list(a = function(x) paste0(max(x), max(g))))
  )
)
for (input in names(dt_unattached_inputs)) {
  for (grouping in names(dt_groupings)) {
    for (summary in names(dt_unattached_reads)) {
      for (sort in c("none", "first")) {
        if ((input == "grouped") != startsWith(grouping, "group")) {
          next
        }
        local({
          input_expr <- dt_unattached_inputs[[input]]
          args <- qualified_grouping(dt_groupings[[grouping]])
          read <- dt_unattached_reads[[summary]]
          sort_arg <- sort
          probes[[paste(
            "dtplyr", input, grouping, paste0(summary, "_unattached"), sort,
            sep = ":"
          )]] <<- function() {
            call <- rlang::call2(
              quote(marginplyr::summarize_with_margins), input_expr,
              s = quote(sum(v)), !!!read, !!!args, .sort = sort_arg
            )
            sorted(eval(call, list(d = d, nm = key_name), baseenv()))
          }
        })
      }
    }
  }
}
dt_bound_list_entries <- list(
  literal = alist(across(v, list(a = function(x) paste0(max(x), g)))),
  lambda = alist(across(v, list(a = ~ paste0(max(.x), g)))),
  dots = alist(across(v, list(a = paste0), g)),
  dots_inner_pronoun = alist(across(v, list(a = function(x, k) {
    paste0(max(k), sum(sapply(x, function(.x) .x * 2)))
  }), g)),
  literal_reduced = alist(
    across(v, list(a = function(x) paste0(max(x), max(g))))
  ),
  lambda_reduced = alist(across(v, list(a = ~ paste0(max(.x), max(g))))),
  no_key = alist(across(v, list(a = function(x) paste0(x, "!"))))
)
for (binding in c("promise", "function")) {
  for (grouping in grep("^group", names(dt_groupings), value = TRUE,
                        invert = TRUE)) {
    for (summary in names(dt_bound_list_entries)) {
      local({
        bound <- binding
        args <- dt_groupings[[grouping]]
        entry <- dt_bound_list_entries[[summary]]
        probes[[paste(
          "dtplyr:plain", grouping, "bound_list",
          paste(bound, summary, sep = "_"), sep = ":"
        )]] <<- function() {
          caller <- new.env(parent = globalenv())
          if (bound == "promise") {
            delayedAssign("list", NULL, assign.env = caller)
          } else {
            caller$list <- function(...) base::list(...)
          }
          call <- rlang::call2(
            quote(marginplyr::summarize_with_margins), dtplyr::lazy_dt(d),
            s = quote(sum(v)), !!!entry, !!!args
          )
          sorted(eval(call, caller))
        }
      })
    }
  }
}
dt_bound_pronoun_dots <- list(
  first_reversed = alist(across(v, function(x, k) paste0(max(x), k),
                                first(rev(g)))),
  first = alist(across(v, function(x, k) paste0(max(x), k), first(g)))
)
for (grouping in grep("^group", names(dt_groupings), value = TRUE,
                      invert = TRUE)) {
  for (summary in names(dt_bound_pronoun_dots)) {
    local({
      args <- dt_groupings[[grouping]]
      dots <- dt_bound_pronoun_dots[[summary]]
      probes[[paste(
        "dtplyr:plain", grouping, "bound_pronoun", summary, sep = ":"
      )]] <<- function() {
        caller <- new.env(parent = globalenv())
        caller$.x <- 100
        call <- rlang::call2(
          quote(marginplyr::summarize_with_margins), dtplyr::lazy_dt(d),
          s = quote(sum(v)), !!!dots, !!!args
        )
        sorted(eval(call, caller))
      }
    })
  }
}
arrow_spliced <- list(
  index_var = alist(s = sum(v), x = .data[[nm]] - 1L),
  paren_var = alist(s = sum(v), x = (.data)[[nm]] - 1L),
  exact_first_var = alist(
    s = sum(v), x = .data[[exact = TRUE, nm]] - 1L
  ),
  call_var = alist(s = sum(v), x = (.data)[[index_of(nm)]] - 1L),
  lazy_var = alist(s = sum(v), x = .data[[lazy_k]] - 1L),
  inside_var = alist(s = sum(v), x = max(.data[[nm]])),
  inside_paren = alist(s = sum(v), x = max((.data)[[nm]])),
  inside_exact_first = alist(
    s = sum(v), x = max(.data[[exact = TRUE, nm]])
  ),
  inside_call = alist(s = sum(v), x = max((.data)[[index_of(nm)]])),
  other_var = alist(s = sum(v), x = .data[[other]])
)
for (input in names(arrow_inputs)) {
  for (grouping in names(arrow_groupings)) {
    for (summary in names(arrow_spliced)) {
      name <- paste("arrow", input, grouping, "spliced", summary, sep = ":")
      probes[[name]] <- spliced_probe(
        rlang::call2(arrow_inputs[[input]]), arrow_spliced[[summary]],
        arrow_groupings[[grouping]]
      )
    }
  }
}
