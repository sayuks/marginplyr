# Probes for `regression-sweep.R`: what an `across()` on a dtplyr step reads
# where its `.fns` names a grouping key whose name data.table locks (#2207).
# dtplyr evaluates a `.fns` outside `list()` that is no `~` lambda where the
# call is made, so the name is the caller's variable there.
#
# A probe's oracle is the `margins:` probe of the same name with the key `g`,
# and for `.BY` also the `native:` one, dtplyr's own `summarise()`. The script
# under this file on #2207 pairs them.
# `K` in a shape stands for the key.
suppressMessages(library(dplyr))
options(lifecycle_verbosity = "quiet")

keys <- c("g", ".BY", ".SDall", ".xSD", ".iSD", ".N", ".I", ".SD", ".GRP",
          ".NGRP")
shapes <- c(
  literal = "across(v, function(x) paste(sum(x), K))",
  literal_paren = "across(v, (function(x) paste(sum(x), K)))",
  literal_default = "across(v, function(x, q = K) paste(sum(x), q))",
  literal_formal = "across(v, function(K) sum(K))",
  literal_assign = "across(v, function(x) { K <- 7; sum(x) + K })",
  literal_nested =
    "across(v, function(x) sapply(sum(x), function(z) paste(z, K)))",
  literal_lambda =
    "across(v, function(x) purrr::map_chr(sum(x), ~ paste(.x, K)))",
  literal_get = "across(v, function(x) paste(sum(x), get('K')))",
  literal_pronoun = "across(v, function(x) paste(sum(x), .data$K))",
  literal_index = "across(v, function(x) paste(sum(x), .data[['K']]))",
  literal_rows = "across(v, function(x) paste(x, K))",
  literal_names =
    "across(v, function(x) paste(sum(x), K), .names = '{.col}_a')",
  literal_two = "across(c(v, i), function(x) paste(sum(x), K))",
  literal_fns = "across(.fns = function(x) paste(sum(x), K), .cols = v)",
  literal_qualified = "dplyr::across(v, function(x) paste(sum(x), K))",
  literal_beside =
    "across(v, function(x) paste(sum(x), K)), y = max(as.character(K))",
  call = "across(v, times(K))", call_paren = "across(v, (times(K)))",
  call_head = "across(v, (times)(K))",
  call_names = "across(v, times(K), .names = '{.col}_a')",
  call_two = "across(c(v, i), times(K))",
  call_field = "across(v, helpers$times(K))",
  call_literal = "across(v, identity(function(x) paste(sum(x), K)))",
  call_braces = "across(v, { z <- K; function(x) paste(sum(x), z) })",
  call_if = "across(v, if (nchar(K) > 1) sum else max)",
  call_partial = "across(v, purrr::partial(paste, K, collapse = ''))",
  call_compose = "across(v, purrr::compose(~ paste(.x, K), sum))",
  call_mapper = "across(v, purrr::as_mapper(~ paste(sum(.x), K)))",
  call_bit = "across(v, times(paste0(K, marginplyr::grouping_bit(K))))",
  call_list = "across(v, (list(a = function(x) paste(sum(x), K))))",
  call_quosure = "across(v, !!rlang::quo(times(K)))",
  unlisted_literal =
    "across(v, list(a = function(x) paste(sum(x), K)), .names = '{.col}_a')",
  unlisted_call = "across(v, list(a = times(K)), .names = '{.col}_a')",
  unlisted_mapper = paste0(
    "across(v, list(a = purrr::as_mapper(~ paste(sum(.x), K))), .names = ",
    "'{.col}_a')"
  ),
  unlisted_lambda =
    "across(v, list(a = ~ paste(sum(.x), max(K))), .names = '{.col}_a')",
  returned = "across(v, identity(~ paste(sum(.data$.x), max(.data$K))))",
  returned_index =
    "across(v, identity(~ paste(sum(.data$.x), max(.data[['K']]))))",
  returned_name =
    "across(v, identity(~ paste(sum(.data$.x), max(.data[[key_name]]))))",
  returned_first = "across(v, identity(~ dplyr::first(.data[[key_name]])))",
  returned_key = "across(v, identity(~ .data$K))",
  returned_bare = "across(v, identity(~ K))",
  returned_both = "across(v, if (nchar(K) > 0) ~ max(.data[[key_name]]))",
  returned_two_sided =
    "across(v, identity(y ~ paste(sum(.data$.x), max(.data$K))))",
  returned_return =
    "across(v, { return(~ paste(sum(.data$.x), max(.data$K))) })",
  returned_variable = "across(v, (reads_key))",
  returned_rows = "across(v, (reads_rows))",
  returned_function = "across(v, make_lambda())",
  returned_nested = "z = unlist(across(v, (reads_key)))",
  returned_forward = "across(v, (helpers$join), max(K))",
  returned_other = "across(v, (reads_other))",
  returned_other_key = "across(v, (reads_both))",
  returned_other_nested = "z = unlist(across(v, (reads_other)))",
  returned_other_call = "across(v, identity(reads_other))",
  returned_other_literal =
    "across(v, (~ sum(.data$.x) * max(.data[[letters[9]]])))",
  returned_other_string = "across(v, (~ sum(.data$.x) * max(.data[['i']])))",
  returned_quosure = "across(v, (~ max(!!rlang::quo(K))))",
  returned_quosure_untranslated =
    "across(v, (~ dplyr::n_distinct(!!rlang::quo(K))))",
  quoted_list = "across(v, quote(list(a = ~ max(.data$K))))",
  quoted_list_literal =
    "across(v, quote(list(a = function(x) paste(sum(x), max(K)))))",
  quoted_lambda = "across(v, quote(~ max(.data$K)))",
  # dtplyr passes the parts of these that read the key to data.table as written.
  untranslated_index = "across(v, (~ c(a = 5, b = 6)[[max(K)]]))",
  untranslated_index_data = "across(v, (~ c(a = 5, b = 6)[[max(.data$K)]]))",
  untranslated_index_call =
    "across(v, identity(~ c(a = 5, b = 6)[[max(K)]]))",
  untranslated_index_nested =
    "z = unlist(across(v, (~ c(a = 5, b = 6)[[max(K)]])))",
  untranslated_dollar = "across(v, (~ list(q = max(K))$q))",
  untranslated_distinct = "across(v, (~ n_distinct(K)))",
  untranslated_distinct_data = "across(v, (~ n_distinct(.data$K)))",
  untranslated_distinct_call = "across(v, identity(~ n_distinct(K)))",
  untranslated_function = paste0(
    "across(v, (~ (function(z) paste(z, max(K)))(sum(.data$.x))))"
  ),
  untranslated_function_data = paste0(
    "across(v, (~ (function(z) paste(z, max(.data$K)))(sum(.data$.x))))"
  ),
  untranslated_beside =
    "across(v, (~ paste(max(.data$K), c(a = 5, b = 6)[[max(K)]])))",
  untranslated_inlined = "across(v, (~ (!!function(x) max(x))(K)))",
  untranslated_inlined_pronoun =
    "across(v, (~ (!!function(x) max(x))(.data$K)))",
  untranslated_inlined_known = "across(v, (~ (!!max)(.data$K)))",
  untranslated_inlined_rows = "across(v, (~ (!!max)(n_distinct(K), n())))",
  untranslated_inlined_column =
    "across(v, (~ (!!sum)(.data$.x, n_distinct(K))))",
  untranslated_inlined_other = "across(v, (~ (!!sum)(.data$i, n_distinct(K))))",
  untranslated_inlined_index =
    "across(v, (~ (!!sum)(.data$.x, c(a = 5, b = 6)[[max(K)]])))",
  untranslated_inlined_call =
    "across(v, identity(~ (!!sum)(.data$.x, n_distinct(K))))",
  untranslated_inlined_data =
    "across(v, (~ (!!sum)(.data$.x, n_distinct(.data$K))))",
  untranslated_inlined_nested =
    "z = unlist(across(v, (~ (!!sum)(.data$.x, n_distinct(K)))))",
  untranslated_inlined_alone = "across(v, (~ (!!max)(n_distinct(K))))",
  untranslated_named = "across(v, (~ sum(.data$.x, n_distinct(K))))",
  inlined_rows = "across(v, (~ (!!max)(nchar(.data$K), n())))",
  inlined_column = "across(v, (~ (!!max)(nchar(.data$K), .data$.x)))",
  lambda = "across(v, ~ paste(sum(.x), max(K)))",
  lambda_paren = "across(v, (~ paste(sum(.data$.x), max(.data[[key_name]]))))",
  lambda_literal = "across(v, ~ sapply(sum(.x), function(z) paste(z, max(K))))",
  list_literal = "across(v, list(a = function(x) paste(sum(x), max(K))))",
  list_call = "across(v, list(a = times(K)))",
  list_two = "across(v, list(a = function(x) paste(sum(x), max(K)), b = sum))",
  function_name = "across(v, K)", function_paren = "across(v, (K))",
  function_list = "across(v, list(a = K))",
  function_unlisted = "across(v, list(a = K), .names = '{.col}_a')",
  forward = "across(v, function(x, k) paste(sum(x), max(k), K), K)",
  forward_max = "across(v, function(x, k) paste(sum(x), k, K), max(K))",
  forward_first = "across(v, function(x, k) paste(sum(x), k, K), first(K))",
  forward_call = "across(v, times2(K), max(K))",
  forward_formal = "across(v, function(x, K) paste(sum(x), K), max(K))",
  forward_name = "across(v, paste, K)",
  forward_returned =
    "across(v, identity(~ paste(sum(.data$.x), max(.data$K))), max(K))",
  nested_literal = "z = unlist(across(v, function(x) paste(sum(x), K)))",
  nested_call = "z = unlist(across(v, times(K)))",
  nested_mapper =
    "z = unlist(across(v, purrr::as_mapper(~ paste(sum(.x), K))))",
  nested_lambda = "z = unlist(across(v, ~ paste(sum(.x), max(K))))",
  nested_beside = "z = paste(unlist(across(v, times(K))), max(K))",
  nested_if_any = "z = sum(if_any(v, function(x) x > nchar(K)))",
  nested_if_all = "z = sum(if_all(c(v, i), over(K)))",
  nested_twice =
    "z = paste(unlist(across(v, times(K))), sum(if_any(v, over(K))))",
  nested_extra = "z = unlist(across(v, function(x) paste(x, K)))",
  nested_extra_call = "z = unlist(across(v, over(K)))",
  nested_extra_beside =
    "z = unlist(across(v, function(x) paste(x, K))), y = max(as.character(K))",
  nested_returned =
    "z = unlist(across(v, identity(~ paste(max(.data$.x), max(.data$K)))))",
  nested_returned_rows =
    "z = unlist(across(v, identity(~ paste(.data$.x, .data$K))))",
  nested_paren_rows = "z = unlist(across(v, (~ paste(.data$.x, .data$K))))",
  nested_rows =
    "z = unlist(across(v, function(x) x))[1] + sum(across(v, over(K)))",
  quosure_beside =
    "z = paste(unlist(across(v, function(x) sum(x))), max(!!rlang::quo(K)))",
  quosure_other = paste0(
    "z = paste(unlist(across(v, function(x) sum(x))), max(!!rlang::quo(i)), ",
    "max(K))"
  ),
  quosure_forward =
    "across(v, function(x, k) paste(sum(x), max(k)), !!rlang::quo(K))",
  quosure_forward_other = "across(v, weighted.mean, !!rlang::quo(i))",
  quosure_call = paste0(
    "z = paste(unlist(across(v, function(x) sum(x))), ",
    "!!rlang::quo(max(K)))"
  ),
  quosure_columns = "across(!!rlang::quo(v), function(x) sum(x))",
  verb_literal =
    "z = nrow(filter(., if_any(v, function(x) x > nchar(max(K)))))",
  verb_call = "z = nrow(filter(., if_any(v, over(K))))",
  verb_lambda = "z = nrow(filter(., if_any(v, ~ .x > nchar(max(K)))))",
  verb_frame = paste0(
    "z = sum(mutate(data.frame(v = v, k = K), across(v, function(x) x * ",
    "nchar(max(K))))$v)"
  ),
  plain = "z = paste(sum(v), max(K))",
  plain_literal = "z = (function(x) paste(sum(x), max(K)))(v)",
  share_literal = paste0(
    "across(v, function(x) sum(x) * nchar(K)), p = ",
    "marginplyr::share_of_total(v)"
  ),
  share_list =
    "across(v, list(a = times(K))), p = marginplyr::share_of_total(v_a)",
  share_unlisted = paste0(
    "across(v, list(a = times(K)), .names = '{.col}_a'), p = ",
    "marginplyr::share_of_total(v_a)"
  ),
  share_nested =
    "z = sum(unlist(across(v, times(K)))), p = marginplyr::share_of_total(z)",
  share_nested_literal = paste0(
    "z = sum(unlist(across(v, function(x) sum(x) * nchar(K)))), p = ",
    "marginplyr::share_of_total(z)"
  ),
  share_beside =
    "across(i, times(K)), s = sum(v), p = marginplyr::share_of_total(s)"
)
# What the caller binds to the key's name. In `apart` the step was made in a
# frame that sees none of it.
bindings <- c("value", "apart", "function", "unbound")
tails <- c(
  by = ".by = all_of(key_name)",
  rollup = ".grouping = marginplyr::rollup(all_of(key_name))",
  by_rollup = ".by = h, .grouping = marginplyr::rollup(all_of(key_name))",
  omitted = ".grouping = marginplyr::grouping_sets(all_of(key_name), h)"
)

sorted <- function(x, key) {
  x <- as.data.frame(collect(x))
  names(x)[names(x) == key] <- "key"
  x <- x[do.call(order, unname(lapply(x, as.character))), , drop = FALSE]
  rownames(x) <- NULL
  x
}
probe <- function(key, shape, binding, tail) {
  force(tail)
  # The key's name in a string is written as it is, elsewhere as a symbol.
  text <- gsub("\\bK\\b", key, shapes[[shape]])
  function() {
    data <- data.frame(
      key = c("a", "a", "b", "b"), h = c("p", "q", "p", "p"),
      v = c(1, 2, 4, 9), i = c(3L, 1L, 2L, 2L)
    )
    names(data)[[1L]] <- key
    env <- new.env(parent = globalenv())
    step_env <- if (binding == "apart") new.env(parent = globalenv()) else env
    step_env$data <- data
    env$step <- eval(quote(dtplyr::lazy_dt(data)), step_env)
    env$key_name <- key
    env$times <- function(k) {
      force(k)
      function(x) sum(x) * nchar(k[1])
    }
    env$times2 <- function(k) {
      force(k)
      function(x, m) paste(sum(x), k, m)
    }
    env$over <- function(k) {
      force(k)
      function(x) x > nchar(k) - 2
    }
    env$helpers <- list(times = env$times, join = function(x, ...) {
      paste(c(sum(x), ...), collapse = "-")
    })
    env$reads_key <- eval(bquote(
      ~ paste(sum(.data$.x), max(.data[[.(key)]]))
    ), env)
    env$reads_rows <- eval(bquote(~ paste(.data$.x, .data[[.(key)]])), env)
    env$make_lambda <- function() env$reads_key
    env$reads_other <- eval(quote(
      ~ sum(.data$.x) * max(.data[[letters[9]]])
    ), env)
    env$reads_both <- eval(bquote(
      ~ paste(max(.data[[letters[9]]]), max(.data[[.(key)]]))
    ), env)
    if (binding == "function") {
      env[[key]] <- function(x) sum(x) * 100
    } else if (binding != "unbound") {
      env[[key]] <- "mine"
    }
    call <- if (tail == "native") {
      paste0("dplyr::summarise(step, ", text, ", .by = all_of(key_name))")
    } else {
      paste0("marginplyr::summarize_with_margins(step, ", text, ", ",
             tails[[tail]], ")")
    }
    suppressWarnings(sorted(eval(parse(text = call), env), key))
  }
}

cross <- function(...) expand.grid(..., stringsAsFactors = FALSE)
cells <- rbind(
  cross(key = keys[1:6], shape = names(shapes), binding = "value",
        tail = names(tails)),
  cross(key = keys[1:6], shape = names(shapes), binding = bindings[-1L],
        tail = "rollup"),
  # The rest of the names take the same path.
  cross(key = keys[-(1:6)],
        shape = c("literal", "call", "call_mapper", "unlisted_call", "returned",
                  "lambda", "forward", "nested_call", "share_nested"),
        binding = "value", tail = c("by", "rollup")),
  cross(key = keys[1:2], shape = names(shapes), binding = bindings,
        tail = "native")
)
probes <- Map(probe, cells$key, cells$shape, cells$binding, cells$tail)
names(probes) <- paste(
  ifelse(cells$tail == "native", "native", "margins"), cells$key, cells$shape,
  cells$binding, cells$tail, sep = ":"
)
