# A search of a summary expression is skipped where the expression spells no
# name from a written list, and a call headed by an ordinary name is read from
# that name alone. Each expression here has its answer from one listed name, so
# a list that loses the name answers for it differently.

test_that("a search is made for each name that alone can give it an answer", {
  env <- new.env()
  rebinding <- c(
    "x <- 1", "x = 1", "x <<- 1", "for (x in 1) NULL", "assign('x', 1)",
    "delayedAssign('x', 1)", "makeActiveBinding('x', f, e)",
    "list2env(list(x = 1), e)", "do.call('list2env', list(list(x = 1), e))",
    "rlang::exec('list2env', list(x = 1), e)",
    "rlang::invoke('list2env', list(list(x = 1), e))",
    "match.fun('assign')('x', 1)", "getFunction('assign')('x', 1)",
    "get('assign')('x', 1)", "get0('assign')('x', 1)"
  )
  for (code in rebinding) {
    expect_identical(
      lookup_rebound_names(str2lang(code), env), "x", info = code
    )
  }

  reparenting <- c(
    "parent.env(e) <- emptyenv()", "`parent.env<-`(e, emptyenv())",
    "do.call('parent.env<-', list(e, emptyenv()))",
    "rlang::exec('parent.env<-', e, emptyenv())",
    "rlang::invoke('parent.env<-', list(e, emptyenv()))",
    "rlang::env_poke_parent(e, emptyenv())",
    "match.fun('parent.env<-')(e, emptyenv())"
  )
  for (code in reparenting) {
    found <- lookup_reparented_environments(str2lang(code), env, character())
    expect_length(found, 1L)
  }

  for (operator in c("<-", "=")) {
    empty <- as.call(list(as.name(operator), quote(y), quote(expr = )))
    expect_error(
      lookup_reparented_environments(empty, env, character()),
      "missing", info = operator
    )
  }

  # The names of these calls are only in their strings.
  for (reader in c("str2lang(", "str2expression(", "parse(text = ")) {
    read <- paste0("eval(", reader, "'cur_group_id()'))")
    for (code in c(read, paste0("function(x = ", read, ") x"))) {
      expect_identical(
        find_summary_context_helpers(str2lang(code)), "cur_group_id",
        info = code
      )
    }
  }
  for (reader in c("as.name", "as.symbol")) {
    code <- paste0("across(v, eval(", reader, "('share_of_total')))")
    expect_identical(share_expression_kind(str2lang(code)), "total",
                     info = code)
  }
  # A default is not among the names `all.names()` answers.
  expect_identical(
    find_summary_context_helpers(quote(function(x = cur_group_id()) x)),
    "cur_group_id"
  )
  # A refusal is one of the answers a skipped search would lose.
  expect_error(
    find_summary_context_helpers(quote(base::bquote(f(..(x)), splice = TRUE))),
    class = "marginplyr_error"
  )
})

test_that("a call no parser writes is answered as the search answers it", {
  heads <- list(
    call("(", quote(`~`)), call("::"), call(":::"), call("function"),
    call("function", quote(x)), 1, quote(expr = ),
    call("::", quote(base), quote(f(x)))
  )
  escaped <- as.name("<U+0063>ur_group_id")
  calls <- c(lapply(heads, function(head) as.call(list(head, 1))), list(
    as.call(list(escaped)), escaped,
    call("function", list(x = quote(cur_group_id())), quote(x))
  ))
  read <- function(expr) {
    tryCatch(find_summary_context_helpers(expr), error = conditionMessage)
  }
  answers <- lapply(calls, read)
  local_mocked_bindings(spelled_names = function(expr) NULL)
  expect_identical(answers, lapply(calls, read))
})

test_that("the names of an expression are kept only for code", {
  held <- function(expr) {
    spelled_names(expr)
    rlang::obj_address(expr) %in% spelled_names_kept$nodes
  }
  written <- "f(x, n = 'a', -1L, (function(y = 2) { y })(NULL))"
  for (keep in c(TRUE, FALSE)) {
    expect_true(held(parse(text = written, keep.source = keep)[[1L]]))
  }

  marked <- quote(f(x))
  attr(marked, "note") <- 1:2
  values <- list(1:2, pairlist(a = 1:2), new.env(), list(1), marked,
                 structure(1, note = 1:2),
                 structure(1:2, class = "srcref"))
  for (value in values) {
    expect_false(held(as.call(list(quote(f), value))))
  }
  for (name in c("srcref", "srcfile", "wholeSrcref")) {
    marked <- quote(f(x))
    attr(marked, name) <- new.env()
    expect_false(held(marked))
  }
  expect_false(held(as.call(list(sum, 1))))

  # A value beside a source reference that is otherwise as the parser writes it.
  file <- structure(new.env(), class = "srcfile")
  references <- list(
    structure(1:8, srcfile = file),
    structure(1:8, class = "srcref", srcfile = file, note = 1:2),
    structure(list(1:2), class = "srcref", srcfile = file)
  )
  for (reference in references) {
    expect_false(held(structure(quote(f(x)), wholeSrcref = reference)))
  }
  expect_false(held(structure(quote({ x }), srcref = list(1:2))))
  marked <- quote(function(y = 2) y)
  attr(marked[[2L]], "note") <- 1:2
  expect_false(held(marked))
})

test_that("an expression edited in place is read again", {
  expr <- quote(identity(x))
  expect_identical(spelled_names(expr), c("identity", "x"))
  rlang::node_poke_car(rlang::node_cdr(expr), quote(y))
  expect_identical(spelled_names(expr), c("identity", "y"))
})

test_that("a call read from its head is the call read part by part", {
  families <- static_spelling_families()
  names <- unique(c(
    unlist(lapply(families, static_spelling_names)),
    "quote", "substitute", "bquote", "expr", "quo", "expression", "function",
    "eval", "eval.parent", "eval_tidy", "eval_bare", "match.fun",
    "getFunction", "get", "get0", "(", "~", "::", ":::", "sum", "\u00e9",
    "<U+00E9>"
  ))
  heads <- c(
    lapply(names, as.name),
    lapply(names, function(name) call("::", quote(base), as.name(name))),
    list(quote((sum)), quote(f(x)), quote((function(x) x)), sum)
  )
  calls <- lapply(heads, function(head) as.call(list(head, quote(x), quote(y))))
  read <- function(expr) {
    list(
      static_call_name(expr), static_call_ns(expr), static_callee_name(expr),
      captured_call_parts(expr), evaluated_call_args(expr),
      searched_call_parts(expr), independent_mask_call_parts(expr),
      lapply(families, static_spelling_name, expr = expr),
      lapply(families, static_spelling_reference_name, expr = expr)
    )
  }
  from_head <- lapply(calls, read)
  local_mocked_bindings(static_head_facts = function(expr) NULL)
  expect_identical(from_head, lapply(calls, read))
})

test_that("a part whose visit answers no state is read under its parent's", {
  visit <- function(expr, state) {
    if (!is.call(expr)) return(list(value = paste0(expr, state)))
    answer <- list(parts = as.list(expr)[-1L])
    if (identical(expr[[1L]], quote(inner))) answer$state <- "i"
    answer
  }
  expect_identical(
    search_language(quote(f(a, inner(g(b, d)), c)), visit, "o"),
    list("ao", "bi", "di", "co")
  )
})

test_that("only a named carrier takes a written definition", {
  expect_null(scope_definition_write("x", 1))
  expect_null(scope_definition_write(quote(body("x")), 1))
})

test_that("a literal branch is read under each call that writes one", {
  # Each `share` is the branch's own binding, so no share is read.
  result <- summarize_with_margins(
    data.frame(g = "a", v = 1),
    total = sum(v),
    share = share_of_total(total),
    chosen = {
      # jarl-ignore if_always_true: The literal condition is the input.
      if (TRUE) share <- 2
      share
    },
    switched = {
      # jarl-ignore implicit_assignment: The assigning arm is the input.
      switch("a", a = share <- 3)
      share
    },
    .grouping = rollup(g)
  )
  expect_identical(result$chosen, c(2, 2))
  expect_identical(result$switched, c(3, 3))
})
