# Probes for `regression-sweep.R`: which names a `function` literal given to
# `across()` outside `list()` reads on dtplyr, where a share or a grouping
# column forwarded through `...` has marginplyr write it into a `~` lambda
# (#2141).
#
# An `m:` probe is a Margin call. Its oracle is the `n:` probe of the same
# name: native dtplyr without the share, at each grouping set's keys, bound,
# with the share computed from its values. `compare` reads two builds, so
# agreement with the oracle is read off one `run` output, by pairing its `m:`
# names with its `n:` names. The bodies that call `grouping_bit()`, which native
# dtplyr does not have, have no oracle. `list` and `unlisted` are the controls:
# marginplyr takes the entry of an `unlisted` one out of its `list()` (#2116).
suppressMessages(library(dplyr))

frame <- data.frame(
  g = c("a", "a", "b"), h = c("p", "q", "p"), v = c(1, 2, 4),
  w = c(10, 20, 30), i = c(1L, 2L, 4L)
)

# What the literal adds to `sum(x)`. `w` is the name under test.
bodies <- c(
  none = "0", read = "w[1]", sum = "sum(w)", paren = "(w)[1]",
  nested = "sum(sapply(1:2, \\(y) w[1]))",
  nested_default = "(\\(q = w[1]) q)()",
  local = "{ w <- 7; w }", late = "{ z <- w[1]; w <- 7; z }",
  loop = "{ for (j in 1:2) z <- w[1]; z }", field = "list(w = 7)$w",
  get = "get('w')[1]", get0 = "get0('w', ifnotfound = 3)[1]",
  mget = "mget('w', inherits = TRUE)[[1]][1]", exists = "exists('w')",
  eval = "eval(quote(w))[1]", evalq = "evalq(w)[1]",
  with = "with(list(), w)[1]", with_own = "with(list(w = 3), w)",
  do_call = "do.call('sum', list(w))", called = "w(1)",
  formula = "purrr::map_dbl(1, ~ w[1])", pipe = "x %>% length(.) %>% sum(w[1])",
  other = "w[1] + i[1]", other_only = "i[1]", key = "nchar(g[1])",
  key_and = "nchar(g[1]) + w[1]", count = "n()", dt_count = ".N",
  pronoun = ".data$w[1]", bit = "grouping_bit(g)",
  bit_and = "grouping_bit(g) + w[1]"
)
# `%b` is the body's addition, `%f` a further formal.
literals <- c(
  body = "\\(x%f) sum(x) + %b", default = "\\(x%f, q = %b) sum(x) + q",
  braces = "\\(x%f) { s <- sum(x); return(s + %b) }"
)
places <- c(
  bare = "across(v, %l%a)", paren = "across(v, (%l)%a)",
  qualified = "dplyr::across(v, %l%a)",
  two = "across(c(v, i), %l%a)", object = "across(v, !!(%l)%a)",
  list = "across(v, list(a = %l)%a)",
  unlisted = "across(v, list(a = %l)%a, .names = '{.col}_a')"
)
forwards <- c(
  no = "", key = ", k = g", max = ", k = max(g)", first = ", k = first(g)",
  first_list = ", k = first(list(g))[[1]]", column = ", k = h",
  const = ", k = 1"
)
# Where `w` is bound besides the column: `caller` where the call is made,
# `step` where the input is made, `both` in each, `unbound` nowhere, `missing`
# in the caller's frame with no such column in the input.
bindings <- c("unbound", "caller", "step", "both", "missing", "function")
tails <- c(
  by = ".by = g", rollup = ".grouping = rollup(g)",
  by_rollup = ".by = g, .grouping = rollup(h)"
)
grouping_sets_of <- list(
  by = list("g"), rollup = list("g", character()),
  by_rollup = list(c("g", "h"), "g")
)

cells <- expand.grid(
  body = names(bodies), literal = names(literals), place = names(places),
  forward = names(forwards), binding = bindings, tail = names(tails),
  share = c(FALSE, TRUE), stringsAsFactors = FALSE
)
cells <- cells[with(cells, {
  plain <- literal == "body" & place == "bare" & tail == "rollup"
  (body %in% c("none", "read", "other", "get", "eval", "called", "key") |
     literal == "body" & forward %in% c("no", "key")) &
    (literal == "body" | place %in% c("bare", "list", "unlisted")) &
    (forward %in% c("no", "key") | place %in% c("bare", "list", "unlisted")) &
    (tail != "by_rollup" | place == "bare" & literal == "body") &
    ((binding == "function") == (body == "called") | plain)
}), ]

fill <- function(text, mark, value) gsub(mark, value, text, fixed = TRUE)
cell_text <- function(cell) {
  literal <- fill(literals[[cell$literal]], "%b", bodies[[cell$body]])
  literal <- fill(literal, "%f", if (cell$forward == "no") "" else ", k")
  fill(
    fill(places[[cell$place]], "%l", literal), "%a", forwards[[cell$forward]]
  )
}

sorted <- function(x) {
  x <- as.data.frame(x)
  x <- x[do.call(order, unname(lapply(x, as.character))), , drop = FALSE]
  rownames(x) <- NULL
  x
}

probe <- function(cell, native) {
  force(cell)
  force(native)
  function() {
    input <- frame
    if (cell$binding == "missing") input$w <- NULL
    step_env <- new.env(parent = globalenv())
    step_env$data <- input
    if (cell$binding %in% c("step", "both")) step_env$w <- 5000
    env <- new.env(parent = globalenv())
    env$input <- eval(quote(dtplyr::lazy_dt(data)), step_env)
    if (cell$binding %in% c("caller", "both", "missing")) env$w <- 1000
    if (cell$binding == "function") env$w <- function(z) z + 500
    for (name in c("rollup", "share_of_total", "summarize_with_margins",
                   if (!native) "grouping_bit")) {
      env[[name]] <- getExportedValue("marginplyr", name)
    }
    run <- function(call) {
      suppressWarnings(collect(eval(parse(text = call), env)))
    }
    source <- if (cell$place %in% c("list", "unlisted")) "v_a" else "v"
    if (!native) {
      share <- if (cell$share) sprintf(", p = share_of_total(%s)", source)
      return(sorted(run(paste0(
        "summarize_with_margins(input, ", cell_text(cell), share, ", ",
        tails[[cell$tail]], ", .margin_label = '(all)')"
      ))))
    }
    sets <- grouping_sets_of[[cell$tail]]
    out <- lapply(sets, function(set) {
      by <- if (length(set)) sprintf(", .by = c(%s)", toString(set))
      result <- as.data.frame(run(
        paste0("dplyr::summarise(input, ", cell_text(cell), by, ")")
      ))
      for (missing in setdiff(unlist(sets), set)) result[[missing]] <- "(all)"
      result
    })
    if (cell$share) {
      total <- out[[length(out)]]
      out <- lapply(out, function(part) {
        rows <- if (cell$tail == "rollup") 1L else match(part$g, total$g)
        part$p <- part[[source]] / total[[source]][rows]
        part
      })
    }
    out <- bind_rows(out)
    keys <- unique(unlist(sets))
    sorted(out[c(keys, setdiff(names(out), keys))])
  }
}

ids <- apply(cells, 1, function(cell) paste(trimws(cell), collapse = "|"))
rows <- lapply(seq_len(nrow(cells)), function(j) as.list(cells[j, ]))
probes <- c(
  stats::setNames(lapply(rows, probe, native = FALSE), paste0("m:", ids)),
  stats::setNames(lapply(rows, probe, native = TRUE), paste0("n:", ids))
)
