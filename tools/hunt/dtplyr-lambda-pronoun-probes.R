# Probes for `regression-sweep.R`: what the caller's `.x` or `.` means in an
# `across()` function or an argument it forwards, where marginplyr writes the
# function into a `~` lambda for dtplyr (#2129).
#
# An `m:` probe is a Margin call. Its oracle is the `n:` probe of the same
# name, native dtplyr at each grouping set's keys, bound; or, for a call with a
# share, the `l:` probe, the same call on the local data frame. `compare` reads
# two builds, so agreement with the oracle is read off one `run` output, by
# pairing its `m:` names with its `n:` and `l:` names.
suppressMessages(library(dplyr))

frame <- function(key) {
  d <- data.frame(
    g = c("a", "a", "b"), h = c("p", "q", "p"), v = c(1, 2, 4),
    i = c(1L, 2L, 4L)
  )
  names(d)[1] <- key
  d
}

# `%r` is what the function returns.
fns <- c(
  plain = "\\(x, k) %r",
  nested = "\\(x, k) { n <- sum(sapply(1:3, \\(.x) .x)); %r }",
  nested_dot = "\\(x, k) { n <- sum(sapply(1:3, \\(.) .)); %r }",
  tilde = "\\(x, k) { n <- sum(purrr::map_dbl(1:3, ~ .x)); %r }",
  tilde_dot = "\\(x, k) { n <- sum(purrr::map_dbl(1:3, ~ .)); %r }",
  pipe = "\\(x, k) { n <- x %>% sum(., 1); %r }",
  formal_x = "\\(.x, k) { x <- .x; n <- 1; %r }",
  formal_dot = "\\(., k) { x <- .; n <- 1; %r }",
  formal_key = "\\(x, .x) { k <- .x; n <- 1; %r }",
  assign = "\\(x, k) { .x <- 5; n <- .x; %r }",
  field = "\\(x, k) { n <- list(.x = 7)$.x; %r }",
  quoted = "\\(x, k) { n <- nchar(deparse(quote(.x + .))); %r }",
  subst = "\\(x, k) { n <- nchar(deparse(substitute(x))); %r }",
  default = "\\(x, k, .x = 3) { n <- .x; %r }"
)
returns <- c(
  num = "sum(x) + nchar(max(k))",
  numn = paste(
    "sum(x) + nchar(max(k)) +",
    "(if (exists('n', inherits = FALSE)) n else 0)"
  ),
  text = "paste0(max(k), if (exists('n', inherits = FALSE)) n)",
  rows = "paste0(k, max(x))"
)
# `%k` is the key.
args <- c(
  key = "%k", first = "first(%k)", first_list = "first(list(%k))[1]",
  first_list_raw = "first(list(%k))", nested = "sapply(%k, \\(.x) .x)",
  nested_max = "max(sapply(%k, \\(.) .))", const = "'zz'", col = "i",
  bare_x = ".x", key_and_x = "paste0(max(%k), .x)",
  key_and_dot = "paste0(max(%k), nrow(.))"
)
# `%f` is the function, `%n` the name of its second formal and `%a` the
# forwarded argument.
places <- c(
  bare = "across(v, %f, %n%a)",
  object = "across(v, !!(%f), %n%a)",
  list = "across(v, list(a = %f), %n%a)",
  two = "across(c(v, i), list(a = %f, b = %f), %n%a)",
  names = "across(v, %f, %n%a, .names = '{.col}_a')",
  named_fn = "across(v, paste0, %a)"
)
tails <- c(
  rollup = ".by = `%K`, .grouping = rollup(h)",
  dim = ".grouping = rollup(`%K`)"
)
grouping_sets_of <- function(key, tail) {
  switch(
    tail, rollup = list(c(key, "h"), key), dim = list(key, character())
  )
}

cells <- expand.grid(
  f = names(fns), r = names(returns), a = names(args), p = names(places),
  t = names(tails), s = c(FALSE, TRUE), k = c("g", ".x"),
  b = c("unbound", "bound"), stringsAsFactors = FALSE
)
dropped <- with(cells, list(
  # A share needs one number per group, and a local data frame has no `.`.
  s & (r %in% c("text", "rows") | p == "named_fn" | a == "key_and_dot"),
  p == "named_fn" & (f != "plain" | r != "num"),
  k == ".x" & !(f %in% c("plain", "nested", "formal_key") &
                  r %in% c("num", "rows") & b == "unbound"),
  p %in% c("two", "names") & r == "numn",
  f %in% c("nested_dot", "tilde_dot", "formal_dot", "assign", "field",
           "quoted", "default") &
    (t != "rollup" | !p %in% c("bare", "list") | !a %in% c("key", "const")),
  p %in% c("object", "two", "names") &
    !(a %in% c("key", "nested_max") &
        f %in% c("plain", "nested", "pipe", "formal_key")),
  b == "bound" &
    !(p %in% c("bare", "object", "list", "named_fn") & t == "rollup" &
        r %in% c("num", "rows"))
))
cells <- cells[!Reduce(`|`, dropped), ]

cell_text <- function(cell, native = FALSE) {
  fill <- function(text, mark, value) gsub(mark, value, text, fixed = TRUE)
  key <- if (cell$k == "g") "g" else "`.x`"
  # Native dtplyr drops the `.names` of a bare literal and keeps that of one in
  # a `list()`.
  place <- places[[cell$p]]
  if (native && cell$p == "names") place <- fill(place, "%f", "list(a = %f)")
  text <- fill(
    place, "%f", fill(fns[[cell$f]], "%r", returns[[cell$r]])
  )
  text <- fill(text, "%n", if (cell$f == "formal_key") ".x = " else "k = ")
  text <- fill(text, "%a", fill(args[[cell$a]], "%k", key))
  if (cell$s) {
    source <- if (cell$p %in% c("bare", "object")) "v" else "v_a"
    text <- paste0(text, ", p = share_of_total(", source, ")")
  }
  text
}

sorted <- function(x) {
  x <- as.data.frame(collect(x))
  x[] <- lapply(x, function(column) {
    if (!is.list(column)) return(column)
    vapply(column, function(e) paste(deparse(e), collapse = ""), "")
  })
  x <- x[do.call(order, unname(lapply(x, as.character))), , drop = FALSE]
  rownames(x) <- NULL
  x
}

probe <- function(cell, how = c("margin", "native", "local")) {
  how <- match.arg(how)
  text <- cell_text(cell, how == "native")
  function() {
    input <- dtplyr::lazy_dt(frame(cell$k))
    if (how == "local") input <- as_tibble(input)
    env <- new.env(parent = globalenv())
    env$input <- input
    if (cell$b == "bound") env$.x <- 100
    for (name in c("rollup", "share_of_total", "summarize_with_margins")) {
      env[[name]] <- getExportedValue("marginplyr", name)
    }
    run <- function(call) suppressWarnings(eval(parse(text = call), env))
    if (how == "native") {
      sets <- grouping_sets_of(cell$k, cell$t)
      out <- lapply(sets, function(set) {
        by <- if (length(set)) {
          sprintf(", .by = c(%s)", toString(sprintf("`%s`", set)))
        }
        result <- as.data.frame(run(
          paste0("dplyr::summarise(input, ", text, by, ")")
        ))
        for (missing in setdiff(unlist(sets), set)) {
          result[[missing]] <- "(all)"
        }
        result
      })
      return(sorted(bind_rows(out)))
    }
    sorted(run(paste0(
      "summarize_with_margins(input, ", text, ", ",
      gsub("%K", cell$k, tails[[cell$t]], fixed = TRUE),
      ", .margin_label = '(all)')"
    )))
  }
}

ids <- apply(cells, 1, function(cell) paste(trimws(cell), collapse = "|"))
rows <- lapply(seq_len(nrow(cells)), function(j) as.list(cells[j, ]))
probes <- c(
  stats::setNames(lapply(rows, probe), paste0("m:", ids)),
  stats::setNames(
    lapply(rows[!cells$s], probe, how = "native"),
    paste0("n:", ids[!cells$s])
  ),
  stats::setNames(
    lapply(rows[cells$s], probe, how = "local"), paste0("l:", ids[cells$s])
  )
)
