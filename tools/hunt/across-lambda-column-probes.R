# Probes for `regression-sweep.R`: what `.x` and `.` mean in a `~` lambda that
# `across()`, `if_any()` or `if_all()` maps over columns, where a grouping key
# has that name (#2134).
#
# An `m:` probe is a Margin call. Its oracle is the `n:` probe of the same
# name: the native `summarise()` of the same input kind at each grouping set's
# keys, bound. `compare` reads two builds, so agreement with the oracle is read
# off one `run` output, by pairing its `m:` names with its `n:` names. A call
# with a share has no native form. The second oracle of every `m:` probe, and
# the only one of a share, is the `m:` probe of the same name on key `g`.
suppressMessages(library(dplyr))

frame <- function(key) {
  d <- data.frame(
    g = c("a", "a", "b"), h = c("p", "q", "p"), v = c(1, 2, 4),
    w = c(3, 5, 9), i = c(1L, 2L, 4L)
  )
  names(d)[1] <- key
  d
}

# `%p` is the pronoun, `%k` the key as a name.
bodies <- c(
  sum = "sum(%p)", paste = "paste0(%p, '!')", self = "%p",
  matrix = "matrix(%p, nrow = 1)", t = "t(%p)", paren = "(%p)",
  pronoun = "paste0(.data$%p, '!')", string = "paste0(.data[['%k']], '!')",
  string_max = "paste0(max(.data[['%k']]), max(%p))",
  string_rows = "paste0(.data[['%k']], %p)",
  other_key = "paste0(h, %p)", max_other = "paste0(max(h), max(%p))",
  fn_inner = "sapply(%p, function(y) y + 1)",
  fn_same = "sum(sapply(%p, function(%p) 2))",
  index = "%p[1]", index_missing = "matrix(%p)[1, ]",
  braces = "{ z <- %p; z * 2 }", iff = "if (length(%p) > 1) %p else 0",
  mean = "mean(%p)", n = "n() + sum(%p)", first = "first(%p)",
  first_list = "first(list(%p))[[1]]",
  case = "max(case_when(%p > 1 ~ 1, TRUE ~ 0))"
)
positions <- c(
  bare = "across(v, ~ %b)", qualified = "dplyr::across(v, ~ %b)",
  list = "across(v, list(a = ~ %b))",
  two = "across(c(v, w), list(a = ~ %b, m = max))",
  names = "across(v, ~ %b, .names = '{.col}_a')",
  if_any = "x = if_any(c(v, w), ~ (%b) > 2)",
  if_all = "x = if_all(c(v, w), list(~ (%b) > 2))",
  if_any_in = "x = any(if_any(c(v, w), ~ (%b) > 2))",
  unlist = "x = unlist(across(v, ~ %b))", nested = "x = sum(across(v, ~ %b))",
  nested_list = "x = unlist(across(v, list(a = ~ %b)))",
  median = "across(i, ~ median(%b))",
  literal = "across(v, list(function(z) %b))",
  forwarded = "across(v, \\(x, k) paste0(max(k), sum(x)), k = %b)",
  mapped = "x = purrr::map_dbl(v, ~ %b)",
  summary = "x = %b",
  share = "across(v, ~ %b), p = share_of_total(v)",
  share_across = paste0(
    "across(c(v, w), ~ %b), ",
    "across(c(v, w), share_of_total, .names = '{.col}_p')"
  )
)
tails <- c(
  by = ".by = `%K`", rollup = ".grouping = rollup(`%K`)",
  by_rollup = ".by = `%K`, .grouping = rollup(h)",
  cube = ".grouping = cube(h, `%K`)"
)
grouping_sets_of <- function(key, tail) {
  switch(
    tail, by = list(key), rollup = list(key, character()),
    by_rollup = list(c(key, "h"), key),
    cube = list(c("h", key), "h", key, character())
  )
}
kinds <- list(
  dtplyr = function(d) dtplyr::lazy_dt(d),
  dtplyr_step = function(d) mutate(dtplyr::lazy_dt(d), u = v * 2),
  local = identity,
  arrow = function(d) arrow::arrow_table(!!!d),
  sqlite = function(d) {
    con <- DBI::dbConnect(RSQLite::SQLite())
    copy_to(con, d, "t")
  },
  duckdb = function(d) {
    con <- DBI::dbConnect(duckdb::duckdb())
    copy_to(con, d, "t")
  }
)

cells <- expand.grid(
  b = names(bodies), p = names(positions), t = names(tails),
  s = c(".x", "."), k = c(".x", ".", "g"), i = names(kinds),
  stringsAsFactors = FALSE
)
share <- startsWith(cells$p, "share")
cells <- cells[!(
  # Another kind has no key-read walk, so a reduced set covers it.
  (!cells$i %in% c("dtplyr") & (cells$t != "rollup" | cells$s == ".")) |
    (cells$i == "dtplyr_step" & cells$p %in% c("qualified", "names")) |
    # DuckDB's `first()` has no fixed row to take.
    (cells$i == "duckdb" & cells$b == "first") |
    (share & !cells$b %in% c(
      "sum", "mean", "n", "first", "index", "fn_same", "string_max", "paste",
      "case"
    ))
), ]

sorted <- function(x) {
  x <- as.data.frame(collect(x))
  x[] <- lapply(x, function(column) {
    column <- as.vector(column)
    if (!is.list(column)) return(column)
    vapply(column, function(e) paste(deparse(e), collapse = ""), "")
  })
  x <- x[do.call(order, unname(lapply(x, as.character))), , drop = FALSE]
  rownames(x) <- NULL
  x
}

cell_text <- function(cell) {
  text <- gsub("%b", bodies[[cell$b]], positions[[cell$p]], fixed = TRUE)
  text <- gsub("%p", cell$s, text, fixed = TRUE)
  gsub("%k", cell$k, text, fixed = TRUE)
}

probe <- function(cell, native) {
  text <- cell_text(cell)
  function() {
    env <- new.env(parent = globalenv())
    env$input <- kinds[[cell$i]](frame(cell$k))
    for (name in c("rollup", "cube", "share_of_total",
                   "summarize_with_margins")) {
      env[[name]] <- getExportedValue("marginplyr", name)
    }
    run <- function(call) suppressWarnings(eval(parse(text = call), env))
    if (!native) {
      return(sorted(run(paste0(
        "summarize_with_margins(input, ", text, ", ",
        gsub("%K", cell$k, tails[[cell$t]], fixed = TRUE),
        ", .margin_label = '(all)')"
      ))))
    }
    sets <- grouping_sets_of(cell$k, cell$t)
    out <- lapply(sets, function(set) {
      by <- if (length(set)) {
        sprintf(", .by = c(%s)", toString(sprintf("`%s`", set)))
      }
      result <- as.data.frame(collect(run(
        paste0("dplyr::summarise(input, ", text, by, ")")
      )))
      for (missing in setdiff(unlist(sets), set)) {
        result[[missing]] <- rep("(all)", nrow(result))
      }
      result
    })
    sorted(bind_rows(out))
  }
}

ids <- apply(cells, 1, function(cell) paste(trimws(cell), collapse = "|"))
rows <- lapply(seq_len(nrow(cells)), function(j) as.list(cells[j, ]))
is_share <- startsWith(cells$p, "share")
probes <- c(
  stats::setNames(lapply(rows, probe, native = FALSE), paste0("m:", ids)),
  stats::setNames(
    lapply(rows[!is_share], probe, native = TRUE), paste0("n:", ids[!is_share])
  )
)
