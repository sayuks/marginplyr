# Probes for `regression-sweep.R`: SQLite set-operation and collapsed inputs
# reached through joins, over a table whose fourth column is an unreferenced
# Boolean word (`TRUE`, `fAlSe`) or its Boolean-free twin (`word`).
#
# `sql` is the rendered query of a call that collects, and fails where
# collecting fails, so a repaired call is a repair rather than a changed
# rendering; `render` is the rendered query whether or not it collects.
# `rows` is the collected rows, `compute` the rows collected after
# `compute()`, `build` and `collect` the number of statements sent while
# building the call and while collecting it. A `twin` probe stops unless the
# Boolean-word call collects the twin's rows, with the word renamed back, and
# sends as many statements; a twin agreement therefore shows as a repair or
# not at all.
suppressMessages(library(dplyr))

con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
facts <- data.frame(g = c("a", "a", "b"), h = c("x", "y", "x"), v = 1:3,
                    word = 4:6)
words <- c("TRUE", "fAlSe", "word")
for (word in words) {
  data <- facts
  names(data)[4L] <- word
  DBI::dbWriteTable(con, paste0("facts_", word), data)
}
DBI::dbWriteTable(con, "o", data.frame(g = "a", w = 10L))
DBI::dbWriteTable(con, "o2", data.frame(h = c("x", "y"), z = c(100L, 200L)))
# A right-hand table carrying the Boolean word, for a Boolean-free left input.
DBI::dbWriteTable(con, "o_true", data.frame(g = "a", `TRUE` = 10L,
                                            check.names = FALSE))
DBI::dbWriteTable(con, "facts_raw", data.frame(
  g = c("a", "a", "b"), h = c("x", "y", "x"), v = 1:3, flag = 4:6
))

sources <- list(
  union_all = function(t) union_all(t, t),
  union = function(t) union(t, t),
  intersect = function(t) intersect(t, t),
  setdiff = function(t) setdiff(t, filter(t, v > 100L)),
  collapse = function(t) collapse(t),
  filtered = function(t) filter(union_all(t, t), v > 0L)
)
o <- function() tbl(con, "o")
o2 <- function() tbl(con, "o2")
joins <- list(
  none = function(x) x,
  left = function(x) left_join(x, o(), by = "g"),
  inner = function(x) inner_join(x, o(), by = "g"),
  cross = function(x) cross_join(x, select(o(), w)),
  semi = function(x) semi_join(x, o(), by = "g"),
  anti = function(x) anti_join(x, o(), by = "g"),
  left_left = function(x) {
    left_join(left_join(x, o(), by = "g"), o2(), by = "h")
  },
  left_filter_left = function(x) {
    left_join(filter(left_join(x, o(), by = "g"), v > 0L), o2(), by = "h")
  },
  filter_above = function(x) filter(left_join(x, o(), by = "g"), v > 0L),
  mutate_above = function(x) mutate(left_join(x, o(), by = "g"), u = v * 2L),
  select_above = function(x) select(left_join(x, o(), by = "g"), g, h, v),
  mutate_below = function(x) left_join(mutate(x, u = v * 2L), o(), by = "g"),
  right_side = function(x) left_join(o(), x, by = "g"),
  right = function(x) right_join(x, o(), by = "g"),
  full = function(x) full_join(x, o(), by = "g")
)
verbs <- list(
  rollup_none = function(x) {
    summarize_with_margins(x, s = sum(v, na.rm = TRUE),
                           .grouping = rollup(g, h), .sort = "none")
  },
  rollup_last = function(x) {
    summarize_with_margins(x, s = sum(v, na.rm = TRUE),
                           .grouping = rollup(g, h), .sort = "last")
  },
  set_none = function(x) {
    summarize_with_margins(x, s = sum(v, na.rm = TRUE),
                           .grouping = grouping_set(g, h), .sort = "none")
  },
  set_last = function(x) {
    summarize_with_margins(x, s = sum(v, na.rm = TRUE),
                           .grouping = grouping_set(g, h), .sort = "last")
  },
  expand_none = function(x) {
    expand_with_margins(x, .grouping = rollup(g, h), .sort = "none")
  },
  expand_last = function(x) {
    expand_with_margins(x, .grouping = rollup(g, h), .sort = "last")
  }
)

# The value of `code` and the number of statements sent while evaluating it.
count_statements <- function(code) {
  count <- 0L
  send <- DBI::dbSendQuery
  value <- testthat::with_mocked_bindings(
    code, .package = "DBI",
    dbSendQuery = function(...) {
      count <<- count + 1L
      send(...)
    }
  )
  list(value = value, count = count)
}
# Rows in a fixed order where the call asked for none, so a plan that returns
# the same rows in another order is not a difference.
canonical <- function(rows, verb) {
  rows <- as.data.frame(rows)
  if (endsWith(verb, "_none")) {
    rows <- rows[do.call(order, unname(as.list(rows))), , drop = FALSE]
    rownames(rows) <- NULL
  }
  rows
}

# Builds one `probe_groups` entry for a `(shape, word, verb)` query, sharing
# `build`, `collect`, and `sql_render` across its requested `outputs`.
query_group <- function(prefix, build, verb, outputs, word = NULL,
                        twin_word = NULL, also = character()) {
  force(prefix)
  force(build)
  force(verb)
  force(outputs)
  force(word)
  force(twin_word)
  force(also)
  need_render <- "render" %in% outputs
  setup <- function() {
    built <- count_statements(build(word))
    collected <- tryCatch(count_statements(collect(built$value)),
                          error = identity)
    rendered <- if (need_render || !inherits(collected, "error")) {
      tryCatch(as.character(dbplyr::sql_render(built$value)), error = identity)
    }
    list(built = built, collected = collected, rendered = rendered)
  }
  make_output <- function(output) {
    switch(
      output,
      sql = function(state) {
        if (inherits(state$collected, "error")) stop(state$collected)
        if (inherits(state$rendered, "error")) stop(state$rendered)
        state$rendered
      },
      render = function(state) {
        if (inherits(state$rendered, "error")) stop(state$rendered)
        state$rendered
      },
      rows = function(state) {
        if (inherits(state$collected, "error")) stop(state$collected)
        canonical(state$collected$value, verb)
      },
      compute = function(state) {
        canonical(collect(compute(state$built$value)), verb)
      },
      build = function(state) state$built$count,
      collect = function(state) {
        if (inherits(state$collected, "error")) stop(state$collected)
        state$collected$count
      },
      twin = function(state) {
        if (inherits(state$collected, "error")) stop(state$collected)
        twin <- count_statements(collect(build(twin_word)))
        rows <- canonical(state$collected$value, verb)
        twin_names <- c(stats::setNames(twin_word, word), also)
        renamed <- names(rows) %in% names(twin_names)
        names(rows)[renamed] <- twin_names[names(rows)[renamed]]
        boolean_count <- state$built$count + state$collected$count
        if (!isTRUE(all.equal(rows, canonical(twin$value, verb))) ||
              boolean_count != twin$count) {
          stop("differs from the Boolean-free twin", call. = FALSE)
        }
        TRUE
      }
    )
  }
  out_fns <- lapply(outputs, make_output)
  names(out_fns) <- paste(prefix, outputs, sep = "|")
  list(setup = setup, outputs = out_fns)
}

group_store <- new.env(parent = emptyenv())
group_store$groups <- list()
add_group <- function(group) {
  group_store$groups[[length(group_store$groups) + 1L]] <- group
}

# A group evaluates its arguments when it runs, after the loops have moved on,
# so it holds its own forced copies.
probe_for <- function(word, source, join, verb, outputs) {
  force(source)
  force(join)
  force(verb)
  build <- function(w) {
    verbs[[verb]](joins[[join]](sources[[source]](tbl(con, paste0("facts_",
                                                                  w)))))
  }
  query_group(paste(word, source, join, verb, sep = "|"), build, verb, outputs,
              word = word, twin_word = "word")
}

for (word in words) {
  for (source in names(sources)) {
    for (join in names(joins)) {
      for (verb in names(verbs)) {
        outputs <- c("sql", "rows", "compute", "build", "collect")
        if (word != "word") outputs <- c(outputs, "twin")
        if (join %in% c("right_side", "right", "full")) {
          outputs <- c(outputs, "render")
        }
        add_group(probe_for(word, source, join, verb, outputs))
      }
    }
  }
}

union_of <- function(name) {
  t <- tbl(con, name)
  union_all(t, t)
}
# An expansion naming the word, collected into a table so the summary reads it
# as the caller's own data. Materialize it once so `overwrite = TRUE` takes the
# same code path on every probe regardless of execution or worker order.
expanded <- function() {
  compute(
    # `g` and `h` are NSE column names evaluated by `expand_with_margins()`.
    # nolint next: object_usage_linter.
    expand_with_margins(union_of("facts_TRUE"), .grouping = rollup(g, h)),
    name = "expanded_TRUE", overwrite = TRUE, temporary = TRUE
  )
}
invisible(expanded())
extras <- list(
  plain_union_left_of_word = function() {
    left_join(union_of("facts_word"), tbl(con, "o_true"), by = "g")
  },
  plain_union_left_of_word_union = function() {
    left_join(union_of("facts_word"), union_of("o_true"), by = "g")
  },
  word_union_both_sides = function() {
    right <- select(union_of("facts_word"), g, z = word)
    left_join(union_of("facts_TRUE"), distinct(right, g, .keep_all = TRUE),
              by = "g")
  },
  raw_mutate_left = function() {
    raw <- tbl(con, sql("SELECT * FROM facts_raw"))
    left_join(mutate(raw, `TRUE` = flag), o(), by = "g")
  },
  raw_plain_left_of_word = function() {
    raw <- tbl(con, sql("SELECT * FROM facts_word"))
    left_join(raw, tbl(con, "o_true"), by = "g")
  },
  raw_left = function() {
    raw <- tbl(con, sql("SELECT * FROM facts_TRUE"))
    left_join(raw, o(), by = "g")
  },
  table_left = function() left_join(tbl(con, "facts_TRUE"), o(), by = "g"),
  mutate_word_above_join = function() {
    mutate(left_join(union_of("facts_word"), o(), by = "g"), `TRUE` = word)
  },
  rename_word_above_join = function() {
    rename(left_join(union_of("facts_word"), o(), by = "g"), `TRUE` = word)
  },
  mutate_word_below_join = function() {
    left_join(mutate(union_of("facts_word"), `TRUE` = word * 2L), o(),
              by = "g")
  },
  summarise_word_below_join = function() {
    counted <- summarise(group_by(union_of("facts_word"), g, h),
                         v = sum(v, na.rm = TRUE), `TRUE` = n(),
                         .groups = "drop")
    left_join(counted, o(), by = "g")
  },
  raw_mutate_word_below_join = function() {
    raw <- tbl(con, sql("SELECT * FROM facts_raw"))
    left_join(mutate(raw, `TRUE` = flag * 2L), o(), by = "g")
  },
  rename_word_below_join = function() {
    left_join(rename(union_of("facts_word"), `TRUE` = word), o(), by = "g")
  },
  filtered_table_left = function() {
    left_join(filter(tbl(con, "facts_TRUE"), v > 0L), o(), by = "g")
  },
  semi_then_left = function() {
    left_join(semi_join(union_of("facts_TRUE"), o(), by = "g"), o2(),
              by = "h")
  },
  expanded_left = function() {
    left_join(filter(expanded(), !is.na(v)), o(), by = "g")
  }
)
extra_probe <- function(input, verb, outputs) {
  force(input)
  force(verb)
  build <- function(w) verbs[[verb]](extras[[input]]())
  query_group(paste("extra", input, verb, sep = "|"), build, verb, outputs)
}
for (input in names(extras)) {
  for (verb in names(verbs)) {
    outputs <- c("sql", "rows", "build", "collect")
    # Shapes #1940 leaves failing: the word reaches the first only from the
    # right, where native fails too; the second reads a plain table.
    if (input %in% c("plain_union_left_of_word_union",
                     "filtered_table_left")) {
      outputs <- c(outputs, "render")
    }
    add_group(extra_probe(input, verb, outputs))
  }
}

# A layer dbplyr cannot fold into a join, between two joins over a
# Boolean-free union. Each shape takes the word it names, `word2` for its twin;
# in the last two the word reaches the inner join from its right input.
for (word in c("TRUE", "fAlSe", "word2")) {
  right <- data.frame(g = "a", x = 10L)
  names(right)[2L] <- word
  DBI::dbWriteTable(con, paste0("right_", word), right)
}
nested <- list(
  mutate_between_joins = function(w) {
    joined <- left_join(union_of("facts_word"), o(), by = "g")
    left_join(mutate(joined, !!w := word * 2L), o2(), by = "h")
  },
  mutate_between_semi = function(w) {
    joined <- semi_join(union_of("facts_word"), o(), by = "g")
    left_join(mutate(joined, !!w := word * 2L), o2(), by = "h")
  },
  summarise_between_joins = function(w) {
    joined <- left_join(union_of("facts_word"), o(), by = "g")
    counted <- summarise(group_by(joined, g, h), v = sum(v, na.rm = TRUE),
                         !!w := n(), .groups = "drop")
    left_join(counted, o2(), by = "h")
  },
  right_table_word_nested = function(w) {
    joined <- left_join(union_of("facts_word"), tbl(con, paste0("right_", w)),
                        by = "g")
    left_join(mutate(joined, u = v * 2L), o2(), by = "h")
  },
  right_union_word_nested = function(w) {
    joined <- left_join(union_of("facts_word"),
                        union_of(paste0("right_", w)), by = "g")
    left_join(mutate(joined, u = v * 2L), o2(), by = "h")
  }
)
# A group over `build`, a function of the word, whose twin is `word2`. `also`
# maps any further output name of the Boolean-word call to its twin's.
word2_probe <- function(prefix, build, word, verb, outputs,
                        also = character()) {
  query_group(prefix, build, verb, outputs, word = word, twin_word = "word2",
              also = also)
}
nested_probe <- function(input, word, verb, outputs) {
  force(input)
  force(verb)
  word2_probe(paste("nested", input, word, verb, sep = "|"),
              function(w) verbs[[verb]](nested[[input]](w)), word, verb,
              outputs)
}
for (input in names(nested)) {
  for (word in c("TRUE", "fAlSe")) {
    for (verb in names(verbs)) {
      outputs <- c("sql", "rows", "build", "collect", "twin")
      if (input == "right_union_word_nested") outputs <- c(outputs, "render")
      add_group(nested_probe(input, word, verb, outputs))
    }
  }
}

folded_sources <- list(
  union_all = function() union_of("facts_word"),
  collapse = function() collapse(tbl(con, "facts_word")),
  table = function() tbl(con, "facts_word")
)
folded_makers <- list(
  rename = function(x, w) rename(x, !!w := word),
  bare_mutate = function(x, w) mutate(x, !!w := word)
)
folded_shapes <- list(
  above_none = function(x, make, w) make(left_join(x, o(), by = "g"), w),
  above_join2 = function(x, make, w) {
    left_join(make(left_join(x, o(), by = "g"), w), o2(), by = "h")
  },
  above_mutate = function(x, make, w) {
    mutate(make(left_join(x, o(), by = "g"), w), u = v * 2L)
  },
  above_window = function(x, make, w) {
    made <- make(left_join(x, o(), by = "g"), w)
    ungroup(mutate(group_by(made, g), r = row_number()))
  },
  above_mutate_select = function(x, make, w) {
    made <- mutate(make(left_join(x, o(), by = "g"), w), u = v * 2L)
    select(made, -all_of("w"))
  },
  above_arrange = function(x, make, w) {
    arrange(make(left_join(x, o(), by = "g"), w), v)
  },
  semi_below_join2 = function(x, make, w) {
    left_join(semi_join(make(x, w), o(), by = "g"), o2(), by = "h")
  },
  inner_above_mutate = function(x, make, w) {
    mutate(make(inner_join(x, o(), by = "g"), w), u = v * 2L)
  },
  below_left_mutate = function(x, make, w) {
    mutate(left_join(make(x, w), o(), by = "g"), u = v * 2L)
  },
  above_mutate_join2 = function(x, make, w) {
    made <- make(left_join(x, o(), by = "g"), w)
    left_join(mutate(made, u = v * 2L), o2(), by = "h")
  }
)
folded_probe <- function(source, maker, shape, word, verb, outputs) {
  force(source)
  force(maker)
  force(shape)
  force(verb)
  build <- function(w) {
    verbs[[verb]](folded_shapes[[shape]](folded_sources[[source]](),
                                         folded_makers[[maker]], w))
  }
  word2_probe(paste("folded", source, maker, shape, word, verb, sep = "|"),
              build, word, verb, outputs)
}
for (source in names(folded_sources)) {
  for (maker in names(folded_makers)) {
    for (shape in names(folded_shapes)) {
      for (word in c("TRUE", "fAlSe")) {
        for (verb in names(verbs)) {
          outputs <- c("sql", "rows", "compute", "build", "collect", "twin")
          if (shape == "above_mutate_select" ||
                (shape == "above_arrange" && source == "table")) {
            outputs <- c(outputs, "render")
          }
          add_group(folded_probe(source, maker, shape, word, verb, outputs))
        }
      }
    }
  }
}

right_folded_lefts <- list(
  union_all = function() union_of("facts_word"),
  table = function() tbl(con, "facts_word")
)
right_folded_rights <- list(
  table = function(t) t,
  union_all = function(t) union_all(t, t),
  collapse = function(t) collapse(t)
)
right_folded_makers <- list(
  rename = function(x, from, w) rename(x, !!w := !!rlang::sym(from)),
  bare_mutate = function(x, from, w) mutate(x, !!w := !!rlang::sym(from))
)
right_folded_shapes <- list(
  above_none = function(x, right, make, w) {
    make(left_join(x, right(o()), by = "g"), "w", w)
  },
  above_mutate = function(x, right, make, w) {
    mutate(make(left_join(x, right(o()), by = "g"), "w", w), u = v * 2L)
  },
  above_join2 = function(x, right, make, w) {
    made <- make(left_join(x, right(o()), by = "g"), "w", w)
    left_join(made, o2(), by = "h")
  },
  inner_above_mutate = function(x, right, make, w) {
    mutate(make(inner_join(x, right(o()), by = "g"), "w", w), u = v * 2L)
  },
  chain_above_mutate = function(x, right, make, w) {
    chained <- left_join(left_join(x, o(), by = "g"), right(o2()), by = "h")
    mutate(make(chained, "z", w), u = v * 2L)
  }
)
right_folded_probe <- function(left, right, maker, shape, word, verb,
                               outputs) {
  force(left)
  force(right)
  force(maker)
  force(shape)
  force(verb)
  build <- function(w) {
    verbs[[verb]](right_folded_shapes[[shape]](
      right_folded_lefts[[left]](), right_folded_rights[[right]],
      right_folded_makers[[maker]], w
    ))
  }
  word2_probe(paste("right_folded", left, right, maker, shape, word, verb,
                    sep = "|"),
              build, word, verb, outputs)
}
for (left in names(right_folded_lefts)) {
  for (right in names(right_folded_rights)) {
    for (maker in names(right_folded_makers)) {
      for (shape in names(right_folded_shapes)) {
        for (word in c("TRUE", "fAlSe")) {
          for (verb in names(verbs)) {
            outputs <- c("sql", "rows", "compute", "build", "collect", "twin")
            add_group(right_folded_probe(left, right, maker, shape, word, verb,
                                         outputs))
          }
        }
      }
    }
  }
}

# One Boolean word on each side of a join: the left word is the source's own
# (`source`), or one a `rename()` folded into the join's select list makes
# from `word` (`folded`); the right word comes from a table joined as itself
# or as a union, collapse or filter of itself. `chain` takes the right word
# from the second join of a folded chain. `cross` and `left_keep` take every
# column of a right input with more than one, which dbplyr writes as that
# input's star; `cross_named` takes the word alone, which it names. Where it
# names the word of a right input that is not a bare table, native fails, and
# the shape also records `render`.
for (word in c("TRUE", "fAlSe")) {
  DBI::dbWriteTable(con, paste0("both_", word),
                    stats::setNames(data.frame("a", 1L, 10L),
                                    c("g", "k", word)))
  DBI::dbWriteTable(con, paste0("bothh_", word),
                    stats::setNames(data.frame("x", 1L, 10L),
                                    c("h", "k", word)))
  DBI::dbWriteTable(con, paste0("bothk_", word),
                    stats::setNames(data.frame("a", 1L, 10L),
                                    c("g2", "k", word)))
  DBI::dbWriteTable(con, paste0("bothc_", word),
                    stats::setNames(data.frame(1L, 10L), c("k", word)))
}
both_rights <- list(
  table = function(t) t,
  union_all = function(t) union_all(t, t),
  collapse = function(t) collapse(t),
  filter = function(t) filter(t, k > 0L)
)
both_joins <- list(
  left = function(x, right, rw) {
    left_join(x, right(tbl(con, paste0("both_", rw))), by = "g")
  },
  inner = function(x, right, rw) {
    inner_join(x, right(tbl(con, paste0("both_", rw))), by = "g")
  },
  left_keep = function(x, right, rw) {
    left_join(x, right(tbl(con, paste0("bothk_", rw))),
              by = join_by(g == g2), keep = TRUE)
  },
  cross = function(x, right, rw) {
    cross_join(x, right(tbl(con, paste0("bothc_", rw))))
  },
  cross_named = function(x, right, rw) {
    named <- function(t) select(t, all_of(rw))
    table <- tbl(con, paste0("bothc_", rw))
    # `filter()` reads `k`, so it runs before the selection drops it.
    cross_join(x, if (identical(right, both_rights$filter)) {
      named(right(table))
    } else {
      right(named(table))
    })
  },
  chain = function(x, right, rw) {
    left_join(left_join(x, o(), by = "g"),
              right(tbl(con, paste0("bothh_", rw))), by = "h")
  }
)
both_above <- list(
  none = function(x) x,
  mutate = function(x) mutate(x, u = v * 2L)
)
both_build <- function(left, lw, right, join, above) {
  rw <- setdiff(c("TRUE", "fAlSe"), lw)
  source <- if (left == "source") paste0("facts_", lw) else "facts_word"
  joined <- both_joins[[join]](union_of(source), both_rights[[right]], rw)
  if (left == "folded") joined <- rename(joined, !!lw := "word")
  both_above[[above]](joined)
}
both_probe <- function(left, right, join, above, word, verb, outputs) {
  force(left)
  force(right)
  force(join)
  force(above)
  force(verb)
  build <- function(w) verbs[[verb]](both_build(left, w, right, join, above))
  word2_probe(paste("both", left, right, join, above, word, verb, sep = "|"),
              build, word, verb, outputs)
}
for (left in c("source", "folded")) {
  for (right in names(both_rights)) {
    for (join in names(both_joins)) {
      for (above in names(both_above)) {
        for (word in c("TRUE", "fAlSe")) {
          for (verb in names(verbs)) {
            outputs <- c("sql", "rows", "build", "collect")
            if (right != "table" && !join %in% c("cross", "left_keep")) {
              outputs <- c(outputs, "render")
            }
            add_group(both_probe(left, right, join, above, word, verb, outputs))
          }
        }
      }
    }
  }
}

# A `rename()` or bare `mutate()` folded into a join's select list makes the
# word from a bare right table's column that is itself the other Boolean word,
# with a layer above the join. The twin makes `word2` from `word3`.
DBI::dbWriteTable(con, "right_word3", data.frame(g = "a", word3 = 10L))
renamed_from <- c(`TRUE` = "fAlSe", fAlSe = "TRUE", word2 = "word3")
renamed_shapes <- list(
  left_mutate = function(from, w) {
    joined <- left_join(union_of("facts_word"),
                        tbl(con, paste0("right_", from)), by = "g")
    mutate(rename(joined, !!w := !!rlang::sym(from)), u = v * 2L)
  },
  inner_mutate = function(from, w) {
    joined <- inner_join(union_of("facts_word"),
                         tbl(con, paste0("right_", from)), by = "g")
    mutate(rename(joined, !!w := !!rlang::sym(from)), u = v * 2L)
  },
  left_window = function(from, w) {
    joined <- left_join(union_of("facts_word"),
                        tbl(con, paste0("right_", from)), by = "g")
    made <- rename(joined, !!w := !!rlang::sym(from))
    ungroup(mutate(group_by(made, g), r = row_number()))
  },
  bare_mutate = function(from, w) {
    joined <- left_join(union_of("facts_word"),
                        tbl(con, paste0("right_", from)), by = "g")
    mutate(mutate(joined, !!w := !!rlang::sym(from)), u = v * 2L)
  }
)
renamed_probe <- function(shape, word, verb, outputs) {
  force(shape)
  force(verb)
  build <- function(w) {
    verbs[[verb]](renamed_shapes[[shape]](renamed_from[[w]], w))
  }
  # A bare `mutate()` keeps the column the word is made from.
  word2_probe(paste("renamed", shape, word, verb, sep = "|"),
              build, word, verb, outputs,
              also = stats::setNames("word3", renamed_from[[word]]))
}
for (shape in names(renamed_shapes)) {
  for (word in c("TRUE", "fAlSe")) {
    for (verb in names(verbs)) {
      outputs <- c("sql", "rows", "compute", "build", "collect", "twin")
      add_group(renamed_probe(shape, word, verb, outputs))
    }
  }
}

# A plain table carrying the word, or a set operation or collapse of it
# (#1948, #1951, #1958). `t` is the table, and every shape is a function of
# it; the twin is the same shape over `facts_word2`. `render` is recorded for
# every shape.
DBI::dbWriteTable(con, "pk", data.frame(k = 1:2))
DBI::dbWriteTable(con, "facts_word2",
                  stats::setNames(facts, c("g", "h", "v", "word2")))
plain_sources <- list(
  table = function(t) t,
  filter = function(t) filter(t, v > 0L),
  union_all = function(t) union_all(t, t),
  union = function(t) union(t, t),
  collapse = function(t) collapse(t),
  left = function(t) left_join(t, o(), by = "g")
)
plain_shapes <- list(
  filter_left = function(t) left_join(filter(t, v > 0L), o(), by = "g"),
  filter_inner = function(t) inner_join(filter(t, v > 0L), o(), by = "g"),
  filter_semi = function(t) semi_join(filter(t, v > 0L), o(), by = "g"),
  table_left = function(t) left_join(t, o(), by = "g"),
  left_mutate = function(t) mutate(left_join(t, o(), by = "g"), u = v * 2L),
  left_mutate_left = function(t) {
    left_join(mutate(left_join(t, o(), by = "g"), u = v * 2L), o2(), by = "h")
  },
  filter_left_left = function(t) {
    left_join(left_join(filter(t, v > 0L), o(), by = "g"), o2(), by = "h")
  },
  left_mutate_mutate = function(t) {
    mutate(mutate(left_join(t, o(), by = "g"), u = v * 2L), u2 = u + 1L)
  },
  table_cross = function(t) cross_join(t, select(o(), w))
)
stacked <- list(
  bare = function(x) x,
  filter = function(x) filter(x, v > 0L),
  mutate = function(x) mutate(x, u = v * 2L),
  window = function(x) ungroup(mutate(group_by(x, g), r = row_number())),
  arrange = function(x) arrange(x, v),
  head = function(x) head(x, 2L),
  mutate_mutate = function(x) mutate(mutate(x, u = v * 2L), u2 = u + 1L),
  filter_mutate = function(x) filter(mutate(x, u = v * 2L), u > 2L),
  window_mutate = function(x) {
    mutate(ungroup(mutate(group_by(x, g), r = row_number())), u = v * 2L)
  },
  filter_mutate_arrange = function(x) {
    filter(mutate(arrange(x, v), u = v * 2L), u > 2L)
  }
)
for (source in c("table", "union_all", "collapse")) {
  for (layer in names(stacked)) {
    local({
      source <- source
      layer <- layer
      plain_shapes[[paste("stacked", source, layer, sep = "_")]] <<-
        function(t) stacked[[layer]](plain_sources[[source]](t))
    })
  }
}
cross_rights <- plain_sources[c("table", "union_all", "union", "collapse",
                                "filter")]
cross_above <- list(
  none = function(x) x,
  mutate = function(x) mutate(x, u = v * 2L),
  left = function(x) left_join(x, o2(), by = "h")
)
for (right in names(cross_rights)) {
  for (above in names(cross_above)) {
    local({
      right <- right
      above <- above
      plain_shapes[[paste("cross", right, above, sep = "_")]] <<- function(t) {
        joined <- cross_join(tbl(con, "pk"), cross_rights[[right]](t))
        cross_above[[above]](joined)
      }
    })
  }
}
windowed <- list(
  distinct = function(x) distinct(x, g, .keep_all = TRUE),
  slice_max = function(x) slice_max(x, v, n = 2),
  window_filter = function(x) {
    ungroup(filter(group_by(x, g), v == max(v, na.rm = TRUE)))
  }
)
windowed_sources <- plain_sources[c("table", "filter", "union_all",
                                    "collapse", "left")]
for (w in names(windowed)) {
  for (source in names(windowed_sources)) {
    for (place in c("bare", "join_left")) {
      local({
        w <- w
        source <- source
        place <- place
        plain_shapes[[paste("windowed", w, source, place, sep = "_")]] <<-
          function(t) {
            x <- windowed[[w]](windowed_sources[[source]](t))
            if (place == "join_left") x <- left_join(x, o2(), by = "h")
            x
          }
      })
    }
  }
}
# A filtered, computed expansion on a join's left (#1948). Each word's
# expansion is computed once, here, so a probe counts only its own call.
for (word in c("TRUE", "fAlSe", "word2")) {
  compute(
    expand_with_margins(tbl(con, paste0("facts_", word)),
                        .grouping = rollup(g, h)),
    name = paste0("plain_expanded_", word), temporary = TRUE
  )
}
# `v` is an NSE column name evaluated by dplyr verbs.
# nolint start: object_usage_linter.
plain_shapes$expanded_left <- function(t) {
  expanded <- tbl(con, paste0("plain_expanded_", dbplyr::op_vars(t)[[4L]]))
  left_join(filter(expanded, !is.na(v)), o(), by = "g")
}
plain_shapes$head_relocate <- function(t) head(relocate(t, v), 2L)
plain_shapes$arrange_relocate <- function(t) arrange(relocate(t, v), v)
# nolint end
plain_probe <- function(shape, word, verb, outputs) {
  force(shape)
  force(verb)
  build <- function(w) {
    verbs[[verb]](plain_shapes[[shape]](tbl(con, paste0("facts_", w))))
  }
  word2_probe(paste("plain", shape, word, verb, sep = "|"),
              build, word, verb, outputs)
}
for (shape in names(plain_shapes)) {
  for (word in c("TRUE", "fAlSe")) {
    for (verb in names(verbs)) {
      outputs <- c("sql", "render", "rows", "compute", "build", "collect",
                   "twin")
      add_group(plain_probe(shape, word, verb, outputs))
    }
  }
}

# A source carrying two Boolean words under a select layer dbplyr writes by
# name, which drops or renames the second word (#1958). The twin carries
# `word2` and `word3`.
for (word in names(renamed_from)) {
  data <- facts
  names(data)[4L] <- word
  data[[renamed_from[[word]]]] <- 7:9
  DBI::dbWriteTable(con, paste0("facts2_", word), data)
}
two_word_shapes <- list(
  distinct_drop = function(x, second) {
    select(distinct(x, g, .keep_all = TRUE), -all_of(second))
  },
  distinct_rename = function(x, second) {
    rename(distinct(x, g, .keep_all = TRUE), other = all_of(second))
  },
  slice_drop = function(x, second) {
    select(slice_max(x, v, n = 2), -all_of(second))
  }
)
two_word_sources <- list(
  union_all = function(t) union_all(t, t),
  collapse = function(t) collapse(t),
  left = function(t) left_join(t, o(), by = "g")
)
two_word_probe <- function(shape, source, word, verb, outputs) {
  force(shape)
  force(source)
  force(verb)
  build <- function(w) {
    x <- two_word_sources[[source]](tbl(con, paste0("facts2_", w)))
    verbs[[verb]](two_word_shapes[[shape]](x, renamed_from[[w]]))
  }
  word2_probe(paste("two_word", shape, source, word, verb, sep = "|"),
              build, word, verb, outputs)
}
for (shape in names(two_word_shapes)) {
  for (source in names(two_word_sources)) {
    for (word in c("TRUE", "fAlSe")) {
      for (verb in names(verbs)) {
        outputs <- c("sql", "render", "rows", "compute", "build", "collect",
                     "twin")
        add_group(two_word_probe(shape, source, word, verb, outputs))
      }
    }
  }
}

# Bare-table right and full joins with layers above (#2011). `none` is the
# control directly under the verb, which stays unbound.
rf_verbs <- c(
  verbs,
  list(
    share_none = function(x) {
      summarize_with_margins(
        x, s = sum(v, na.rm = TRUE), p = share_of_total(s),
        .grouping = rollup(g, h), .sort = "none", .check_share_source = FALSE
      )
    },
    share_last = function(x) {
      summarize_with_margins(
        x, s = sum(v, na.rm = TRUE), p = share_of_total(s),
        .grouping = rollup(g, h), .sort = "last", .check_share_source = FALSE
      )
    }
  )
)
rf_joins <- list(right = right_join, full = full_join)
rf_aboves <- list(
  none = function(x) x,
  mutate = function(x) mutate(x, u = v * 2L),
  filter = function(x) filter(x, v > 0L),
  left = function(x) left_join(x, o2(), by = "h"),
  semi = function(x) semi_join(x, o2(), by = "h"),
  mutate_left = function(x) left_join(mutate(x, u = v * 2L), o2(), by = "h")
)
rf_inputs <- list(
  left_word = function(join, w) {
    join(tbl(con, paste0("facts_", w)), o(), by = "g")
  },
  filtered_right = function(join, w) {
    join(tbl(con, paste0("facts_", w)), filter(o(), w > 0L), by = "g")
  },
  right_word = function(join, w) {
    join(tbl(con, "facts_word"), tbl(con, paste0("right_", w)), by = "g")
  },
  both_words = function(join, w) {
    join(tbl(con, paste0("facts_", w)),
         tbl(con, paste0("right_", renamed_from[[w]])), by = "g")
  }
)
rf_probe <- function(join_name, input_name, above_name, word, verb, outputs) {
  force(join_name)
  force(input_name)
  force(above_name)
  force(verb)
  build <- function(w) {
    x <- rf_inputs[[input_name]](rf_joins[[join_name]], w)
    rf_verbs[[verb]](rf_aboves[[above_name]](x))
  }
  also <- if (input_name == "both_words") {
    stats::setNames("word3", renamed_from[[word]])
  } else {
    character()
  }
  word2_probe(
    paste("rf_bare", join_name, input_name, above_name, word, verb, sep = "|"),
    build, word, verb, outputs, also = also
  )
}
for (join_name in names(rf_joins)) {
  for (input_name in names(rf_inputs)) {
    aboves <- if (input_name == "left_word") {
      names(rf_aboves)
    } else {
      c("none", "mutate", "left")
    }
    for (above_name in aboves) {
      for (word in c("TRUE", "fAlSe")) {
        for (verb in names(rf_verbs)) {
          outputs <- c("sql", "render", "rows", "compute", "build", "collect",
                       "twin")
          add_group(rf_probe(join_name, input_name, above_name, word, verb,
                             outputs))
        }
      }
    }
  }
}

count_warnings <- function(code) {
  count <- 0L
  withr::with_envvar(c(TESTTHAT = ""), withCallingHandlers(
    code,
    warning = function(cnd) {
      count <<- count + 1L
      invokeRestart("muffleWarning")
    }
  ))
  count
}
warned_probe <- function(word, verb) {
  force(word)
  force(verb)
  function() {
    count_warnings(verbs[[verb]](
      # `v` is an NSE column name evaluated by `mutate()`.
      # nolint next: object_usage_linter.
      mutate(tbl(con, paste0("facts_", word)), r = cumsum(v))
    ))
  }
}
probes <- list()
for (word in c("TRUE", "fAlSe", "word")) {
  for (verb in names(verbs)) {
    probes[[paste("warned", word, verb, sep = "|")]] <- warned_probe(word, verb)
  }
}
probe_groups <- group_store$groups
