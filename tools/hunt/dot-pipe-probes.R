# Probes for `regression-sweep.R`: a nested data-mask verb on the right of a
# magrittr data pipe that writes `.` as an argument of its own, so magrittr
# inserts nothing and R matches the verb's input among the written arguments
# (#1989). Each `unpiped` probe writes the same input without a pipe, the
# reference the piped probe is read against.
suppressMessages({
  library(dplyr)
  library(magrittr)
})

d <- tibble(g = c("a", "a", "b"), h = c("p", "q", "p"), v = c(1, 2, 4))
nested_g <- tibble(g = c("x", "y", "z"), aa = c(1L, 1L, 2L))

margins <- function(..., .grouping = rollup(g), .data = d) {
  as.data.frame(summarize_with_margins(.data, ..., .grouping = .grouping))
}

input <- quote(nested_g[seq_len(1L + grouping_bit(g)), ])
pipes <- c("%>%", "%!>%", "%T>%")

# `IN` in a shape is replaced by `input`, and `P` by each pipe.
substitute_shape <- function(shape, pipe, input) {
  do.call(substitute, list(shape, list(IN = input, P = as.name(pipe))))
}

piped <- list(
  input_first = quote(nrow(P(nested_g, dplyr::filter(IN, .preserve = .)))),
  input_named = quote(nrow(P(
    nested_g, dplyr::filter(.preserve = ., .data = IN)
  ))),
  input_partial = quote(nrow(P(
    nested_g, dplyr::filter(.d = IN, .preserve = .)
  ))),
  input_bare = quote(nrow(P(nested_g, filter(IN, .preserve = .)))),
  slice = quote(nrow(P(
    nested_g, dplyr::slice(IN, dplyr::n(), .preserve = .)
  ))),
  dot_input = quote(nrow(P(
    nested_g, dplyr::filter(.[seq_len(1L + grouping_bit(g)), ], .preserve = .)
  ))),
  selection_owned = quote(nrow(P(nested_g, dplyr::filter(
    IN, dplyr::if_any(dplyr::everything(), ~ .x == "x"), .preserve = .
  )))),
  n_input = quote(nrow(P(
    nested_g, dplyr::filter(nested_g[seq_len(dplyr::n()), ], .preserve = .)
  ))),
  pick_input = quote(nrow(P(nested_g, dplyr::filter(
    nested_g[seq_len(nrow(dplyr::pick(v))), ], .preserve = .
  )))),
  across_input = quote(nrow(P(nested_g, dplyr::filter(
    nested_g[seq_len(ncol(dplyr::across(v))), ], .preserve = .
  )))),
  if_any_input = quote(nrow(P(nested_g, dplyr::filter(
    nested_g[seq_len(sum(dplyr::if_any(v, ~ .x > 1)) + 1L), ], .preserve = .
  )))),
  cur_group_id = quote(nrow(P(nested_g, dplyr::filter(
    nested_g[seq_len(dplyr::cur_group_id()), ], .preserve = .
  )))),
  cur_group = quote(nrow(P(nested_g, dplyr::filter(
    nested_g[seq_len(nrow(cur_group())), ], .preserve = .
  )))),
  cur_group_rows = quote(nrow(P(nested_g, dplyr::filter(
    nested_g[seq_len(length(cur_group_rows())), ], .preserve = .
  )))),
  whole_input = quote(nrow(P(nested_g, dplyr::filter(nested_g, .preserve = .)))),
  pick_owned = quote(nrow(P(nested_g, dplyr::filter(
    nested_g, aa < max(dplyr::pick(aa)$aa), .preserve = .
  )))),
  nested_dot = quote(nrow(P(nested_g, dplyr::filter(
    aa == 1L, .preserve = identical(., nested_g)
  )))),
  owned_helper = quote(nrow(P(
    nested_g, dplyr::filter(., aa > grouping_bit(g))
  ))),
  owned_helper_named = quote(nrow(P(
    nested_g, dplyr::filter(.data = ., aa > grouping_bit(g))
  )))
)

probes <- list()
for (pipe in pipes) {
  for (name in names(piped)) {
    local({
      shape <- substitute_shape(piped[[name]], pipe, input)
      probes[[paste(name, pipe)]] <<- function() margins(n = !!shape)
    })
  }
}

unpiped <- list(
  input_first = quote(nrow(dplyr::filter(IN, .preserve = FALSE))),
  slice = quote(nrow(dplyr::slice(IN, dplyr::n(), .preserve = FALSE))),
  pick_owned = quote(nrow(dplyr::filter(
    nested_g, aa < max(dplyr::pick(aa)$aa), .preserve = FALSE
  ))),
  cur_group_id = quote(nrow(dplyr::filter(
    nested_g[seq_len(dplyr::cur_group_id()), ], .preserve = FALSE
  )))
)
for (name in names(unpiped)) {
  local({
    shape <- substitute_shape(unpiped[[name]], "%>%", input)
    probes[[paste(name, "unpiped")]] <<- function() margins(n = !!shape)
  })
}

# `grouping_id()` in the written input, under a Grouping set it can name.
id_input <- quote(nested_g[seq_len(1L + grouping_id(g, h)), ])
for (pipe in c(pipes, "unpiped")) {
  local({
    shape <- if (identical(pipe, "unpiped")) {
      substitute_shape(
        quote(nrow(dplyr::filter(IN, .preserve = FALSE))), "%>%", id_input
      )
    } else {
      substitute_shape(piped$input_first, pipe, id_input)
    }
    probes[[paste("grouping_id", pipe)]] <<- function() {
      margins(n = !!shape, .grouping = rollup(g, h))
    }
  })
}

# The assignment pipe, which needs a binding to assign back to.
assigned <- list(
  input_first = quote({
    x <- nested_g
    x %<>% dplyr::filter(IN, .preserve = .)
    nrow(x)
  }),
  whole_input = quote({
    x <- nested_g
    x %<>% dplyr::filter(nested_g, .preserve = .)
    nrow(x)
  }),
  pick_owned = quote({
    x <- nested_g
    x %<>% dplyr::filter(nested_g, aa < max(dplyr::pick(aa)$aa), .preserve = .)
    nrow(x)
  }),
  owned_helper = quote({
    x <- nested_g
    x %<>% dplyr::filter(., aa > grouping_bit(g))
    nrow(x)
  })
)
for (name in names(assigned)) {
  local({
    shape <- substitute_shape(assigned[[name]], "%>%", input)
    probes[[paste(name, "%<>%")]] <<- function() margins(n = !!shape)
  })
}

# A dot-pipe verb inside a longer chain, alone and after another verb.
chains <- list(
  chain = quote(nested_g %>% dplyr::filter(IN, .preserve = .) %>% nrow()),
  chain_after_verb = quote(
    nested_g %>%
      dplyr::mutate(k = 1L) %>%
      dplyr::filter(IN, .preserve = .) %>%
      nrow()
  ),
  chain_eager = quote(
    nested_g %!>% dplyr::filter(IN, .preserve = .) %!>% nrow()
  )
)
for (name in names(chains)) {
  local({
    shape <- substitute_shape(chains[[name]], "%>%", input)
    probes[[name]] <<- function() margins(n = !!shape)
  })
}

# An earlier summary's name read in the written input, and a share of it.
probes$earlier_name <- function() {
  margins(k = 1L + grouping_bit(g), n = nrow(
    nested_g %>% dplyr::filter(nested_g[seq_len(k), ], .preserve = .)
  ))
}
probes$share_of_piped <- function() {
  margins(n = nrow(
    nested_g %>% dplyr::filter(nested_g[seq_len(1L + grouping_bit(g)), ],
                               .preserve = .)
  ), p = share_of_total(n))
}

# A base data frame as the summary's input.
probes$data_frame_input <- function() {
  shape <- substitute_shape(piped$input_first, "%>%", input)
  margins(n = !!shape, .data = as.data.frame(d))
}

# A parenthesized right-hand side, which magrittr applies rather than inserts
# into; ADR 0019 places it apart from the rule above.
probes$parenthesized_rhs <- function() {
  shape <- substitute_shape(
    quote(nrow(nested_g %>% (dplyr::filter(IN, .preserve = .)))), "%>%", input
  )
  margins(n = !!shape)
}

# The same shapes on dtplyr, and on arrow, which receives the nested call
# unshielded.
probes$dtplyr_input <- function() {
  shape <- substitute_shape(piped$input_first, "%>%", input)
  margins(n = !!shape, .data = dtplyr::lazy_dt(d)) |> as.data.frame()
}
probes$dtplyr_pick_input <- function() {
  shape <- substitute_shape(piped$pick_input, "%>%", input)
  margins(n = !!shape, .data = dtplyr::lazy_dt(d)) |> as.data.frame()
}
probes$arrow_input <- function() {
  shape <- substitute_shape(piped$input_first, "%>%", input)
  margins(n = !!shape, .data = arrow::arrow_table(d))
}
probes$dtplyr_whole_input <- function() {
  shape <- substitute_shape(piped$whole_input, "%>%", input)
  margins(n = !!shape, .data = dtplyr::lazy_dt(d)) |> as.data.frame()
}

# The assignment pipe at the head of a chain, which magrittr assigns the whole
# chain's value to: a later verb that writes `.`, after one or more steps, and
# an inserted chain.
assigned_chains <- list(
  dot_after_verb = quote({
    x <- nested_g
    x %<>% dplyr::mutate(k = 1L) %>% dplyr::filter(IN, .preserve = .)
    nrow(x)
  }),
  dot_after_two_verbs = quote({
    x <- nested_g
    x %<>%
      dplyr::mutate(k = 1L) %>%
      dplyr::mutate(j = 2L) %>%
      dplyr::filter(IN, .preserve = .)
    nrow(x)
  }),
  dot_after_head = quote({
    x <- nested_g
    x %<>% dplyr::mutate(k = 1L) %>% head(3) %>% dplyr::filter(IN, .preserve = .)
    nrow(x)
  }),
  dot_after_pick = quote({
    x <- nested_g
    x %<>%
      dplyr::filter(aa < max(dplyr::pick(aa)$aa)) %>%
      dplyr::filter(IN, .preserve = .)
    nrow(x)
  }),
  pick_before_dot = quote({
    x <- nested_g
    x %<>%
      dplyr::mutate(k = nrow(dplyr::pick(aa))) %>%
      dplyr::filter(., .preserve = .)
    sum(x$k)
  }),
  inserted_after_verb = quote({
    x <- nested_g
    x %<>% dplyr::mutate(k = 1L) %>% dplyr::filter(aa == 1L)
    nrow(x)
  })
)
for (name in names(assigned_chains)) {
  local({
    shape <- substitute_shape(assigned_chains[[name]], "%>%", input)
    probes[[paste(name, "%<>% chain")]] <<- function() margins(n = !!shape)
  })
}
probes$dtplyr_assigned_chain <- function() {
  shape <- substitute_shape(assigned_chains$dot_after_verb, "%>%", input)
  margins(n = !!shape, .data = dtplyr::lazy_dt(d)) |> as.data.frame()
}

# A dot-pipe verb first, in the middle, or last in a chain beside a recognized
# verb, a plain function, or a plain function reading the summary's `pick()`,
# under each lead pipe and each of the four pipes into the dot-pipe verb, or
# out of it where it is first, on a data frame and on dtplyr. Each returns the
# whole value or the whole assigned `x`. In the dot-pipe verb's place, a
# `written` probe writes `.` but reads no Grouping helper, and a `twin` probe
# does neither. `chain_cells` keeps each probe's shape before `IN` is replaced,
# for a reader comparing the probe with magrittr's own value.
neighbours <- list(
  mutate = quote(dplyr::mutate(z = 1L)),
  filter = quote(dplyr::filter(g == "y")),
  nrow = quote(nrow()),
  rev = quote(rev()),
  pick = quote(head(nrow(dplyr::pick(v))))
)
placed <- list(
  dot = quote(dplyr::filter(IN, .preserve = .)),
  written = quote(dplyr::filter(nested_g, .preserve = .)),
  twin = quote(dplyr::filter(aa < 2L))
)
chain_of <- function(lead, steps, pipes) {
  lhs <- if (identical(lead, "%<>%")) quote(x) else quote(nested_g)
  out <- call(lead, lhs, steps[[1L]])
  for (i in seq_along(pipes)) out <- call(pipes[[i]], out, steps[[i + 1L]])
  if (identical(lead, "%<>%")) {
    return(bquote({
      x <- nested_g
      .(out)
      list(x)
    }))
  }
  call("list", out)
}
chain_cells <- list()
for (lead in c("%<>%", pipes)) {
  for (position in c("first", "middle", "last")) {
    for (neighbour in names(neighbours)) {
      for (pipe in c(pipes, "%<>%")) {
        for (kind in names(placed)) {
          for (dt in c(FALSE, TRUE)) {
            local({
              nb <- neighbours[[neighbour]]
              cell <- switch(position,
                first = chain_of(lead, list(placed[[kind]], nb), pipe),
                middle = chain_of(
                  lead, list(nb, placed[[kind]], nb), c(pipe, "%>%")
                ),
                last = chain_of(lead, list(nb, placed[[kind]]), pipe)
              )
              shape <- substitute_shape(cell, "%>%", input)
              name <- paste(position, neighbour, lead, pipe, kind)
              if (dt) {
                name <- paste("dtplyr", name)
                probes[[name]] <<- function() {
                  margins(n = !!shape, .data = dtplyr::lazy_dt(d)) |>
                    as.data.frame()
                }
              } else {
                probes[[name]] <<- function() margins(n = !!shape)
              }
              chain_cells[[name]] <<- cell
            })
          }
        }
      }
    }
  }
}

# The assignment pipe leading a chain that ends in a plain function, and
# #2035's chain, which writes no `.`.
probes$`dot_then_nrow %<>% chain` <- function() {
  shape <- substitute_shape(quote({
    x <- nested_g
    x %<>% dplyr::filter(IN, .preserve = .) %>% nrow()
    x
  }), "%>%", input)
  margins(n = !!shape)
}
probes$`inserted_then_filter %<>% chain` <- function() {
  margins(n = list({
    x <- nested_g
    x %<>% dplyr::mutate(k = 1L) %>% dplyr::filter(aa == 1L)
    x
  }))
}

# A dot-pipe verb whose input reads `pick()`, leading a chain on dtplyr.
probes$dtplyr_pick_chain <- function() {
  shape <- substitute_shape(
    quote(nested_g %>% dplyr::filter(
      nested_g[seq_len(nrow(dplyr::pick(v))), ], .preserve = .
    ) %>% nrow()),
    "%>%", input
  )
  margins(n = !!shape, .data = dtplyr::lazy_dt(d)) |> as.data.frame()
}

# A later plain step reading the summary's `pick()` after a dot-pipe verb:
# the assignment pipe leading the chain, with and without a Grouping helper or
# a `pick()` of the verb's own, and the same chains led by `%>%`.
pick_tails <- list(
  helper = quote({
    x <- nested_g
    x %<>%
      dplyr::filter(IN, .preserve = .) %>%
      nrow() %>%
      magrittr::add(nrow(dplyr::pick(v)))
    x
  }),
  whole = quote({
    x <- nested_g
    x %<>%
      dplyr::filter(nested_g, .preserve = .) %>%
      nrow() %>%
      magrittr::add(nrow(dplyr::pick(v)))
    x
  }),
  owned_pick = quote({
    x <- nested_g
    x %<>%
      dplyr::filter(IN, aa < max(dplyr::pick(aa)$aa), .preserve = .) %>%
      nrow() %>%
      magrittr::add(nrow(dplyr::pick(v)))
    x
  }),
  led_helper = quote(
    nested_g %>%
      dplyr::filter(IN, .preserve = .) %>%
      nrow() %>%
      magrittr::add(nrow(dplyr::pick(v)))
  ),
  led_whole = quote(
    nested_g %>%
      dplyr::filter(nested_g, .preserve = .) %>%
      nrow() %>%
      magrittr::add(nrow(dplyr::pick(v)))
  ),
  led_owned_pick = quote(
    nested_g %>%
      dplyr::filter(IN, aa < max(dplyr::pick(aa)$aa), .preserve = .) %>%
      nrow() %>%
      magrittr::add(nrow(dplyr::pick(v)))
  )
)
for (name in names(pick_tails)) {
  local({
    shape <- substitute_shape(pick_tails[[name]], "%>%", input)
    probes[[paste("pick_tail", name)]] <<- function() margins(n = !!shape)
    probes[[paste("dtplyr pick_tail", name)]] <<- function() {
      margins(n = !!shape, .data = dtplyr::lazy_dt(d)) |> as.data.frame()
    }
  })
}

# The left sides reading the summary's `pick()` are the controls dtplyr has to
# see.
lhs_shapes <- list(
  subset = quote(nrow(nested_g[1:2, ] %>% dplyr::filter(aa == 1L))),
  helper = quote(nrow(
    nested_g[seq_len(1L + grouping_bit(g)), ] %>% dplyr::filter(aa == 1L)
  )),
  plain_chain = quote(nrow(
    nested_g[1:2, ] %>% head(2) %>% dplyr::filter(aa == 1L)
  )),
  verb_chain = quote(nrow(
    nested_g[1:2, ] %>% dplyr::mutate(k = 1L) %>% dplyr::filter(aa == 1L)
  )),
  bound = quote({
    x <- nested_g[1:2, ] %>% dplyr::filter(aa == 1L)
    nrow(x)
  }),
  tee = quote(nrow(
    nested_g[nested_g$aa == 1L, ] %T>% dplyr::filter(aa == 1L)
  )),
  eager = quote(nrow(nested_g[1:2, ] %!>% dplyr::filter(aa == 1L))),
  nested_dot = quote(nrow(nested_g[1:2, ] %>% dplyr::filter(
    aa == 1L, .preserve = identical(., nested_g)
  ))),
  written_input = quote(nrow(
    nested_g[1:2, ] %>% dplyr::filter(IN, .preserve = .)
  )),
  written_whole = quote(nrow(
    nested_g[1:2, ] %>% dplyr::filter(nested_g, .preserve = .)
  )),
  dot_step = quote(nrow(
    nested_g %>% head(nrow(.) - 1L) %>% dplyr::filter(aa == 1L)
  )),
  dot_step_mutate = quote(nrow(
    nested_g %>% head(nrow(.) - 1L) %>% dplyr::mutate(k = 1L)
  )),
  dot_step_assigned = quote({
    x <- nested_g
    x %<>% head(nrow(.) - 1L) %>% dplyr::filter(aa == 1L)
    nrow(x)
  }),
  subset_assigned = quote({
    x <- nested_g
    x[1:2, ] %<>% dplyr::mutate(aa = 5L)
    sum(x$aa)
  }),
  pick = quote(nrow(dplyr::pick(v) %>% dplyr::filter(v > 1))),
  pick_tee = quote(nrow(dplyr::pick(v) %T>% dplyr::filter(v > 1))),
  pick_assigned = quote({
    x <- dplyr::pick(v)
    x %<>% dplyr::filter(v > 1)
    nrow(x)
  })
)
for (name in names(lhs_shapes)) {
  local({
    shape <- substitute_shape(lhs_shapes[[name]], "%>%", input)
    probes[[paste("lhs", name)]] <<- function() margins(n = !!shape)
    probes[[paste("dtplyr lhs", name)]] <<- function() {
      margins(n = !!shape, .data = dtplyr::lazy_dt(d)) |> as.data.frame()
    }
  })
}

# A `.`-led functional sequence bound to a name rather than applied where it
# is written, and the same sequence applied where it is written, under each
# pipe, on a data frame and on dtplyr.
sequence_shapes <- list(
  bound = quote({
    f <- P(., dplyr::filter(aa == 1L))
    list(f(nested_g))
  }),
  bound_written = quote({
    f <- P(., dplyr::filter(nested_g, .preserve = .))
    list(f(nested_g))
  }),
  applied = quote(list((P(., dplyr::filter(aa == 1L)))(nested_g)))
)
for (pipe in pipes) {
  for (name in names(sequence_shapes)) {
    local({
      shape <- substitute_shape(sequence_shapes[[name]], pipe, input)
      probes[[paste("sequence", name, pipe)]] <<- function() margins(n = !!shape)
      probes[[paste("dtplyr sequence", name, pipe)]] <<- function() {
        margins(n = !!shape, .data = dtplyr::lazy_dt(d)) |> as.data.frame()
      }
    })
  }
}

# The assignment pipe leading a chain whose later plain step reads the
# summary's `pick()`, with a left side dtplyr's translation cannot read or a
# step before the verb that writes `.`, and that step joined by the eager pipe,
# on a data frame and on dtplyr.
assigned_pick_shapes <- list(
  subset = quote({
    x <- nested_g
    x[1:2, ] %<>% dplyr::filter(aa == 1L) %>% head(nrow(dplyr::pick(v)))
    list(x)
  }),
  dot_step = quote({
    x <- nested_g
    x %<>%
      head(nrow(.) - 1L) %>%
      dplyr::filter(aa == 1L) %>%
      head(nrow(dplyr::pick(v)))
    list(x)
  }),
  dot_step_eager = quote({
    x <- nested_g
    x %<>%
      head(nrow(.) - 1L) %!>%
      dplyr::filter(aa == 1L) %>%
      head(nrow(dplyr::pick(v)))
    list(x)
  })
)
for (name in names(assigned_pick_shapes)) {
  local({
    shape <- assigned_pick_shapes[[name]]
    probes[[paste("assigned_pick", name)]] <<- function() margins(n = !!shape)
    probes[[paste("dtplyr assigned_pick", name)]] <<- function() {
      margins(n = !!shape, .data = dtplyr::lazy_dt(d)) |> as.data.frame()
    }
  })
}

# The assignment pipe leading a chain, with a plain step reading the summary's
# `pick()` or, in one, none, on a data frame and on dtplyr.
tee_eager_shapes <- list(
  pick_before_tee = quote({
    x <- nested_g
    x %<>% head(nrow(dplyr::pick(v))) %T>% nrow() %!>% dplyr::mutate(z = 1L)
    list(x)
  }),
  pick_after_tee = quote({
    x <- nested_g
    x %<>% dplyr::filter(aa == 1L) %T>% nrow() %!>% head(nrow(dplyr::pick(v)))
    list(x)
  }),
  between_eager = quote({
    x <- nested_g
    x %<>%
      dplyr::filter(aa == 1L) %!>%
      head(nrow(dplyr::pick(v))) %T>%
      nrow() %!>%
      dplyr::mutate(z = 1L)
    list(x)
  }),
  lazy_then_eager = quote({
    x <- nested_g
    x %<>%
      dplyr::filter(aa == 1L) %>%
      head(nrow(dplyr::pick(v))) %!>%
      dplyr::mutate(z = 1L)
    list(x)
  }),
  eager_tee_then_lazy = quote({
    x <- nested_g
    x %<>%
      dplyr::filter(aa == 1L) %!>%
      head(nrow(dplyr::pick(v))) %T>%
      nrow() %>%
      dplyr::mutate(z = 1L)
    list(x)
  }),
  assigned_mid = quote({
    x <- nested_g
    x %<>%
      head(nrow(dplyr::pick(v))) %<>%
      dplyr::filter(aa == 1L) %!>%
      dplyr::mutate(z = 1L)
    list(x)
  }),
  no_pick = quote({
    x <- nested_g
    x %<>% head(2L) %T>% nrow() %!>% dplyr::mutate(z = 1L)
    list(x)
  }),
  eager_assigned_eager = quote({
    x <- nested_g
    x %<>%
      head(nrow(dplyr::pick(v))) %!>%
      dplyr::filter(aa == 1L) %<>%
      dplyr::mutate(y = 2L) %!>%
      dplyr::mutate(z = 1L)
    list(x)
  }),
  eager_tee_last = quote({
    x <- nested_g
    x %<>% head(nrow(dplyr::pick(v))) %!>% dplyr::filter(aa == 1L) %T>% nrow()
    list(x)
  }),
  eager_assigned_last = quote({
    x <- nested_g
    x %<>%
      head(nrow(dplyr::pick(v))) %!>%
      dplyr::filter(aa == 1L) %<>%
      dplyr::mutate(y = 2L)
    list(x)
  }),
  eager_assigned_lazy = quote({
    x <- nested_g
    x %<>%
      head(nrow(dplyr::pick(v))) %!>%
      dplyr::filter(aa == 1L) %<>%
      dplyr::mutate(y = 2L) %>%
      dplyr::mutate(z = 1L)
    list(x)
  }),
  lazy_assigned_eager = quote({
    x <- nested_g
    x %<>%
      head(nrow(dplyr::pick(v))) %>%
      dplyr::filter(aa == 1L) %<>%
      dplyr::mutate(y = 2L) %!>%
      dplyr::mutate(z = 1L)
    list(x)
  })
)
for (name in names(tee_eager_shapes)) {
  local({
    shape <- tee_eager_shapes[[name]]
    probes[[paste("tee_eager", name)]] <<- function() margins(n = !!shape)
    probes[[paste("dtplyr tee_eager", name)]] <<- function() {
      margins(n = !!shape, .data = dtplyr::lazy_dt(d)) |> as.data.frame()
    }
  })
}

# A `.`-led functional sequence whose later plain step reads the summary's
# `pick()`, bound to a name, passed to `lapply()`, applied where it is written,
# and never called, on a data frame and on dtplyr.
nested_v <- tibble(v = c(1, 5, 9, 7))
pick_sequence_shapes <- list(
  bound = quote({
    f <- . %>% dplyr::filter(v > 1) %>% head(nrow(dplyr::pick(v)))
    list(f(nested_v))
  }),
  bound_absent_column = quote({
    f <- . %>% dplyr::filter(aa == 1L) %>% head(nrow(dplyr::pick(v)))
    list(f(nested_g))
  }),
  lapply = quote(lapply(
    list(nested_v), . %>% dplyr::filter(v > 1) %>% head(nrow(dplyr::pick(v)))
  )),
  applied = quote(list(
    (. %>% dplyr::filter(v > 1) %>% head(nrow(dplyr::pick(v))))(nested_v)
  )),
  is_function = quote({
    f <- . %>% dplyr::filter(v > 1) %>% head(nrow(dplyr::pick(v)))
    is.function(f)
  }),
  nrow = quote(nrow(
    . %>% dplyr::filter(v > 1) %>% head(nrow(dplyr::pick(v)))
  ))
)
for (name in names(pick_sequence_shapes)) {
  local({
    shape <- pick_sequence_shapes[[name]]
    probes[[paste("pick_sequence", name)]] <<- function() margins(n = !!shape)
    probes[[paste("dtplyr pick_sequence", name)]] <<- function() {
      margins(n = !!shape, .data = dtplyr::lazy_dt(d)) |> as.data.frame()
    }
  })
}

qualified_pipe_shapes <- list(
  inner_assign = quote({
    x <- nested_g
    magrittr::`%<>%`(x, head(nrow(dplyr::pick(v)))) %>%
      dplyr::filter(aa == 1L)
    paste(dim(x), collapse = "x")
  }),
  inner_lazy = quote({
    x <- nested_g
    magrittr::`%>%`(
      x %<>% head(nrow(dplyr::pick(v))), dplyr::filter(aa == 1L)
    ) %>%
      dplyr::mutate(z = 1L)
    paste(dim(x), collapse = "x")
  }),
  outer_eager = quote({
    x <- nested_g
    magrittr::`%!>%`(
      x %<>% head(nrow(dplyr::pick(v))) %!>% dplyr::filter(aa == 1L),
      dplyr::mutate(z = 1L)
    )
    paste(dim(x), collapse = "x")
  }),
  outer_lazy = quote({
    x <- nested_g
    dplyr::`%>%`(
      x %<>% head(nrow(dplyr::pick(v))) %>% dplyr::filter(aa == 1L),
      dplyr::mutate(z = 1L)
    )
    paste(dim(x), collapse = "x")
  })
)
for (name in names(qualified_pipe_shapes)) {
  local({
    shape <- qualified_pipe_shapes[[name]]
    probes[[paste("qualified_pipe", name)]] <<- function() margins(n = !!shape)
    probes[[paste("dtplyr qualified_pipe", name)]] <<- function() {
      margins(n = !!shape, .data = dtplyr::lazy_dt(d)) |> as.data.frame()
    }
  })
}

# The summary's mask read by a later plain step of an assignment-led chain,
# assigned and, for `n()`, as the chain's value, on a data frame and on dtplyr.
mask_readers <- list(
  pick = quote(nrow(dplyr::pick(v))),
  across = quote(nrow(dplyr::across(v))),
  if_any = quote(sum(dplyr::if_any(v, ~ .x > 0))),
  if_all = quote(sum(dplyr::if_all(v, ~ .x > 0))),
  c_across = quote(length(dplyr::c_across(v))),
  n = quote(dplyr::n()),
  row_number = quote(max(dplyr::row_number())),
  data = quote(length(.data$v)),
  data_index = quote(length(.data[["v"]])),
  env = quote(nrow(.env$nested_g)),
  column = quote(length(v)),
  row_number_arg = quote(max(dplyr::row_number(v)))
)
mask_read_shapes <- lapply(mask_readers, function(reader) {
  bquote({
    x <- nested_g
    x %<>% dplyr::filter(aa >= 1L) %>% head(.(reader))
    list(x)
  })
})
names(mask_read_shapes) <- paste0(names(mask_readers), "_assigned")
mask_read_shapes$n_value <- quote({
  x <- nested_g
  y <- x %<>% dplyr::filter(aa >= 1L) %>% head(dplyr::n())
  list(y)
})
for (name in names(mask_read_shapes)) {
  local({
    shape <- mask_read_shapes[[name]]
    probes[[paste("mask_read", name)]] <<- function() margins(n = !!shape)
    probes[[paste("dtplyr mask_read", name)]] <<- function() {
      margins(n = !!shape, .data = dtplyr::lazy_dt(d)) |> as.data.frame()
    }
  })
}

# A `.`-led functional sequence whose steps after the verb are tees, bound to a
# name and passed to `lapply()`, with the same sequence ending in `%>%` and
# applied where it is written as controls, on a data frame and on dtplyr.
tee_sequence_shapes <- list(
  pick = quote({
    f <- . %>% dplyr::filter(aa >= 1L) %T>% head(nrow(dplyr::pick(v)))
    list(f(nested_g))
  }),
  pick_after_tee = quote({
    f <- . %>%
      dplyr::filter(aa >= 1L) %T>%
      head(3L) %T>%
      head(nrow(dplyr::pick(v)))
    list(f(nested_g))
  }),
  n = quote({
    f <- . %>% dplyr::filter(aa >= 1L) %T>% head(dplyr::n())
    list(f(nested_g))
  }),
  data = quote({
    f <- . %>% dplyr::filter(aa >= 1L) %T>% head(length(.data$v))
    list(f(nested_g))
  }),
  lapply = quote(lapply(
    list(nested_g),
    . %>% dplyr::filter(aa >= 1L) %T>% head(nrow(dplyr::pick(v)))
  )),
  lazy_tail = quote({
    f <- . %>% dplyr::filter(aa >= 1L) %>% head(nrow(dplyr::pick(v)))
    list(f(nested_g))
  }),
  applied = quote(list(
    (. %>% dplyr::filter(aa >= 1L) %T>% head(nrow(dplyr::pick(v))))(nested_g)
  ))
)
for (name in names(tee_sequence_shapes)) {
  local({
    shape <- tee_sequence_shapes[[name]]
    probes[[paste("tee_sequence", name)]] <<- function() margins(n = !!shape)
    probes[[paste("dtplyr tee_sequence", name)]] <<- function() {
      margins(n = !!shape, .data = dtplyr::lazy_dt(d)) |> as.data.frame()
    }
  })
}

# An assignment pipe below the chain's lead, which magrittr assigns to a pipe
# call and refuses, before a dot-pipe verb that never forces its `.`, with an
# inserted verb that does as the control, on a data frame and on dtplyr.
mid_assigned_shapes <- list(
  helper = quote(list(
    nested_g %>%
      dplyr::filter(aa >= 1L) %<>%
      head(3L) %>%
      dplyr::filter(IN, .preserve = .)
  )),
  written = quote(list(
    nested_g %>%
      dplyr::filter(aa >= 1L) %<>%
      head(3L) %>%
      dplyr::filter(nested_g, .preserve = .)
  )),
  eager_lead = quote(list(
    nested_g %!>%
      dplyr::filter(aa >= 1L) %<>%
      head(3L) %>%
      dplyr::filter(nested_g, .preserve = .)
  )),
  inserted = quote(list(
    nested_g %>% dplyr::filter(aa >= 1L) %<>% head(3L) %>% dplyr::filter(aa < 2L)
  ))
)
for (name in names(mid_assigned_shapes)) {
  local({
    shape <- substitute_shape(mid_assigned_shapes[[name]], "%>%", input)
    probes[[paste("mid_assigned", name)]] <<- function() margins(n = !!shape)
    probes[[paste("dtplyr mid_assigned", name)]] <<- function() {
      margins(n = !!shape, .data = dtplyr::lazy_dt(d)) |> as.data.frame()
    }
  })
}

# The summary's mask read in a later step of an assignment-led chain and of a
# `.`-led sequence's tee, on a data frame and on dtplyr.
body_read_shapes <- list(
  n_value = quote(list(
    nested_g %<>%
      dplyr::filter(aa >= 1L) %>%
      head(vapply(1L, function(i) dplyr::n(), 1L))
  )),
  n_assigned = quote({
    x <- nested_g
    x %<>%
      dplyr::filter(aa >= 1L) %>%
      head(vapply(1L, function(i) dplyr::n(), 1L))
    list(x)
  }),
  pick_value = quote(list(
    nested_g %<>%
      dplyr::filter(aa >= 1L) %>%
      head(vapply(1L, function(i) nrow(dplyr::pick(v)), 1L))
  )),
  n_tee = quote({
    f <- . %>%
      dplyr::filter(aa >= 1L) %T>%
      head(vapply(1L, function(i) dplyr::n(), 1L))
    list(f(nested_g))
  }),
  data_tee = quote({
    f <- . %>%
      dplyr::filter(aa >= 1L) %T>%
      head(vapply(1L, function(i) length(.data$v), 1L))
    list(f(nested_g))
  }),
  direct_value = quote(list(
    nested_g %<>% dplyr::filter(aa >= 1L) %>% head(dplyr::n())
  )),
  direct_tee = quote({
    f <- . %>% dplyr::filter(aa >= 1L) %T>% head(dplyr::n())
    list(f(nested_g))
  })
)
for (name in names(body_read_shapes)) {
  local({
    shape <- body_read_shapes[[name]]
    probes[[paste("body_read", name)]] <<- function() margins(n = !!shape)
    probes[[paste("dtplyr body_read", name)]] <<- function() {
      margins(n = !!shape, .data = dtplyr::lazy_dt(d)) |> as.data.frame()
    }
  })
}

# A data pipe into a recognized verb on a SQL input, on duckdb.
sql_pipe_shapes <- list(
  inserted = quote(nrow(nested_g %>% dplyr::filter(aa == 1L))),
  written = quote(nrow(nested_g %>% dplyr::filter(IN, .preserve = .))),
  owned_helper = quote(nrow(
    nested_g %>% dplyr::filter(., aa > grouping_bit(g))
  )),
  local_inserted = quote(local(nrow(nested_g %>% dplyr::filter(aa == 1L)))),
  local_written = quote(local(nrow(
    nested_g %>% dplyr::filter(IN, .preserve = .)
  )))
)
for (name in names(sql_pipe_shapes)) {
  local({
    shape <- substitute_shape(sql_pipe_shapes[[name]], "%>%", input)
    probes[[paste("duckdb sql_pipe", name)]] <<- function() {
      con <- DBI::dbConnect(duckdb::duckdb())
      on.exit(DBI::dbDisconnect(con, shutdown = TRUE))
      DBI::dbWriteTable(con, "d", as.data.frame(d))
      out <- margins(n = !!shape, .data = dplyr::tbl(con, "d"))
      out <- out[order(out$g), , drop = FALSE]
      rownames(out) <- NULL
      out
    }
  })
}

# An assignment pipe whose target reads the summary's mask, before a verb, on
# a data frame and on dtplyr.
target_read_shapes <- list(
  n = quote({
    x <- nested_g
    x[seq_len(dplyr::n()), ] %<>% dplyr::filter(aa >= 1L) %>% head(3L)
    list(x)
  }),
  data = quote({
    x <- nested_g
    x[seq_len(length(.data$v)), ] %<>% dplyr::filter(aa >= 1L) %>% head(3L)
    list(x)
  })
)
for (name in names(target_read_shapes)) {
  local({
    shape <- target_read_shapes[[name]]
    probes[[paste("target_read", name)]] <<- function() margins(n = !!shape)
    probes[[paste("dtplyr target_read", name)]] <<- function() {
      margins(n = !!shape, .data = dtplyr::lazy_dt(d)) |> as.data.frame()
    }
  })
}

# A `.`-led functional sequence holding a `%$%`, which magrittr joins into the
# chain, before a verb under `%>%`, `%!>%` or `%T>%`, bound to a name or passed
# to `lapply()`, and, as a control, an assignment-led chain holding a `%$%`, on
# a data frame and on dtplyr.
exposition_led_shapes <- list(
  bound = quote({
    f <- . %$% data.frame(g, aa) %>% dplyr::filter(aa == 1L)
    nrow(f(nested_g))
  }),
  lapply = quote(nrow(lapply(
    list(nested_g), . %$% data.frame(g, aa) %>% dplyr::filter(aa == 1L)
  )[[1L]])),
  eager = quote({
    f <- . %$% data.frame(g, aa) %!>% dplyr::filter(aa == 1L)
    nrow(f(nested_g))
  }),
  tee = quote({
    f <- . %$% data.frame(g, aa) %T>% dplyr::filter(aa == 1L)
    nrow(f(nested_g))
  }),
  mid = quote({
    f <- . %>% head(3L) %$% data.frame(g, aa) %>% dplyr::filter(aa == 1L)
    nrow(f(nested_g))
  }),
  mid_tee = quote({
    f <- . %>% head(3L) %$% data.frame(g, aa) %T>% dplyr::filter(aa == 1L)
    nrow(f(nested_g))
  }),
  assigned = quote({
    x <- nested_g
    x %<>%
      dplyr::filter(aa >= 1L) %$%
      data.frame(g, aa) %>%
      dplyr::filter(aa == 1L)
    nrow(x)
  })
)
for (name in names(exposition_led_shapes)) {
  local({
    shape <- exposition_led_shapes[[name]]
    probes[[paste("exposition_led", name)]] <<- function() margins(n = !!shape)
    probes[[paste("dtplyr exposition_led", name)]] <<- function() {
      margins(n = !!shape, .data = dtplyr::lazy_dt(d)) |> as.data.frame()
    }
  })
}

# A plain step holding `.` below its own arguments after a dot-pipe verb or a
# step reading the summary's mask, and a mask reader inside `quote()`, on a
# data frame and on dtplyr. `plain` reaches no nested verb.
nested_dot_step_shapes <- list(
  written = quote(nrow(
    nested_g %>%
      dplyr::filter(IN, .preserve = .) %>%
      head(nrow(.) - 1L)
  )),
  twin = quote(nrow(
    nested_g %>%
      dplyr::filter(nested_g[seq_len(1L), ], .preserve = .) %>%
      head(nrow(.) - 1L)
  )),
  written_reader = quote(nrow(
    nested_g %>%
      dplyr::filter(IN, .preserve = .) %>%
      head(dplyr::n() + 1L) %>%
      head(nrow(.) - 1L)
  )),
  assigned_reader = quote({
    x <- nested_g
    y <- x %<>%
      dplyr::filter(aa >= 1L) %>%
      head(dplyr::n() + 1L) %>%
      head(nrow(.) - 1L)
    list(c(nrow(x), nrow(y)))
  }),
  assigned_tee = quote({
    x <- nested_g
    y <- x %<>%
      dplyr::filter(aa >= 1L) %T>%
      head(dplyr::n()) %>%
      head(nrow(.) - 1L)
    list(c(nrow(x), nrow(y)))
  }),
  quoted_tee = quote({
    f <- . %>%
      dplyr::filter(aa >= 1L) %T>%
      head(eval(quote(dplyr::n()))) %T>%
      head(3L)
    nrow(f(nested_g))
  }),
  quoted_assigned = quote({
    x <- nested_g
    y <- x %<>%
      dplyr::filter(aa >= 1L) %T>%
      head(eval(quote(dplyr::n()))) %>%
      head(3L)
    list(c(nrow(x), nrow(y)))
  }),
  plain = quote(nrow(nested_g %>% head(nrow(.) - 1L)))
)
for (name in names(nested_dot_step_shapes)) {
  local({
    shape <- substitute_shape(nested_dot_step_shapes[[name]], "%>%", input)
    probes[[paste("nested_dot_step", name)]] <<- function() margins(n = !!shape)
    probes[[paste("dtplyr nested_dot_step", name)]] <<- function() {
      margins(n = !!shape, .data = dtplyr::lazy_dt(d)) |> as.data.frame()
    }
  })
}
