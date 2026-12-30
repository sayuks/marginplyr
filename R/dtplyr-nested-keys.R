# On dtplyr, the grouping keys that a call nested in a summary of `.SD` reads
# beside its data (ADR 0044, amendment for #2219).

# The column names data.table locks in the frame it evaluates a `j` in.
data_table_locked_names <- function() {
  c(".N", ".I", ".SD", ".SDall", ".GRP", ".NGRP", ".BY", ".xSD", ".iSD")
}

# `j` is the call dtplyr built from the summaries of a step, and `vars` the
# step's columns. `keys` holds the name of the `by` column of each key the
# grouping set holds, by the caller's name of the key, and `omitted` the names
# of the keys it omits.
bind_nested_key_reads <- function(j, keys, omitted, vars) {
  grouping <- c(names(keys), omitted)
  # data.table refuses an assignment to one of these.
  keys <- keys[!names(keys) %in% data_table_locked_names()]
  used <- new.env(parent = emptyenv())
  used$names <- c(all.names(j), vars)
  for (i in seq_along(j)[-1L]) {
    if (reads_group_columns(j[[i]])) {
      j[[i]] <- rewrite_language(
        j[[i]],
        function(node, state) {
          nested_key_rewrite_step(node, state, keys, grouping, used)
        },
        state = list(
          beside = FALSE, bound = FALSE, captured = FALSE, chained = FALSE,
          as_written = FALSE, in_fns = FALSE,
          shadowed = assigned_names(j[[i]]), formals = character(), env = NULL,
          scopes = NULL
        )
      )
    }
  }
  if (length(used$outside) == 0L) {
    return(j)
  }
  # data.table looks a name that starts with `..` up in the scope it is called
  # from, where it finds one outside the head of a call.
  outside <- used$outside
  precede_j_read(
    j, vars, function(call) any(outside %in% all.names(call)),
    rlang::call2(
      quote(base::quote), rlang::call2("c", !!!rlang::syms(outside))
    )
  )
}

# Whether `expr` names `.SD`, as a string or in the text of one too.
reads_group_columns <- function(expr) {
  isTRUE(search_language(expr, function(node, state) {
    if (is.character(node)) {
      return(list(value = if (any(grepl(".SD", node, fixed = TRUE))) TRUE))
    }
    if (rlang::is_symbol(node, ".SD")) {
      return(list(value = TRUE))
    }
    list(parts = nested_node_parts(node))
  }, first = TRUE))
}

nested_node_parts <- function(node) {
  if (rlang::is_quosure(node)) {
    list(rlang::quo_get_expr(node))
  } else if (is.call(node) || is.pairlist(node)) {
    unclass(as.list(node))
  }
}

# Whether evaluating one of `parts` could read a column that `keys` names.
may_read_held_key <- function(parts, keys) {
  names <- names(keys)
  if (length(names) == 0L) {
    return(FALSE)
  }
  lookups <- c("get", "get0", "mget", "eval", "evalq")
  may_read <- function(node, in_quosure) {
    if (is.character(node)) {
      named <- vapply(names, function(name) {
        any(grepl(name, node, fixed = TRUE))
      }, logical(1))
      return(list(value = if (any(named)) TRUE))
    }
    if (is.symbol(node)) {
      return(list(value = if (as.character(node) %in% names) TRUE))
    }
    if (rlang::is_quosure(node)) {
      return(list(parts = nested_node_parts(node), state = TRUE))
    }
    if (is.call(node)) {
      # A quosure has a `.env` of its own, which holds no key.
      if (in_quosure && is_pronoun_read(node, ".env")) {
        return(NULL)
      }
      if (rlang::is_call(node, lookups) || is_computed_pronoun_read(node)) {
        return(list(value = TRUE))
      }
    }
    list(parts = nested_node_parts(node))
  }
  isTRUE(search_language(
    as.call(c(list(quote(list)), parts)), may_read, state = FALSE, first = TRUE
  ))
}

# `node` is no quosure.
is_pronoun_read <- function(node, pronouns = c(".data", ".env")) {
  rlang::is_call(node, c("$", "[["), n = 2L) &&
    rlang::is_symbol(node[[2L]], pronouns)
}

# `node` is no quosure.
is_computed_pronoun_read <- function(node) {
  is_pronoun_read(node) && rlang::is_call(node, "[[") &&
    is.language(node[[3L]])
}

assigned_names <- function(expr) {
  unlist(search_language(expr, function(node, state) {
    list(
      value = if (rlang::is_call(node, c("<-", "<<-", "=", "for")) &&
                    length(node) > 1L) {
        assignment_target_names(node[[2L]])
      },
      parts = nested_node_parts(node)
    )
  }))
}

env_read_names <- function(parts, grouping) {
  visit <- function(node, state) {
    if (rlang::is_quosure(node)) {
      return(NULL)
    }
    if (is_pronoun_read(node, ".env")) {
      return(list(value = if (is_computed_pronoun_read(node)) {
        grouping
      } else {
        as.character(node[[3L]])
      }))
    }
    list(parts = nested_node_parts(node))
  }
  unlist(search_language(as.call(c(list(quote(list)), parts)), visit))
}

# One node of `bind_nested_key_reads()`, as `rewrite_language()` enters it. In
# `state`, `beside` says that a call the pass rewrites evaluates `node` beside
# its data, `bound` that this call is a data-mask verb, `captured` that rlang
# captures `node` there, `chained` that `node` is the left side of a magrittr
# pipe, and `env` is the environment of the quosure `node` stands in.
# `as_written` says that native dtplyr would leave `node` as the caller wrote
# it, `in_fns` is `written_call_parts()`'s, `shadowed` holds the names bound
# nearer than the keys there, and `formals` those that functions within the
# quosure bind. `scopes` collects, for the nearest rewritten call, the
# environment given to each quosure in it. `used$names` holds the names a
# generated one must differ from, and `used$outside` collects those data.table
# has to find outside `j`.
nested_key_rewrite_step <- function(node, state, keys, grouping, used) {
  if (!rlang::is_call(node)) {
    return(list(value = node))
  }
  if (rlang::is_quosure(node)) {
    return(nested_quosure_step(node, state, keys, grouping))
  }
  chained <- state$chained
  state$chained <- FALSE
  if (rlang::is_call(node, "(", n = 1L)) {
    return(list(
      map = function(rewrite) {
        node[2L] <- list(rewrite(node[[2L]], state))
        node
      },
      finish = identity
    ))
  }
  read <- nested_pronoun_read(node, state, keys, grouping, used)
  if (!is.null(read)) {
    return(list(value = read))
  }
  if (is_dtplyr_literal_call(node)) {
    state$as_written <- TRUE
    return(list(
      map = function(rewrite) {
        node[[2L]][[2L]] <- rewrite(node[[2L]][[2L]], state)
        node
      },
      finish = identity
    ))
  }
  data <- if (!state$bound && !chained) assigned_data(node)
  if (is.null(data) || !may_read_held_key(list(node), keys)) {
    return(nested_call_step(node, state, keys, grouping, used))
  }
  scopes <- new.env(parent = emptyenv())
  step <- nested_call_step(
    node, nested_argument_state(state, scopes), keys, grouping, used
  )
  list(
    map = step$map,
    finish = function(node) {
      nested_key_call(step$finish(node), data, keys, scopes)
    }
  )
}

assigned_data <- function(node) {
  args <- static_call_args(node)
  if (length(args) != 2L) {
    return(NULL)
  }
  if (is_magrittr_pipe(node) && rlang::is_call(args[[1L]]) &&
        is_magrittr_pipe(args[[1L]])) {
    return(assigned_data(args[[1L]]))
  }
  assigns <- rlang::is_call(node, c("<-", "<<-", "=")) ||
    identical(static_call_name(node), "%<>%")
  # The data is evaluated once more, so it is no other call.
  if (assigns && rlang::is_call(args[[1L]], "[") && length(args[[1L]]) > 1L &&
        is_element_read(args[[1L]][[2L]])) {
    args[[1L]][[2L]]
  }
}

is_element_read <- function(expr) {
  is_name_part(expr) || rlang::is_call(expr, c("$", "[["), n = 2L) &&
    is_element_read(expr[[2L]])
}

# `target` is what an assignment writes to. A call in it is no read, but its
# later arguments are evaluated.
rewrite_assignment_target <- function(target, rewrite) {
  if (!rlang::is_call(target)) {
    return(target)
  }
  map_call_parts(target, function(part, index) {
    if (index == 1L) rewrite_assignment_target(part, rewrite) else rewrite(part)
  })
}

is_shield_head <- function(expr) {
  rlang::is_call(expr) && !rlang::is_quosure(expr) &&
    identical(expr[[1L]], nested_mask_thunk)
}

nested_call_step <- function(node, state, keys, grouping, used) {
  args <- static_call_args(node)
  if (length(args) == 2L && !rlang::is_missing(args[[2L]]) &&
        is_magrittr_pipe(node)) {
    state$in_fns <- FALSE
    return(nested_pipe_step(node, state, keys))
  }
  if (rlang::is_call(node, "function")) {
    state$shadowed <- c(state$shadowed, names(node[[2L]]))
    state$formals <- c(state$formals, names(node[[2L]]))
  }
  input <- nested_data_input(node)
  scopes <- NULL
  inner <- state
  if (input > 0L && may_read_held_key(args[-input], keys)) {
    # The verb around a call binds the keys while the call runs, and names an
    # unnamed argument by its text.
    if (!state$bound) {
      scopes <- new.env(parent = emptyenv())
      inner <- nested_argument_state(state, scopes)
    }
    if (!is.null(nested_mask_input(node))) {
      inner$bound <- inner$captured <- TRUE
    }
    if (state$as_written) {
      # Beside a `.env` read that is left, `.data` would name the same value.
      inner$shadowed <- c(
        state$shadowed, env_read_names(args[-input], grouping)
      )
    }
  }
  assigns <- rlang::is_call(node, c("<-", "<<-", "=")) && length(args) > 0L
  written <- if (is_shield_head(node)) {
    FALSE
  } else {
    # dtplyr writes `uniqueN()` for `n_distinct()`.
    written_call_parts(node, state$in_fns, translated = TRUE) |
      rlang::is_call(node, "uniqueN")
  }
  fns <- fns_index(node, state$in_fns)
  part_state <- function(index) {
    part <- if (index %in% c(0L, input)) state else inner
    part$as_written <- state$as_written || isTRUE(written[index]) ||
      index == 0L && !is_shield_head(node[[1L]])
    part$in_fns <- index %in% fns
    part
  }
  list(
    map = function(rewrite) {
      rewrite_evaluated_call_parts(
        node, function(part) rewrite(part, state),
        rewrite_head = function(part) rewrite(part, part_state(0L)),
        rewrite_at = function(index) {
          function(part) {
            rewrite_part <- function(part) rewrite(part, part_state(index))
            if (assigns && index == 1L) {
              rewrite_assignment_target(part, rewrite_part)
            } else {
              rewrite_part(part)
            }
          }
        },
        skip_owned = FALSE
      )
    },
    finish = function(node) {
      if (is.null(scopes)) {
        return(node)
      }
      data <- node[[input + 1L]]
      name <- NULL
      if (is.call(data)) {
        # data.table looks a name that starts with `..` up outside `j`.
        name <- new_margin_internal_names(
          1L, used$names, prefix = ".marginplyr_input_"
        )
        used$names <- c(used$names, name)
        node[[input + 1L]] <- rlang::sym(name)
      }
      nested_key_call(node, data, keys, scopes, name)
    }
  )
}

nested_argument_state <- function(state, scopes) {
  state$beside <- TRUE
  state$scopes <- scopes
  state
}

nested_key_call <- function(call, data, keys, scopes, name = NULL) {
  rlang::call2(
    marginplyr_private_call("read_beside_held_keys"), call, data, keys = keys,
    !!!if (!is.null(name)) list(name = name),
    !!!if (length(scopes$found) > 0L) list(scopes = scopes$found)
  )
}

# A quosure is evaluated in its own environment, which the keys are not in, so
# one beside the data of a rewritten call is given an environment of its own for
# them.
nested_quosure_step <- function(quosure, state, keys, grouping) {
  env <- rlang::quo_get_env(quosure)
  inside <- state
  inside$beside <- state$beside && may_read_held_key(list(quosure), keys)
  inside$env <- env
  inside$formals <- character()
  list(
    map = function(rewrite) {
      rlang::quo_set_expr(quosure, rewrite(rlang::quo_get_expr(quosure),
                                           inside))
    },
    finish = function(quosure) {
      if (!inside$beside) {
        return(quosure)
      }
      scope <- new.env(parent = env)
      outer <- grouping[rlang::env_has(env, grouping, inherit = TRUE)]
      rlang::env_bind_lazy(
        scope,
        !!!rlang::set_names(rlang::syms(outer), paste0("..", outer)),
        .eval_env = env
      )
      state$scopes$found <- c(state$scopes$found, list(scope))
      rlang::quo_set_env(quosure, scope)
    }
  )
}

# dtplyr writes the bare name for a read through `.data` and, for one through
# `.env`, a name that data.table looks up outside `j`, but does not see into the
# head that hides a nested verb.
nested_pronoun_read <- function(node, state, keys, grouping, used) {
  if (!is_pronoun_read(node)) {
    return(NULL)
  }
  computed <- is_computed_pronoun_read(node)
  in_quosure <- is.environment(state$env)
  name <- if (computed && in_quosure) {
    tryCatch(
      eval(node[[3L]], state$env),
      error = function(cnd) unless_time_limit(cnd, NULL)
    )
  } else if (is.symbol(node[[3L]])) {
    as.character(node[[3L]])
  } else {
    node[[3L]]
  }
  if (rlang::is_symbol(node[[2L]], ".env")) {
    if (in_quosure) {
      # The `.env` of a nested verb in a function is that function's.
      is_outside <- state$beside &&
        !(state$as_written && any(name %in% state$formals))
    } else {
      is_outside <- !state$as_written
    }
    if (is_outside && computed && !in_quosure) {
      rlang::call2(
        marginplyr_private_call("nested_env_value"), node, node[[3L]], grouping
      )
    } else if (is_outside && rlang::is_string(name, grouping)) {
      outside <- paste0("..", name)
      if (!in_quosure) used$outside <- union(used$outside, outside)
      rlang::sym(outside)
    }
  } else if (state$beside) {
    readable <- setdiff(names(keys), if (state$as_written) state$shadowed)
    if (computed && !in_quosure) {
      # rlang evaluates the index where it captures the argument.
      if (state$captured) {
        call("!", call("!", rlang::call2(
          marginplyr_private_call("nested_pronoun_column"), node[[3L]], readable
        )))
      }
    } else if (rlang::is_string(name, readable)) {
      rlang::sym(name)
    }
  }
}

# `read` is the read of `name` through `.env` that the caller wrote.
nested_env_value <- function(read, name, grouping) {
  frame <- data_table_frame(parent.frame())
  if (!rlang::is_string(name, grouping) || identical(frame, emptyenv())) {
    return(read)
  }
  get(name, envir = parent.env(frame))
}

nested_pronoun_column <- function(name, keys) {
  if (rlang::is_string(name) && name %in% keys) {
    rlang::sym(name)
  } else {
    call("[[", quote(.data), name)
  }
}

nested_mask_input <- function(expr) {
  name <- static_spelling_name(expr, "tidyr_class_mask")
  if (is.null(name)) {
    return(independent_mask_input(expr))
  }
  static_spelling_rule("tidyr_class_mask")$inputs[[name]]
}

# The position of the data beside which `expr` evaluates its other arguments.
# It is a data frame only where `read_beside_held_keys()` finds it so.
nested_data_input <- function(expr) {
  name <- static_call_name(expr)
  namespace <- static_call_ns(expr)
  # `[` names no argument, and its data comes first.
  formal <- if (any(name %in% c("[", "[<-"))) "" else nested_mask_input(expr)
  if (is.null(formal) && (is.null(namespace) || namespace == "base")) {
    formal <- switch(name %||% "",
      with = , within = "data",
      subset = "x",
      transform = "_data"
    )
  }
  if (is.null(formal)) {
    return(0L)
  }
  args <- static_call_args(expr)
  input <- if (nzchar(formal)) {
    input_argument_index(args, formal)
  } else {
    min(1L, length(args))
  }
  if (input == 0L || rlang::is_missing(args[[input]]) ||
        rlang::is_symbol(args[[input]], "...")) {
    return(0L)
  }
  input
}

# `node` is a magrittr pipe of two operands. Its data is the `.` of its right
# side, which leaves the chain one pipe, and a function where it starts at `.`.
nested_pipe_step <- function(node, state, keys) {
  args <- static_call_args(node)
  left <- if (input_argument_index(args, "lhs") == 2L) 2L else 1L
  right <- 3L - left
  exposes <- identical(static_call_name(node), "%$%")
  assigns <- identical(static_call_name(node), "%<>%")
  inserts <- !exposes && rlang::is_call(args[[right]]) &&
    !is_parenthesized(args[[right]]) && !rlang::is_quosure(args[[right]])
  if (inserts) {
    rhs <- piped_step_call(args[[right]])
  }
  input <- if (inserts) nested_data_input(rhs) else 0L
  binds <- !state$bound && if (exposes) {
    may_read_held_key(args[right], keys)
  } else {
    input > 0L && may_read_held_key(static_call_args(rhs)[-input], keys)
  }
  scopes <- new.env(parent = emptyenv())
  list(
    map = function(rewrite) {
      left_state <- state
      left_state$chained <- TRUE
      args[[left]] <- if (assigns) {
        rewrite_assignment_target(args[[left]], function(part) {
          rewrite(part, state)
        })
      } else {
        rewrite(args[[left]], left_state)
      }
      args[[right]] <- if (binds && exposes) {
        rewrite(args[[right]], nested_argument_state(state, scopes))
      } else if (binds) {
        rewrite(rhs, state)
      } else {
        rewrite(args[[right]], state)
      }
      rebuild_static_call(node, args)
    },
    finish = function(node) {
      if (!binds) {
        return(node)
      }
      rhs <- node[[right + 1L]]
      node[[right + 1L]] <- if (exposes) {
        nested_key_call(rhs, quote(.), keys, scopes)
      } else if (writes_dot_argument(rhs)) {
        rhs
      } else {
        # The pipe would insert its left side.
        call("{", rhs)
      }
      node
    }
  )
}

piped_step_call <- function(step) {
  if (writes_dot_argument(step)) {
    return(step)
  }
  rebuild_static_call(step, c(list(quote(.)), static_call_args(step)))
}

# `node` is a call `call_dtplyr_literal()` makes of a `function` literal, which
# it is given quoted.
is_dtplyr_literal_call <- function(node) {
  is_generated_private_call(node) && identical(
    node[[1L]], marginplyr_private_call("call_dtplyr_literal")
  )
}

# Evaluates `call`, which reads `data` beside other arguments, with each key of
# `keys` bound to the group's one value where data.table binds the group's rows.
# `call` finds `data` under `name` where one is given, and `scopes` holds the
# environments of the quosures in `call`.
read_beside_held_keys <- function(call, data, keys, name = NULL,
                                  scopes = list()) {
  env <- parent.frame()
  if (!is.null(name)) {
    assign(name, data, envir = env)
    on.exit(rm(list = name, envir = env), add = TRUE)
  }
  if (!is.data.frame(data)) {
    return(call)
  }
  frame <- data_table_frame(env)
  bound <- bind_held_keys(frame, keys)
  on.exit(unbind_held_keys(frame, bound), add = TRUE)
  names <- names(keys)[rlang::env_has(env, names(keys), inherit = TRUE)]
  for (scope in scopes) {
    bind_variables(scope, names, env)
  }
  call
}

# `show_j_columns()` has data.table bind every column in `frame`.
bind_held_keys <- function(frame, keys) {
  bound <- list()
  if (identical(frame, emptyenv())) {
    return(bound)
  }
  for (key in names(keys)) {
    column <- frame[[key]]
    # Anything but the column is the summary's own assignment, or the value an
    # enclosing call has bound.
    if (rlang::is_reference(column, .subset2(frame$.SDall, key))) {
      value <- frame[[keys[[key]]]]
      assign(key, value, envir = frame)
      bound[[key]] <- list(column = column, value = value)
    }
  }
  bound
}

unbind_held_keys <- function(frame, bound) {
  for (key in names(bound)) {
    # `call` can have assigned the name itself.
    if (rlang::is_reference(frame[[key]], bound[[key]]$value)) {
      assign(key, bound[[key]]$column, envir = frame)
    }
  }
}
