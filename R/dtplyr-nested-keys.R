# On dtplyr, the grouping keys that a call nested in a summary of `.SD` reads
# beside its data (ADR 0044, amendment for #2219).

# The column names data.table locks in the frame it evaluates a `j` in.
data_table_locked_names <- function() {
  c(".N", ".I", ".SD", ".SDall", ".GRP", ".NGRP", ".BY", ".xSD", ".iSD")
}

# `j` is the call dtplyr built from the summaries of a grouped step, and `vars`
# the step's columns. `keys` holds the name of the `by` column of each key the
# grouping set holds, by the caller's name of the key.
bind_nested_key_reads <- function(j, keys, vars) {
  # data.table refuses an assignment to one of these.
  keys <- keys[!names(keys) %in% data_table_locked_names()]
  if (length(keys) == 0L) {
    return(j)
  }
  used <- new.env(parent = emptyenv())
  used$names <- c(all.names(j), vars)
  for (i in seq_along(j)[-1L]) {
    if (reads_group_columns(j[[i]])) {
      j[[i]] <- rewrite_language(
        j[[i]],
        function(node, state) {
          nested_key_rewrite_step(node, state, keys, used)
        },
        state = list(
          beside = FALSE, bound = FALSE, captured = FALSE, env = NULL,
          scopes = NULL
        )
      )
    }
  }
  j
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
  lookups <- c("get", "get0", "mget", "eval", "evalq")
  may_read <- function(node, state) {
    if (is.character(node)) {
      named <- vapply(names, function(name) {
        any(grepl(name, node, fixed = TRUE))
      }, logical(1))
      return(list(value = if (any(named)) TRUE))
    }
    if (is.symbol(node)) {
      return(list(value = if (as.character(node) %in% names) TRUE))
    }
    if (is.call(node) && !rlang::is_quosure(node) &&
          (rlang::is_call(node, lookups) || is_computed_pronoun_read(node))) {
      return(list(value = TRUE))
    }
    list(parts = nested_node_parts(node))
  }
  isTRUE(search_language(
    as.call(c(list(quote(list)), parts)), may_read, first = TRUE
  ))
}

# `node` is no quosure.
is_computed_pronoun_read <- function(node) {
  rlang::is_call(node, "[[", n = 2L) && rlang::is_symbol(node[[2L]], ".data") &&
    is.language(node[[3L]])
}

# One node of `bind_nested_key_reads()`, as `rewrite_language()` enters it. In
# `state`, `beside` says that a call the pass rewrites evaluates `node` beside
# its data, `bound` that this call is a data-mask verb, `captured` that rlang
# captures `node` there, and `env` is the environment of the quosure `node`
# stands in. `scopes` collects, for the nearest such call, the environment given
# to each quosure in it. `used$names` holds the names a generated one must
# differ from.
nested_key_rewrite_step <- function(node, state, keys, used) {
  if (!rlang::is_call(node)) {
    return(list(value = node))
  }
  if (rlang::is_quosure(node)) {
    return(nested_quosure_step(node, state))
  }
  if (rlang::is_call(node, "(", n = 1L)) {
    return(list(
      map = function(rewrite) {
        node[2L] <- list(rewrite(node[[2L]], state))
        node
      },
      finish = identity
    ))
  }
  if (state$beside) {
    read <- nested_pronoun_read(node, state, keys)
    if (!is.null(read)) {
      return(list(value = read))
    }
  }
  if (is_dtplyr_literal_call(node)) {
    return(list(
      map = function(rewrite) {
        node[[2L]][[2L]] <- rewrite(node[[2L]][[2L]], state)
        node
      },
      finish = identity
    ))
  }
  args <- static_call_args(node)
  if (length(args) == 2L && !rlang::is_missing(args[[2L]]) &&
        is_magrittr_pipe(node)) {
    return(nested_pipe_step(node, state, keys))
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
    # A data-mask verb captures all that is written in its arguments.
    if (!is.null(independent_mask_input(node))) {
      inner$bound <- inner$captured <- TRUE
    }
  }
  # The call an assignment writes to is no read.
  target <- if (rlang::is_call(node, c("<-", "<<-", "=")) &&
                  length(args) > 0L && is.call(args[[1L]])) {
    1L
  }
  list(
    map = function(rewrite) {
      rewrite_evaluated_call_parts(
        node, function(part) rewrite(part, state),
        rewrite_at = function(index) {
          function(part) {
            if (index %in% target) {
              return(part)
            }
            rewrite(part, if (index == input) state else inner)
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
nested_quosure_step <- function(quosure, state) {
  env <- rlang::quo_get_env(quosure)
  inside <- state
  inside$captured <- FALSE
  inside$env <- env
  list(
    map = function(rewrite) {
      rlang::quo_set_expr(quosure, rewrite(rlang::quo_get_expr(quosure),
                                           inside))
    },
    finish = function(quosure) {
      if (!state$beside) {
        return(quosure)
      }
      scope <- new.env(parent = env)
      state$scopes$found <- c(state$scopes$found, list(scope))
      rlang::quo_set_env(quosure, scope)
    }
  )
}

# What a read through `.data` becomes beside nested data, which does not hold
# the key, or `NULL` where `node` is no such read of a key. dtplyr writes the
# bare name, but does not see into the head that hides a nested verb.
nested_pronoun_read <- function(node, state, keys) {
  if (!rlang::is_call(node, c("$", "[["), n = 2L) ||
        !rlang::is_symbol(node[[2L]], ".data")) {
    return(NULL)
  }
  if (is_computed_pronoun_read(node) && is.environment(state$env)) {
    name <- tryCatch(
      eval(node[[3L]], state$env),
      error = function(cnd) unless_time_limit(cnd, NULL)
    )
  } else if (is_computed_pronoun_read(node)) {
    # rlang evaluates the index where it captures the argument.
    return(if (state$captured) {
      call("!", call("!", rlang::call2(
        marginplyr_private_call("nested_pronoun_column"), node[[3L]],
        names(keys)
      )))
    })
  } else {
    name <- node[[3L]]
    if (is.symbol(name)) name <- as.character(name)
  }
  if (rlang::is_string(name) && name %in% names(keys)) rlang::sym(name)
}

nested_pronoun_column <- function(name, keys) {
  if (rlang::is_string(name) && name %in% keys) {
    rlang::sym(name)
  } else {
    call("[[", quote(.data), name)
  }
}

# The position of the data beside which `expr` evaluates its other arguments,
# or `0L`. It is a data frame only where `read_beside_held_keys()` finds it so.
nested_data_input <- function(expr) {
  name <- static_call_name(expr)
  namespace <- static_call_ns(expr)
  # `[` names no argument, and its data comes first.
  formal <- if (identical(name, "[")) "" else independent_mask_input(expr)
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
      if (!(assigns && is.call(args[[left]]))) {
        args[[left]] <- rewrite(args[[left]], state)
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

# The call that a magrittr pipe evaluates for `step`, a call on its right.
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
#
# The binding is replaced and put back rather than hidden by an environment
# below data.table's frame, where an assignment in `call` would be lost.
read_beside_held_keys <- function(call, data, keys, name = NULL,
                                  scopes = list()) {
  env <- parent.frame()
  # Before the keys are bound, `data` is evaluated and still reads the rows.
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

# Answers, for `unbind_held_keys()`, what each key bound here was and is.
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
