# Every function that registers an exit action or changes interrupt
# suspension, and what it calls to do so. Which of them an interrupt or time
# limit can leave before the action runs is a reading of each site against
# `design/architecture.md`'s *Exit actions and interrupt suspension*, not a
# property a scan can decide, so this gate only keeps that reading complete: a
# new site moves the snapshot, and is placed under the section before the
# snapshot is accepted.
#
# It reads the loaded namespace for the reason `helper-namespace-walk.R`'s
# header gives, and takes its enumeration and visitor from there.

# The exit-action and suspension calls below `expr`: the base primitives by
# name, `tryCatch()` only with a `finally` argument, and a scoped helper only
# when qualified, since an unqualified `local_*()` or `with_*()` cannot be told
# from a package function of that name.
exit_action_targets <- function(expr) {
  targets <- character()
  base <- c("on.exit", "reg.finalizer", "suspendInterrupts", "allowInterrupts")
  visit_calls(expr, function(node) {
    head <- node[[1L]]
    qualified <- is.call(head) && length(head) == 3L &&
      as.character(head[[1L]]) %in% c("::", ":::")
    name <- if (is.name(head)) {
      as.character(head)
    } else if (qualified) {
      as.character(head[[3L]])
    } else {
      return(invisible(NULL))
    }
    target <- if (qualified) {
      paste0(as.character(head[[2L]]), "::", name)
    } else {
      name
    }
    if (name %in% base) {
      targets[[length(targets) + 1L]] <<- target
    } else if (identical(name, "tryCatch") && "finally" %in% names(node)) {
      targets[[length(targets) + 1L]] <<- paste0(target, "(finally = )")
    } else if (qualified && grepl("^((local|with|scoped)_|defer)", name)) {
      targets[[length(targets) + 1L]] <<- target
    }
  })
  sort(unique(targets))
}

test_that("functions registering an exit action or changing suspension", {
  ns <- asNamespace("marginplyr")
  sites <- character()
  for (name in namespace_functions(ns)) {
    targets <- exit_action_targets(body(get(name, envir = ns)))
    if (length(targets) > 0L) {
      sites[[length(sites) + 1L]] <- paste0(
        name, ": ", paste(targets, collapse = ", ")
      )
    }
  }
  expect_snapshot(cat(sort(sites), sep = "\n"))
})

test_that("the exit-action scan recognizes each spelling it reads", {
  # Over synthetic bodies, because a site written beside this file for the
  # purpose would be in no namespace the gate walks.
  body <- quote({
    on.exit(f())
    base::suspendInterrupts(g())
    tryCatch(h(), finally = i())
    tryCatch(h(), error = identity)
    rlang::local_options(x = 1)
    withr::defer(j())
    local_options(x = 1)
    function() allowInterrupts(k())
  })
  expect_identical(exit_action_targets(body), c(
    "allowInterrupts", "base::suspendInterrupts", "on.exit",
    "rlang::local_options", "tryCatch(finally = )", "withr::defer"
  ))
})
