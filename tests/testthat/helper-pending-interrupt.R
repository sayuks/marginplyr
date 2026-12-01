# A copy of `fn` in which an interrupt is marked pending and delivered at
# chosen calls, for the hazard `design/architecture.md`'s *Exit actions and
# interrupt suspension* describes. R can deliver a pending interrupt at a call
# made outside a suspension, but where it polls differs by platform and build,
# so these shadows decide delivery instead and no real interrupt is ever left
# pending.
#
# In the copy, each call named in `pends` marks an interrupt pending when it
# returns. Each call named in `polls`, and `suspendInterrupts()`, raises a
# marked interrupt on entry while no shadowed `suspendInterrupts()` is active.
# Only calls written in `fn`'s own body, or in a function it defines, see the
# shadows. The copy is not a namespace function, so a frame walk that looks for
# package frames does not find it.
#
# Returns the copy as `fn`, `pend()` to mark an interrupt from inside a call,
# and `deliver()` to raise one still marked, as R's next poll would.
shadow_pending_interrupt <- function(fn, pends = character(),
                                     polls = character()) {
  original <- environment(fn)
  state <- new.env(parent = emptyenv())
  state$pending <- FALSE
  state$depth <- 0L
  pend <- function() {
    state$pending <- TRUE
    invisible(NULL)
  }
  deliver <- function() {
    if (state$pending && state$depth == 0L) {
      state$pending <- FALSE
      rlang::interrupt()
    }
    invisible(NULL)
  }
  shadows <- list(suspendInterrupts = function(expr) {
    deliver()
    state$depth <- state$depth + 1L
    on.exit({
      state$depth <- state$depth - 1L
    })
    base::suspendInterrupts(expr)
  })
  for (name in pends) {
    shadows[[name]] <- local({
      real <- get(name, envir = original, mode = "function")
      function(...) {
        value <- real(...)
        pend()
        value
      }
    })
  }
  for (name in polls) {
    shadows[[name]] <- local({
      real <- get(name, envir = original, mode = "function")
      function(...) {
        deliver()
        real(...)
      }
    })
  }
  environment(fn) <- list2env(shadows, parent = original)
  list(fn = fn, pend = pend, deliver = deliver)
}
