# A time limit that expires where it is called, standing in for a round trip
# longer than the caller's bound. A test calls it from inside the statement it
# is about, so that it is that statement, and nothing planned before it, that
# the limit lands on. The wait evaluates R rather than sleeping because R
# checks a limit while evaluating, and off Windows a sleep that outlasts it
# does not deliver it.
# The loop after the wait is for a process stalled across the wait's end,
# which leaves it before R has checked the expired limit. It counts
# evaluations, not time, since a second stall could end a timed wait the same
# way: R polls about once in a thousand of them, and R_CheckTimeLimits() skips
# several polls between two time checks. Inside an interrupt suspension no
# poll happens, and the call returns with the limit undelivered.
expire_time_limit <- function() {
  setTimeLimit(elapsed = 0.1, transient = TRUE)
  deadline <- proc.time()[["elapsed"]] + 0.5
  while (proc.time()[["elapsed"]] < deadline) NULL
  for (i in seq_len(1e4)) NULL
}

# Evaluates `code`, in which `expire_time_limit()` is reached, and returns
# what it raised, or `NULL` when it returned. R's byte compiler catches every
# error raised while it compiles a closure, a time limit among them, and
# `load_all()` leaves the package's closures for it to compile on first use,
# so it is switched off here: the package's own handlers are then the only
# ones the limit can reach.
catch_time_limited <- function(code) {
  inner <- function() {
    jit <- compiler::enableJIT(0)
    on.exit({
      setTimeLimit(elapsed = Inf)
      compiler::enableJIT(jit)
    })
    tryCatch({
      allowInterrupts(code)
      NULL
    }, error = identity)
  }
  with_rlang_options_restored(suspendInterrupts(inner()))
}

# Evaluates `code`, then puts back the options rlang sets for its own calls. A
# time limit or an interrupt landing inside `rlang::abort()` can leave them
# set, and a later backtrace in the same process then fails (#2198). The
# restore runs suspended for the reason `design/architecture.md`'s *Exit
# actions and interrupt suspension* gives. Options outside the prefix are not
# put back, because dbplyr counts the names it generates in some of them.
with_rlang_options_restored <- function(code) {
  rlang_options <- function() {
    all <- options()
    all[startsWith(names(all), "rlang:::")]
  }
  inner <- function() {
    old <- rlang_options()
    on.exit({
      set <- names(rlang_options())
      options(stats::setNames(vector("list", length(set)), set))
      options(old)
    })
    allowInterrupts(code)
  }
  suspendInterrupts(inner())
}

# R's own message for an expired elapsed limit, in the session's language. A
# `stop()` with it stands in for a limit `R_ProcessEvents()` delivers inside a
# suspension, which no test can schedule.
time_limit_message <- function() {
  gettext("reached elapsed time limit", domain = "R")
}
