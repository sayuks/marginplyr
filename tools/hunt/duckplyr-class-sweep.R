#!/usr/bin/env Rscript
# Which column classes does a Margin verb return differently for a duckplyr
# frame than for the plain data frame of the same rows?
# `design/agents/bug-hunt.md` says when to run it.
#
#   Rscript tools/hunt/duckplyr-class-sweep.R LIBRARY
#   Rscript tools/hunt/duckplyr-class-sweep.R LIBRARY attached
#
# LIBRARY is the private library holding the pinned build (step 1). Each probe
# puts one class in one role (a Margin dimension under the default label and
# under a typed-missing one, a fixed `.by` key, a summary value, a column an
# expansion carries) on a frame built two ways: by
# `duckplyr::as_duckdb_tibble()`, and by a `mutate()` duckplyr evaluates in R,
# which is the only way a frame holds a class DuckDB has no type for. ADR
# 0044's reference for a duckplyr frame is the same call on the plain data
# frame, so that call is the oracle. A miss is a probe whose columns are not
# `identical()` to the oracle's, or that fails where the oracle returns.
#
# With `attached`, the question is whether `duckplyr::methods_overwrite()`,
# which `library(duckplyr)` calls, changes what a Margin verb or
# `inspect_grouping()` returns for any local input (#2152). The oracle is the
# same call on the same frame before `methods_overwrite()`, and a miss is a
# probe whose class or columns, or whose error, differ from it.
args <- commandArgs(trailingOnly = TRUE)
.libPaths(c(args[[1L]], .libPaths()))
Sys.setenv(DUCKPLYR_FALLBACK_COLLECT = "0", DUCKPLYR_FALLBACK_AUTOUPLOAD = "0")
options(duckdb.home = file.path(tempdir(), "duckdb"))
suppressMessages({
  library(marginplyr)
  library(dplyr)
})

# Four values per class, alternating, so a key has two groups.
optional <- function(package, value) {
  if (nzchar(system.file(package = package))) value()
}
classes <- Filter(Negate(is.null), list(
  integer = c(1L, 2L, 1L, 2L),
  double = c(1.5, 2.5, 1.5, 2.5),
  character = c("p", "q", "p", "q"),
  logical = c(TRUE, FALSE, TRUE, FALSE),
  factor = factor(c("p", "q", "p", "q"), levels = c("q", "p", "r")),
  factor_na_level = factor(c("p", NA, "p", NA), exclude = NULL),
  ordered = factor(c("p", "q", "p", "q"), ordered = TRUE),
  Date = as.Date(c("2026-01-01", "2026-01-02", "2026-01-01", "2026-01-02")),
  POSIXct = as.POSIXct(c(0, 3600, 0, 3600), origin = "1970-01-01", tz = "UTC"),
  difftime_mins = as.difftime(c(1, 2, 1, 2), units = "mins"),
  difftime_days = as.difftime(c(1, 2, 1, 2), units = "days"),
  latin1 = iconv(c("é", "q", "é", "q"), "UTF-8", "latin1"),
  integer64 = optional("bit64", function() bit64::as.integer64(c(1, 2, 1, 2))),
  hms = optional("hms", function() hms::hms(c(60, 120, 60, 120)))
))

plain <- data.frame(g = c("a", "a", "b", "b"), v = c(1, 2, 3, 4))
builders <- list(
  converted = function(value) {
    out <- plain
    out$z <- value
    duckplyr::as_duckdb_tibble(out)
  },
  evaluated = function(value) {
    mutate(duckplyr::as_duckdb_tibble(plain), z = identity(value))
  }
)
calls <- list(
  dimension = function(input) {
    summarize_with_margins(input, n = sum(v), .grouping = rollup(z))
  },
  dimension_null_label = function(input) {
    summarize_with_margins(
      input, n = sum(v), .grouping = rollup(z), .margin_label = NULL
    )
  },
  key = function(input) {
    summarize_with_margins(input, n = sum(v), .by = z, .grouping = rollup(g))
  },
  summary = function(input) {
    summarize_with_margins(input, m = dplyr::first(z), .grouping = rollup(g))
  },
  expand_dimension = function(input) {
    expand_with_margins(input, .grouping = rollup(z))
  },
  expand_carried = function(input) {
    expand_with_margins(input, .grouping = rollup(g))
  }
)
if (identical(args[-1L], "attached")) {
  on_data_frame <- function(value) {
    out <- plain
    out$z <- value
    out
  }
  builders <- c(builders, list(
    data_frame = on_data_frame,
    tibble = function(value) tibble::as_tibble(on_data_frame(value)),
    data_table = function(value) {
      data.table::as.data.table(on_data_frame(value))
    },
    sf = function(value) {
      out <- on_data_frame(value)
      out$x <- out$y <- c(1, 2, 3, 4)
      sf::st_as_sf(out, coords = c("x", "y"))
    }
  ))
  calls <- c(calls, list(
    share = function(input) {
      summarize_with_margins(
        input, n = sum(v), p = share_of_total(n), .grouping = rollup(z)
      )
    },
    sorted = function(input) {
      summarize_with_margins(
        input, n = n(), a = any(v > 1), .grouping = cube(g, z),
        .sort = "last"
      )
    },
    expand_sorted = function(input) {
      expand_with_margins(input, .grouping = rollup(z), .sort = "first")
    },
    expand_null_label = function(input) {
      expand_with_margins(input, .grouping = rollup(z), .margin_label = NULL)
    },
    nest = function(input) nest_with_margins(input, .grouping = rollup(z)),
    nest_null_label = function(input) {
      nest_with_margins(input, .grouping = rollup(z), .margin_label = NULL)
    },
    nest_by = function(input) {
      nest_by_with_margins(input, .grouping = rollup(z))
    },
    nest_by_null_label = function(input) {
      nest_by_with_margins(input, .grouping = rollup(z), .margin_label = NULL)
    },
    inspect = function(input) {
      inspect_grouping(input, .grouping = rollup(where(is.numeric)))
    }
  ))
  attached_outcome <- function(expr) {
    tryCatch(
      if (is.data.frame(expr)) list(class(expr), as.list(expr)) else expr,
      error = function(cnd) {
        paste(class(cnd)[[1L]], gsub("\\s+", " ", conditionMessage(cnd)))
      }
    )
  }
  frames <- list()
  for (class in names(classes)) {
    for (builder in names(builders)) {
      frame <- tryCatch({
        built <- builders[[builder]](classes[[class]])
        # A frame duckplyr cannot hold fails here, not in the Margin verb.
        length(built$z)
        built
      }, error = function(cnd) NULL)
      if (is.null(frame)) {
        cat(sprintf("%-16s %-10s | not built\n", class, builder))
      } else {
        frames[[sprintf("%-16s %-10s", class, builder)]] <- frame
      }
    }
  }
  sweep <- function() {
    lapply(frames, function(frame) {
      lapply(calls, function(call) attached_outcome(call(frame)))
    })
  }
  before <- sweep()
  suppressMessages(duckplyr::methods_overwrite())
  after <- sweep()
  misses <- errors <- 0L
  for (frame in names(frames)) {
    for (role in names(calls)) {
      oracle <- before[[frame]][[role]]
      margin <- after[[frame]][[role]]
      errors <- errors + (is.character(oracle) && is.character(margin))
      if (!identical(margin, oracle)) {
        misses <- misses + 1L
        cat(sprintf(
          "%s %-20s | MISS | %s\n", frame, role,
          if (is.character(margin)) margin else "result differs"
        ))
      }
    }
  }
  cat(
    misses, "of", length(frames) * length(calls),
    "probes differ once duckplyr's methods are in place;", errors,
    "fail both ways\n"
  )
  quit(status = 0L)
}
outcome <- function(expr) {
  tryCatch(as.list(as.data.frame(expr)), error = function(cnd) {
    substr(gsub("\\s+", " ", conditionMessage(cnd)), 1L, 60L)
  })
}
describe <- function(value, role) {
  if (is.character(value)) {
    return(value)
  }
  column <- value[[if (role %in% "summary") "m" else "z"]]
  paste0(
    paste(class(column), collapse = "/"),
    if (!is.null(attr(column, "units"))) paste0(" ", attr(column, "units"))
  )
}

misses <- 0L
for (class in names(classes)) {
  for (builder in names(builders)) {
    frame <- tryCatch({
      built <- builders[[builder]](classes[[class]])
      # A frame duckplyr cannot hold fails here, not in the Margin verb.
      length(built$z)
      built
    }, error = function(cnd) NULL)
    if (is.null(frame)) {
      cat(sprintf("%-16s %-9s | duckplyr does not hold it\n", class, builder))
      next
    }
    rows <- tibble::as_tibble(as.data.frame(frame))
    for (role in names(calls)) {
      oracle <- outcome(calls[[role]](rows))
      margin <- outcome(calls[[role]](frame))
      miss <- !is.character(oracle) && !identical(margin, oracle)
      misses <- misses + miss
      cat(sprintf(
        "%-16s %-9s %-20s | oracle: %-60s | duckplyr frame: %-60s%s\n",
        class, builder, role, describe(oracle, role), describe(margin, role),
        if (miss) " | MISS" else ""
      ))
    }
  }
}
cat(
  misses,
  "probes whose result on the duckplyr frame is not the plain frame's\n"
)
