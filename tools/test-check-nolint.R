# Runs tools/check-nolint.R over fixture files in a disposable directory with
# lintr's default linters.
# The markers are assembled with `marker()` so that this file holds none.
expect <- function(ok, detail) if (!isTRUE(ok)) stop(detail, call. = FALSE)
source("tools/check-nolint.R")

marker <- function(rest) paste0("# no", "lint", rest)
t_and_f <- function(form, reason = " reason") {
  marker(paste0(form, ": T_and_F_symbol_linter.", reason))
}

local({
  workspace <- tempfile("check-nolint-")
  dir.create(file.path(workspace, "R"), recursive = TRUE)
  on.exit(unlink(workspace, recursive = TRUE), add = TRUE)
  writeLines("linters <- lintr::linters_with_defaults()",
             file.path(workspace, ".lintr.R"))

  long <- paste0("x <- \"", strrep("a", 70), "\"")
  short <- paste0("y <- \"", strrep("b", 30), "\"")
  # Past the limit with only its other name left in the marker.
  kept_long <- paste0("x <- c(T, \"", strrep("c", 50), "\")")
  # Exactly at the limit once only `line_length_linter` and its comma go.
  exact_long <- paste0("x <- c(T, \"", strrep("e", 35), "\")")
  roxy_table <- paste0("#' | col | ", strrep("x", 72), " |")
  roxy_prose <- paste0("#' ", strrep("x", 80))
  cases <- list(
    live = paste("x <- T", t_and_f("")),
    inert = paste("x <- TRUE", t_and_f("")),
    abbreviated = paste("x <- T", marker(": T_and. reason")),
    unknown = paste("x <- T",
                    marker(": T_and_F_symbol_linter, no_such_linter. reason")),
    bare_live = paste("x <- T", marker("")),
    unterminated_live = paste("x <- T", marker(": T_and_F_symbol_linter")),
    bare_start_live = c(marker(" start"), "x <- T", marker(" end")),
    bare_next_live = c(marker(" next"), "x <- T"),
    bare_inert = paste("x <- TRUE", marker("")),
    block_live = c(t_and_f(" start"), "x <- T", "y <- F", marker(" end")),
    block_inert = c(t_and_f(" start"), "x <- TRUE", marker(" end")),
    next_live = c(t_and_f(" next"), "x <- T"),
    redundant = c(
      t_and_f(" start"), paste("x <- T", t_and_f("")), "y <- F", marker(" end")
    ),
    long_live = c(
      "# reason",
      paste(long, "# extended past the limit", marker(": line_length_linter."))
    ),
    long_lengthened = c(
      "# reason",
      paste(short, marker(": line_length_linter, T_and_F_symbol_linter."))
    ),
    long_kept = c(
      "# reason",
      paste(kept_long, marker(": T_and_F_symbol_linter, line_length_linter."))
    ),
    bare_redundant = c(
      t_and_f(" start"), paste("x <- T", marker("")), marker(" end")
    ),
    long_reasoned = paste(
      paste0("z <- \"", strrep("d", 50), "\""),
      marker(": line_length_linter. the reason")
    ),
    long_unspaced = c(
      "# reason",
      paste(exact_long, marker(":T_and_F_symbol_linter,line_length_linter."))
    ),
    reason_trailing = paste("x <- T", t_and_f("", " trailing reason")),
    reason_preceding = c(
      "# preceding reason", paste("x <- T", t_and_f("", ""))
    ),
    reason_missing = paste("x <- T", t_and_f("", "")),
    reason_empty_comment = c("#", paste("x <- T", t_and_f("", ""))),
    reason_roxygen_table = paste(roxy_table, marker(": line_length_linter.")),
    reason_roxygen_prose = paste(roxy_prose, marker(": line_length_linter.")),
    reason_roxygen_prev = c("#' docs", paste("x <- T", t_and_f("", ""))),
    reason_consecutive = c(
      "# shared comment covers only the immediately following marker",
      paste("x <- T", t_and_f("", "")),
      paste("y <- F", t_and_f("", ""))
    ),
    reason_block_preceding = c(
      "# block reason", t_and_f(" start", ""), "x <- T", marker(" end")
    ),
    reason_block_missing = c(t_and_f(" start", ""), "x <- T", marker(" end")),
    reason_next_missing = c(t_and_f(" next", ""), "x <- T")
  )
  for (name in names(cases)) {
    writeLines(cases[[name]], file.path(workspace, "R", paste0(name, ".R")))
  }
  writeLines("x <- T", file.path(workspace, "R", "unmarked.R"))
  expect(nchar(cases$long_lengthened[[2L]]) > 80L && nchar(short) <= 80L,
         "the lengthened fixture must pass the limit only with its marker")

  reported <- check_nolint(workspace)
  key <- paste(basename(reported$file), reported$line, reported$linter)
  expected <- c(
    "inert.R 1 T_and_F_symbol_linter",
    "unknown.R 1 no_such_linter",
    "bare_live.R 1 <all>",
    "bare_inert.R 1 <all>",
    "unterminated_live.R 1 <all>",
    "bare_start_live.R 1 <all>",
    "bare_next_live.R 1 <all>",
    "block_inert.R 1 T_and_F_symbol_linter",
    "redundant.R 2 T_and_F_symbol_linter",
    "long_lengthened.R 2 line_length_linter",
    "long_lengthened.R 2 T_and_F_symbol_linter",
    "bare_redundant.R 1 T_and_F_symbol_linter",
    "bare_redundant.R 2 <all>",
    "long_reasoned.R 1 line_length_linter",
    "long_unspaced.R 2 line_length_linter",
    "reason_missing.R 1 <no-reason>",
    "reason_empty_comment.R 2 <no-reason>",
    "reason_roxygen_prose.R 1 <no-reason>",
    "reason_roxygen_prev.R 2 <no-reason>",
    "reason_consecutive.R 3 <no-reason>",
    "reason_block_missing.R 1 <no-reason>",
    "reason_next_missing.R 1 <no-reason>"
  )
  expect(setequal(key, expected), paste0(
    "check_nolint() reported:\n  ", paste(key, collapse = "\n  "),
    "\nexpected:\n  ", paste(expected, collapse = "\n  ")
  ))

  # The scan reaches tools/ and .github/, and never investigation/.
  for (directory in c("tools", ".github/scripts", "investigation")) {
    dir.create(file.path(workspace, directory), recursive = TRUE)
    writeLines(cases$inert, file.path(workspace, directory, "inert.R"))
  }
  scanned <- nolint_candidate_files(workspace)
  expect(all(c("tools/inert.R", ".github/scripts/inert.R") %in% scanned),
         "tools/ and .github/ must be scanned")
  expect(!any(startsWith(scanned, "investigation/")),
         "investigation/ must not be scanned")
})

# A lintr that drops an internal this script calls stops the check.
refused <- tryCatch(lintr_internal("parse_exclusions", "no_such_argument"),
                    error = conditionMessage)
expect(grepl("no longer takes no_such_argument", refused, fixed = TRUE),
       "a missing internal argument must stop the check")
refused <- tryCatch(lintr_internal("no_such_internal"),
                    error = conditionMessage)
expect(grepl("has no internal", refused, fixed = TRUE),
       "a missing internal must stop the check")

# Neither this file nor the script holds a marker of its own.
own <- unlist(lapply(c("tools/check-nolint.R", "tools/test-check-nolint.R"),
                     readLines))
expect(!any(grepl(marker_patterns()$exclude, own, perl = TRUE)),
       "the check and its test must hold no marker")

cat(
  "check-nolint reports each inert name, each unnamed marker, ",
  "each unreasoned marker, and no live reasoned marker.\n",
  sep = ""
)
