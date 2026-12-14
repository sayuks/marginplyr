# Exercise tools/hunt/journal-results.R and tools/hunt/hunt-records.R on a
# scratch hunt: a journal with one finder return of two candidates and one
# refuter return, two `args` files naming two lanes and two groups, one group
# holding both candidates, and a `## known` section on one candidate. The
# table, the `no return` lines, the counts and the coverage sections are
# what `hunt-records.R` prints; neither script writes outside SCRATCH.
journal_results <- normalizePath("tools/hunt/journal-results.R")
hunt_records <- normalizePath("tools/hunt/hunt-records.R")
rscript <- file.path(R.home("bin"), "Rscript")
expect <- function(ok, detail) if (!isTRUE(ok)) stop(detail, call. = FALSE)
run <- function(script, ...) {
  output <- suppressWarnings(
    system2(rscript, c(shQuote(script), ...), stdout = TRUE, stderr = TRUE)
  )
  status <- attr(output, "status")
  list(
    status = if (is.null(status)) 0L else status,
    output = output,
    text = paste(output, collapse = "\n")
  )
}
has <- function(result, fragment) {
  expect(
    grepl(fragment, result$text, fixed = TRUE),
    paste0("Missing `", fragment, "` in:\n", result$text)
  )
}
row_of <- function(result, id) {
  rows <- grep(paste0("^\\| ", id, " \\|"), result$output, value = TRUE)
  expect(
    length(rows) == 1L,
    paste0("No single row for ", id, ":\n", result$text)
  )
  trimws(strsplit(rows, "|", fixed = TRUE)[[1L]][-1L])
}
as_json <- function(value) {
  jsonlite::toJSON(value, auto_unbox = TRUE, null = "null")
}

workspace <- tempfile("hunt-records-")
scratch <- file.path(workspace, "scratch")
dir.create(file.path(scratch, "args"), recursive = TRUE)

candidate <- function(title, severity, direction) {
  list(
    title = title, severity = severity, direction = direction,
    cause_function = "cause()", repro_code = c("x <- 1", "## not a field")
  )
}
journal <- file.path(workspace, "journal.jsonl")
writeLines(c(
  as_json(list(type = "started", label = "lane A: first", phase = "Find")),
  as_json(list(
    type = "result",
    result = list(
      lane = "A",
      candidates = list(
        candidate("first", "P2", "wrong_value"),
        candidate("second", "P3", "wrong_refusal")
      ),
      not_reproduced = list("odd one", "another"),
      covered = list("verbs read"),
      not_covered = list("joins"),
      lane_notes = "short notes"
    )
  )),
  as_json(list(
    type = "result",
    result = list(id = "LA-1", verdict = "stands", model_used = "opus")
  ))
), journal)
writeLines(
  as_json(list(scratch = scratch, lanes = list(
    list(id = "A", name = "first lane", model = "sonnet", effort = "high"),
    list(id = "B", name = "second lane", model = "sonnet", effort = "high")
  ))),
  file.path(scratch, "args", "01-find.json")
)
writeLines(
  as_json(list(scratch = scratch, groups = list(
    list(id = "LA-1", refuter = "fable", members = list("LA-1", "LA-2")),
    list(id = "LB-1", refuter = "opus", members = list("LB-1"))
  ))),
  file.path(scratch, "args", "02-verify.json")
)
# A later file's entry replaces an earlier one's with the same id.
writeLines(
  as_json(list(scratch = scratch, lanes = list(
    list(id = "A", name = "first lane", model = "opus", effort = "high")
  ))),
  file.path(scratch, "args", "03-find.json")
)
writeLines(
  c("Planned: 2 lanes, 2 groups.", "Second line."),
  file.path(scratch, "plan.md")
)

parsed <- run(journal_results, shQuote(scratch), shQuote(journal))
expect(parsed$status == 0L, parsed$text)
first_file <- file.path(scratch, "cands", "LA-1.md")
second_file <- file.path(scratch, "cands", "LA-2.md")
expect(
  file.exists(first_file) && file.exists(second_file),
  "journal-results.R wrote no candidate files"
)
expect(
  any(readLines(first_file) == "## lane") && "A" %in% readLines(first_file),
  "A candidate file does not name its lane"
)
coverage_file <- file.path(scratch, "lanes", "A", "coverage.md")
expect(file.exists(coverage_file), "journal-results.R wrote no coverage.md")
coverage_lines <- readLines(coverage_file)
for (field in c("not_reproduced", "covered", "not_covered", "lane_notes")) {
  expect(
    paste("##", field) %in% coverage_lines,
    paste("coverage.md has no", field, "section")
  )
}

writeLines(
  c(
    readLines(first_file), "", "## known", "",
    "- #11 (OPEN; bug) one [matched: cause]",
    "- #12 (CLOSED, COMPLETED; bug) two [matched: cause]",
    "- #13 (CLOSED, NOT_PLANNED; wontfix) three [matched: cause]", "",
    "- `cause`: in no note, test or ADR"
  ),
  first_file
)

before <- list.files(workspace, recursive = TRUE, all.files = TRUE)
mtimes <- file.mtime(file.path(workspace, before))
records <- run(hunt_records, shQuote(scratch))
expect(records$status == 0L, records$text)
after <- list.files(workspace, recursive = TRUE, all.files = TRUE)
expect(
  identical(before, after) &&
    identical(mtimes, file.mtime(file.path(workspace, before))),
  "hunt-records.R changed a file"
)

# Rows: lane, the lane's latest model, severity, direction, the lookup split
# and the group's id, refuter and verdict.
expect(
  identical(
    row_of(records, "LA-1"),
    c("LA-1", "A", "opus", "P2", "wrong_value", "1 open, 2 closed",
      "LA-1", "fable", "stands")
  ),
  paste(row_of(records, "LA-1"), collapse = " / ")
)
expect(
  identical(
    row_of(records, "LA-2"),
    c("LA-2", "A", "opus", "P3", "wrong_refusal", "no lookup",
      "LA-1", "fable", "stands")
  ),
  paste(row_of(records, "LA-2"), collapse = " / ")
)
has(records, "lane B: no return")
has(records, "group LB-1: no return")
expect(
  !grepl("lane A: no return", records$text, fixed = TRUE) &&
    !grepl("group LA-1: no return", records$text, fixed = TRUE),
  records$text
)
has(records, "2 lanes, 2 groups")
has(records, "Planned: 2 lanes, 2 groups.")
has(records, "Second line.")
for (fragment in c(
  "A", "odd one", "another", "verbs read", "joins", "short notes"
)) {
  has(records, fragment)
}
has(records, "### A")
has(records, "#### not_covered")

# No refutation file, no group and no plan: the row says so and the script
# still exits 0.
unlink(file.path(scratch, "refs"), recursive = TRUE)
unlink(file.path(scratch, "plan.md"))
writeLines(
  as_json(list(scratch = scratch, groups = list(
    list(id = "LA-1", refuter = "fable", members = list("LA-1"))
  ))),
  file.path(scratch, "args", "02-verify.json")
)
bare <- run(hunt_records, shQuote(scratch))
expect(bare$status == 0L, bare$text)
expect(
  identical(row_of(bare, "LA-1")[7:9], c("LA-1", "fable", "no refutation")),
  paste(row_of(bare, "LA-1"), collapse = " / ")
)
expect(
  identical(row_of(bare, "LA-2")[6:9], c("no lookup", "-", "-",
                                         "no refutation")),
  paste(row_of(bare, "LA-2"), collapse = " / ")
)
has(bare, "group LA-1: no return")
cat("Hunt records fixtures passed.\n")
