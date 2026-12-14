# Run `.github/scripts/report-upstream-verbs.R` against a `gh` stub placed first
# on PATH, and hold what it calls to what that script's header promises: one
# issue per finding, no second issue for a finding already filed, a comment
# when the finding changed, and no call at all where there is nothing to say.
#
# The stub keeps the repository's issues in a state file, so a second run reads
# what the first one wrote, which is how "the run after that files nothing" is
# observed rather than assumed. Run it with:
#
#     Rscript tools/test-upstream-verbs-report.R
expect <- function(ok, detail) if (!isTRUE(ok)) stop(detail, call. = FALSE)
root <- normalizePath(".")
rscript <- file.path(R.home("bin"), "Rscript")
workspace <- tempfile("upstream-verbs-report-")
dir.create(workspace)
on.exit(unlink(workspace, recursive = TRUE), add = TRUE)
stub_dir <- file.path(workspace, "bin")
dir.create(stub_dir)

# The `gh` the script calls. It records every call with the body file's text,
# answers the commands the script uses from `state.json`, and honours
# `--limit`, because a full page is itself a case under test.
stub <- c(
  paste0("#!", rscript),
  'dir <- Sys.getenv("GH_STUB_DIR")',
  "args <- commandArgs(trailingOnly = TRUE)",
  "value <- function(flag) {",
  "  at <- which(args == flag)",
  "  if (length(at) == 0L) NA_character_ else args[[at[[1L]] + 1L]]",
  "}",
  'state_path <- file.path(dir, "state.json")',
  "state <- jsonlite::read_json(state_path)",
  'body_file <- value("--body-file")',
  paste0(
    "body <- if (!is.na(body_file)) ",
    'paste(readLines(body_file, warn = FALSE, encoding = "UTF-8"), ',
    'collapse = "\n")'
  ),
  paste0(
    "call <- list(args = as.list(args), ",
    "body = if (is.null(body)) NA_character_ else body)"
  ),
  paste0(
    "write(jsonlite::toJSON(call, auto_unbox = TRUE, ",
    'null = "null", na = "null"),'
  ),
  '  file.path(dir, "calls.jsonl"), append = TRUE)',
  paste0(
    "save <- function() jsonlite::write_json(state, state_path, ",
    'auto_unbox = TRUE, null = "null", pretty = TRUE)'
  ),
  'if (identical(args[1:2], c("label", "list"))) {',
  paste0(
    "  cat(jsonlite::toJSON(",
    "lapply(state$labels, function(name) list(name = name)), ",
    "auto_unbox = TRUE))"
  ),
  '} else if (identical(args[1:2], c("issue", "list"))) {',
  '  limit <- as.integer(value("--limit"))',
  "  shown <- utils::head(state$issues, limit)",
  '  cat(jsonlite::toJSON(shown, auto_unbox = TRUE, null = "null"))',
  '} else if (identical(args[1:2], c("issue", "create"))) {',
  paste0(
    "  number <- max(c(100L, ",
    "vapply(state$issues, function(issue) issue$number, integer(1)))) + 1L"
  ),
  "  state$issues[[length(state$issues) + 1L]] <- list(",
  paste0(
    '    number = number, title = value("--title"), ',
    'state = "OPEN", stateReason = NULL,'
  ),
  "    closedAt = NULL, body = body, comments = list())",
  "  save()",
  '  cat(sprintf("https://github.com/sayuks/marginplyr/issues/%d\\n", number))',
  '} else if (identical(args[1:2], c("issue", "comment"))) {',
  "  number <- as.integer(args[[3L]])",
  "  for (index in seq_along(state$issues)) {",
  "    if (identical(state$issues[[index]]$number, number)) {",
  paste0(
    "      state$issues[[index]]$comments",
    "[[length(state$issues[[index]]$comments) + 1L]] <- list(body = body)"
  ),
  "    }",
  "  }",
  "  save()",
  paste0(
    '  cat("https://github.com/sayuks/marginplyr/issues/", ',
    'number, "#issuecomment-1\\n", sep = "")'
  ),
  "} else {",
  '  message("gh stub: unexpected call: ", paste(args, collapse = " "))',
  "  quit(status = 2L)",
  "}"
)
writeLines(stub, file.path(stub_dir, "gh"))
Sys.chmod(file.path(stub_dir, "gh"), "755")
state_path <- file.path(workspace, "state.json")
calls_path <- file.path(workspace, "calls.jsonl")

reset <- function(
  labels = c("upstream-verbs", "needs-triage"),
  issues = list()
) {
  unlink(calls_path)
  jsonlite::write_json(
    list(labels = as.list(labels), issues = issues),
    state_path,
    auto_unbox = TRUE,
    null = "null"
  )
}
state <- function() jsonlite::read_json(state_path)
calls <- function() {
  if (!file.exists(calls_path)) return(list())
  lapply(readLines(calls_path), jsonlite::fromJSON, simplifyVector = FALSE)
}
writes <- function() {
  Filter(function(call) {
    args <- unlist(call$args)
    args[[1L]] == "issue" && args[[2L]] %in% c("create", "comment")
  }, calls())
}
creates <- function() {
  Filter(function(call) unlist(call$args)[[2L]] == "create", writes())
}
comments <- function() {
  Filter(function(call) unlist(call$args)[[2L]] == "comment", writes())
}
flag <- function(call, name) {
  args <- unlist(call$args)
  args[[which(args == name)[[1L]] + 1L]]
}
set_issue <- function(number, ...) {
  current <- state()
  for (index in seq_along(current$issues)) {
    if (identical(current$issues[[index]]$number, as.integer(number))) {
      current$issues[[index]] <- utils::modifyList(
        current$issues[[index]],
        list(...)
      )
    }
  }
  jsonlite::write_json(current, state_path, auto_unbox = TRUE, null = "null")
}

installed <- list(
  list(
    package = "dbplyr",
    version = "2.6.0.9000",
    head = TRUE,
    remote = "tidyverse/dbplyr",
    sha = "0123456789abcdef0123456789abcdef01234567"
  ),
  list(
    package = "arrow",
    version = "26.0.1",
    head = FALSE,
    remote = NULL,
    sha = NULL
  )
)
artifact_state <- new.env(parent = emptyenv())
artifact_state$count <- 0L
artifact <- function(findings, status = "findings") {
  artifact_state$count <- artifact_state$count + 1L
  path <- file.path(
    workspace,
    sprintf("upstream-verbs-%02d.json", artifact_state$count)
  )
  jsonlite::write_json(
    list(status = status, installed = installed, findings = findings),
    path,
    auto_unbox = TRUE,
    null = "null"
  )
  path
}
generic_finding <- function(
  generic = "made_up_verb",
  formals = c("x", "..."),
  families = "sqlite",
  classes = "tbl_lazy"
) {
  list(
    kind = "generic",
    generic = generic,
    owner = "dplyr",
    formals = as.list(formals),
    families = as.list(families),
    classes = as.list(classes)
  )
}
family_finding <- function(
  family = "sqlite",
  tokens = "sqlite `filter` in direction A",
  stale = character(),
  message = "boom"
) {
  list(
    kind = "family",
    family = family,
    stale = as.list(stale),
    tests = list(list(
      description = "behaviour: every probe agrees or is listed",
      tokens = as.list(tokens),
      message = message
    ))
  )
}
run_finding <- function(
  reasons = list(list(code = "head-install-failed", subject = "dplyr"))
) {
  list(kind = "run", reasons = reasons)
}

report <- function(
  path,
  filing = "true",
  summary = file.path(workspace, "summary.md")
) {
  unlink(summary)
  result <- processx::run(
    rscript,
    ".github/scripts/report-upstream-verbs.R",
    wd = root,
    error_on_status = FALSE,
    timeout = 120000,
    cleanup_tree = TRUE,
    env = c(
      "current",
      PATH = paste(stub_dir, Sys.getenv("PATH"), sep = .Platform$path.sep),
      GH_STUB_DIR = workspace,
      GITHUB_REPOSITORY = "sayuks/marginplyr",
      GITHUB_STEP_SUMMARY = summary,
      UPSTREAM_VERBS_RESULT = path,
      UPSTREAM_VERBS_FILE = filing
    )
  )
  result$summary <- if (file.exists(summary)) {
    paste(readLines(summary), collapse = "\n")
  } else {
    ""
  }
  result$output <- paste(result$stdout, result$stderr)
  result
}
ok <- function(result) expect(result$status == 0L, result$output)

# A new finding is filed, with both labels, an English title and a body that
# leads with what was installed and ends with the identity marker.
reset()
first <- artifact(list(generic_finding()))
ok(report(first))
expect(length(creates()) == 1L, "A new generic finding is filed once")
made <- creates()[[1L]]
expect(
  flag(made, "--title") == "Upstream verb not in the ledger: made_up_verb",
  flag(made, "--title")
)
expect(
  identical(unlist(made$args)[unlist(made$args) == "--label"] |> length(), 2L),
  "Two labels"
)
expect(
  all(c("needs-triage", "upstream-verbs") %in% unlist(made$args)),
  "Both labels"
)
expect(
  identical(flag(made, "--repo"), "sayuks/marginplyr"),
  "The repository is named"
)
expect(
  grepl(
    "tidyverse/dbplyr@0123456789abcdef0123456789abcdef01234567",
    made$body,
    fixed = TRUE
  ),
  "A commit is written owner/repo@sha"
)
expect(
  regexpr("dbplyr", made$body, fixed = TRUE) <
    regexpr("made_up_verb", made$body, fixed = TRUE),
  "The body leads with what was installed"
)
expect(
  grepl("<!-- upstream-verbs-identity: [0-9a-f]{32} -->\\s*$", made$body),
  "The body ends with a marker"
)

# The same finding a second time produces no write.
reset(issues = state()$issues)
unlink(calls_path)
ok(report(first))
expect(length(writes()) == 0L, "The same finding is not filed twice")

# A changed identity produces a comment, and the run after that none.
changed <- artifact(list(generic_finding(formals = c("x", "y", "..."))))
unlink(calls_path)
ok(report(changed))
expect(
  length(creates()) == 0L && length(comments()) == 1L,
  "A changed identity is a comment"
)
expect(
  identical(
    unlist(comments()[[1L]]$args)[[3L]],
    as.character(state()$issues[[1L]]$number)
  ),
  "The comment goes to the issue already filed"
)
unlink(calls_path)
ok(report(changed))
expect(length(writes()) == 0L, "The comment's marker is the new latest")

# A second failing cell in a family already reported is a comment.
reset()
ok(report(artifact(list(family_finding()))))
expect(length(creates()) == 1L, "A family finding is filed")
expect(
  flag(creates()[[1L]], "--title") ==
    "The verb ledger fails at upstream head: sqlite",
  "Family title"
)
unlink(calls_path)
ok(report(artifact(list(family_finding(tokens = c(
  "sqlite `filter` in direction A",
  "sqlite `mutate` in direction B under summarize_with_margins"
))))))
expect(
  length(comments()) == 1L && length(creates()) == 0L,
  "A second failing cell is a comment"
)

# A same-title issue closed as a duplicate produces no call for a generic,
# whose title alone is its identity.
reset()
ok(report(first))
number <- state()$issues[[1L]]$number
set_issue(
  number,
  state = "CLOSED",
  stateReason = "DUPLICATE",
  closedAt = "2026-01-02T00:00:00Z"
)
unlink(calls_path)
changed_after_duplicate <- artifact(list(generic_finding(formals = "z")))
ok(report(changed_after_duplicate))
expect(
  length(writes()) == 0L,
  "A generic closed as a duplicate is never refiled"
)

# Closed as not planned: the same identity is suppressed and named in the
# summary; a different one files anew for a family and never for a generic.
reset()
ok(report(artifact(list(family_finding()))))
number <- state()$issues[[1L]]$number
set_issue(
  number,
  state = "CLOSED",
  stateReason = "NOT_PLANNED",
  closedAt = "2026-01-02T00:00:00Z"
)
unlink(calls_path)
suppressed <- report(artifact(list(family_finding())))
ok(suppressed)
expect(
  length(writes()) == 0L,
  "Not planned with the same identity files nothing"
)
expect(
  grepl("suppressed", suppressed$summary, ignore.case = TRUE),
  "The summary names what was suppressed"
)
ok(report(artifact(list(
  family_finding(tokens = "sqlite `select` in direction A")
))))
expect(
  length(creates()) == 1L,
  "Not planned with a different identity is filed anew"
)
expect(
  grepl(paste0("#", number), creates()[[1L]]$body, fixed = TRUE),
  "The new issue links the closed one"
)
reset()
ok(report(first))
number <- state()$issues[[1L]]$number
set_issue(
  number,
  state = "CLOSED",
  stateReason = "NOT_PLANNED",
  closedAt = "2026-01-02T00:00:00Z"
)
unlink(calls_path)
ok(report(artifact(list(generic_finding(formals = "z")))))
expect(
  length(writes()) == 0L,
  "A generic closed as not planned is never refiled"
)

# Closed as completed: filed anew linking it, and the run after that, with the
# new issue open, produces no write.
reset()
ok(report(first))
number <- state()$issues[[1L]]$number
set_issue(
  number,
  state = "CLOSED",
  stateReason = "COMPLETED",
  closedAt = "2026-01-02T00:00:00Z"
)
unlink(calls_path)
ok(report(first))
expect(length(creates()) == 1L, "Completed is filed anew")
expect(
  grepl(paste0("#", number), creates()[[1L]]$body, fixed = TRUE),
  "It links the completed one"
)
unlink(calls_path)
ok(report(first))
expect(length(writes()) == 0L, "The new open issue decides")

# The most recently closed of several decides.
reset()
ok(report(first))
number <- state()$issues[[1L]]$number
set_issue(
  number,
  state = "CLOSED",
  stateReason = "COMPLETED",
  closedAt = "2026-01-02T00:00:00Z"
)
ok(report(first))
newer <- state()$issues[[2L]]$number
set_issue(
  newer,
  state = "CLOSED",
  stateReason = "NOT_PLANNED",
  closedAt = "2026-03-02T00:00:00Z"
)
unlink(calls_path)
ok(report(first))
expect(length(writes()) == 0L, "The latest closure decides")

# A missing label stops the run before any write.
reset(labels = "needs-triage")
missing <- report(first)
expect(
  missing$status != 0L && grepl("upstream-verbs", missing$output, fixed = TRUE),
  missing$output
)
expect(length(writes()) == 0L, "A missing label files nothing")

# A full page from the listing stops the run.
many <- lapply(seq_len(200L), function(index) {
  list(
    number = index,
    title = paste("Other", index),
    state = "OPEN",
    stateReason = NULL,
    closedAt = NULL,
    body = "",
    comments = list()
  )
})
reset(issues = many)
full <- report(first)
expect(
  full$status != 0L && grepl("full page", full$output, fixed = TRUE),
  full$output
)
expect(length(writes()) == 0L, "A full page files nothing")

# A registered name that is also shell syntax reaches gh intact.
reset()
ok(report(artifact(list(
  generic_finding(generic = "$<-", formals = c("x", "name", "value"))
))))
expect(
  flag(creates()[[1L]], "--title") == "Upstream verb not in the ledger: $<-",
  "Title keeps $<-"
)
reset()
ok(report(artifact(list(generic_finding(generic = "[")))))
expect(
  flag(creates()[[1L]], "--title") == "Upstream verb not in the ledger: [",
  "Title keeps ["
)

# Upstream text goes in a fence longer than any run of backticks in it.
reset()
tricky <- paste0("a ```` run\n", "```\n")
ok(report(artifact(list(family_finding(message = tricky)))))
body <- creates()[[1L]]$body
fences <- regmatches(body, gregexpr("(?m)^`{3,}", body, perl = TRUE))[[1L]]
expect(any(nchar(fences) >= 5L), "The fence outgrows the backticks it holds")

# One run files at most ten issues and names the rest in the summary.
reset()
eleven <- lapply(
  sprintf("verb_%02d", 1:11),
  function(name) generic_finding(generic = name)
)
result <- report(artifact(eleven))
ok(result)
expect(
  length(creates()) == 10L,
  paste("Ten issues at most, got", length(creates()))
)
expect(
  grepl("verb_11", result$summary, fixed = TRUE),
  "The eleventh is named in the summary"
)

# An absent artifact fails without a call, and so does one that does not parse.
reset()
absent <- report(file.path(workspace, "absent.json"))
expect(
  absent$status != 0L && length(calls()) == 0L,
  "An absent artifact fails without a call"
)
garbled <- file.path(workspace, "garbled.json")
writeLines("{not json", garbled)
bad <- report(garbled)
expect(
  bad$status != 0L && length(calls()) == 0L,
  "A garbled artifact fails without a call"
)

# An unknown family and an over-long generic are rejected.
reset()
outside <- report(artifact(list(family_finding(family = "made_up_family"))))
expect(
  outside$status != 0L && length(calls()) == 0L,
  "An unknown family is rejected"
)
long <- report(artifact(list(generic_finding(generic = strrep("x", 200L)))))
expect(
  long$status != 0L && length(calls()) == 0L,
  "An over-long generic is rejected"
)

# Nothing to file: `ok` and `error` make no call, and filing off prints the
# issues and makes none either.
reset()
ok(report(artifact(list(), status = "ok")))
expect(length(calls()) == 0L, "ok makes no call")
ok(report(artifact(list(), status = "error")))
expect(length(calls()) == 0L, "error makes no call")
printed <- report(first, filing = "false")
ok(printed)
expect(length(calls()) == 0L, "Filing off makes no call")
expect(
  grepl(
    "Upstream verb not in the ledger: made_up_verb",
    printed$output,
    fixed = TRUE
  ),
  "Filing off prints the issue"
)
cat("Upstream-verb report fixtures passed.\n")
