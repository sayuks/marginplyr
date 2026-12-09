# Turns the JSON `verify-upstream-verbs.R` wrote into GitHub issues. It is the
# only code of `upstream-verbs.yaml` that holds a write token, so it reads the
# artifact as data -- parsed with jsonlite and nothing else -- and runs nothing
# the job that produced it ran.
#
# Environment:
#
#   UPSTREAM_VERBS_RESULT   the artifact's path. Absent or unparseable, the
#                           script fails without calling `gh`.
#   UPSTREAM_VERBS_FILE     `true` to file; anything else prints what would be
#                           filed and calls nothing.
#   GITHUB_REPOSITORY       `owner/name`, passed to every `gh` call.
#   GITHUB_STEP_SUMMARY     where what was suppressed or left over is named.
#
# De-duplication is by exact title over the issues carrying the
# `upstream-verbs` label, each body and comment this script writes ending in a
# marker that holds a hash of the finding's identity. `decide()` applies the
# rule, to the issue that decides, the lowest-numbered open one with the title
# and otherwise the most recently closed:
#
# - open, and the latest marker is the finding's identity: nothing is done;
# - open, and the marker differs: the issue gets a comment;
# - closed as not planned or as a duplicate, and the marker is the finding's
#   identity or the finding is a *generic* one: the finding is suppressed and
#   named in the step summary;
# - otherwise, including no such issue and an issue closed as completed: a new
#   issue is filed, its body opening "Follows #n, closed as ..." when a closed
#   issue decided.
#
# Run it locally against a `gh` stub with `tools/test-upstream-verbs-report.R`.

source("tests/testthat/helper-optional-backends.R")
source("tests/testthat/helper-upstream-verbs.R")

label <- "upstream-verbs"
# The most `gh issue list` may return before the page counts as full. A full
# page may have dropped issues, and filing against it could duplicate one.
list_limit <- 200L
# The most issues one run files or comments on.
file_limit <- 10L
run_codes <- c(
  "head-status-missing" = "The head status file the workflow passed does not exist.",
  "head-install-failed" = "The development head of {%s} did not install.",
  "head-not-loaded" = "{%s} was installed at its development head and the namespace that loaded is not that install.",
  "package-not-loaded" = "{%s} did not load, so its family could not be checked.",
  "marginplyr-not-loaded" = "marginplyr did not load.",
  "helper-not-loaded" = "The ledger helper did not load.",
  "file-missing" = "`%s` did not appear in the test results.",
  "test-skipped" = "A test in `%s` was skipped.",
  "ledger-failed" = "The ledger's own file `%s` failed."
)

fail <- function(...) stop(paste0(...), call. = FALSE)

write_summary <- function(lines) {
  path <- Sys.getenv("GITHUB_STEP_SUMMARY", "")
  if (nzchar(path)) {
    write(lines, file = path, append = TRUE)
  }
  cat(lines, sep = "\n")
  invisible(lines)
}

# What the artifact must hold, checked before anything is read from it: it is
# data from a job that ran unreleased code.
string_vector <- function(value, what, max_length = 200L, max_n = 200L) {
  if (is.null(value)) {
    return(character())
  }
  items <- as.list(value)
  if (length(items) > max_n || !all(vapply(items, function(item) {
    is.character(item) && length(item) == 1L && !is.na(item)
  }, logical(1)))) {
    fail("The artifact's ", what, " is not a short list of strings.")
  }
  vapply(items, function(item) substr(item, 1L, max_length), character(1))
}

one_string <- function(value, what, pattern, max_length) {
  if (!is.character(value) || length(value) != 1L || is.na(value) ||
        nchar(value) > max_length || !grepl(pattern, value, perl = TRUE)) {
    fail("The artifact's ", what, " is not acceptable.")
  }
  value
}

validate_installed <- function(entry) {
  list(
    package = one_string(entry$package, "package name", "^[A-Za-z][A-Za-z0-9.]*$", 60L),
    version = one_string(entry$version, "version", "^[0-9A-Za-z._-]+$", 40L),
    head = isTRUE(entry$head),
    remote = if (is.null(entry$remote)) NULL else one_string(
      entry$remote, "remote", "^[A-Za-z0-9._-]+/[A-Za-z0-9._-]+$", 80L
    ),
    sha = if (is.null(entry$sha)) NULL else one_string(
      entry$sha, "commit", "^[0-9a-f]{7,40}$", 40L
    )
  )
}

validate_finding <- function(finding) {
  kind <- one_string(finding$kind, "finding kind", "^(generic|family|run)$", 10L)
  if (identical(kind, "generic")) {
    return(list(
      kind = kind,
      # Titles carry the name, so nothing that could break a line or a code
      # span is accepted, and nothing long.
      generic = one_string(finding$generic, "generic name", "^[^[:cntrl:]`]+$", 64L),
      owner = one_string(finding$owner, "owner", "^[A-Za-z][A-Za-z0-9.]*$", 40L),
      formals = if (is.null(finding$formals)) NULL else string_vector(finding$formals, "formals"),
      families = {
        families <- string_vector(finding$families, "families", 20L, 10L)
        if (!all(families %in% upstream_verb_families())) {
          fail("The artifact names a family outside the ledger's families.")
        }
        families
      },
      classes = string_vector(finding$classes, "classes", 80L, 40L)
    ))
  }
  if (identical(kind, "family")) {
    family <- one_string(finding$family, "family", "^[a-z]+$", 20L)
    if (!family %in% upstream_verb_families()) {
      fail("The artifact names a family outside the ledger's families.")
    }
    tests <- lapply(as.list(finding$tests), function(test) list(
      description = substr(one_string(test$description, "test description", "^.+$", 1000L), 1L, 300L),
      tokens = string_vector(test$tokens, "tokens", 200L, 100L),
      message = if (is.null(test$message)) "" else substr(
        one_string(test$message, "failure text", "^[\\s\\S]*$", 100000L), 1L, 3000L
      )
    ))
    if (length(tests) > 60L) {
      fail("The artifact's family finding lists too many tests.")
    }
    return(list(
      kind = kind, family = family, tests = tests,
      stale = string_vector(finding$stale, "stale names", 64L, 100L)
    ))
  }
  reasons <- lapply(as.list(finding$reasons), function(reason) list(
    code = one_string(reason$code, "reason code", paste0("^(", paste(names(run_codes), collapse = "|"), ")$"), 40L),
    subject = one_string(reason$subject, "reason subject", "^[A-Za-z0-9._/-]{1,80}$", 80L)
  ))
  if (length(reasons) == 0L || length(reasons) > 60L) {
    fail("The artifact's run finding has no reasons or too many.")
  }
  list(kind = kind, reasons = reasons)
}

read_artifact <- function(path) {
  if (!nzchar(path) || !file.exists(path)) {
    fail("The artifact `", path, "` does not exist, so nothing was filed.")
  }
  parsed <- tryCatch(
    jsonlite::read_json(path, simplifyVector = FALSE),
    error = function(condition) {
      fail("The artifact does not parse as JSON, so nothing was filed.")
    }
  )
  status <- one_string(parsed$status, "status", "^(ok|findings|error)$", 10L)
  installed <- lapply(as.list(parsed$installed), validate_installed)
  findings <- lapply(as.list(parsed$findings), validate_finding)
  list(status = status, installed = installed, findings = findings)
}

# The text a finding's identity is made of: versions and SHAs are not part of
# it.
identity_text <- function(finding) {
  parts <- switch(finding$kind,
    generic = c(
      paste0("generic:", finding$generic),
      paste0("formals:", if (is.null(finding$formals)) "<primitive>" else paste(finding$formals, collapse = "\u001f")),
      paste0("owner:", finding$owner),
      paste0("families:", paste(sort(finding$families), collapse = ",")),
      paste0("classes:", paste(sort(finding$classes), collapse = ","))
    ),
    family = c(
      paste0("family:", finding$family),
      paste0("failing:", sort(unique(unlist(lapply(finding$tests, `[[`, "tokens"))))),
      paste0("stale:", sort(unique(finding$stale)))
    ),
    run = paste0("reason:", sort(unique(vapply(
      finding$reasons, function(reason) paste(reason$code, reason$subject), character(1)
    ))))
  )
  paste(parts, collapse = "\n")
}

identity_hash <- function(finding) {
  path <- tempfile("identity-")
  on.exit(unlink(path))
  writeLines(identity_text(finding), path, useBytes = TRUE)
  unname(tools::md5sum(path))
}

marker_pattern <- "<!-- upstream-verbs-identity: ([0-9a-f]{32}) -->"

marker <- function(finding) {
  sprintf("<!-- upstream-verbs-identity: %s -->", identity_hash(finding))
}

latest_marker <- function(texts) {
  found <- character()
  for (text in texts) {
    hits <- regmatches(text, gregexpr(marker_pattern, text))[[1L]]
    found <- c(found, sub(marker_pattern, "\\1", hits))
  }
  if (length(found) == 0L) NA_character_ else found[[length(found)]]
}

title_of <- function(finding) {
  switch(finding$kind,
    generic = paste0("Upstream verb not in the ledger: ", finding$generic),
    family = paste0("The verb ledger fails at upstream head: ", finding$family),
    run = "The upstream-verb run could not complete"
  )
}

# A code fence longer than any run of backticks in the text it holds.
fenced <- function(text) {
  runs <- gregexpr("`+", text)[[1L]]
  longest <- if (runs[[1L]] == -1L) 0L else max(attr(runs, "match.length"))
  ticks <- strrep("`", max(3L, longest + 1L))
  c(ticks, text, ticks)
}

installed_lines <- function(installed) {
  c("Installed in this run:", "", vapply(installed, function(entry) {
    if (entry$head && !is.null(entry$remote) && !is.null(entry$sha)) {
      sprintf("- {%s} %s, development head `%s@%s`", entry$package, entry$version, entry$remote, entry$sha)
    } else {
      sprintf("- {%s} %s, release", entry$package, entry$version)
    }
  }, character(1)), "")
}

ran_at_head <- function(installed) any(vapply(installed, function(entry) entry$head, logical(1)))

body_of <- function(finding, installed, lead = character()) {
  held <- c(
    "The ledger holds its family vectors to the installed release (#1962), so a name seen only at a development head cannot change here until that release. This issue stays open until then.",
    ""
  )
  body <- switch(finding$kind,
    generic = c(
      sprintf(
        "A generic registered for %s is in no family's vector in `upstream_verb_generics()`.",
        paste(finding$families, collapse = ", ")
      ), "",
      fenced(paste(
        c(
          paste0("generic: ", finding$generic),
          paste0("owner: ", finding$owner),
          paste0("formals: ", if (is.null(finding$formals)) "(primitive)" else paste(finding$formals, collapse = ", ")),
          paste0("families: ", paste(finding$families, collapse = ", ")),
          paste0("classes: ", paste(finding$classes, collapse = ", "))
        ),
        collapse = "\n"
      )), "",
      "Add a `table` row to `upstream_verb_spec()` with a probe, or an `other` row, and name it in `upstream_verb_generics()`.",
      "", if (ran_at_head(installed)) held
    ),
    family = c(
      sprintf("The `%s` family's ledger files fail.", finding$family), "",
      unlist(lapply(finding$tests, function(test) c(
        paste0("`", gsub("`", "'", test$description), "`"), "",
        fenced(test$message), ""
      ))),
      if (length(finding$stale) > 0L) c(
        "Names the family's vector holds that the registry does not:", "",
        fenced(paste(finding$stale, collapse = "\n")), "",
        if (ran_at_head(installed)) held
      )
    ),
    run = c(
      "The run could not answer, so nothing else was checked on the reasons below.", "",
      vapply(finding$reasons, function(reason) {
        paste0("- ", sprintf(run_codes[[reason$code]], reason$subject))
      }, character(1)), ""
    )
  )
  c(installed_lines(installed), lead, body, marker(finding))
}

gh <- function(args, what) {
  command <- Sys.which("gh")
  if (!nzchar(command)) {
    fail("`gh` is not on PATH.")
  }
  result <- processx::run(command, args, error_on_status = FALSE, timeout = 60000)
  if (result$status != 0L) {
    fail("`gh ", paste(args[seq_len(min(2L, length(args)))], collapse = " "), "` failed (", what, "): ", result$stderr)
  }
  result$stdout
}

body_file <- function(lines) {
  path <- tempfile("upstream-verbs-body-", fileext = ".md")
  writeLines(lines, path, useBytes = TRUE)
  path
}

# The existing issues, as `list(number, title, state, reason, closed, texts)`,
# `texts` being the body and then each comment's body.
read_issues <- function(repository) {
  labels <- jsonlite::fromJSON(gh(c(
    "label", "list", "--repo", repository, "--search", label,
    "--json", "name", "--limit", "100"
  ), "labels"), simplifyVector = FALSE)
  if (!label %in% vapply(labels, function(entry) entry$name, character(1))) {
    fail(
      "The `", label, "` label does not exist. Create it once with `gh label create ",
      label, "`; listing issues by a missing label returns nothing and succeeds."
    )
  }
  listed <- jsonlite::fromJSON(gh(c(
    "issue", "list", "--repo", repository, "--label", label, "--state", "all",
    "--limit", as.character(list_limit),
    "--json", "number,title,state,stateReason,closedAt,body,comments"
  ), "issues"), simplifyVector = FALSE)
  if (length(listed) >= list_limit) {
    fail("`gh issue list` returned a full page of ", list_limit, " issues, so a match may be missing; nothing was filed.")
  }
  lapply(listed, function(issue) list(
    number = issue$number,
    title = issue$title,
    state = toupper(issue$state),
    reason = if (is.null(issue$stateReason)) "" else toupper(issue$stateReason),
    closed = if (is.null(issue$closedAt)) "" else issue$closedAt,
    texts = c(
      if (is.null(issue$body)) "" else issue$body,
      vapply(issue$comments, function(comment) if (is.null(comment$body)) "" else comment$body, character(1))
    )
  ))
}

# What to do about one finding: the issue that decides, if any, and what this
# file's header says follows from its state.
decide <- function(finding, issues) {
  same <- Filter(function(issue) identical(issue$title, title_of(finding)), issues)
  if (length(same) == 0L) {
    return(list(action = "create"))
  }
  open <- Filter(function(issue) identical(issue$state, "OPEN"), same)
  decider <- if (length(open) > 0L) {
    open[[which.min(vapply(open, function(issue) issue$number, numeric(1)))]]
  } else {
    same[[order(
      vapply(same, function(issue) issue$closed, character(1)),
      vapply(same, function(issue) issue$number, numeric(1)),
      decreasing = TRUE
    )[[1L]]]]
  }
  current <- identity_hash(finding)
  recorded <- latest_marker(decider$texts)
  if (identical(decider$state, "OPEN")) {
    if (identical(recorded, current)) {
      return(list(action = "none", issue = decider$number))
    }
    return(list(action = "comment", issue = decider$number))
  }
  if (decider$reason %in% c("NOT_PLANNED", "DUPLICATE")) {
    if (identical(recorded, current) || identical(finding$kind, "generic")) {
      return(list(action = "suppressed", issue = decider$number, reason = decider$reason))
    }
  }
  list(action = "create", previous = decider$number, previous_reason = decider$reason)
}

main <- function() {
  artifact <- read_artifact(Sys.getenv("UPSTREAM_VERBS_RESULT", ""))
  if (!identical(artifact$status, "findings")) {
    write_summary(sprintf(
      "The upstream-verb run's status is `%s`; nothing is filed.", artifact$status
    ))
    return(invisible(NULL))
  }
  findings <- artifact$findings
  if (length(findings) == 0L) {
    fail("The artifact's status is `findings` and it holds none.")
  }
  if (!identical(Sys.getenv("UPSTREAM_VERBS_FILE", "false"), "true")) {
    lines <- "Filing is off; these are the issues that would be considered."
    for (finding in findings) {
      lines <- c(lines, "", paste0("### ", title_of(finding)), "", body_of(finding, artifact$installed))
    }
    write_summary(lines)
    return(invisible(NULL))
  }
  repository <- Sys.getenv("GITHUB_REPOSITORY", "")
  if (!grepl("^[A-Za-z0-9._-]+/[A-Za-z0-9._-]+$", repository)) {
    fail("GITHUB_REPOSITORY is not `owner/name`.")
  }
  issues <- read_issues(repository)
  acted <- 0L
  summary <- character()
  for (finding in findings) {
    decision <- decide(finding, issues)
    title <- title_of(finding)
    if (decision$action %in% c("none", "suppressed")) {
      if (identical(decision$action, "suppressed")) {
        summary <- c(summary, sprintf(
          "- Suppressed `%s`: #%d was closed as %s.", title, decision$issue,
          tolower(gsub("_", " ", decision$reason))
        ))
      }
      next
    }
    if (acted >= file_limit) {
      summary <- c(summary, sprintf("- Left over (the %d-issue limit): `%s`.", file_limit, title))
      next
    }
    acted <- acted + 1L
    if (identical(decision$action, "comment")) {
      path <- body_file(body_of(finding, artifact$installed, c(
        "This finding changed since the last report on this issue.", ""
      )))
      gh(c("issue", "comment", as.character(decision$issue), "--repo", repository, "--body-file", path), "comment")
      summary <- c(summary, sprintf("- Commented on #%d: `%s`.", decision$issue, title))
    } else {
      lead <- if (!is.null(decision$previous)) c(sprintf(
        "Follows #%d, closed as %s.", decision$previous,
        tolower(gsub("_", " ", decision$previous_reason))
      ), "") else character()
      path <- body_file(body_of(finding, artifact$installed, lead))
      created <- gh(c(
        "issue", "create", "--repo", repository, "--title", title,
        "--body-file", path, "--label", "needs-triage", "--label", label
      ), "create")
      summary <- c(summary, sprintf("- Filed `%s`: %s", title, trimws(created)))
    }
  }
  write_summary(c("Upstream-verb findings:", "", if (length(summary) > 0L) summary else "- Nothing new to file."))
  invisible(NULL)
}

tryCatch(main(), error = function(condition) {
  message(conditionMessage(condition))
  quit(status = 1L)
})
