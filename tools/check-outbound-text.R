# Refuses tracker text that cites a commit nobody can open, or that carries a
# local path into another repository's tracker.
#
# `.claude/settings.json` runs this as a PreToolUse hook on the calls that
# publish text: `gh` issue, PR and API writes through Bash, and the T3 tracker
# tools. The hook's JSON arrives on standard input; exit status 2 refuses the
# call and hands standard error to the agent, and 0 lets it through. Both
# checks are of a fixed form, which is why they are a hook and not a rule an
# agent has to remember: a record citing a mistyped full SHA reads exactly like
# one citing a real commit, and a sessioninfo library path reads like any other
# line of a reprex.
#
# * A full 40-hex SHA must name a commit of this repository, locally or on its
#   GitHub remote. A SHA inside a link to another repository, or written as
#   `owner/repo@sha`, is that repository's and is not looked up.
# * Text bound for another repository must not name a local path: the home
#   directory, macOS temporary and Homebrew prefixes, or any `/Users/<name>/`.
#
# A body that has to break either rule, such as a correction quoting the wrong
# SHA, carries `outbound-check: skip`.
#
# Text inside a Bash command is read from the command itself, so a heredoc body
# written and posted in one call is covered. A body file is read when its path
# is literal; one named through a shell variable is covered only by the
# heredoc that wrote it in the same call.
#
# `OUTBOUND_CHECK_OFFLINE=1` skips the GitHub lookup, so a SHA has to resolve
# locally; `tools/test-check-outbound-text.R` sets it.

own_repo <- function() {
  url <- tryCatch(
    system2("git", c("remote", "get-url", "origin"), stdout = TRUE, stderr = FALSE),
    error = function(e) character(), warning = function(w) character()
  )
  m <- regmatches(url, regexec("github[.]com[:/]([^/]+/[^/.]+)", url))
  if (length(m) && length(m[[1]]) == 2) tolower(m[[1]][[2]]) else NA_character_
}

# The publishing calls a Bash command makes, or NULL when it publishes nothing.
bash_target <- function(command) {
  publishing <- grepl(
    paste0(
      "\\bgh\\s+(issue|pr)\\s+(create|comment|edit|review)\\b|",
      "\\bgh\\s+api\\b[^\n]*(comments|issues|pulls)"
    ),
    command, perl = TRUE
  )
  if (!publishing) return(NULL)
  repo <- regmatches(command, regexpr("(--repo|-R)[ =][^ \n]+", command))
  api <- regmatches(command, regexpr("repos/[^/ \n]+/[^/ \n]+/", command))
  repo <- if (length(repo)) sub("^(--repo|-R)[ =]", "", repo)
    else if (length(api)) sub("^repos/([^/]+/[^/]+)/$", "\\1", api)
    else NA_character_
  files <- regmatches(command, gregexpr(
    "(--body-file[ =]|body=@)[\"']?[^ \"'\n;|&]+", command
  ))[[1]]
  files <- sub("^(--body-file[ =]|body=@)[\"']?", "", files)
  files <- files[!grepl("$", files, fixed = TRUE) & file.exists(files)]
  texts <- c(command, vapply(files, function(f) {
    paste(readLines(f, warn = FALSE), collapse = "\n")
  }, character(1)))
  list(repo = tolower(gsub("[\"']", "", repo)), text = paste(texts, collapse = "\n"))
}

mcp_target <- function(input) {
  bodies <- c(input$title, input$body, vapply(
    input$comments %||% list(), function(x) x$body %||% "", character(1)
  ))
  repo <- input$repository %||% input$scope %||% {
    url <- input$url %||% ""
    m <- regmatches(url, regexec("github[.]com/([^/]+/[^/]+)/", url))[[1]]
    if (length(m) == 2) m[[2]] else NA_character_
  }
  list(repo = tolower(repo), text = paste(bodies, collapse = "\n"))
}

`%||%` <- function(x, y) if (is.null(x)) y else x

foreign_sha_spans <- function(text) {
  c(
    regmatches(text, gregexpr(
      "github[.]com/[^/ ]+/[^/ ]+/(blob|tree|commit|commits)/[0-9a-f]{40}", text
    ))[[1]],
    regmatches(text, gregexpr("[A-Za-z0-9_.-]+/[A-Za-z0-9_.-]+@[0-9a-f]{40}", text))[[1]]
  )
}

unresolved_shas <- function(text, own) {
  shas <- unique(regmatches(text, gregexpr("\\b[0-9a-f]{40}\\b", text, perl = TRUE))[[1]])
  spans <- foreign_sha_spans(text)
  own_spans <- spans[grepl(paste0("github.com/", own, "/"), tolower(spans), fixed = TRUE)]
  foreign <- setdiff(
    unlist(regmatches(spans, gregexpr("[0-9a-f]{40}", spans))),
    unlist(regmatches(own_spans, gregexpr("[0-9a-f]{40}", own_spans)))
  )
  shas <- setdiff(shas, foreign)
  Filter(function(sha) {
    local <- system2("git", c("cat-file", "-e", paste0(sha, "^{commit}")),
      stdout = FALSE, stderr = FALSE)
    if (local == 0) return(FALSE)
    if (is.na(own) || identical(Sys.getenv("OUTBOUND_CHECK_OFFLINE"), "1")) return(TRUE)
    remote <- system2("gh", c("api", "--silent", paste0("repos/", own, "/commits/", sha)),
      stdout = FALSE, stderr = FALSE)
    remote != 0
  }, shas)
}

local_paths <- function(text) {
  home <- normalizePath("~", mustWork = FALSE)
  patterns <- c(
    if (nzchar(home) && home != "/") paste0("\\Q", home, "/\\E"),
    "/Users/[^/\\s]+/", "/private/(tmp|var)/", "/var/folders/", "/opt/homebrew/"
  )
  hits <- unlist(lapply(patterns, function(p) {
    regmatches(text, gregexpr(paste0(p, "[^\\s`'\")]*"), text, perl = TRUE))[[1]]
  }))
  unique(hits)
}

main <- function(json) {
  hook <- jsonlite::fromJSON(json, simplifyVector = FALSE)
  input <- hook$tool_input %||% list()
  target <- if (identical(hook$tool_name, "Bash")) bash_target(input$command %||% "")
    else mcp_target(input)
  if (is.null(target) || !nzchar(target$text)) return(0L)
  if (grepl("outbound-check: skip", target$text, fixed = TRUE)) return(0L)
  own <- own_repo()
  problems <- character()
  bad <- unresolved_shas(target$text, own)
  if (length(bad)) problems <- c(problems, paste0(
    "These full SHAs name no commit of ", own, ": ", paste(bad, collapse = ", "),
    ". Take each from `git rev-parse` rather than from memory."
  ))
  foreign <- !is.na(target$repo) && !is.na(own) && target$repo != own
  if (foreign) {
    paths <- local_paths(target$text)
    if (length(paths)) problems <- c(problems, paste0(
      "Text bound for ", target$repo, " names local paths: ",
      paste(paths, collapse = ", "), ". Remove them before posting."
    ))
  }
  if (!length(problems)) return(0L)
  message(paste(problems, collapse = "\n"),
    "\nIf the text has to keep them, add `outbound-check: skip` to it.")
  2L
}

if (sys.nframe() == 0L) {
  quit(status = main(paste(readLines(file("stdin"), warn = FALSE), collapse = "\n")))
}
