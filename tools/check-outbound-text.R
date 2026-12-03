# Refuses tracker text that cites a commit nobody can open, or that carries a
# local path into another repository's tracker.
#
# `.claude/settings.json` runs this as a PreToolUse hook on the calls that
# publish text: `gh issue` and `gh pr` create, comment, edit, review, close and
# merge, `gh api` writes, and the T3 tracker tools named in `tracker_tools`.
# The hook's JSON arrives on standard input; exit status 2 refuses the call and
# hands standard error to the agent, and 0 lets it through. Both checks are of
# a fixed form, which is why they are a hook and not a rule an agent has to
# remember: a record citing a mistyped full SHA reads exactly like one citing
# a real commit, and a sessioninfo library path reads like any other line of a
# reprex.
#
# * A full 40-hex SHA must name a commit of this repository, locally or on its
#   GitHub remote. A SHA inside a GitHub link to another repository, or
#   written `owner/repo@sha` for another repository, is that repository's and
#   is not looked up.
# * Text bound for another repository must not name a local path: the home
#   directory, `/Users/<name>/`, `/tmp/`, macOS temporary directories, or the
#   Homebrew prefix.
#
# Only the text being published is read: heredoc bodies in the command, the
# values of body, title and comment arguments, and body files named by a
# literal path. Paths elsewhere in the command, such as the body file's own
# location, are not text anyone receives. A call whose destination is not
# named is bound for this repository, as `gh` without `--repo` and a T3 tool
# given only a project are.
#
# A body that has to break either rule, such as a correction quoting the wrong
# SHA, carries `outbound-check: skip`.
#
# `OUTBOUND_CHECK_OFFLINE=1` skips the GitHub lookup, so a SHA has to resolve
# locally; `tools/test-check-outbound-text.R` sets it.

tracker_tools <- paste0("mcp__t3-code__", c(
  "comment_on_issue", "create_issue", "pull_request_create",
  "pull_request_update", "pull_request_respond", "pull_request_review"
))

`%||%` <- function(x, y) if (is.null(x)) y else x

# The lower-case `owner/repo` each GitHub reference in `text` names, in order:
# links on github.com and raw.githubusercontent.com, and `owner/repo@sha`.
github_repo <- function(text) {
  m <- regmatches(text, gregexpr(
    "(github[.]com[:/]|raw[.]githubusercontent[.]com/)[A-Za-z0-9_.-]+/[A-Za-z0-9_.-]+",
    text, perl = TRUE
  ))[[1]]
  tolower(sub("[.]git$", "", sub("^[^/:]+[:/]", "", sub("^raw[.]", "", m))))
}

own_repo <- function() {
  url <- tryCatch(
    system2("git", c("remote", "get-url", "origin"), stdout = TRUE, stderr = FALSE),
    error = function(e) character(), warning = function(w) character()
  )
  repo <- github_repo(paste(url, collapse = " "))
  if (length(repo)) repo[[1]] else NA_character_
}

# The published text of a Bash command and where it goes, or NULL when the
# command publishes nothing.
bash_target <- function(command, own) {
  command <- gsub("\\\\\n", " ", command)
  gh_text <- grepl("\\bgh\\s+(issue|pr)\\s+(create|comment|edit|review|close|merge)\\b",
    command, perl = TRUE)
  gh_api <- grepl("\\bgh\\s+api\\b", command, perl = TRUE) && grepl(
    "\\s(-X|--method)\\s*(POST|PATCH|PUT)\\b|\\s(-f|-F|--field|--raw-field|--input)\\s",
    command, perl = TRUE
  )
  if (!gh_text && !gh_api) return(NULL)
  value <- "(\"(?:[^\"\\\\]|\\\\.)*\"|'[^']*'|[^\\s;|&]+)"
  args <- regmatches(command, gregexpr(paste0(
    "(?:\\s(?:--body|-b|--title|-t|--comment|-c|--subject)[\\s=]",
    "|\\s(?:-f|-F|--field|--raw-field)\\s+(?:body|title)=)", value
  ), command, perl = TRUE))[[1]]
  args <- sub("^\\s*\\S+?[\\s=]+(?:(?:body|title)=)?", "", args, perl = TRUE)
  args <- gsub("^[\"']|[\"']$", "", args)
  inline <- args[!startsWith(args, "@")]
  files <- c(
    sub("^@", "", args[startsWith(args, "@")]),
    gsub("[\"']", "", sub("^\\s*\\S+\\s+", "", regmatches(command, gregexpr(
      "\\s(?:--body-file|-F|--input)\\s+[\"']?[^\\s\"';|&]+", command, perl = TRUE
    ))[[1]], perl = TRUE))
  )
  files <- files[!grepl("$", files, fixed = TRUE) & !grepl("=", files, fixed = TRUE) &
    file.exists(files)]
  heredocs <- regmatches(command, gregexpr(
    "<<-?\\s*['\"]?(\\w+)['\"]?[^\n]*\n(?s:.*?)\n\\1(?=\n|$)", command, perl = TRUE
  ))[[1]]
  heredocs <- sub("^[^\n]*\n", "", sub("\n\\w+$", "", heredocs))
  text <- c(heredocs, inline, vapply(files, function(f) {
    paste(readLines(f, warn = FALSE), collapse = "\n")
  }, character(1)))
  # Where it goes is read from the command around the text, not from the text.
  bare <- command
  for (piece in c(heredocs, inline)) bare <- sub(piece, " ", bare, fixed = TRUE)
  flag <- regmatches(bare, regexpr("(?:--repo|-R)[\\s=]+[^\\s]+", bare, perl = TRUE))
  api <- regmatches(bare, regexpr("\\brepos/[^/\\s]+/[^/\\s]+/", bare, perl = TRUE))
  url <- regmatches(bare, regexpr(
    "\\bgh\\s+(?:issue|pr)\\s+\\w+\\s+https://github[.]com/\\S+", bare, perl = TRUE
  ))
  url <- github_repo(paste(url, collapse = " "))
  repo <- if (length(flag)) tolower(gsub("[\"']", "", sub("^\\S+?[\\s=]+", "", flag, perl = TRUE)))
    else if (length(api)) tolower(sub("^repos/([^/]+/[^/]+)/$", "\\1", api))
    else if (length(url)) url[[1]]
    else own
  if (identical(repo, "{owner}/{repo}")) repo <- own
  list(repo = repo, text = paste(text, collapse = "\n"))
}

tool_target <- function(input, own) {
  bodies <- c(input$title, input$body, vapply(
    input$comments %||% list(), function(x) x$body %||% "", character(1)
  ))
  repo <- input$repository %||% input$scope
  if (is.null(repo) && !is.null(input$url)) repo <- github_repo(input$url)[1]
  list(repo = tolower(repo %||% own), text = paste(bodies, collapse = "\n"))
}

# The 40-hex SHAs in `text` that belong to this repository: every one except
# those inside a reference to another repository.
own_shas <- function(text, own) {
  shas <- unique(regmatches(text, gregexpr("\\b[0-9a-f]{40}\\b", text, perl = TRUE))[[1]])
  refs <- regmatches(text, gregexpr(paste0(
    "(?:github[.]com/|raw[.]githubusercontent[.]com/)[A-Za-z0-9_.-]+/[A-Za-z0-9_.-]+",
    "/[^\\s)\"'>]*|[A-Za-z0-9_.-]+/[A-Za-z0-9_.-]+@[0-9a-f]{40}"
  ), text, perl = TRUE))[[1]]
  elsewhere <- refs[vapply(refs, function(ref) {
    repo <- if (grepl("@", ref, fixed = TRUE)) tolower(sub("@.*", "", ref))
      else github_repo(ref)[1]
    !identical(repo, own)
  }, logical(1))]
  setdiff(shas, unlist(regmatches(elsewhere, gregexpr("[0-9a-f]{40}", elsewhere))))
}

unresolved <- function(shas, own) {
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
    "/Users/[^/\\s]+/", "(?<![\\w.])/tmp/", "/private/(?:tmp|var)/", "/var/folders/",
    "/opt/homebrew/"
  )
  unique(unlist(lapply(patterns, function(p) {
    regmatches(text, gregexpr(paste0(p, "[^\\s`'\")]*"), text, perl = TRUE))[[1]]
  })))
}

main <- function(json) {
  hook <- jsonlite::fromJSON(json, simplifyVector = FALSE)
  input <- hook$tool_input %||% list()
  own <- own_repo()
  target <- if (identical(hook$tool_name, "Bash")) bash_target(input$command %||% "", own)
    else if (hook$tool_name %in% tracker_tools) tool_target(input, own)
  if (is.null(target) || !nzchar(target$text)) return(0L)
  if (grepl("outbound-check: skip", target$text, fixed = TRUE)) return(0L)
  problems <- character()
  bad <- unresolved(own_shas(target$text, own), own)
  if (length(bad)) problems <- c(problems, paste0(
    "These full SHAs name no commit of ", own, ": ", paste(bad, collapse = ", "),
    ". Take each from `git rev-parse` rather than from memory."
  ))
  if (!is.na(own) && !identical(target$repo, own)) {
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
