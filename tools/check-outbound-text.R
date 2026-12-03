# Refuses tracker text that cites a commit of this repository that does not
# exist, or that carries a local path into another repository's tracker.
#
# `.claude/settings.json` runs this as a PreToolUse hook on the calls that
# publish text: `gh issue` and `gh pr` create, comment, edit, review, close,
# reopen and merge, `gh api` writes, and the T3 tracker tools named in
# `tracker_tools`. The hook's JSON arrives on standard input; exit status 2
# refuses the call and hands standard error to the agent, and 0 lets it
# through. Both checks are of a fixed form, which is why they are a hook and
# not a rule an agent has to remember: a record citing a mistyped full SHA
# reads exactly like one citing a real commit, and a sessioninfo library path
# reads like any other line of a reprex.
#
# * A full 40-hex SHA must name a commit of this repository, locally or on its
#   GitHub remote. A SHA inside a GitHub link to another repository, or
#   written `owner/repo@sha` for another repository, is that repository's and
#   is not looked up. For a Bash call this reads the whole command and every
#   body file it names by an absolute path, so a body form the parser below
#   does not recognise is still read.
# * Text bound for another repository must not name a local path: the home
#   directory, `/Users/<name>/`, `/tmp/`, macOS temporary directories, or the
#   Homebrew prefix. This reads heredoc bodies, the values of body, title and
#   comment arguments, and body files, and not the rest of the command, which
#   routinely names local paths nobody receives. A body the hook cannot read
#   before the call runs (standard input without a heredoc, a variable, a
#   relative path, a file the same call writes) is refused, so a body bound
#   elsewhere is written in an earlier call and passed by its absolute path.
#
# A call is bound for another repository when any `--repo`, `GH_REPO=`,
# `repos/<owner>/<repo>/` or GitHub issue or pull-request link in the command
# outside its published text names one, and for a T3 tool when its repository,
# scope or url does.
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

matches <- function(text, pattern) regmatches(text, gregexpr(pattern, text, perl = TRUE))[[1]]

# The lower-case `owner/repo` of each GitHub link in `text`, in order: links on
# github.com, including an SSH remote, and raw.githubusercontent.com.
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

unquote <- function(x) {
  x <- gsub("'\\\\''", "'", x)
  gsub("^[\"']|[\"']$", "", x)
}

# What a Bash command publishes, or NULL when it publishes nothing: `scan`, the
# text the SHA check reads; `published`, the text the path check reads;
# `unreadable`, body sources the hook cannot read; and `foreign`, whether any
# destination named is another repository.
bash_target <- function(command, own) {
  command <- gsub("\\\\\n", " ", command)
  gh_text <- grepl(
    "\\bgh\\s+(issue|pr)\\s+(create|comment|edit|review|close|reopen|merge)\\b",
    command, perl = TRUE
  )
  gh_api <- grepl("\\bgh\\s+api\\b", command, perl = TRUE) && grepl(
    "\\s(-X|--method)\\s*(POST|PATCH|PUT)\\b|\\s(-f|-F|--field|--raw-field|--input)\\s",
    command, perl = TRUE
  )
  if (!gh_text && !gh_api) return(NULL)
  value <- "(?!-)(\"(?:[^\"\\\\]|\\\\.)*\"|'[^']*'(?:\\\\''[^']*')*|[^\\s;|&]+)"
  sep <- "(?:=|\\s+)"
  # `-c`/`--comment` takes a value except on `gh pr review`, where it is a
  # switch and `(?!-)` stops it swallowing the flag after it.
  arg_pattern <- paste0("\\s(?:--body|-b|--title|-t|--comment|-c|--subject)", sep, value)
  args <- matches(command, arg_pattern)
  args <- unquote(sub("^\\s*\\S+?(?:=|\\s+)", "", args, perl = TRUE))
  field_pattern <- paste0(
    "\\s(?:-f|-F|--field|--raw-field)\\s+",
    "(\"(?:body|title)=(?:[^\"\\\\]|\\\\.)*\"|'(?:body|title)=[^']*'|(?:body|title)=", value, ")"
  )
  fields <- matches(command, field_pattern)
  fields <- sub("^(?:body|title)=", "", unquote(sub("^\\s*\\S+\\s+", "", fields, perl = TRUE)))
  args <- c(args, fields)
  inline <- args[!startsWith(args, "@")]
  sources <- c(
    sub("^@", "", args[startsWith(args, "@")]),
    unquote(sub("^\\s*\\S+?(?:=|\\s+)", "", matches(command, paste0(
      "\\s(?:--body-file|--input|-F)", sep, "(-(?![^\\s;|&])|", value, ")"
    )), perl = TRUE))
  )
  # `gh api -F key=value` is a field, not a file.
  sources <- sources[!grepl("^\\w+=", sources)]
  heredoc_pattern <- "<<-?\\s*['\"]?(\\w+)['\"]?[^\n]*\n(?s:.*?)\n\\1(?=\n|$|\\))"
  heredocs <- matches(command, heredoc_pattern)
  heredocs <- sub("^[^\n]*\n", "", sub("\n\\w+$", "", heredocs))
  readable <- startsWith(sources, "/") & !grepl("$", sources, fixed = TRUE) &
    file.exists(sources)
  stdin_ok <- sources == "-" & length(heredocs) > 0
  files <- vapply(sources[readable], function(f) {
    paste(readLines(f, warn = FALSE), collapse = "\n")
  }, character(1))
  # Where it goes is read from the command around the text, not from the text.
  bare <- command
  for (p in c(heredoc_pattern, arg_pattern, field_pattern)) bare <- gsub(p, " ", bare, perl = TRUE)
  repos <- c(
    sub("^\\S+?(?:=|\\s+)", "", matches(bare, "(?:--repo|-R)(?:=|\\s+)[^\\s;|&]+"), perl = TRUE),
    sub("^GH_REPO=", "", matches(bare, "\\bGH_REPO=[^\\s;|&]+")),
    sub("^repos/([^/]+/[^/]+)/$", "\\1", matches(bare, "\\brepos/[^/\\s]+/[^/\\s]+/")),
    github_repo(paste(matches(bare, "https://github[.]com/[^/\\s]+/[^/\\s]+/(?:issues|pull)/\\d+"),
      collapse = " "))
  )
  repos <- tolower(unquote(repos))
  repos[repos == "{owner}/{repo}"] <- own
  published <- c(heredocs, inline, files)
  list(
    foreign = !is.na(own) && any(repos != own),
    repos = unique(repos[repos != own]),
    scan = paste(c(command, files), collapse = "\n"),
    published = paste(published, collapse = "\n"),
    unreadable = sources[!readable & !stdin_ok]
  )
}

tool_target <- function(input, own) {
  text <- paste(c(input$title, input$body, vapply(
    input$comments %||% list(), function(x) x$body %||% "", character(1)
  )), collapse = "\n")
  repo <- input$repository %||% input$scope
  if (is.null(repo) && !is.null(input$url)) repo <- github_repo(input$url)[1]
  repo <- tolower(repo %||% own)
  list(foreign = !is.na(own) && !identical(repo, own), repos = repo, scan = text, published = text,
    unreadable = character())
}

# The 40-hex SHAs in `text` that belong to this repository: every one except
# those inside a reference to another repository.
own_shas <- function(text, own) {
  shas <- unique(matches(text, "\\b[0-9a-f]{40}\\b"))
  refs <- matches(text, paste0(
    "(?:github[.]com/|raw[.]githubusercontent[.]com/)[A-Za-z0-9_.-]+/[A-Za-z0-9_.-]+",
    "/[^\\s)\"'>]*|(?<![\\w./-])[A-Za-z0-9-]+/[A-Za-z0-9_.-]+@[0-9a-f]{40}"
  ))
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
  unique(unlist(lapply(patterns, function(p) matches(text, paste0(p, "[^\\s`'\")]*")))))
}

main <- function(json) {
  hook <- jsonlite::fromJSON(json, simplifyVector = FALSE)
  input <- hook$tool_input %||% list()
  own <- own_repo()
  target <- if (identical(hook$tool_name, "Bash")) bash_target(input$command %||% "", own)
    else if (hook$tool_name %in% tracker_tools) tool_target(input, own)
  if (is.null(target)) return(0L)
  if (grepl("outbound-check: skip", target$scan, fixed = TRUE)) return(0L)
  problems <- character()
  bad <- unresolved(own_shas(target$scan, own), own)
  if (length(bad)) problems <- c(problems, paste0(
    "These full SHAs name no commit of ", own, ": ", paste(bad, collapse = ", "),
    ". Take each from `git rev-parse` rather than from memory; cite another ",
    "repository's commit as `owner/repo@sha` or by a permalink."
  ))
  if (target$foreign) {
    where <- paste(target$repos, collapse = ", ")
    paths <- local_paths(target$published)
    if (length(paths)) problems <- c(problems, paste0(
      "Text bound for ", where, " names local paths: ",
      paste(paths, collapse = ", "), ". Remove them before posting."
    ))
    if (length(target$unreadable)) problems <- c(problems, paste0(
      "Text bound for ", where, " comes from ", paste(target$unreadable, collapse = ", "),
      ", which cannot be read before the call runs. Write the body in an earlier ",
      "call and pass its absolute path."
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
