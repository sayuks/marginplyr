# Refuses tracker text that cites a commit of this repository that does not
# exist, or that carries a local path into another repository's tracker.
#
# `.claude/settings.json` runs this as a PreToolUse hook on the calls that
# publish text: `gh issue` and `gh pr` create, new, comment, edit, review,
# close, reopen and merge, `gh api` calls whose method writes, and the T3
# tracker tools named in `tracker_tools`. The hook's JSON arrives on standard
# input; exit status 2 refuses the call and hands standard error to the
# agent, and 0 lets it through. Both checks are of a fixed form, which is why
# they are a hook and not a rule an agent has to remember: a record citing a
# mistyped full SHA reads exactly like one citing a real commit, and a
# sessioninfo library path reads like any other line of a reprex.
#
# * A full 40-hex SHA must name a commit of this repository, locally or on its
#   GitHub remote. A SHA inside a GitHub link to another repository, or
#   written `owner/repo@sha` for another repository, is that repository's and
#   is not looked up. For a Bash call this reads the whole command, its body
#   files, and every regular file it names by an absolute path or one under
#   `~`, `$HOME` or `$TMPDIR` as this process sees them. That is a best
#   effort: a body the shell assembles from elsewhere is not seen.
# * A call bound for another repository that carries text has one accepted
#   shape, because a shell command cannot be read reliably for what it will
#   publish: a single `gh` command, with no other command, redirection or
#   expansion, whose body comes from `--body-file`, `--input` or `@` naming an
#   existing file by its absolute path. Any other shape is refused. The body
#   file and the title must not name a local path: the home directory,
#   `/Users/<name>/`, `/tmp/`, macOS temporary directories, or the Homebrew
#   prefix.
#
# A call is bound for another repository when a publishing `gh` command names
# one by `--repo`, `repos/<owner>/<repo>/` or an issue or pull-request link,
# when `GH_REPO=` does, or when such a command keeps a `$` outside its body
# and file arguments, which may hold a destination; and a T3 tool is when its
# repository, scope or url names one. Outside a GitHub checkout every named
# destination counts as another repository. A T3 tool given only a project,
# and `gh` run without a destination after a `cd` into another repository's
# clone, are taken as bound here. Git and relative paths resolve against the
# hook's `cwd`.
#
# A body that has to break either rule, such as a correction quoting the wrong
# SHA, carries `outbound-check: skip` in its published text: the body values,
# heredocs and body files.
#
# An error in this script exits 1, which lets the call through; a missing
# script makes `Rscript` exit 2, which refuses every call the hook matches
# until the registration or the file is restored.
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
github_link <- paste0(
  "(?<![\\w.-])(?:github[.]com[:/]|raw[.]githubusercontent[.]com/)",
  "[A-Za-z0-9_.-]+/[A-Za-z0-9_.-]+"
)
github_repo <- function(text) {
  m <- matches(text, github_link)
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

flag_value <- function(x) unquote(sub("^\\s*\\S+?(?:=|\\s+)", "", x, perl = TRUE))

# A path as the shell would see it: `~`, `$HOME` and `$TMPDIR` expanded, and a
# relative path taken from the working directory `main()` set.
expand_path <- function(path) {
  path <- sub("^~(?=/)", Sys.getenv("HOME"), path, perl = TRUE)
  for (v in c("HOME", "TMPDIR")) {
    path <- gsub(paste0("[$]\\{?", v, "\\}?(?![A-Za-z0-9_])"), Sys.getenv(v), path, perl = TRUE)
  }
  relative <- !startsWith(path, "/")
  path[relative] <- file.path(getwd(), path[relative])
  path
}

# The text of each non-empty regular file in `paths` under 1 MB, as valid UTF-8: an
# invalid string makes every later pattern match return nothing.
read_text <- function(paths) {
  paths <- unique(as.character(paths))
  # A device or FIFO reports size 0, and reading one can block.
  size <- file.size(paths[file_test("-f", paths)])
  paths <- paths[file_test("-f", paths)][size > 0 & size < 1e6]
  vapply(paths, function(f) {
    lines <- tryCatch(readLines(f, warn = FALSE), error = function(e) character())
    # Reading invalid bytes as Latin-1 keeps every ASCII SHA and path intact.
    bad <- !validUTF8(lines)
    lines[bad] <- iconv(lines[bad], "latin1", "UTF-8")
    paste(lines, collapse = "\n")
  }, character(1), USE.NAMES = FALSE)
}

# The `gh` commands in `command` that publish, each up to the next separator:
# an issue or pull-request verb that writes, read as the first word after
# `gh issue`/`gh pr` and any `--repo`, or a `gh api` call whose method writes.
publishing_calls <- function(command) {
  calls <- matches(command, "\\bgh\\s[^;&|\n]*")
  text <- grepl(paste0(
    "^gh\\s+(?:issue|pr)(?:\\s+(?:--repo|-R)(?:=|\\s+)?\\S+)?\\s+",
    "(?:create|new|comment|edit|review|close|reopen|merge)\\b"
  ), calls, perl = TRUE)
  method <- sub(".*\\s(?:-X|--method)(?:\\s*|=)([A-Za-z]+).*", "\\1", calls, perl = TRUE)
  method[method == calls] <- NA
  fields <- grepl("\\s(-f|-F|--field|--raw-field|--input)(\\s|=)", calls, perl = TRUE)
  api <- grepl("^gh\\s+api\\b", calls, perl = TRUE) &
    ifelse(is.na(method), fields, toupper(method) %in% c("POST", "PATCH", "PUT", "DELETE"))
  calls[text | api]
}

# What a Bash command publishes, or NULL when it calls no publishing command.
# `scan` is what the SHA check reads, `published` where the skip marker counts
# and what the path check reads, `repos` the other repositories the command
# names, and `shape` why a call bound for one of them is not in the accepted
# shape.
bash_target <- function(command, own) {
  command <- gsub("\\\\\n", " ", command)
  # The opening line is kept apart from the body: it can carry the command.
  heredoc_pattern <- "(<<-?\\s*['\"]?([\\w-]+)['\"]?[^\n]*)\n(?s:.*?)\n\\2(?=\n|$|\\))"
  calls <- publishing_calls(gsub(heredoc_pattern, "\\1", command, perl = TRUE))
  if (!length(calls)) return(NULL)
  value <- "(?!-|https://)(\"(?:[^\"\\\\]|\\\\.)*\"|'[^']*'(?:\\\\''[^']*')*|[^\\s;|&]+)"
  sep <- "(?:=|\\s+)"
  # `-c`/`--comment` takes a value except on `gh pr review`, where it is a
  # switch and `(?!-|https://)` stops it swallowing the flag or link after it.
  body_pattern <- paste0("\\s(?:--body|-b|--comment|-c)", sep, value)
  title_pattern <- paste0("\\s(?:--title|-t|--subject)", sep, value)
  field_pattern <- paste0(
    "\\s(?:-f|-F|--field|--raw-field)\\s+",
    "(\"(?:body|title)=(?:[^\"\\\\]|\\\\.)*\"|'(?:body|title)=[^']*'|(?:body|title)=", value, ")"
  )
  file_pattern <- paste0("\\s(?:--body-file|--input|-F)", sep, "(-(?![^\\s;|&])|", value, ")")
  fields <- unquote(sub("^([\"']?)(?:body|title)=", "\\1",
    sub("^\\s*\\S+\\s+", "", matches(command, field_pattern), perl = TRUE)))
  values <- c(flag_value(matches(command, body_pattern)), fields)
  titles <- flag_value(matches(command, title_pattern))
  sources <- c(sub("^@", "", values[startsWith(values, "@")]),
    flag_value(matches(command, file_pattern)))
  sources <- sources[!grepl("^\\w+=", sources)]
  inline <- values[!startsWith(values, "@")]
  heredocs <- matches(command, heredoc_pattern)
  heredocs <- sub("^[^\n]*\n", "", sub("\n[\\w-]+$", "", heredocs, perl = TRUE))
  files <- read_text(expand_path(sources[sources != "-"]))
  named <- matches(command, "(?<![\\w.$/-])(?:/|~/|[$]\\{?(?:HOME|TMPDIR)\\}?/)[^\\s;|&<>'\"()`]+")

  # Where it goes is read from the publishing `gh` commands, with their text
  # and their file arguments removed; whatever `$` is left is a destination
  # the hook cannot read.
  bare <- paste(calls, collapse = "\n")
  for (p in c(body_pattern, title_pattern, field_pattern, file_pattern)) {
    bare <- gsub(p, " ", bare, perl = TRUE)
  }
  repo_flag <- "\\s(?:--repo|-R)(?:=|\\s+)?[^\\s;|&]+"
  repos <- c(
    sub("^\\s*(?:--repo|-R)(?:=|\\s+)?", "", matches(bare, repo_flag), perl = TRUE),
    sub("^GH_REPO=", "", matches(command, "\\bGH_REPO=[^\\s;|&]+")),
    sub("^repos/([^/]+/[^/]+)/$", "\\1", matches(bare, "\\brepos/[^/\\s]+/[^/\\s]+/")),
    github_repo(paste(matches(bare, "https://github[.]com/[^/\\s]+/[^/\\s]+/(?:issues|pull)/\\d+"),
      collapse = " ")),
    if (grepl("$", gsub(repo_flag, " ", bare, perl = TRUE), fixed = TRUE)) "$"
  )
  repos <- tolower(unquote(repos))
  repos[repos == "{owner}/{repo}"] <- own
  repos[grepl("$", repos, fixed = TRUE)] <- "a repository held in a shell variable"
  repos <- unique(repos[!repos %in% own])

  # The accepted shape for another repository: one `gh` command, titles in
  # plain quotes, and every body from an absolute path to an existing file.
  rest <- gsub(paste0("\\s(?:--title|-t|--subject)", sep, "(\"[^\"$`\\\\]*\"|'[^']*')"),
    " ", command, perl = TRUE)
  shape <- c(
    if (grepl("[;&|<>`\n]|[$]", rest, perl = TRUE))
      "it runs more than one command or uses a redirection or shell expansion",
    if (length(inline) || length(heredocs)) "its body is written in the command",
    if (any(!startsWith(sources, "/") | !file_test("-f", sources) | file.size(sources) %in% 0))
      "a body file is not an existing file named by its absolute path"
  )
  list(
    repos = repos,
    scan = paste(c(command, files, read_text(expand_path(named))), collapse = "\n"),
    published = paste(c(titles, heredocs, inline, files), collapse = "\n"),
    shape = shape
  )
}

# What a T3 tracker tool publishes, in the fields `bash_target()` returns.
tool_target <- function(input, own) {
  text <- paste(c(input$title, input$body, vapply(
    input$comments %||% list(), function(x) x$body %||% "", character(1)
  )), collapse = "\n")
  repo <- input$repository %||% input$scope
  if (is.null(repo) && !is.null(input$url)) repo <- github_repo(input$url)[1]
  repo <- tolower(repo %||% own)
  list(repos = setdiff(repo, own), scan = text, published = text, shape = character())
}

# The 40-hex SHAs in `text` that belong to this repository: every one except
# those inside a reference to another repository.
own_shas <- function(text, own) {
  shas <- unique(matches(text, "\\b[0-9a-f]{40}\\b"))
  refs <- matches(text, paste0(
    github_link,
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
  # Paths and git resolve against the directory the call runs in.
  if (!is.null(hook$cwd) && dir.exists(hook$cwd)) {
    old <- setwd(hook$cwd)
    on.exit(setwd(old))
  }
  own <- own_repo()
  target <- if (identical(hook$tool_name, "Bash")) bash_target(input$command %||% "", own)
    else if (hook$tool_name %in% tracker_tools) tool_target(input, own)
  if (is.null(target)) return(0L)
  if (grepl("outbound-check: skip", target$published, fixed = TRUE)) return(0L)
  problems <- character()
  flagged <- FALSE
  bad <- unresolved(own_shas(target$scan, own), own)
  if (length(bad)) flagged <- TRUE
  if (length(bad)) problems <- c(problems, paste0(
    "These full SHAs name no commit of ", own, ": ", paste(bad, collapse = ", "),
    ". Take each from `git rev-parse` rather than from memory; cite another ",
    "repository's commit as `owner/repo@sha` or by a permalink."
  ))
  if (length(target$repos)) {
    where <- paste(target$repos, collapse = ", ")
    if (length(target$shape)) problems <- c(problems, paste0(
      "A call bound for ", where, " is refused because ", paste(target$shape, collapse = "; "),
      ". Write the body to a file in an earlier call, then post with one `gh` command ",
      "passing it as `--body-file <absolute path>`, with nothing else in the call."
    ))
    paths <- local_paths(target$published)
    if (length(paths)) flagged <- TRUE
    if (length(paths)) problems <- c(problems, paste0(
      "Text bound for ", where, " names local paths: ",
      paste(paths, collapse = ", "), ". Remove them before posting."
    ))
  }
  if (!length(problems)) return(0L)
  message(paste(problems, collapse = "\n"), if (flagged)
    "\nIf the text has to keep them, add `outbound-check: skip` to it.")
  2L
}

if (sys.nframe() == 0L) {
  quit(status = main(paste(readLines(file("stdin"), warn = FALSE), collapse = "\n")))
}
