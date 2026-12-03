# Refuses tracker text that cites a full SHA naming no commit of this
# repository.
#
# `.claude/settings.json` runs this as a PreToolUse hook on Bash calls whose
# input contains `gh ` and on the T3 tracker tools named in `tracker_tools`.
# The hook's JSON arrives on standard input; exit status 2 refuses the call and
# hands standard error to the agent, and 0 lets it through. The check is a hook
# rather than a rule an agent has to remember because a record citing a
# mistyped full SHA reads exactly like one citing a real commit.
#
# A Bash command is read when `publishes()` takes it to post through `gh`.
# What is read is the command's own text and every non-empty regular file
# under 1 MB it names by an absolute path, a path under `~`, `$HOME` or
# `$TMPDIR` (as this process sees them), or a path given to `--body-file`,
# `--input`, `-F` or `@`. Files are read as they stand before the command
# runs. That is a best effort: a body the shell assembles from elsewhere is
# not read. For a T3 tool, its title, body and review comments are read.
#
# A full 40-hex SHA in that text must name a commit of this repository,
# locally or on its GitHub remote. One inside a link to another repository on
# github.com or raw.githubusercontent.com, or written `owner/repo@sha` for
# another repository, is that repository's and is not looked up. Text that has
# to quote a wrong SHA, such as a correction, carries `outbound-check: skip`
# in the command or a body file.
#
# Git and relative paths resolve against the hook's `cwd`; outside a GitHub
# checkout this repository is the one holding this script. An error in this
# script exits 1, which lets the call through; a missing script makes
# `Rscript` exit 2, which refuses every call the hook matches until the
# registration or the file is restored.
#
# `OUTBOUND_CHECK_OFFLINE=1` skips the GitHub lookup, so a SHA has to resolve
# locally; `tools/test-check-outbound-text.R` sets it.

tracker_tools <- paste0("mcp__t3-code__", c(
  "comment_on_issue", "create_issue", "pull_request_create",
  "pull_request_update", "pull_request_respond", "pull_request_review"
))

`%||%` <- function(x, y) if (is.null(x)) y else x

# Every match of the Perl regex `pattern` in the single string `text`.
matches <- function(text, pattern) regmatches(text, gregexpr(pattern, text, perl = TRUE))[[1]]

# The lower-case `owner/repo` of each GitHub link in `text`, in order: links on
# github.com, including www and an SSH remote, and raw.githubusercontent.com.
github_link <- paste0(
  "(?<![\\w.-])(?:(?:www[.])?github[.]com[:/]|raw[.]githubusercontent[.]com/)",
  "[A-Za-z0-9_.-]+/[A-Za-z0-9_.-]+"
)
github_repo <- function(text) {
  m <- sub("^www[.]", "", matches(text, github_link))
  tolower(sub("[.]git$", "", sub("^[^/:]+[:/]", "", sub("^raw[.]", "", m))))
}

# The lower-case `owner/repo` of the checkout at `dir`'s origin, or NA when
# `dir` is not a checkout with a GitHub origin.
own_repo <- function(dir = ".") {
  url <- tryCatch(
    system2("git", c("-C", shQuote(dir), "remote", "get-url", "origin"),
      stdout = TRUE, stderr = FALSE),
    error = function(e) character(), warning = function(w) character()
  )
  repo <- github_repo(paste(url, collapse = " "))
  if (length(repo)) repo[[1]] else NA_character_
}

# The directory of the script R was started on, read before `main()` changes
# the working directory; a call run outside any checkout takes its repository
# as this one.
script_dir <- local({
  file <- sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE))
  if (length(file)) dirname(normalizePath(file[1], mustWork = FALSE)) else getwd()
})

# `paths` as the shell would see them: `~`, `$HOME` and `$TMPDIR` expanded.
expand_vars <- function(paths) {
  paths <- sub("^~(?=/)", Sys.getenv("HOME"), paths, perl = TRUE)
  for (v in c("HOME", "TMPDIR")) {
    paths <- gsub(paste0("[$]\\{?", v, "\\}?(?![A-Za-z0-9_])"), Sys.getenv(v), paths, perl = TRUE)
  }
  paths
}

# The files `command` names, either every one or only those given as a body
# (`body = TRUE`), with a relative path tried against the working directory
# `main()` set and each directory the command `cd`s into.
named_files <- function(command, body = FALSE) {
  command <- gsub("\"([$]\\{?(?:HOME|TMPDIR)\\}?)\"", "\\1", command, perl = TRUE)
  word <- "[^\\s\"';|&<>()`$]+"
  paths <- c(
    sub("^(?:--body-file|--input|-F)[=\\s]*[\"']?", "", matches(command,
      paste0("(?:--body-file|--input|-F)[=\\s]+[\"']?(?!\\w+=)", word)), perl = TRUE),
    sub("^@", "", matches(command, paste0("(?<==)@", word))),
    if (!body) matches(command,
      "(?<![\\w.$/-])(?:/|~/|[$]\\{?(?:HOME|TMPDIR)\\}?/)[^\\s;|&<>'\"()`]+")
  )
  paths <- expand_vars(paths)
  bases <- c(getwd(), expand_vars(sub("^cd\\s+[\"']?", "",
    matches(command, "\\bcd\\s+[\"']?[^\\s;&|\"']+"), perl = TRUE)))
  relative <- !startsWith(paths, "/")
  unique(c(paths[!relative], as.vector(outer(bases, paths[relative], file.path))))
}

# The text of each non-empty regular file in `paths` under 1 MB, as valid
# UTF-8: an invalid string makes every later pattern match return nothing.
read_text <- function(paths) {
  regular <- paths[file_test("-f", paths)]
  # A device or FIFO reports size 0, and reading one can block.
  size <- file.size(regular)
  regular <- regular[size > 0 & size < 1e6]
  vapply(regular, function(f) {
    lines <- tryCatch(readLines(f, warn = FALSE), error = function(e) character())
    # Reading invalid bytes as Latin-1 keeps every ASCII SHA intact.
    bad <- !validUTF8(lines)
    lines[bad] <- iconv(lines[bad], "latin1", "UTF-8")
    paste(lines, collapse = "\n")
  }, character(1), USE.NAMES = FALSE)
}

# Whether `command` looks like it posts through `gh`. Each `gh` invocation is
# read up to the next `|`, `;`, `&` or newline, so another command's flags do
# not count: it posts when it has an issue or pull-request verb that writes,
# or is `gh api` with a writing method, or with fields and no method.
publishes <- function(command) {
  calls <- matches(gsub("\\\\\n", " ", command), "(?i)\\bgh\\b[^|;&\\n]*")
  verbs <- "\\b(issue|pr)\\b.*\\b(create|new|comment|edit|review|close|reopen|merge)\\b"
  api <- grepl("^gh\\s+api\\b", calls, perl = TRUE, ignore.case = TRUE)
  method <- sub(".*(?:-X|--method)[=\\s]*['\"]?([A-Za-z]+).*", "\\1", calls, perl = TRUE)
  method[method == calls] <- NA
  fields <- grepl("\\s(-f|-F|--field|--raw-field|--input)[=\\s]", calls, perl = TRUE)
  writes <- ifelse(is.na(method), fields, toupper(method) %in% c("POST", "PATCH", "PUT", "DELETE"))
  any(grepl(verbs, calls, perl = TRUE, ignore.case = TRUE) | (api & writes))
}

# The text a hook call is checked against, and the part of it where the skip
# marker counts, or NULL when the call is not read.
hook_text <- function(tool, input) {
  if (identical(tool, "Bash")) {
    command <- input$command %||% ""
    if (!publishes(command)) return(NULL)
    body <- read_text(named_files(command, body = TRUE))
    return(list(
      text = paste(c(command, body, read_text(named_files(command))), collapse = "\n"),
      marked = paste(c(command, body), collapse = "\n")
    ))
  }
  if (!tool %in% tracker_tools) return(NULL)
  text <- paste(c(input$title, input$body, vapply(
    input$comments %||% list(), function(x) x$body %||% "", character(1)
  )), collapse = "\n")
  list(text = text, marked = text)
}

# The 40-hex SHAs in `text` that belong to this repository: those left once
# every reference to another repository is removed. An `x/y@sha` whose `x/y`
# is a path or a git ref in `dir` is a version of that path or ref, not a
# repository.
own_shas <- function(text, own, dir) {
  refs <- matches(text, paste0(
    github_link,
    "/[^\\s)\"'>]*|(?<![\\w./-])[A-Za-z0-9-]+/[A-Za-z0-9_.-]+@[0-9a-f]{40}"
  ))
  for (ref in refs) {
    at <- grepl("@", ref, fixed = TRUE) && !grepl("github", ref, fixed = TRUE)
    name <- sub("@.*", "", ref)
    local <- at && (file.exists(file.path(dir, name)) || system2("git",
      c("-C", shQuote(dir), "rev-parse", "--verify", "--quiet", shQuote(name)),
      stdout = FALSE, stderr = FALSE) == 0)
    repo <- if (at) tolower(name) else github_repo(ref)[1]
    if (!local && !identical(repo, own)) text <- gsub(ref, " ", text, fixed = TRUE)
  }
  unique(matches(text, "\\b[0-9a-f]{40}\\b"))
}

# The SHAs among `shas` that name no commit in the checkout at `dir` nor, unless
# offline or `own` is unknown, on `own`'s GitHub remote.
unresolved <- function(shas, own, dir) {
  Filter(function(sha) {
    local <- system2("git", c("-C", shQuote(dir), "cat-file", "-e", paste0(sha, "^{commit}")),
      stdout = FALSE, stderr = FALSE)
    if (local == 0) return(FALSE)
    if (is.na(own) || identical(Sys.getenv("OUTBOUND_CHECK_OFFLINE"), "1")) return(TRUE)
    remote <- system2("gh", c("api", "--silent", paste0("repos/", own, "/commits/", sha)),
      stdout = FALSE, stderr = FALSE)
    remote != 0
  }, shas)
}

# The exit status for the hook call in `json`: 2 to refuse, 0 to let it run.
main <- function(json) {
  hook <- jsonlite::fromJSON(json, simplifyVector = FALSE)
  # Paths and git resolve against the directory the call runs in.
  if (!is.null(hook$cwd) && dir.exists(hook$cwd)) {
    old <- setwd(hook$cwd)
    on.exit(setwd(old))
  }
  read <- hook_text(hook$tool_name %||% "", hook$tool_input %||% list())
  if (is.null(read) || grepl("outbound-check: skip", read$marked, fixed = TRUE)) return(0L)
  dir <- "."
  own <- own_repo(dir)
  if (is.na(own)) {
    dir <- script_dir
    own <- own_repo(dir)
  }
  bad <- unresolved(own_shas(read$text, own, dir), own, dir)
  if (!length(bad)) return(0L)
  message(
    "These full SHAs name no commit of ", own, ": ", paste(bad, collapse = ", "),
    ". Take each from `git rev-parse` rather than from memory; cite another ",
    "repository's commit as `owner/repo@sha` or by a permalink. If the text has ",
    "to quote a wrong SHA, add `outbound-check: skip` to it."
  )
  2L
}

if (sys.nframe() == 0L) {
  quit(status = main(paste(readLines(file("stdin"), warn = FALSE), collapse = "\n")))
}
