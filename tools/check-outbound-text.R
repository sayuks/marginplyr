# Refuses tracker text that cites a full SHA naming no commit of this
# repository.
#
# Three invocation modes are supported:
# 1. Claude Code PreToolUse hook (JSON on stdin with `tool_name` and
#    `tool_input`): checks `Bash` calls whose command posts through `gh` and
#    the T3 tracker tools named in `tracker_tools`. Exit status 2 refuses the
#    call and writes the reason to stderr; exit status 0 lets it through.
# 2. Antigravity PreToolUse hook (`.agents/hooks.json`, JSON on stdin with
#    `toolCall` or `hookEventName == "PreToolUse"`): checks `run_command`
#    (`args.CommandLine`) and `call_mcp_tool` for `ServerName == "t3-code"`
#    (unwrapping `ToolName == "tool_call"` as well as direct tracker tool
#    names). Because Antigravity fails open on non-zero exit codes, every
#    decision exits 0 and writes JSON to stdout:
#    `{"decision":"deny","reason":"..."}` to refuse, or `{}` to allow.
# 3. CLI file arguments: passing one or more file paths on the command line
#    checks those files directly without reading stdin, applying
#    `outbound-check: skip` per file. Exit status is 0 when all full SHAs
#    resolve, 2 when any is unresolved, and 1 if any path does not exist or is
#    not a readable regular file.
#
# The check is a hook rather than a rule an agent has to remember because a
# record citing a mistyped full SHA reads exactly like one citing a real
# commit.
#
# A shell command is read when `publishes()` takes it to post through `gh`.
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
# to quote a wrong SHA, such as a correction, carries `outbound-check: skip`:
# in the command it exempts the whole call, and in a file only that file.
#
# Git resolves against the hook's `cwd`; outside a GitHub
# checkout this repository is the one holding this script. An error in this
# script exits 1, which lets the call through; a missing script makes
# `Rscript` exit 2, which refuses Claude Code hook calls until the
# registration or the file is restored (Antigravity fails open on non-zero
# exit).
#
# `OUTBOUND_CHECK_OFFLINE=1` skips the GitHub lookup, so a SHA has to resolve
# locally; `tools/test-check-outbound-text.R` sets it.

tracker_tool_names <- c(
  "comment_on_issue", "create_issue", "pull_request_create",
  "pull_request_update", "pull_request_respond", "pull_request_review"
)
tracker_tools <- paste0("mcp__t3-code__", tracker_tool_names)

`%||%` <- function(x, y) if (is.null(x)) y else x

# Every match of the Perl regex `pattern` in the single string `text`.
matches <- function(text, pattern) {
  regmatches(text, gregexpr(pattern, text, perl = TRUE))[[1]]
}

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
    system2(
      "git",
      c("-C", shQuote(dir), "remote", "get-url", "origin"),
      stdout = TRUE,
      stderr = FALSE
    ),
    error = function(e) character(),
    warning = function(w) character()
  )
  repo <- github_repo(paste(url, collapse = " "))
  if (length(repo)) repo[[1]] else NA_character_
}

# The directory of the script R was started on, read before `main()` changes
# the working directory; a call run outside any checkout takes its repository
# as this one.
script_dir <- local({
  file <- sub(
    "^--file=",
    "",
    grep("^--file=", commandArgs(FALSE), value = TRUE)
  )
  if (length(file)) {
    dirname(normalizePath(file[1], mustWork = FALSE))
  } else {
    getwd()
  }
})

# `paths` as the shell would see them: `~`, `$HOME` and `$TMPDIR` expanded.
expand_vars <- function(paths) {
  paths <- sub("^~(?=/)", Sys.getenv("HOME"), paths, perl = TRUE)
  for (v in c("HOME", "TMPDIR")) {
    paths <- gsub(
      paste0("[$]\\{?", v, "\\}?(?![A-Za-z0-9_])"),
      Sys.getenv(v),
      paths,
      perl = TRUE
    )
  }
  paths
}

# The files `command` names, with a relative path tried against the working
# directory `main()` set and each directory the command `cd`s into.
named_files <- function(command) {
  command <- gsub(
    "\"([$]\\{?(?:HOME|TMPDIR)\\}?)\"",
    "\\1",
    command,
    perl = TRUE
  )
  word <- "[^\\s\"';|&<>()`$]+"
  paths <- c(
    sub(
      "^(?:--body-file|--input|-F)[=\\s]*[\"']?",
      "",
      matches(
        command,
        paste0("(?:--body-file|--input|-F)[=\\s]+[\"']?(?!\\w+=)", word)
      ),
      perl = TRUE
    ),
    sub("^@", "", matches(command, paste0("(?<==)@", word))),
    matches(
      command,
      "(?<![\\w.$/-])(?:/|~/|[$]\\{?(?:HOME|TMPDIR)\\}?/)[^\\s;|&<>'\"()`]+"
    )
  )
  paths <- expand_vars(paths)
  bases <- c(
    getwd(),
    expand_vars(sub(
      "^cd\\s+[\"']?",
      "",
      matches(command, "\\bcd\\s+[\"']?[^\\s;&|\"']+"),
      perl = TRUE
    ))
  )
  relative <- !startsWith(paths, "/")
  unique(c(
    paths[!relative],
    as.vector(outer(bases, paths[relative], file.path))
  ))
}

# Read `path` as valid UTF-8: invalid bytes are decoded as Latin-1 so every
# ASCII SHA stays intact.
read_utf8 <- function(path) {
  lines <- readLines(path, warn = FALSE)
  bad <- !validUTF8(lines)
  lines[bad] <- iconv(lines[bad], "latin1", "UTF-8")
  paste(lines, collapse = "\n")
}

# The text of each non-empty regular file in `paths` under 1 MB, as valid
# UTF-8: an invalid string makes every later pattern match return nothing.
read_text <- function(paths) {
  regular <- paths[file_test("-f", paths)]
  # A device or FIFO reports size 0, and reading one can block.
  size <- file.size(regular)
  regular <- regular[size > 0 & size < 1e6]
  vapply(regular, function(f) {
    tryCatch(read_utf8(f), error = function(e) "")
  }, character(1), USE.NAMES = FALSE)
}

# Whether `command` looks like it posts through `gh`. A call starts at each
# `gh` word and runs to the next `|`, `;`, newline, or `&` outside a
# redirection, so a nested `gh` starts a call of its own without ending the
# outer one, and a nested call's fields also count for the outer one, which
# errs towards reading. A call posts when it has an issue or pull-request verb
# that writes, or is `gh api` with a writing method, or with fields and no
# `GET`. A writing method counts even inside a quoted value; a `GET` is looked
# for outside field values, `=`-joined flag values and command substitutions,
# backticks included.
publishes <- function(command) {
  command <- gsub("\\\\\n", " ", command)
  starts <- gregexpr("(?i)\\bgh\\b", command, perl = TRUE)[[1]]
  if (starts[1] < 0) return(FALSE)
  calls <- vapply(
    substring(command, starts),
    function(rest) {
      regmatches(
        rest,
        regexpr("^(?:[^|;&\\n]|(?<=[<>])&|&(?=>))*", rest, perl = TRUE)
      )
    },
    character(1)
  )
  # Anchored at the first `issue` or `pr` word, so a long call is not searched
  # again from each one.
  verbs <- paste0(
    "^(?:(?!\\b(?:issue|pr)\\b).)*\\b(issue|pr)\\b.*",
    "\\b(create|new|comment|edit|review|close|reopen|merge)\\b"
  )
  api <- grepl("^gh\\s+api\\b", calls, perl = TRUE, ignore.case = TRUE)
  method <- function(m, text = calls) {
    grepl(
      paste0("\\s(?:-X|--method)[=\\s]*['\"]?(?:", m, ")\\b"),
      text,
      perl = TRUE,
      ignore.case = TRUE
    )
  }
  quoted <- "\"(?:[^\"\\\\]|\\\\.)*\"|'[^']*'|[$]'(?:[^'\\\\]|\\\\.)*'"
  field_value <- paste0(
    "(?:(?:-f|-F|--field|--raw-field)(?:\\s+|=)",
    "|(?<!\\S)--?(?!X=|method=)[A-Za-z][\\w-]*=)",
    "(?:", quoted, "|\\\\.|[^\\s\"'\\\\$`()]|[$](?!['(]))+"
  )
  substitution <- paste0(
    "('[^']*')|",
    "(\"(?:[^\"\\\\$`]|\\\\.?|[$](?!\\())*+(?:\"|$|(?=[$]\\(|`)))|",
    "`[^`]*`|",
    "[$]\\((?:[^()]++|\\((?:[^()]++|\\([^()]*\\))*+\\)|\\()*+(?:\\)|$)"
  )
  outside <- gsub(
    substitution,
    "\\1\\2 ",
    gsub(field_value, " ", calls, perl = TRUE),
    perl = TRUE
  )
  fields <- grepl(
    "\\s(-f|-F|--field|--raw-field|--input)[=\\s]",
    calls,
    perl = TRUE
  )
  writes <- method("POST|PATCH|PUT|DELETE") | (fields & !method("GET", outside))
  any(grepl(verbs, calls, perl = TRUE, ignore.case = TRUE) | (api & writes))
}

# The texts a shell command is checked against, the command itself first, or
# NULL when the command does not post through `gh`.
command_texts <- function(command) {
  if (!is.character(command) || length(command) != 1L || !publishes(command)) {
    return(NULL)
  }
  c(command, read_text(named_files(command)))
}

# The combined text fields of a T3 tracker tool call, or NULL for non-list
# input.
tracker_texts <- function(input) {
  if (!is.list(input)) return(NULL)
  paste(c(input$title, input$body, vapply(
    input$comments %||% list(), function(x) x$body %||% "", character(1)
  )), collapse = "\n")
}

# The texts a Claude Code hook call is checked against, the call's own first,
# or NULL when the call is not read.
hook_text <- function(tool, input) {
  if (identical(tool, "Bash")) {
    return(command_texts(input$command %||% ""))
  }
  if (!tool %in% tracker_tools) return(NULL)
  tracker_texts(input)
}

# Whether `hook` is an Antigravity PreToolUse payload.
is_antigravity_hook <- function(hook) {
  is.list(hook) && (
    identical(hook$hookEventName, "PreToolUse") ||
      (is.list(hook$toolCall) && !is.null(hook$toolCall$name))
  )
}

# The texts an Antigravity PreToolUse `toolCall` object is checked against,
# or NULL when the call is not read.
antigravity_hook_text <- function(tool_call) {
  if (!is.list(tool_call)) return(NULL)
  tool <- tool_call$name %||% ""
  args <- tool_call$args %||% list()
  if (!is.list(args)) return(NULL)
  if (identical(tool, "run_command")) {
    return(command_texts(args$CommandLine %||% ""))
  }
  if (identical(tool, "call_mcp_tool")) {
    if (!identical(args$ServerName, "t3-code")) return(NULL)
    mcp_tool <- args$ToolName %||% ""
    mcp_args <- args$Arguments %||% list()
    if (!is.list(mcp_args)) return(NULL)
    if (identical(mcp_tool, "tool_call")) {
      inner_name <- mcp_args$name %||% ""
      if (!inner_name %in% tracker_tool_names) return(NULL)
      return(tracker_texts(mcp_args$arguments %||% list()))
    }
    if (mcp_tool %in% tracker_tool_names) {
      return(tracker_texts(mcp_args))
    }
  }
  NULL
}

# The 40-hex SHAs in `text` that belong to this repository: those left once
# every reference to another repository is removed. An `x/y@sha` whose `x/y`
# is a path in the checkout at `dir` or a git ref there is a version of that
# path or ref, not a repository.
own_shas <- function(text, own, dir) {
  top <- tryCatch(
    system2(
      "git",
      c("-C", shQuote(dir), "rev-parse", "--show-toplevel"),
      stdout = TRUE,
      stderr = FALSE
    ),
    error = function(e) dir,
    warning = function(w) dir
  )
  refs <- matches(text, paste0(
    github_link,
    "/[^\\s)\"'>]*|(?<![\\w./-])[A-Za-z0-9-]+/[A-Za-z0-9_.-]+@[0-9a-f]{40}"
  ))
  for (ref in refs) {
    at <- grepl("@", ref, fixed = TRUE) && !grepl("github", ref, fixed = TRUE)
    name <- sub("@.*", "", ref)
    local <- at && (
      any(file.exists(file.path(c(dir, top[1]), name))) ||
        system2(
          "git",
          c(
            "-C", shQuote(dir), "rev-parse", "--verify", "--quiet",
            shQuote(name)
          ),
          stdout = FALSE,
          stderr = FALSE
        ) == 0
    )
    repo <- if (at) tolower(name) else github_repo(ref)[1]
    if (!local && !identical(repo, own)) {
      text <- gsub(ref, " ", text, fixed = TRUE)
    }
  }
  unique(matches(text, "\\b[0-9a-f]{40}\\b"))
}

# The SHAs among `shas` that name no commit in the checkout at `dir` nor, unless
# offline or `own` is unknown, on `own`'s GitHub remote.
unresolved <- function(shas, own, dir) {
  Filter(function(sha) {
    local <- system2(
      "git",
      c("-C", shQuote(dir), "cat-file", "-e", paste0(sha, "^{commit}")),
      stdout = FALSE,
      stderr = FALSE
    )
    if (local == 0) return(FALSE)
    if (is.na(own) || identical(Sys.getenv("OUTBOUND_CHECK_OFFLINE"), "1")) {
      return(TRUE)
    }
    remote <- system2(
      "gh",
      c("api", "--silent", paste0("repos/", own, "/commits/", sha)),
      stdout = FALSE,
      stderr = FALSE
    )
    remote != 0
  }, shas)
}

# Return the refusal message when `texts` contains any unresolved full SHA of
# this repository, skipping any element carrying `outbound-check: skip`, or
# NULL when all resolve.
unresolved_reason <- function(texts) {
  marked <- grepl("outbound-check: skip", texts, fixed = TRUE)
  remaining <- texts[!marked]
  if (!length(remaining)) return(NULL)
  dir <- "."
  own <- own_repo(dir)
  if (is.na(own)) {
    dir <- script_dir
    own <- own_repo(dir)
  }
  bad <- unresolved(
    own_shas(paste(remaining, collapse = "\n"), own, dir),
    own,
    dir
  )
  if (!length(bad)) return(NULL)
  paste0(
    "These full SHAs name no commit of ", own, ": ",
    paste(bad, collapse = ", "),
    ". Take each from `git rev-parse` rather than from memory; cite another ",
    "repository's commit as `owner/repo@sha` or by a permalink. If the text ",
    "has to quote a wrong SHA, add `outbound-check: skip` to it."
  )
}

# Check `texts` for unresolved full SHAs of this repository, skipping any
# element carrying `outbound-check: skip`. Returns 2 when any is unresolved
# and 0 otherwise.
check_texts <- function(texts) {
  reason <- unresolved_reason(texts)
  if (is.null(reason)) return(0L)
  message(reason)
  2L
}

is_regular_file <- function(path) {
  if (!file_test("-f", path)) return(FALSE)
  if (.Platform$OS.type == "unix" && nzchar(Sys.which("test"))) {
    # R's `file_test("-f")` returns TRUE for devices and FIFOs; POSIX `test -f`
    # checks S_ISREG so reading a FIFO cannot block.
    return(system2("test", c("-f", shQuote(path))) == 0L)
  }
  TRUE
}

# Check each file in `paths` directly without reading stdin: 0 when all full
# SHAs resolve, 2 when any is unresolved, and 1 when any path is missing or
# not a readable regular file.
check_files <- function(paths) {
  texts <- character(length(paths))
  for (i in seq_along(paths)) {
    p <- paths[[i]]
    if (!file.exists(p)) {
      message("check-outbound-text: file does not exist: ", p)
      return(1L)
    }
    if (!is_regular_file(p)) {
      message("check-outbound-text: not a regular file: ", p)
      return(1L)
    }
    if (file.access(p, 4L) != 0L) {
      message("check-outbound-text: file is not readable: ", p)
      return(1L)
    }
    text <- tryCatch(read_utf8(p), error = function(e) e)
    if (inherits(text, "error")) {
      message(
        "check-outbound-text: failed to read ",
        p,
        ": ",
        conditionMessage(text)
      )
      return(1L)
    }
    texts[[i]] <- text
  }
  check_texts(texts)
}

# The exit status for the hook call in `json`: for Claude Code, 2 to refuse and
# 0 to let it run; for Antigravity, 0 with JSON on stdout (`decision: "deny"`
# to refuse, `{}` to allow).
main <- function(json) {
  hook <- jsonlite::fromJSON(json, simplifyVector = FALSE)
  if (
    is.character(hook$cwd) &&
      length(hook$cwd) == 1L &&
      nzchar(hook$cwd) &&
      dir.exists(hook$cwd)
  ) {
    old <- setwd(hook$cwd)
    on.exit(setwd(old))
  }
  if (is_antigravity_hook(hook)) {
    read <- antigravity_hook_text(hook$toolCall %||% list())
    if (
      !length(read) || grepl("outbound-check: skip", read[[1]], fixed = TRUE)
    ) {
      cat("{}\n")
      return(0L)
    }
    reason <- unresolved_reason(read)
    if (is.null(reason)) {
      cat("{}\n")
      return(0L)
    }
    cat(
      jsonlite::toJSON(
        list(decision = "deny", reason = reason),
        auto_unbox = TRUE
      ),
      "\n",
      sep = ""
    )
    return(0L)
  }
  read <- hook_text(hook$tool_name %||% "", hook$tool_input %||% list())
  if (!length(read) || grepl("outbound-check: skip", read[[1]], fixed = TRUE)) {
    return(0L)
  }
  check_texts(read)
}

if (sys.nframe() == 0L) {
  args <- commandArgs(trailingOnly = TRUE)
  status <- if (length(args)) {
    check_files(args)
  } else {
    main(paste(readLines(file("stdin"), warn = FALSE), collapse = "\n"))
  }
  quit(status = status)
}
