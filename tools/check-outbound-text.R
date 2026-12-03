# Refuses tracker text that cites a commit of this repository that does not
# exist, or that carries a local path into another repository's tracker.
#
# `.claude/settings.json` runs this as a PreToolUse hook on the calls that
# publish text: `gh issue` and `gh pr` create, new, comment, edit, review,
# close, reopen and merge, `gh api` calls whose method writes and GraphQL
# mutations, and the T3 tracker tools named in `tracker_tools`. The hook's JSON
# arrives on standard input; exit status 2 refuses the call and hands standard
# error to the agent, and 0 lets it through. Both checks are of a fixed form,
# which is why they are a hook and not a rule an agent has to remember: a
# record citing a mistyped full SHA reads exactly like one citing a real
# commit, and a sessioninfo library path reads like any other line of a reprex.
#
# A Bash command is read by `lex_shell()`, which splits it as the shell would,
# including the commands inside `$( )` and backticks; a `gh` call is found
# after shell keywords, variable assignments, `env` and `xargs`. A command the
# lexer cannot read is still scanned for SHAs, and refused if it names another
# repository.
#
# * A full 40-hex SHA must name a commit of this repository, locally or on its
#   GitHub remote. A SHA inside a GitHub link to another repository, or
#   written `owner/repo@sha` for another repository, is that repository's and
#   is not looked up. For a Bash call this reads the whole command, its body
#   files, and every regular file it names by an absolute path or one under
#   `~`, `$HOME` or `$TMPDIR` as this process sees them. That is a best
#   effort: a body the shell assembles from elsewhere is not seen.
# * A call bound for another repository that carries text has one accepted
#   shape: the only command in the Bash call, with no redirection, heredoc or
#   word the shell expands, whose body comes from `--body-file`, `--input` or
#   `-F body=@` naming an existing file by its absolute path; only a title may
#   be inline. Any other shape is refused. The body file and the title must
#   not name a local path: the home directory, `/Users/<name>/`, `/tmp/`,
#   macOS temporary directories, or the Homebrew prefix. A call bound
#   elsewhere that carries no text, such as a close without a comment, passes.
#
# A call is bound for another repository when its `--repo`, a `repos/` path,
# an issue or pull-request link, or `GH_REPO` names one, and also when the
# shell supplies a destination (an expanded `--repo` or positional argument,
# `xargs`) or the call is a GraphQL mutation, which names its target by node
# ID. A T3 tool is bound elsewhere when its repository, scope or url names
# another repository. A T3 tool given only a project, and `gh` run without a
# destination after a `cd` into another repository's clone, are taken as
# bound here. Git and relative paths resolve against the hook's `cwd`; outside
# a GitHub checkout this repository is the one holding this script.
#
# A body that has to break either rule, such as a correction quoting the wrong
# SHA, carries `outbound-check: skip` in its published text or in a shell
# comment of the command.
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

own_repo <- function(dir = ".") {
  url <- tryCatch(
    system2("git", c("-C", shQuote(dir), "remote", "get-url", "origin"),
      stdout = TRUE, stderr = FALSE),
    error = function(e) character(), warning = function(w) character()
  )
  repo <- github_repo(paste(url, collapse = " "))
  if (length(repo)) repo[[1]] else NA_character_
}

# This script's own repository, for a call run outside any checkout.
script_repo <- function() {
  file <- sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE))
  if (length(file)) own_repo(dirname(normalizePath(file[1]))) else NA_character_
}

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

# The text of each non-empty regular file in `paths` under 1 MB, as valid
# UTF-8: an invalid string makes every later pattern match return nothing.
read_text <- function(paths) {
  paths <- unique(as.character(paths))
  regular <- paths[file_test("-f", paths)]
  # A device or FIFO reports size 0, and reading one can block.
  size <- file.size(regular)
  regular <- regular[size > 0 & size < 1e6]
  vapply(regular, function(f) {
    lines <- tryCatch(readLines(f, warn = FALSE), error = function(e) character())
    # Reading invalid bytes as Latin-1 keeps every ASCII SHA and path intact.
    bad <- !validUTF8(lines)
    lines[bad] <- iconv(lines[bad], "latin1", "UTF-8")
    paste(lines, collapse = "\n")
  }, character(1), USE.NAMES = FALSE)
}

# Splits `command` into the simple commands the shell would run, honouring
# quotes, escapes, line continuations, comments, redirections and heredocs.
# Each command is a list of `words` (quotes removed), `dynamic` (whether the
# shell expands something in that word), `stdin` (heredoc or here-string
# text), `redirected`, and `nested` (it runs inside `$( )` or backticks).
# Commands inside a substitution are lexed too and returned after the
# command holding them. The `comments` attribute holds the shell comments.
# An unterminated quote or substitution is an error.
lex_shell <- function(command, nested = FALSE) {
  ch <- strsplit(command, "")[[1]]
  n <- length(ch)
  cmds <- list()
  inner <- list()
  comments <- character()
  pending <- list()
  new_cmd <- function() list(words = character(), dynamic = logical(), stdin = NULL,
    stdin_dynamic = FALSE, redirected = FALSE, nested = nested)
  cur <- new_cmd()
  word <- NULL
  dyn <- FALSE
  after <- ""
  i <- 1L

  end_word <- function() {
    if (is.null(word)) return(invisible())
    if (after == "target") {
      after <<- ""
    } else if (after == "herestring") {
      cur$stdin <<- word
      cur$stdin_dynamic <<- dyn
      after <<- ""
    } else {
      cur$words <<- c(cur$words, word)
      cur$dynamic <<- c(cur$dynamic, dyn)
    }
    word <<- NULL
    dyn <<- FALSE
  }
  end_cmd <- function() {
    end_word()
    if (length(cur$words) || cur$redirected || !is.null(cur$stdin)) {
      cmds[[length(cmds) + 1L]] <<- cur
    }
    cur <<- new_cmd()
  }
  add <- function(x) word <<- paste0(if (is.null(word)) "" else word, x)

  # The index of the character closing a substitution opened at `i`, which
  # holds `open`; quotes, nested substitutions and heredocs inside are skipped.
  close_of <- function(i, open, close) {
    depth <- 1L
    j <- i + 1L
    while (j <= n) {
      c <- ch[j]
      if (c == "\\") {
        j <- j + 2L
        next
      }
      if (c == "'") {
        k <- which(ch[(j + 1L):n] == "'")
        if (!length(k)) stop("unterminated quote")
        j <- j + k[1] + 1L
        next
      }
      if (c == "\"") {
        j <- j + 1L
        while (j <= n && ch[j] != "\"") j <- j + if (ch[j] == "\\") 2L else 1L
        j <- j + 1L
        next
      }
      if (c == "<" && j + 1L <= n && ch[j + 1L] == "<" && (j + 2L > n || ch[j + 2L] != "<")) {
        m <- regmatches(paste(ch[j:n], collapse = ""),
          regexpr("^<<-?\\s*['\"]?[\\w-]+['\"]?", paste(ch[j:n], collapse = ""), perl = TRUE))
        if (length(m)) {
          delim <- gsub("^<<-?\\s*|['\"]", "", m, perl = TRUE)
          nl <- which(ch[j:n] == "\n")
          if (length(nl)) {
            rest <- paste(ch[(j + nl[1]):n], collapse = "")
            end <- regexpr(paste0("(^|\n)[\t]*\\Q", delim, "\\E(?=\n|$|\\))"), rest, perl = TRUE)
            if (end > 0) {
              j <- j + nl[1] + end + attr(end, "match.length") - 1L
              next
            }
          }
        }
      }
      if (c == open) depth <- depth + 1L
      if (c == close) {
        depth <- depth - 1L
        if (depth == 0L) return(j)
      }
      j <- j + 1L
    }
    stop("unterminated substitution")
  }

  # Reads the expansion at `$` or a backtick at `i`, appends its text to the
  # word, lexes any command inside it, and returns the next index.
  expansion <- function(i) {
    dyn <<- TRUE
    if (ch[i] == "`") {
      k <- which(ch[(i + 1L):n] == "`")
      if (!length(k)) stop("unterminated backtick")
      j <- i + k[1]
      inner <<- c(inner, lex_shell(paste(ch[seq_len(j - i - 1L) + i], collapse = ""), TRUE))
    } else if (i < n && ch[i + 1L] == "(") {
      j <- close_of(i + 1L, "(", ")")
      if (!(i + 2L <= n && ch[i + 2L] == "(")) {
        body <- if (j - 1L >= i + 2L) paste(ch[(i + 2L):(j - 1L)], collapse = "") else ""
        inner <<- c(inner, lex_shell(body, TRUE))
      }
    } else if (i < n && ch[i + 1L] == "{") {
      j <- close_of(i + 1L, "{", "}")
    } else {
      j <- i
      while (j < n && grepl("[A-Za-z0-9_@*#?$!-]", ch[j + 1L])) {
        j <- j + 1L
        if (!grepl("[A-Za-z0-9_]", ch[j])) break
      }
    }
    add(paste(ch[i:j], collapse = ""))
    j + 1L
  }

  while (i <= n) {
    c <- ch[i]
    if (c == "\\") {
      if (i < n && ch[i + 1L] == "\n") {
        i <- i + 2L
        next
      }
      add(if (i < n) ch[i + 1L] else "")
      i <- i + 2L
    } else if (c %in% c(" ", "\t")) {
      end_word()
      i <- i + 1L
    } else if (c == "\n") {
      end_cmd()
      i <- i + 1L
      for (p in pending) {
        lines <- character()
        repeat {
          if (i > n) break
          k <- which(ch[i:n] == "\n")
          stop_at <- if (length(k)) i + k[1] - 2L else n
          line <- if (stop_at >= i) paste(ch[i:stop_at], collapse = "") else ""
          i <- stop_at + 2L
          if (identical(if (p$tabs) sub("^\t+", "", line) else line, p$delim)) break
          lines <- c(lines, line)
        }
        text <- paste(lines, collapse = "\n")
        cmds[[p$at]]$stdin <- text
        cmds[[p$at]]$stdin_dynamic <- p$expand && grepl("(?<!\\\\)[$`]", text, perl = TRUE)
      }
      pending <- list()
    } else if (c %in% c(";", "&", "|", "(", ")")) {
      end_cmd()
      i <- i + 1L
    } else if (c %in% c("<", ">")) {
      if (!is.null(word) && grepl("^[0-9]+$", word)) word <- NULL
      end_word()
      cur$redirected <- TRUE
      op <- regmatches(paste(ch[i:min(n, i + 3L)], collapse = ""),
        regexpr("^(<<<|<<-|<<|<>|>>|>&|<&|>\\||<|>)", paste(ch[i:min(n, i + 3L)], collapse = "")))
      i <- i + nchar(op)
      if (op %in% c("<<", "<<-")) {
        while (i <= n && ch[i] %in% c(" ", "\t")) i <- i + 1L
        start <- i
        while (i <= n && !ch[i] %in% c(" ", "\t", "\n", ";", "&", "|", "<", ">", ")")) i <- i + 1L
        raw <- paste(ch[start:(i - 1L)], collapse = "")
        pending[[length(pending) + 1L]] <- list(delim = gsub("['\"\\\\]", "", raw),
          tabs = op == "<<-", expand = !grepl("['\"\\\\]", raw),
          at = length(cmds) + 1L)
      } else if (op == "<<<") {
        after <- "herestring"
      } else if (op %in% c(">&", "<&") && i <= n && grepl("[0-9-]", ch[i])) {
        while (i <= n && grepl("[0-9-]", ch[i])) i <- i + 1L
      } else {
        after <- "target"
      }
    } else if (c == "#" && is.null(word)) {
      k <- which(ch[i:n] == "\n")
      stop_at <- if (length(k)) i + k[1] - 2L else n
      comments <- c(comments, paste(ch[i:stop_at], collapse = ""))
      i <- stop_at + 1L
    } else if (c == "'") {
      k <- if (i < n) which(ch[(i + 1L):n] == "'") else integer()
      if (!length(k)) stop("unterminated quote")
      add(if (k[1] > 1L) paste(ch[(i + 1L):(i + k[1] - 1L)], collapse = "") else "")
      i <- i + k[1] + 1L
    } else if (c == "\"") {
      add("")
      i <- i + 1L
      repeat {
        if (i > n) stop("unterminated quote")
        d <- ch[i]
        if (d == "\"") {
          i <- i + 1L
          break
        }
        if (d == "\\" && i < n && ch[i + 1L] %in% c("$", "`", "\"", "\\", "\n")) {
          if (ch[i + 1L] != "\n") add(ch[i + 1L])
          i <- i + 2L
        } else if (d %in% c("$", "`")) {
          i <- expansion(i)
        } else {
          add(d)
          i <- i + 1L
        }
      }
    } else if (c %in% c("$", "`")) {
      i <- expansion(i)
    } else {
      add(c)
      i <- i + 1L
    }
  }
  end_cmd()
  if (length(pending)) {
    for (p in pending) cmds[[p$at]]$stdin <- ""
  }
  out <- c(cmds, inner)
  attr(out, "comments") <- c(comments, unlist(lapply(inner, attr, "comments")))
  out
}

issue_pr_values <- c(
  "--body", "-b", "--body-file", "-F", "--title", "-t", "--comment", "-c", "--repo", "-R",
  "--label", "-l", "--assignee", "-a", "--milestone", "-m", "--project", "-p", "--reason",
  "-r", "--search", "-S", "--template", "-T", "--base", "-B", "--head", "-H", "--reviewer",
  "--json", "--jq", "-q", "--limit", "-L", "--state", "-s", "--subject", "--match-head-commit",
  "--author-email", "-A", "--add-label", "--remove-label", "--add-assignee",
  "--remove-assignee", "--add-reviewer", "--remove-reviewer", "--add-project",
  "--remove-project", "--duplicate-of"
)
api_values <- c(
  "-X", "--method", "-f", "--raw-field", "-F", "--field", "-H", "--header", "--input",
  "-q", "--jq", "-t", "--template", "--hostname", "--cache", "-p", "--preview"
)
shell_keywords <- c("do", "then", "else", "elif", "if", "while", "until", "!", "{", "time")
wrappers <- c("env", "command", "nohup", "exec", "builtin")

# The options of a `gh` argument list as `(flag, value, dynamic)` rows and the
# positionals, given which flags take a value; `--flag=value` and an attached
# short value (`-Rvalue`) are split.
gh_options <- function(words, dynamic, takes_value) {
  flags <- character()
  values <- character()
  dyn <- logical()
  positional <- character()
  positional_dyn <- logical()
  k <- 1L
  while (k <= length(words)) {
    w <- words[k]
    if (grepl("^--[^=]+=", w)) {
      flags <- c(flags, sub("=.*", "", w))
      values <- c(values, sub("^[^=]+=", "", w))
      dyn <- c(dyn, dynamic[k])
    } else if (grepl("^-[A-Za-z].+", w) && !startsWith(w, "--") &&
      substr(w, 1, 2) %in% takes_value) {
      flags <- c(flags, substr(w, 1, 2))
      values <- c(values, substring(w, 3))
      dyn <- c(dyn, dynamic[k])
    } else if (w %in% takes_value && k < length(words)) {
      flags <- c(flags, w)
      values <- c(values, words[k + 1L])
      dyn <- c(dyn, dynamic[k + 1L])
      k <- k + 1L
    } else if (startsWith(w, "-") && nchar(w) > 1L) {
      flags <- c(flags, w)
      values <- c(values, NA_character_)
      dyn <- c(dyn, FALSE)
    } else {
      positional <- c(positional, w)
      positional_dyn <- c(positional_dyn, dynamic[k])
    }
    k <- k + 1L
  }
  list(flags = flags, values = values, dynamic = dyn,
    positional = positional, positional_dynamic = positional_dyn)
}

# What one simple command publishes through `gh`, or NULL when it publishes
# nothing: `repos` (destinations named, `NA` for one the shell supplies),
# `text` (inline text it publishes), `files` (body files, `-` for standard
# input), and `carries_text`.
gh_call <- function(cmd, own) {
  words <- cmd$words
  dynamic <- cmd$dynamic
  env_repo <- character()
  drop <- function(k) {
    words <<- words[-k]
    dynamic <<- dynamic[-k]
  }
  supplied <- FALSE
  repeat {
    if (!length(words)) return(NULL)
    w <- words[1]
    if (w %in% shell_keywords || w %in% wrappers) {
      drop(1)
    } else if (grepl("^[A-Za-z_][A-Za-z0-9_]*=", w)) {
      if (startsWith(w, "GH_REPO=")) {
        env_repo <- if (dynamic[1]) NA_character_ else sub("^GH_REPO=", "", w)
      }
      drop(1)
    } else if (w == "xargs") {
      # xargs appends arguments the hook cannot see.
      supplied <- TRUE
      drop(1)
      while (length(words) && startsWith(words[1], "-")) drop(1)
    } else {
      break
    }
  }
  if (words[1] != "gh" || length(words) < 2L) return(NULL)
  group <- words[2]
  rest <- words[-(1:2)]
  rest_dyn <- dynamic[-(1:2)]
  if (group %in% c("issue", "pr")) {
    pre <- gh_options(rest, rest_dyn, issue_pr_values)
    verb_at <- which(!startsWith(rest, "-"))
    verb_at <- verb_at[!verb_at %in% (which(rest %in% c("--repo", "-R")) + 1L)]
    if (!length(verb_at)) return(NULL)
    verb <- rest[verb_at[1]]
    if (!verb %in% c("create", "new", "comment", "edit", "review", "close", "reopen", "merge")) {
      return(NULL)
    }
    values <- issue_pr_values
    # On `gh pr review`, `-c`, `-r` and `-a` are switches.
    if (group == "pr" && verb == "review") values <- setdiff(values, c("-c", "--comment", "-r", "-a"))
    o <- gh_options(rest[-verb_at[1]], rest_dyn[-verb_at[1]], values)
    v <- function(f) o$values[o$flags %in% f & !is.na(o$values)]
    vd <- function(f) o$dynamic[o$flags %in% f & !is.na(o$values)]
    repo_flag <- o$flags %in% c("--repo", "-R")
    repos <- ifelse(o$dynamic[repo_flag], NA_character_, o$values[repo_flag])
    links <- o$positional[grepl("^https?://", o$positional)]
    repos <- c(repos, env_repo, github_repo(paste(links, collapse = " ")),
      if (any(o$positional_dynamic) || supplied) NA_character_)
    inline_flags <- c("--body", "-b", "--title", "-t", "--subject",
      if (!(group == "pr" && verb == "review")) c("--comment", "-c"))
    text <- v(inline_flags)
    files <- v(c("--body-file", "-F"))
    carries <- verb %in% c("create", "new", "comment") ||
      length(text) > 0L || length(files) > 0L || "--fill" %in% o$flags ||
      (verb == "edit" && any(o$flags %in% inline_flags))
    return(list(repos = repos, text = text, text_dynamic = any(vd(inline_flags)),
      files = files, files_dynamic = vd(c("--body-file", "-F")), carries_text = carries))
  }
  if (group != "api") return(NULL)
  o <- gh_options(rest, rest_dyn, api_values)
  endpoint <- o$positional[1]
  if (is.na(endpoint)) return(NULL)
  fields <- o$values[o$flags %in% c("-f", "--raw-field", "-F", "--field")]
  field_dyn <- o$dynamic[o$flags %in% c("-f", "--raw-field", "-F", "--field")]
  typed <- o$flags[o$flags %in% c("-f", "--raw-field", "-F", "--field")] %in% c("-F", "--field")
  method <- toupper(o$values[o$flags %in% c("-X", "--method")])
  input <- o$values[o$flags == "--input"]
  key <- sub("=.*", "", fields)
  val <- sub("^[^=]*=", "", fields)
  if (sub("^/", "", endpoint) == "graphql") {
    query <- val[key == "query"]
    if (!any(grepl("^\\s*mutation\\b", query, perl = TRUE))) return(NULL)
    # A mutation names its target by node ID, which the hook cannot resolve.
    return(list(repos = c(NA_character_, env_repo), text = query,
      text_dynamic = any(field_dyn[key == "query"]), files = character(),
      files_dynamic = logical(),
      carries_text = any(grepl("\\b(body|title)\\s*:", query, perl = TRUE))))
  }
  if (!length(method)) method <- if (length(fields) || length(input)) "POST" else "GET"
  if (!any(method %in% c("POST", "PATCH", "PUT", "DELETE"))) return(NULL)
  parts <- regmatches(endpoint, regexec("^/?repos/([^/]+)/([^/]+)/", endpoint))[[1]]
  repo <- if (length(parts) == 3L) {
    if (grepl("$", parts[2], fixed = TRUE) || grepl("$", parts[3], fixed = TRUE)) NA_character_
    else paste(parts[2], parts[3], sep = "/")
  } else character()
  if (identical(repo, "{owner}/{repo}")) repo <- own
  body <- key %in% c("body", "title")
  files <- c(sub("^@", "", val[body & typed & startsWith(val, "@")]), input)
  text <- val[body & !(typed & startsWith(val, "@"))]
  list(repos = c(repo, env_repo, if (supplied) NA_character_), text = text,
    text_dynamic = any(field_dyn[body]), files = files,
    files_dynamic = c(field_dyn[body & typed & startsWith(val, "@")],
      o$dynamic[o$flags == "--input"]),
    carries_text = length(text) > 0L || length(files) > 0L)
}

# What a Bash command publishes, or NULL when it calls no publishing command.
# `scan` is what the SHA check reads, `published` where the skip marker counts
# and what the path check reads, `marked` whether a shell comment carries the
# skip marker, `repos` the other repositories the command names, and `shape`
# why text bound for one of them is not in the accepted shape.
bash_target <- function(command, own) {
  named <- matches(command, "(?<![\\w.$/-])(?:/|~/|[$]\\{?(?:HOME|TMPDIR)\\}?/)[^\\s;|&<>'\"()`]+")
  scan_files <- read_text(expand_path(named))
  cmds <- tryCatch(lex_shell(command), error = function(e) NULL)
  if (is.null(cmds)) {
    # A command the lexer cannot read: SHAs are still scanned, and any other
    # repository it names makes it refused.
    if (!grepl("\\bgh\\s", command, perl = TRUE)) return(NULL)
    repos <- setdiff(c(github_repo(command), sub("^\\S+\\s+", "",
      matches(command, "(?:--repo|-R)[=\\s]+[A-Za-z0-9_.-]+/[A-Za-z0-9_.-]+")), own), own)
    return(list(repos = repos, scan = paste(c(command, scan_files), collapse = "\n"),
      published = command, marked = FALSE,
      shape = if (length(repos)) "the hook cannot read the command"))
  }
  calls <- Filter(Negate(is.null), lapply(cmds, gh_call, own = own))
  if (!length(calls)) return(NULL)
  marked <- any(grepl("outbound-check: skip", attr(cmds, "comments"), fixed = TRUE))
  exports <- unlist(lapply(cmds, function(c) {
    if (identical(c$words[1], "export")) c$words[grepl("^GH_REPO=", c$words)]
  }))
  shared <- if (length(exports)) sub("^GH_REPO=", "", exports) else character()
  foreign <- function(call) {
    r <- tolower(c(call$repos, shared))
    any(is.na(r) | !r %in% own)
  }
  holding <- vapply(cmds, function(c) !is.null(gh_call(c, own)), logical(1))
  gh_cmds <- cmds[holding]
  files <- unlist(lapply(calls, function(c) c$files[c$files != "-"]))
  stdin <- unlist(lapply(gh_cmds, function(c) {
    f <- gh_call(c, own)$files
    if ("-" %in% f && !is.null(c$stdin)) c$stdin
  }))
  body_files <- read_text(expand_path(files))
  published <- c(unlist(lapply(calls, `[[`, "text")), stdin, body_files)
  repos <- unique(unlist(lapply(calls, function(c) tolower(c(c$repos, shared)))))
  repos <- repos[is.na(repos) | !repos %in% own]
  repos[is.na(repos)] <- "a repository the shell supplies"
  outward <- calls[vapply(calls, function(c) foreign(c) && c$carries_text, logical(1))]
  shape <- if (length(outward)) {
    call <- outward[[1]]
    cmd <- gh_cmds[vapply(calls, function(c) identical(c, call), logical(1))][[1]]
    c(
      if (length(cmds) > 1L) "it runs more than one command",
      if (cmd$redirected || !is.null(cmd$stdin)) "it uses a redirection or heredoc",
      if (any(cmd$dynamic)) "a word in it is expanded by the shell",
      if (length(setdiff(call$text, title_values(cmd)))) "its body is written in the command",
      if (!length(call$files)) "it names no body file",
      if (any(!startsWith(call$files, "/") | !file_test("-f", call$files) |
        file.size(call$files) %in% 0)) "a body file is not an existing file named by its absolute path"
    )
  } else character()
  list(
    repos = if (length(outward)) repos else character(),
    scan = paste(c(command, body_files, scan_files), collapse = "\n"),
    published = paste(published, collapse = "\n"),
    marked = marked,
    shape = shape
  )
}

# The title values of a `gh issue`/`gh pr` command, which the accepted shape
# allows inline.
title_values <- function(cmd) {
  o <- gh_options(cmd$words, cmd$dynamic, issue_pr_values)
  o$values[o$flags %in% c("--title", "-t", "--subject") & !is.na(o$values)]
}

# What a T3 tracker tool publishes, in the fields `bash_target()` returns.
tool_target <- function(input, own) {
  text <- paste(c(input$title, input$body, vapply(
    input$comments %||% list(), function(x) x$body %||% "", character(1)
  )), collapse = "\n")
  repo <- input$repository %||% input$scope
  if (is.null(repo) && !is.null(input$url)) repo <- github_repo(input$url)[1]
  repo <- tolower(repo %||% own)
  list(repos = setdiff(repo, own), scan = text, published = text, marked = FALSE,
    shape = character())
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
  if (is.na(own)) own <- script_repo()
  target <- if (identical(hook$tool_name, "Bash")) bash_target(input$command %||% "", own)
    else if (hook$tool_name %in% tracker_tools) tool_target(input, own)
  if (is.null(target)) return(0L)
  if (target$marked || grepl("outbound-check: skip", target$published, fixed = TRUE)) return(0L)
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
