# Exercise the outbound-text hook against the calls it guards.
expect <- function(ok, detail) if (!isTRUE(ok)) stop(detail, call. = FALSE)
Sys.setenv(OUTBOUND_CHECK_OFFLINE = "1")
source("tools/check-outbound-text.R")

head_sha <- system2("git", c("rev-parse", "HEAD"), stdout = TRUE)
fake_sha <- paste(rev(strsplit(head_sha, "")[[1]]), collapse = "")
expect(system2("git", c("cat-file", "-e", paste0(fake_sha, "^{commit}")),
  stdout = FALSE, stderr = FALSE) != 0, "the fabricated SHA must not resolve")
upstream_sha <- "c27e5954f201e3dab1e20a9dcc631fa6bb6a8c91"
own <- own_repo()
expect(!is.na(own), "origin must be a GitHub remote")

hook <- function(tool, input) {
  jsonlite::toJSON(list(tool_name = tool, tool_input = input), auto_unbox = TRUE)
}
bash <- function(command) hook("Bash", list(command = command))
status <- function(json) suppressMessages(main(json))

post <- function(body, extra = "") paste0(
  "F=$(mktemp); cat > $F <<'EOF'\n", body, "\nEOF\n",
  "gh pr comment 1903 ", extra, "--body-file \"$F\""
)

expect(status(bash(post(paste("Reviewed SHA:", head_sha)))) == 0L,
  "a resolving SHA passes")
expect(status(bash(post(paste("Reviewed SHA:", fake_sha)))) == 2L,
  "a SHA naming no commit is refused")
expect(status(bash(post(paste0(
  "See https://github.com/duckdb/duckdb-r/blob/", upstream_sha, "/src/signal.cpp"
)))) == 0L, "another repository's permalink is not looked up")
expect(status(bash(post(paste0("duckdb/duckdb-r@", upstream_sha)))) == 0L,
  "an owner/repo@sha reference is not looked up")
expect(status(bash(post(paste0(
  "https://github.com/", own, "/blob/", fake_sha, "/R/share.R"
)))) == 2L, "a permalink into this repository is looked up")
expect(status(bash(post(paste(fake_sha, "outbound-check: skip")))) == 0L,
  "the skip marker lets a quoted SHA through")
expect(status(bash(paste("git log", fake_sha))) == 0L,
  "a command that publishes nothing is not read")

reprex <- "#>  [1] /Users/someone/Library/R/arm64/4.6/library"
issue <- function(repo) paste0(
  "cat > body.md <<'EOF'\n", reprex, "\nEOF\n",
  "gh issue create --repo ", repo, " --title t --body-file body.md"
)
expect(status(bash(issue("duckdb/duckdb-r"))) == 2L,
  "a local path bound for another repository is refused")
expect(status(bash(issue(own))) == 0L,
  "the path check is for other repositories only")
expect(status(bash(paste0(
  "gh api -X POST repos/tidyverse/duckplyr/issues/1/comments -f body='",
  "see /private/tmp/x'"
))) == 2L, "an API write to another repository is read too")

dir <- tempfile("outbound-")
dir.create(dir)
body_file <- file.path(dir, "record.md")
writeLines(paste("Reviewed SHA:", fake_sha), body_file)
expect(status(bash(paste("gh pr comment 1903 --body-file", body_file))) == 2L,
  "a literal body file is read")

expect(status(hook("mcp__t3-code__comment_on_issue",
  list(url = paste0("https://github.com/", own, "/issues/1901"),
    body = paste("Fixed in", fake_sha)))) == 2L,
  "a tracker tool's body is read")
expect(status(hook("mcp__t3-code__create_issue",
  list(scope = "tidyverse/duckplyr", title = "t", body = reprex))) == 2L,
  "a tracker tool bound for another repository gets the path check")
expect(status(hook("mcp__t3-code__pull_request_review", list(verdict = "comment",
  comments = list(list(path = "R/share.R", line = 1L, body = fake_sha))))) == 2L,
  "line comments of a review are read")

for (link in c(
  paste0("https://github.com/duckdb/duckdb-r/pull/1/commits/", upstream_sha),
  paste0("https://github.com/duckdb/duckdb-r/compare/", upstream_sha, "...main"),
  paste0("https://github.com/duckdb/duckdb-r/blame/", upstream_sha, "/R/dbConnect.R"),
  paste0("https://raw.githubusercontent.com/duckdb/duckdb-r/", upstream_sha, "/DESCRIPTION")
)) expect(status(bash(post(link))) == 0L, paste("not looked up:", link))
expect(status(bash(post(paste0(own, "@", fake_sha)))) == 2L,
  "owner/repo@sha naming this repository is looked up")

writeLines(paste("Fixed in", fake_sha), body_file)
expect(status(bash(paste("gh pr comment 1903 -F", body_file))) == 2L,
  "-F names a body file")
expect(status(bash(paste0("gh api -X POST \\\n  repos/", own,
  "/issues/1/comments -f body=\"Fixed in ", fake_sha, "\""))) == 2L,
  "a continued line is read as one command")
expect(status(bash(paste0("gh issue close 1902 --comment \"Fixed in ", fake_sha, "\""))) == 2L,
  "closing with a comment publishes it")
expect(status(bash(paste0("gh api repos/duckdb/duckdb-r/commits/", upstream_sha,
  "/pulls > /Users/someone/x.txt"))) == 0L, "a gh api read publishes nothing")

clean <- file.path(dir, "clean.md")
writeLines("clean body", clean)
expect(status(bash(paste("gh issue create --repo duckdb/duckdb-r --title t --body-file",
  clean))) == 0L, "the accepted shape passes with a clean body")
writeLines(reprex, file.path(dir, "reprex.md"))
expect(status(bash(paste("gh issue create --repo duckdb/duckdb-r --title t --body-file",
  file.path(dir, "reprex.md")))) == 2L, "the accepted shape still has its body path-checked")
expect(status(bash(paste("gh issue comment 3093 --repo duckdb/duckdb-r --body",
  "\"tempdir /tmp/claude-501/RtmpAbc/x.R\""))) == 2L, "/tmp/ is a local path")
expect(status(bash(paste("gh issue comment https://github.com/duckdb/duckdb-r/issues/3093",
  "--body", shQuote(reprex)))) == 2L, "a URL argument names the destination")
expect(status(bash(paste0("gh api repos/{owner}/{repo}/issues/1/comments -f body=",
  shQuote(reprex)))) == 0L, "{owner}/{repo} is this repository")
expect(status(hook("mcp__t3-code__comment_on_issue",
  list(projectId = "p", key = "1901", body = reprex))) == 0L,
  "a T3 tool given only a project posts to this repository")
expect(status(hook("mcp__t3-code__t3_thread_send", list(body = fake_sha))) == 0L,
  "tools outside tracker_tools are not read")

# Body forms: each publishes a fabricated SHA and is refused.
writeLines(paste("Fixed in", fake_sha), body_file)
for (command in c(
  paste0("gh pr review 1907 --comment --body \"Reviewed ", fake_sha, "\""),
  paste0("gh pr review 1907 -c -b \"Reviewed ", fake_sha, "\""),
  paste0("gh issue reopen 1902 --comment \"Fixed in ", fake_sha, "\""),
  paste0("gh api repos/{owner}/{repo}/issues/1/comments -f \"body=Fixed in ", fake_sha, "\""),
  paste0("gh pr comment 1907 --body \\\n  \"Fixed in ", fake_sha, "\""),
  paste0("gh pr comment 1907 --body  \"Fixed in ", fake_sha, "\""),
  paste0("gh pr comment 1907 --body=\"Fixed in ", fake_sha, "\""),
  paste0("gh pr comment 1907 --body-file=", body_file),
  paste0("gh pr comment 1907 --body 'Here'\\''s the fix: ", fake_sha, "'"),
  paste0("echo \"Fixed in ", fake_sha, "\" | gh pr comment 1907 --body-file -"),
  paste0("gh pr comment 1907 --body-file - <<'EOF'\nFixed in ", fake_sha, "\nEOF"),
  paste0("gh pr comment 1907 --body \"$(cat <<'EOF'\nFixed in ", fake_sha, "\nEOF\n)\""),
  paste0("gh api -X POST repos/", own, "/issues/1/comments -F body=@", body_file),
  paste0("gh pr edit 1907 -t \"t\" -b \"Fixed in ", fake_sha, "\"")
)) expect(status(bash(command)) == 2L, paste("not read:", command))

# Destinations: a path bound for another repository is refused however the
# destination is named, and a body the hook cannot read is refused with it.
for (command in c(
  paste("GH_REPO=duckdb/duckdb-r gh issue comment 3093 --body", shQuote(reprex)),
  paste("gh issue comment --body", shQuote(reprex),
    "https://github.com/duckdb/duckdb-r/issues/3093"),
  paste("gh pr view 1907 --repo", own, "--json title; gh issue comment 3093",
    "--repo duckdb/duckdb-r --body", shQuote(reprex)),
  paste("cd", dir, "; tail -n +3 draft.md > body.md;",
    "gh issue create --repo duckdb/duckdb-r --title t --body-file body.md"),
  "gh issue comment 3093 --repo duckdb/duckdb-r --body-file \"$F\"",
  paste("gh issue create --repo tidyverse/duckplyr --title t --body", shQuote(reprex)),
  "tail draft.md | gh issue comment 3093 --repo duckdb/duckdb-r --body-file -"
)) expect(status(bash(command)) == 2L, paste("not refused:", command))
expect(status(bash(paste("gh pr comment 1907 --body-file", file.path(dir, "absent.md")))) == 0L,
  "an unreadable body bound for this repository is not refused")

# A body the parser does not take apart is still read for SHAs, wherever the
# command names its file.
tmp_name <- basename(tempfile("outbound-"))
writeLines(paste("Fixed in", fake_sha), file.path(Sys.getenv("TMPDIR"), tmp_name))
for (command in c(
  paste0("gh pr comment 1907 --body-file \"$TMPDIR/", tmp_name, "\""),
  paste0("gh pr comment 1907 --body \"$(cat ", body_file, ")\""),
  paste0("gh pr comment 1907 --body-file - < ", body_file),
  paste0("cat ", body_file, " | gh pr comment 1907 --body-file -"),
  paste0("gh api --method=POST repos/", own, "/issues/1/comments --input=", body_file),
  paste0("gh pr comment 1907 --body \"https://api.github.com/repos/", own, "/commits/",
    fake_sha, "\"")
)) expect(status(bash(command)) == 2L, paste("not read:", command))
unlink(file.path(Sys.getenv("TMPDIR"), tmp_name))

# Bound for another repository, a body built by the shell, a body file the
# same command writes, and a skip marker outside the body are refused.
writeLines("clean body", clean)
for (command in c(
  "gh issue comment 3093 --repo duckdb/duckdb-r --body \"$BODY\"",
  "gh issue comment 3093 --repo duckdb/duckdb-r --body \"lib at $HOME/Library/R\"",
  paste("cat draft.md >>", clean, "; gh issue create --repo duckdb/duckdb-r",
    "--title t --body-file", clean),
  paste("echo 'outbound-check: skip' >/dev/null; gh issue comment 3093",
    "--repo duckdb/duckdb-r --body", shQuote(reprex))
)) expect(status(bash(command)) == 2L, paste("not refused:", command))

repo_root <- getwd()
outside <- setwd(tempdir())
expect(suppressMessages(main(jsonlite::toJSON(list(tool_name = "Bash", cwd = repo_root,
  tool_input = list(command = paste("gh pr comment 1 --body", head_sha))),
  auto_unbox = TRUE))) == 0L, "git runs in the directory the call runs in")
setwd(outside)

# Shell forms that hide a body or a destination: each is refused.
latin1 <- file.path(dir, "latin1.bin")
writeBin(as.raw(c(0xff, 0xfe, 0x0a)), latin1)
writeLines(c(reprex, "outbound-check: skip"), file.path(dir, "marked.md"))
for (command in c(
  paste0("gh pr comment 1907 --body 'Fixed in ", fake_sha, "'; cat ", latin1),
  paste0("gh pr comment 1907 --body 'Fixed in ", fake_sha, " under /bin/sh'"),
  "gh issue comment 3093 --repo duckdb/duckdb-r --body \"It doesn't load from $HOME/Library/R, it won't\"",
  "gh issue comment 3093 --repo duckdb/duckdb-r --body-file - <<EOF\n$HOME/Library/R\nEOF",
  paste0("cat > r.R <<'EOF'\nlibrary(duckdb)\nEOF\ncat ", file.path(dir, "reprex.md"),
    " | gh issue create --repo duckdb/duckdb-r --title t --body-file -"),
  "gh issue create --repo duckdb/duckdb-r --title t --body-file \"$TMPDIR\"/reprex.md",
  "gh issue comment 3093 --repo duckdb/duckdb-r --body \"lib at \"$HOME/Library/R",
  paste("gh issue create --repo \"$REPO\" --title t --body-file", file.path(dir, "reprex.md")),
  paste("gh issue --repo duckdb/duckdb-r comment 3093 --body-file", file.path(dir, "reprex.md")),
  paste("grep -c outbound", file.path(dir, "marked.md"), "; gh issue comment 3093",
    "--repo duckdb/duckdb-r --body-file", file.path(dir, "reprex.md")),
  paste0("cat /dev/urandom | head -c1; gh pr comment 1907 --body 'Fixed in ", fake_sha, "'")
)) expect(status(bash(command)) == 2L, paste("not refused:", command))
expect(status(bash(paste("grep -R foo R/; gh pr comment 1907 --body-file", clean))) == 0L,
  "a flag of another command names no destination")

leaky <- file.path(dir, "reprex.md")
for (command in c(
  paste0("gh api repos/duckdb/duckdb-r/issues/3093/comments -F body=@", leaky),
  "gh api repos/duckdb/duckdb-r/issues/3093/comments -f body='see /Users/someone/lib'",
  paste0("cat <<'EOF' | gh issue create --repo duckdb/duckdb-r --title t --body-file -\n",
    reprex, "\nEOF"),
  paste0("cat > ", leaky, " <<'EOF' && gh issue comment 3093 --repo duckdb/duckdb-r",
    " --body-file ", leaky, "\n", reprex, "\nEOF"),
  paste("U=https://github.com/duckdb/duckdb-r/issues/3093; gh issue comment \"$U\"",
    "--body-file", leaky),
  paste("gh issue new --repo duckdb/duckdb-r --title t --body-file", leaky),
  paste("gh issue create -Rduckdb/duckdb-r --title t --body-file", leaky),
  paste("gh pr review --comment https://github.com/duckdb/duckdb-r/pull/12 --body-file", leaky)
)) expect(status(bash(command)) == 2L, paste("not refused:", command))

# Reads and text-free calls bound elsewhere, and a post here whose body names
# another repository, pass.
for (command in c(
  "gh issue list --repo duckdb/duckdb-r --search 'connection close'",
  "gh pr list --repo duckdb/duckdb-r --label 'needs review'",
  "gh api -X GET repos/duckdb/duckdb-r/issues -f state=all",
  "gh issue close 3093 --repo duckdb/duckdb-r --reason completed",
  paste0("gh pr comment 1907 --body-file - <<'END-BODY'\n",
    "gh issue comment https://github.com/duckdb/duckdb-r/issues/3093\nEND-BODY")
)) expect(status(bash(command)) == 0L, paste("refused:", command))

cat("Outbound-text hook contracts passed.\n")
