# Exercise the outbound-text hook against the calls it guards.
expect <- function(ok, detail) if (!isTRUE(ok)) stop(detail, call. = FALSE)
Sys.setenv(OUTBOUND_CHECK_OFFLINE = "1")
source("tools/check-outbound-text.R")

head_sha <- system2("git", c("rev-parse", "HEAD"), stdout = TRUE)
fake_sha <- paste(rev(strsplit(head_sha, "")[[1]]), collapse = "")
expect(system2("git", c("cat-file", "-e", paste0(fake_sha, "^{commit}")),
  stdout = FALSE, stderr = FALSE) != 0, "the fabricated SHA must not resolve")
upstream_sha <- "c27e5954f201e3dab1e20a9dcc631fa6bb6a8c91"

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
  "https://github.com/sayuks/marginplyr/blob/", fake_sha, "/R/share.R"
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
expect(status(bash(issue("sayuks/marginplyr"))) == 0L,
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
  list(url = "https://github.com/sayuks/marginplyr/issues/1901",
    body = paste("Fixed in", fake_sha)))) == 2L,
  "a tracker tool's body is read")
expect(status(hook("mcp__t3-code__create_issue",
  list(scope = "tidyverse/duckplyr", title = "t", body = reprex))) == 2L,
  "a tracker tool bound for another repository gets the path check")
expect(status(hook("mcp__t3-code__pull_request_review", list(verdict = "comment",
  comments = list(list(path = "R/share.R", line = 1L, body = fake_sha))))) == 2L,
  "line comments of a review are read")

cat("Outbound-text hook contracts passed.\n")
