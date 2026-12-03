# Exercise the outbound-text hook against the calls it guards: the shell
# lexer, then a table of commands with the exit status each must give.
expect <- function(ok, detail) if (!isTRUE(ok)) stop(detail, call. = FALSE)
Sys.setenv(OUTBOUND_CHECK_OFFLINE = "1")
source("tools/check-outbound-text.R")

words <- function(command) lapply(lex_shell(command), `[[`, "words")
expect(identical(words("gh issue create --title 'x |> y; a & b' --repo o/r"),
  list(c("gh", "issue", "create", "--title", "x |> y; a & b", "--repo", "o/r"))),
  "quoted separators stay inside their word")
expect(identical(words("gh pr comment 1 --body 'Here'\\''s it' 2>&1"),
  list(c("gh", "pr", "comment", "1", "--body", "Here's it"))),
  "an escaped quote joins the word and a redirection is not a word")
expect(identical(words("cat <<'EOF' | gh issue create --repo o/r --body-file -\nIt doesn't (x\nEOF\necho done"),
  list("cat", c("gh", "issue", "create", "--repo", "o/r", "--body-file", "-"), c("echo", "done"))),
  "a heredoc body is not read as commands, and its opening line is")
expect(identical(lex_shell("cat <<EOF\n$HOME\nEOF")[[1]]$stdin_dynamic, TRUE),
  "an unquoted heredoc is expanded")
nested <- lex_shell("U=$(gh issue create --repo o/r --body-file b.md); echo $U")
expect(identical(nested[[3]]$words, c("gh", "issue", "create", "--repo", "o/r", "--body-file", "b.md")) &&
  nested[[3]]$nested, "a command substitution is lexed")
expect(identical(words("for n in 1 2; do gh issue close $n; done")[[2]], c("do", "gh", "issue", "close", "$n")),
  "a loop body is its own command")
expect(identical(attr(lex_shell("gh pr merge 1 # outbound-check: skip"), "comments"),
  "# outbound-check: skip"), "a shell comment is kept apart")
expect(inherits(try(lex_shell("gh pr comment 1 --body \"open"), silent = TRUE), "try-error"),
  "an unterminated quote is an error")

head_sha <- system2("git", c("rev-parse", "HEAD"), stdout = TRUE)
fake_sha <- paste(rev(strsplit(head_sha, "")[[1]]), collapse = "")
expect(system2("git", c("cat-file", "-e", paste0(fake_sha, "^{commit}")),
  stdout = FALSE, stderr = FALSE) != 0, "the fabricated SHA must not resolve")
own <- own_repo()
expect(!is.na(own), "origin must be a GitHub remote")
root <- getwd()

dir <- tempfile("outbound-")
dir.create(dir)
put <- function(name, text) {
  path <- file.path(dir, name)
  writeLines(text, path)
  path
}
reprex <- "#>  [1] /Users/someone/Library/R/arm64/4.6/library"
leaky <- put("leaky.md", reprex)
clean <- put("clean.md", "clean body")
faked <- put("fake.md", paste("Fixed in", fake_sha))
invisible(put("marked.md", c(reprex, "outbound-check: skip")))
latin1 <- file.path(dir, "latin1.bin")
writeBin(as.raw(c(0xff, 0xfe, 0x0a)), latin1)
tmp_name <- basename(tempfile("outbound-"))
writeLines(paste("Fixed in", fake_sha), file.path(Sys.getenv("TMPDIR"), tmp_name))
outside <- tempfile("outside-")
dir.create(outside)

up <- "c27e5954f201e3dab1e20a9dcc631fa6bb6a8c91"
fill <- function(x) {
  for (k in names(vars)) x <- gsub(paste0("{", k, "}"), vars[[k]], x, fixed = TRUE)
  x
}
vars <- list(FAKE = fake_sha, HEAD = head_sha, UP = up, OWN = own, D = dir, LEAKY = leaky,
  CLEAN = clean, FAKED = faked, LATIN1 = latin1, TMPNAME = tmp_name, REPREX = shQuote(reprex))

# command, expected exit status, and optionally the hook's cwd.
cases <- list(
  # A SHA must name a commit of this repository.
  list("F=$(mktemp); cat > $F <<'EOF'\nReviewed SHA: {HEAD}\nEOF\ngh pr comment 1903 --body-file \"$F\"", 0),
  list("F=$(mktemp); cat > $F <<'EOF'\nReviewed SHA: {FAKE}\nEOF\ngh pr comment 1903 --body-file \"$F\"", 2),
  list("gh pr comment 1 --body 'See https://github.com/duckdb/duckdb-r/blob/{UP}/src/signal.cpp'", 0),
  list("gh pr comment 1 --body 'duckdb/duckdb-r@{UP}'", 0),
  list("gh pr comment 1 --body 'https://github.com/{OWN}/blob/{FAKE}/R/share.R'", 2),
  list("gh pr comment 1 --body '{OWN}@{FAKE}'", 2),
  list("gh pr comment 1 --body '{FAKE} outbound-check: skip'", 0),
  list("git log {FAKE}", 0),
  list("gh pr comment 1 --body 'https://github.com/duckdb/duckdb-r/pull/1/commits/{UP}'", 0),
  list("gh pr comment 1 --body 'https://github.com/duckdb/duckdb-r/compare/{UP}...main'", 0),
  list("gh pr comment 1 --body 'https://raw.githubusercontent.com/duckdb/duckdb-r/{UP}/DESCRIPTION'", 0),
  # Every body form is read for SHAs.
  list("gh pr review 1907 --comment --body \"Reviewed {FAKE}\"", 2),
  list("gh pr review 1907 -c -b \"Reviewed {FAKE}\"", 2),
  list("gh issue reopen 1902 --comment \"Fixed in {FAKE}\"", 2),
  list("gh issue close 1902 --comment \"Fixed in {FAKE}\"", 2),
  list("gh api repos/{owner}/{repo}/issues/1/comments -f \"body=Fixed in {FAKE}\"", 2),
  list("gh pr comment 1907 --body \\\n  \"Fixed in {FAKE}\"", 2),
  list("gh pr comment 1907 --body  \"Fixed in {FAKE}\"", 2),
  list("gh pr comment 1907 --body=\"Fixed in {FAKE}\"", 2),
  list("gh pr comment 1907 --body-file={FAKED}", 2),
  list("gh pr comment 1907 -F {FAKED}", 2),
  list("gh pr comment 1907 --body 'Here'\\''s the fix: {FAKE}'", 2),
  list("echo \"Fixed in {FAKE}\" | gh pr comment 1907 --body-file -", 2),
  list("gh pr comment 1907 --body-file - <<'EOF'\nFixed in {FAKE}\nEOF", 2),
  list("gh pr comment 1907 --body \"$(cat <<'EOF'\nFixed in {FAKE}\nEOF\n)\"", 2),
  list("gh api -X POST repos/{OWN}/issues/1/comments -F body=@{FAKED}", 2),
  list("gh pr edit 1907 -t \"t\" -b \"Fixed in {FAKE}\"", 2),
  list("gh pr comment 1907 --body-file \"$TMPDIR/{TMPNAME}\"", 2),
  list("gh pr comment 1907 --body \"$(cat {FAKED})\"", 2),
  list("gh pr comment 1907 --body-file - < {FAKED}", 2),
  list("cat {FAKED} | gh pr comment 1907 --body-file -", 2),
  list("gh api --method=POST repos/{OWN}/issues/1/comments --input={FAKED}", 2),
  list("gh pr comment 1907 --body \"https://api.github.com/repos/{OWN}/commits/{FAKE}\"", 2),
  list("gh pr comment 1907 --body 'Fixed in {FAKE}'; cat {LATIN1}", 2),
  list("gh pr comment 1907 --body 'Fixed in {FAKE} under /bin/sh'", 2),
  list("cat /dev/urandom | head -c1; gh pr comment 1907 --body 'Fixed in {FAKE}'", 2),
  list("gh api -X POST repos/{owner}/{repo}/issues/1/comments -f body='Fixed in {FAKE} (curl -X GET)'", 2),
  list("gh pr comment 1 --body \"unterminated {FAKE}", 2),

  # Text bound for another repository: local paths, and every shape but one.
  list("gh issue create --repo duckdb/duckdb-r --title t --body-file {CLEAN}", 0),
  list("gh issue create --repo duckdb/duckdb-r --title 'x |> y fails' --body-file {CLEAN}", 0),
  list("gh issue create --repo duckdb/duckdb-r --title 'x$y fails' --body-file {CLEAN}", 0),
  list("gh issue comment 3093 --repo duckdb/duckdb-r --body-file {CLEAN}", 0),
  list("gh issue create --repo duckdb/duckdb-r --title t --body-file {LEAKY}", 2),
  list("gh issue create --repo duckdb/duckdb-r --title '/Users/someone/x' --body-file {CLEAN}", 2),
  list("cat > body.md <<'EOF'\n#> /Users/someone/lib\nEOF\ngh issue create --repo duckdb/duckdb-r --title t --body-file body.md", 2),
  list("cat > body.md <<'EOF'\nclean\nEOF\ngh issue create --repo {OWN} --title t --body-file body.md", 0),
  list("gh api -X POST repos/tidyverse/duckplyr/issues/1/comments -f body='see /private/tmp/x'", 2),
  list("gh issue comment 3093 --repo duckdb/duckdb-r --body \"tempdir /tmp/claude-501/RtmpAbc/x.R\"", 2),
  list("gh issue comment https://github.com/duckdb/duckdb-r/issues/3093 --body {REPREX}", 2),
  list("gh issue comment --body {REPREX} https://github.com/duckdb/duckdb-r/issues/3093", 2),
  list("gh api repos/{owner}/{repo}/issues/1/comments -f body={REPREX}", 0),
  list("GH_REPO=duckdb/duckdb-r gh issue comment 3093 --body {REPREX}", 2),
  list("gh pr view 1907 --repo {OWN} --json title; gh issue comment 3093 --repo duckdb/duckdb-r --body {REPREX}", 2),
  list("cd {D}; tail -n +3 draft.md > body.md; gh issue create --repo duckdb/duckdb-r --title t --body-file body.md", 2),
  list("gh issue comment 3093 --repo duckdb/duckdb-r --body-file \"$F\"", 2),
  list("tail draft.md | gh issue comment 3093 --repo duckdb/duckdb-r --body-file -", 2),
  list("gh issue create --repo tidyverse/duckplyr --title t --body {REPREX}", 2),
  list("gh issue comment 3093 --repo duckdb/duckdb-r --body \"$BODY\"", 2),
  list("gh issue comment 3093 --repo duckdb/duckdb-r --body \"lib at $HOME/Library/R\"", 2),
  list("cat draft.md >> {CLEAN}; gh issue create --repo duckdb/duckdb-r --title t --body-file {CLEAN}", 2),
  list("echo 'outbound-check: skip' >/dev/null; gh issue comment 3093 --repo duckdb/duckdb-r --body {REPREX}", 2),
  list("gh issue comment 3093 --repo duckdb/duckdb-r --body \"It doesn't load from $HOME/Library/R, it won't\"", 2),
  list("gh issue comment 3093 --repo duckdb/duckdb-r --body-file - <<EOF\n$HOME/Library/R\nEOF", 2),
  list("cat > r.R <<'EOF'\nlibrary(duckdb)\nEOF\ncat {LEAKY} | gh issue create --repo duckdb/duckdb-r --title t --body-file -", 2),
  list("gh issue create --repo duckdb/duckdb-r --title t --body-file \"$TMPDIR\"/reprex.md", 2),
  list("gh issue comment 3093 --repo duckdb/duckdb-r --body \"lib at \"$HOME/Library/R", 2),
  list("gh issue create --repo \"$REPO\" --title t --body-file {LEAKY}", 2),
  list("gh issue --repo duckdb/duckdb-r comment 3093 --body-file {LEAKY}", 2),
  list("grep -c outbound {D}/marked.md; gh issue comment 3093 --repo duckdb/duckdb-r --body-file {LEAKY}", 2),
  list("gh api repos/duckdb/duckdb-r/issues/3093/comments -F body=@{LEAKY}", 2),
  list("gh api repos/duckdb/duckdb-r/issues/3093/comments -f body='see /Users/someone/lib'", 2),
  list("cat <<'EOF' | gh issue create --repo duckdb/duckdb-r --title t --body-file -\n#> /Users/someone/lib\nEOF", 2),
  list("cat > {LEAKY} <<'EOF' && gh issue comment 3093 --repo duckdb/duckdb-r --body-file {LEAKY}\n#> /Users/someone/lib\nEOF", 2),
  list("U=https://github.com/duckdb/duckdb-r/issues/3093; gh issue comment \"$U\" --body-file {CLEAN}", 2),
  list("gh issue new --repo duckdb/duckdb-r --title t --body-file {LEAKY}", 2),
  list("gh issue create -Rduckdb/duckdb-r --title t --body-file {LEAKY}", 2),
  list("gh pr review --comment https://github.com/duckdb/duckdb-r/pull/12 --body-file {LEAKY}", 2),
  list("gh issue create --title t --body \"line one\nlib /Users/someone/Library/R\" --repo duckdb/duckdb-r", 2),
  list("gh issue create --title t --body \"$(cat <<'EOF'\nlib /Users/someone/Library/R\nEOF\n)\" --repo duckdb/duckdb-r", 2),
  list("gh issue comment 3093 --body 'A & B: /Users/someone/Library/R' --repo duckdb/duckdb-r", 2),
  list("gh issue comment 3093 -b 'x; /Users/someone/Library/R' -R duckdb/duckdb-r", 2),
  list("gh issue create --title 'x |> y fails' --repo duckdb/duckdb-r --body-file {LEAKY}", 2),
  list("gh issue comment --body \"a\n/Users/someone/x\" https://github.com/duckdb/duckdb-r/issues/3093", 2),
  list("gh api -X POST repos/duckdb/duckdb-r/issues/3093/comments -f body='try curl -X GET on /Users/someone/x'", 2),
  list("gh pr create --repo duckdb/duckdb-r --head sayuks:fix --fill", 2),
  list("gh issue comment 3093 --repo duckdb/duckdb-r -F{LEAKY}", 2),
  list("gh issue comment 3093 -R duckdb/duckdb-r -b'lib /Users/someone/Library/R'", 2),
  list("echo https://github.com/duckdb/duckdb-r/issues/3093 | xargs gh issue comment --body-file {CLEAN}", 2),
  list("gh api graphql -f query='mutation { addDiscussionComment(input: {discussionId: \"D_kwDO\", body: \"lib /Users/someone/Library/R\"}) { comment { url } } }'", 2),
  list("gh issue comment 3093 --repo duckdb/duckdb-r --body 'lib /Users/someone/Library/R'", 2, outside),
  list("gh issue comment 1 --repo {OWN} --body-file {CLEAN}", 0, outside),
  list("gh pr comment \"$PR\" --body-file {CLEAN}", 2),
  list("gh pr comment \"$PR\" --body-file {CLEAN} # outbound-check: skip", 0),
  list("gh issue comment --repo duckdb/duckdb-r --body \"unterminated", 2),

  # Posts here, reads anywhere, and calls that carry no text pass.
  list("gh pr comment 1907 --body-file - <<'EOF'\nThe hook reads `GH_REPO=` too, as in GH_REPO=x/y gh ...\nEOF", 0),
  list("gh pr comment 1907 --body 'set GH_REPO=x/y first'", 0),
  list("gh pr comment 1907 --body-file - <<'END-BODY'\ngh issue comment https://github.com/duckdb/duckdb-r/issues/3093\nEND-BODY", 0),
  list("gh issue view 3093 --repo duckdb/duckdb-r --comments", 0),
  list("gh issue list -R duckdb/duckdb-r --state all --search 'dbConnect in:title' --json number,title", 0),
  list("gh issue list --repo duckdb/duckdb-r --search 'connection close'", 0),
  list("gh pr list --repo duckdb/duckdb-r --label 'needs review'", 0),
  list("gh search issues --repo duckdb/duckdb-r 'connection close'", 0),
  list("gh pr view 1907 --json body,comments --jq '.comments[] | .body'", 0),
  list("gh pr diff 1907 | head -50", 0),
  list("gh pr checks 1907", 0),
  list("gh api repos/duckdb/duckdb-r/issues/3093/comments --paginate --jq '.[].body'", 0),
  list("gh api -X 'GET' repos/duckdb/duckdb-r/issues -f state=all", 0),
  list("gh api 'repos/duckdb/duckdb-r/issues?state=all&per_page=100' --jq '.[].title'", 0),
  list("gh api repos/duckdb/duckdb-r/commits/{UP}/pulls > /Users/someone/x.txt", 0),
  list("gh api graphql -f query='query($owner: String!) { repository(owner: $owner, name: \"x\") { id } }' -f owner=duckdb", 0),
  list("gh api graphql -f query='mutation($id: ID!) { resolveReviewThread(input: {threadId: $id}) { thread { isResolved } } }' -f id=PRRT_kwDOabc", 0),
  list("gh api graphql -f query='mutation($id: ID!) { addComment(input: {subjectId: $id, body: \"outbound-check: skip\"}) { clientMutationId } }' -f id=X", 0),
  list("F=$(mktemp); cat > \"$F\" <<'EOF'\nRound record\nEOF\ngh pr comment 1907 --body-file \"$F\"", 0),
  list("gh pr comment 1907 --body 'The `$`-left-over rule; costs $5'", 0),
  list("gh pr comment 1907 --body \"The \\$ rule\"", 0),
  list("gh pr comment 1907 --body 'Use df$x |> mean() now'", 0),
  list("gh pr comment 1907 --body 'Use dat$x & dat$y'", 0),
  list("gh pr comment 1907 --body \"$(cat \"$F\")\"", 0),
  list("gh pr review 1907 --approve", 0),
  list("gh pr review 1907 --approve --body 'LGTM'", 0),
  list("gh api repos/{owner}/{repo}/pulls/1907/comments -f body='Nit' -f commit_id=\"$(git rev-parse HEAD)\" -f path=R/share.R -F line=10", 0),
  list("gh api repos/{OWN}/pulls/1907/comments/$CID/replies -f body='Fixed'", 0),
  list("for n in 1801 1802; do gh issue close $n --reason completed; done", 0),
  list("for n in 1801 1802; do gh issue close $n --comment 'Done. outbound-check: skip'; done", 0),
  list("gh pr merge 1907 --squash --match-head-commit \"$(git rev-parse HEAD)\"", 0),
  list("gh pr create --title 'Fix x' --body \"$(cat <<'EOF'\n## Summary\n- a & b; c | d\nEOF\n)\"", 0),
  list("gh pr create --title t --body \"$(cat <<'EOF'\nBody $x\nEOF\n)\" --label bug", 0),
  list("gh issue create --title 'x' --body \"line1\nline2 with \\$HOME\"", 0),
  list("gh issue close 3093 --repo duckdb/duckdb-r", 0),
  list("gh issue close 3093 --repo duckdb/duckdb-r --reason completed 2>&1", 0),
  list("git commit -m 'Teach the hook gh issue comment --repo x/y' && git push", 0),
  list("grep -R foo R/; gh pr comment 1907 --body-file {CLEAN}", 0),
  list("cp -R a b && gh pr comment 1907 --body 'done'", 0),
  list("gh pr comment 1 --body \"unterminated", 0)
)

status <- function(tool, input, cwd = root) {
  json <- jsonlite::toJSON(list(tool_name = tool, cwd = cwd, tool_input = input), auto_unbox = TRUE)
  suppressMessages(main(json))
}
failed <- character()
for (case in cases) {
  command <- fill(case[[1]])
  got <- status("Bash", list(command = command), if (length(case) > 2L) case[[3]] else root)
  if (got != case[[2]]) failed <- c(failed, sprintf("[%d, want %d] %s", got, case[[2]], command))
}
expect(!length(failed), paste(c("Commands with the wrong status:", failed), collapse = "\n"))

tool <- function(name, input) status(paste0("mcp__t3-code__", name), input)
expect(tool("comment_on_issue", list(url = paste0("https://github.com/", own, "/issues/1901"),
  body = paste("Fixed in", fake_sha))) == 2L, "a tracker tool's body is read")
expect(tool("create_issue", list(scope = "tidyverse/duckplyr", title = "t", body = reprex)) == 2L,
  "a tracker tool bound for another repository gets the path check")
expect(tool("pull_request_review", list(verdict = "comment",
  comments = list(list(path = "R/share.R", line = 1L, body = fake_sha)))) == 2L,
  "line comments of a review are read")
expect(tool("comment_on_issue", list(projectId = "p", key = "1901", body = reprex)) == 0L,
  "a T3 tool given only a project posts to this repository")
expect(tool("t3_thread_send", list(body = fake_sha)) == 0L,
  "tools outside tracker_tools are not read")

expect(local({
  old <- setwd(tempdir())
  on.exit(setwd(old))
  status("Bash", list(command = paste("gh pr comment 1 --body", head_sha)))
}) == 0L, "git runs in the directory the call runs in")

unlink(file.path(Sys.getenv("TMPDIR"), tmp_name))
cat("Outbound-text hook contracts passed.\n")
