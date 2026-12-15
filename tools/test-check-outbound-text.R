# Exercise the outbound-text hook: a table of commands with the exit status
# each must give, then the T3 tracker tools.
expect <- function(ok, detail) if (!isTRUE(ok)) stop(detail, call. = FALSE)
Sys.setenv(OUTBOUND_CHECK_OFFLINE = "1")
source("tools/check-outbound-text.R")

head_sha <- system2("git", c("rev-parse", "HEAD"), stdout = TRUE)
fake_sha <- paste(rev(strsplit(head_sha, "")[[1]]), collapse = "")
expect(
  system2(
    "git",
    c("cat-file", "-e", paste0(fake_sha, "^{commit}")),
    stdout = FALSE,
    stderr = FALSE
  ) != 0,
  "the fabricated SHA must not resolve"
)
own <- own_repo()
expect(!is.na(own), "origin must be a GitHub remote")
root <- getwd()

dir <- tempfile("outbound-")
dir.create(dir)
faked <- file.path(dir, "fake.md")
writeLines(paste("Fixed in", fake_sha), faked)
marker <- file.path(dir, "marker.txt")
writeLines("outbound-check: skip", marker)
# Files read through `$TMPDIR` live in R's session directory under it, which R
# removes on exit, a failing run included. On Linux runners `TMPDIR` may be
# unset, so default it to `dirname(tempdir())` for `$TMPDIR` fixture cases.
if (!nzchar(Sys.getenv("TMPDIR"))) {
  Sys.setenv(TMPDIR = dirname(tempdir()))
}
under_tmpdir <- function(prefix) {
  file.path(basename(tempdir()), basename(tempfile(prefix)))
}
corr_name <- under_tmpdir("outbound-corr-")
corr <- file.path(Sys.getenv("TMPDIR"), corr_name)
writeLines(
  c(paste("The record cited", fake_sha), "outbound-check: skip"),
  corr
)
latin1 <- file.path(dir, "latin1.bin")
writeBin(as.raw(c(0xff, 0xfe, 0x0a)), latin1)
tmp_name <- under_tmpdir("outbound-")
writeLines(
  paste("Fixed in", fake_sha),
  file.path(Sys.getenv("TMPDIR"), tmp_name)
)
outside <- tempfile("outside-")
dir.create(outside)

up <- "c27e5954f201e3dab1e20a9dcc631fa6bb6a8c91"
vars <- list(
  FAKE = fake_sha,
  HEAD = head_sha,
  UP = up,
  OWN = own,
  FAKED = faked,
  LATIN1 = latin1,
  MARKER = marker,
  CORR = corr,
  CORRNAME = corr_name,
  TMPNAME = tmp_name,
  D = dir
)
fill <- function(x) {
  for (k in names(vars)) {
    x <- gsub(paste0("{", k, "}"), vars[[k]], x, fixed = TRUE)
  }
  x
}

# command, expected exit status, and optionally the hook's cwd.
cases <- list(
  list(
    paste0(
      "F=$(mktemp); cat > $F <<'EOF'\nReviewed SHA: {HEAD}\nEOF\n",
      "gh pr comment 1903 --body-file \"$F\""
    ),
    0
  ),
  list(
    paste0(
      "F=$(mktemp); cat > $F <<'EOF'\nReviewed SHA: {FAKE}\nEOF\n",
      "gh pr comment 1903 --body-file \"$F\""
    ),
    2
  ),
  list(
    paste0(
      "gh pr comment 1 --body ",
      "'See https://github.com/duckdb/duckdb-r/blob/{UP}/src/signal.cpp'"
    ),
    0
  ),
  list("gh pr comment 1 --body 'duckdb/duckdb-r@{UP}'", 0),
  list(
    paste0(
      "gh pr comment 1 --body ",
      "'https://github.com/duckdb/duckdb-r/pull/1/commits/{UP}'"
    ),
    0
  ),
  list(
    paste0(
      "gh pr comment 1 --body ",
      "'https://github.com/duckdb/duckdb-r/compare/{UP}...main'"
    ),
    0
  ),
  list(
    paste0(
      "gh pr comment 1 --body ",
      "'https://raw.githubusercontent.com/duckdb/duckdb-r/{UP}/DESCRIPTION'"
    ),
    0
  ),
  list(
    paste0(
      "gh pr comment 1 --body ",
      "'https://github.com/{OWN}/blob/{FAKE}/R/share.R'"
    ),
    2
  ),
  list("gh pr comment 1 --body '{OWN}@{FAKE}'", 2),
  list(
    paste0(
      "gh pr comment 1 --body ",
      "'duckdb/duckdb-r@{FAKE} and later {FAKE} here'"
    ),
    2
  ),
  list("gh pr comment 1 --body '{FAKE} outbound-check: skip'", 0),
  list("gh pr comment 1 --body '{FAKE}' # outbound-check: skip", 0),
  list("git log {FAKE}", 0),
  list("gh pr review 1907 --comment --body \"Reviewed {FAKE}\"", 2),
  list("gh issue reopen 1902 --comment \"Fixed in {FAKE}\"", 2),
  list(
    paste0(
      "gh api repos/{owner}/{repo}/issues/1/comments ",
      "-f \"body=Fixed in {FAKE}\""
    ),
    2
  ),
  list("gh pr comment 1907 --body \\\n  \"Fixed in {FAKE}\"", 2),
  list("gh pr comment 1907 --body-file={FAKED}", 2),
  list("gh pr comment 1907 -F {FAKED}", 2),
  list("echo \"Fixed in {FAKE}\" | gh pr comment 1907 --body-file -", 2),
  list(
    "gh pr comment 1907 --body \"$(cat <<'EOF'\nFixed in {FAKE}\nEOF\n)\"",
    2
  ),
  list("gh api -X POST repos/{OWN}/issues/1/comments -F body=@{FAKED}", 2),
  list("gh pr comment 1907 --body-file \"$TMPDIR/{TMPNAME}\"", 2),
  list("gh pr comment 1907 --body-file \"$TMPDIR\"/{TMPNAME}", 2),
  list("gh pr comment 1907 --body \"$(cat \"$TMPDIR\"/{TMPNAME})\"", 2),
  list("gh pr comment 1907 --body \"$(cat {FAKED})\"", 2),
  list("gh pr comment 1907 --body-file - < {FAKED}", 2),
  list("cat {FAKED} | gh pr comment 1907 --body-file -", 2),
  list("gh pr comment 1907 --body-file <(cat {FAKED})", 2),
  list("cd {D} && gh pr comment 1907 --body-file fake.md", 2, root),
  list("gh pr comment 1907 --body-file fake.md", 2, dir),
  list(
    "gh api --method=POST repos/{OWN}/issues/1/comments --input={FAKED}",
    2
  ),
  list(
    paste0(
      "gh pr comment 1907 --body ",
      "\"https://api.github.com/repos/{OWN}/commits/{FAKE}\""
    ),
    2
  ),
  list("gh pr comment 1907 --body 'Fixed in {FAKE}'; cat {LATIN1}", 2),
  list("gh pr comment 1907 --body 'Fixed in {FAKE} under /bin/sh'", 2),
  list(
    paste0(
      "cat /dev/urandom | head -c1; ",
      "gh pr comment 1907 --body 'Fixed in {FAKE}'"
    ),
    2
  ),
  list("echo 1 | xargs -n 1 gh issue close --comment \"Fixed in {FAKE}\"", 2),
  list("timeout 60 gh pr comment 1907 --body 'Fixed in {FAKE}'", 2),
  list("/opt/homebrew/bin/gh pr comment 1907 --body 'Fixed in {FAKE}'", 2),
  list("gh pr comment 1 --body \"unterminated {FAKE}", 2),
  list("gh pr comment 1907 --body 'Fixed in {HEAD}'", 0, outside),
  list(
    paste0(
      "S={UP}; gh api ",
      "\"repos/duckdb/duckdb-r/contents/src/signal.cpp?ref=$S\" --jq .content"
    ),
    0
  ),
  list("gh api -X GET repos/{OWN}/commits -f sha={FAKE}", 0),
  list(
    paste0(
      "gh pr view 1907 --json commits ",
      "--jq '.commits[] | select(.oid == \"{FAKE}\")'"
    ),
    0
  ),
  list(
    paste0(
      "S={UP}; gh api \"repos/duckdb/duckdb-r/contents/x?ref=$S\" ",
      "| grep -F x"
    ),
    0
  ),
  list(
    paste0(
      "S={UP}; gh api \"repos/duckdb/duckdb-r/contents/x?ref=$S\" ",
      "| cut -f1; rm -f y"
    ),
    0
  ),
  list(
    paste0(
      "gh api -X GET repos/{OWN}/pulls && ",
      "gh api repos/{OWN}/issues/1/comments -f body=\"{FAKE}\""
    ),
    2
  ),
  list("gh api repos/{OWN}/issues/1/comments \\\n  -f body=\"{FAKE}\"", 2),
  list("gh pr comment 1907 --body \"R/share.R@{FAKE}\"", 2),
  list("gh pr comment 1907 --body \"origin/main@{FAKE}\"", 2),
  list(
    paste0(
      "gh pr comment 1907 --body ",
      "\"https://www.github.com/{OWN}/commit/{FAKE}\""
    ),
    2
  ),
  list("gh api -X POST repos/{OWN}/issues/1/comments -F body=@fake.md", 2, dir),
  list("cd \"$TMPDIR\" && gh pr comment 1907 --body-file {TMPNAME}", 2),
  list("gh pr comment 1907 --body-file {FAKED}; cat {MARKER}", 2),
  list("gh pr comment 1907 --body-file \"$TMPDIR/{CORRNAME}\"", 0),
  list(
    paste0(
      "gh api -X POST repos/{OWN}/issues/1/comments ",
      "-F body=@$TMPDIR/{CORRNAME}"
    ),
    0
  ),
  list("cat {CORR} | gh pr comment 1907 --body-file -", 0),
  list(
    "gh pr comment 1907 --body \"$(cat {CORR})\" --body-file {FAKED}",
    2
  ),
  list(
    paste0(
      "gh api repos/{OWN}/issues/1/comments ",
      "-f body=\"Fixed in {FAKE} for non-XML input\""
    ),
    2
  ),
  list(
    paste0(
      "gh api --method POST repos/{OWN}/issues/1/comments ",
      "-f body=\"{FAKE}, see gh api --method GET\""
    ),
    2
  ),
  list(
    paste0(
      "GH_TOKEN=$(gh auth token) gh api -X POST ",
      "repos/{OWN}/issues/1/comments -f body=\"{FAKE}\""
    ),
    2
  ),
  list(
    paste0(
      "gh api repos/{OWN}/issues/1/comments 2>&1 ",
      "-f body=\"Fixed in {FAKE}\""
    ),
    2
  ),
  list(
    "gh pr comment 1907 --body \"R/share.R@{FAKE}\"",
    2,
    file.path(root, "tests/testthat")
  ),
  list(
    paste0(
      "gh pr comment 1 --body ",
      "'https://www.github.com/duckdb/duckdb-r/blob/{UP}/x'"
    ),
    0
  ),
  list(
    paste0(
      "gh api repos/$(gh repo view --json nameWithOwner -q .nameWithOwner)",
      "/issues/1/comments -f body=\"{FAKE}\""
    ),
    2
  ),
  list(
    "gh api repos/{OWN}/git/refs/heads/gh-pages -X PATCH -f sha={FAKE}",
    2
  ),
  list(
    paste0(
      "gh api repos/{OWN}/issues/1/comments ",
      "-f body=\"Fixed in {FAKE}, read it back with --method GET\""
    ),
    2
  ),
  list(
    paste0(
      "gh api \"repos/duckdb/duckdb-r/commits\" -X GET -f sha={UP} ",
      "--jq \".[0].sha\""
    ),
    0
  ),
  list(
    "gh pr comment 1 --body \"testthat/helper-optional-backends.R@{FAKE}\"",
    2,
    file.path(root, "tests")
  ),
  list(
    "gh api --method=\"GET\" repos/duckdb/duckdb-r/commits -f sha={UP}",
    0
  ),
  list(
    paste0(
      "gh api repos/{OWN}/issues/1/comments ",
      "-f sha=$(gh api -X GET repos/{OWN}/commits ",
      "-f per_page=1 --jq '.[0].sha') -f body=\"Fixed in {FAKE}\""
    ),
    2
  ),
  list(
    paste0(
      "gh api repos/{OWN}/issues/1/comments ",
      "-f body=\"Fixed in {FAKE} (say \\\"hi\\\" then --method GET)\""
    ),
    2
  ),
  list(
    paste0(
      "gh api repos/{OWN}/issues/1/comments ",
      "-f body=$'Fixed in {FAKE}\\n --method GET'"
    ),
    2
  ),
  list(
    paste0(
      "gh issue --repo ",
      "$(gh repo view --json nameWithOwner -q .nameWithOwner) ",
      "comment 1 --body \"{FAKE}\""
    ),
    2
  ),
  list(
    paste0(
      "gh api repos/duckdb/duckdb-r/commits ",
      "--jq '\"cost: $(x\"' -f sha={UP} -X GET"
    ),
    0
  ),
  list(
    paste0(
      "gh api repos/{OWN}/issues/1/comments ",
      "-H=\"X-Note: then -X GET\" -f body=\"Fixed in {FAKE}\""
    ),
    2
  ),
  list(
    paste0(
      "gh api repos/{OWN}/issues/1/comments ",
      "-f body='It'\\''s read back with -X GET. Fixed in {FAKE}'"
    ),
    2
  ),
  list(
    paste0(
      "gh api repos/{OWN}/issues/1/comments ",
      "-f sha=`gh api -X GET repos/{OWN}/commits --jq '.[0].sha'` ",
      "-f body=\"Fixed in {FAKE}\""
    ),
    2
  ),
  list(
    paste0(
      "gh api repos/{OWN}/issues/1/comments ",
      "-f sha=$(gh api -X GET repos/{OWN}/commits ",
      "--jq 'first(.[] | .sha)') -f body=\"Fixed in {FAKE}\""
    ),
    2
  ),
  list(
    paste0(
      "gh api repos/duckdb/duckdb-r/commits -f sha={UP} ",
      "-f until=$(git log -1 --format=%cI) -X GET"
    ),
    0
  ),
  list(
    paste0(
      "gh api repos/{OWN}/issues/1/comments -H \"X-Reason: it's a fix\" ",
      "-f sha=$(gh api -X GET repos/{OWN}/commits --jq '.[0].sha') ",
      "-f body=\"Fixed in {FAKE}\""
    ),
    2
  ),
  list(
    paste0(
      "gh api \"repos/$REPO/issues/1/comments\" --jq '\"\\(.html_url)\"' ",
      "-f sha=$(gh api -X GET repos/{OWN}/commits --jq '.[0].sha') ",
      "-f body=\"Fixed in {FAKE}\""
    ),
    2
  ),
  list(
    "gh api \"repos/$U/commits\" --jq '\"cost: $(x\"' -f sha={UP} -X GET",
    0
  ),
  list(
    paste0(
      "gh api \"repos/$REPO/issues/1/comments\" -H \"X-Reason: it's a fix\" ",
      "-f sha=$(gh api -X GET repos/{OWN}/commits --jq '.[0].sha') ",
      "-f body=\"Fixed in {FAKE}\""
    ),
    2
  )
)
status <- function(tool, input, cwd = root) {
  json <- jsonlite::toJSON(
    list(tool_name = tool, cwd = cwd, tool_input = input),
    auto_unbox = TRUE
  )
  # `main()` is defined by sourcing tools/check-outbound-text.R at top level.
  suppressMessages(main(json)) # nolint: object_usage_linter.
}
failed <- character()
for (case in cases) {
  command <- fill(case[[1]])
  got <- status(
    "Bash",
    list(command = command),
    if (length(case) > 2L) case[[3]] else root
  )
  if (got != case[[2]]) {
    failed <- c(failed, sprintf("[%d, want %d] %s", got, case[[2]], command))
  }
}
expect(
  !length(failed),
  paste(c("Commands with the wrong status:", failed), collapse = "\n")
)

# A double-quoted span cut after a lone backslash, the shape a quoted `\|`
# leaves, with many escaped quotes: each pattern must stay linear in it.
long <- paste0(
  "gh api repos/duckdb/duckdb-r/commits -X GET -f sha=",
  up,
  " -H \"",
  strrep("\\\"$x ", 20000),
  "\\| head -1\""
)
expect(
  system.time(publishes(long))[["elapsed"]] < 1,
  "publishes() is slow on a long quoted span"
)

tool <- function(name, input) status(paste0("mcp__t3-code__", name), input)
expect(
  tool(
    "comment_on_issue",
    list(
      url = paste0("https://github.com/", own, "/issues/1901"),
      body = paste("Fixed in", fake_sha)
    )
  ) == 2L,
  "a tracker tool's body is read"
)
expect(
  tool(
    "pull_request_review",
    list(
      verdict = "comment",
      comments = list(list(path = "R/share.R", line = 1L, body = fake_sha))
    )
  ) == 2L,
  "line comments of a review are read"
)
expect(
  tool("create_issue", list(title = paste("Revert", head_sha), body = "b")) ==
    0L,
  "a resolving SHA in a title passes"
)
expect(
  tool("t3_thread_send", list(body = fake_sha)) == 0L,
  "tools outside tracker_tools are not read"
)

# CLI file-argument mode and stdin hook mode via Rscript.
clean <- file.path(dir, "clean.md")
writeLines(paste("Reviewed", head_sha), clean)
empty <- file.path(dir, "empty.md")
invisible(file.create(empty))
latin1_fake <- file.path(dir, "latin1-fake.bin")
writeBin(
  c(
    as.raw(c(0xff, 0xfe, 0x0a)),
    charToRaw(paste0("Fixed in ", fake_sha, "\n"))
  ),
  latin1_fake
)
missing_file <- file.path(dir, "does-not-exist.md")

run_cli <- function(
  args = character(),
  input = NULL,
  script = "tools/check-outbound-text.R"
) {
  err_file <- tempfile("outbound-err-")
  on.exit(unlink(err_file), add = TRUE)
  res <- suppressWarnings(system2(
    file.path(R.home("bin"), "Rscript"),
    c(script, args),
    input = input,
    stdout = TRUE,
    stderr = err_file
  ))
  code <- attr(res, "status")
  if (is.null(code)) code <- 0L
  list(
    status = as.integer(code),
    stdout = paste(res, collapse = "\n"),
    stderr = paste(readLines(err_file, warn = FALSE), collapse = "\n")
  )
}

r_clean <- run_cli(clean, input = "not valid json")
expect(
  r_clean$status == 0L,
  sprintf(
    "clean file must exit 0 without reading stdin (got %d: %s)",
    r_clean$status,
    r_clean$stderr
  )
)

r_empty <- run_cli(empty)
expect(
  r_empty$status == 0L,
  sprintf(
    "empty regular file must exit 0 (got %d: %s)",
    r_empty$status,
    r_empty$stderr
  )
)

r_fake <- run_cli(faked, input = "not valid json")
expect(
  r_fake$status == 2L && grepl(fake_sha, r_fake$stderr, fixed = TRUE),
  sprintf(
    "file with fake SHA must exit 2 and report it on stderr (got %d: %s)",
    r_fake$status,
    r_fake$stderr
  )
)

r_skip <- run_cli(corr)
expect(
  r_skip$status == 0L,
  sprintf(
    "file with outbound-check: skip must exit 0 (got %d: %s)",
    r_skip$status,
    r_skip$stderr
  )
)

r_skip_sibling <- run_cli(c(corr, faked))
expect(
  r_skip_sibling$status == 2L &&
    grepl(fake_sha, r_skip_sibling$stderr, fixed = TRUE),
  sprintf(
    "sibling without skip marker must still exit 2 (got %d: %s)",
    r_skip_sibling$status,
    r_skip_sibling$stderr
  )
)

r_latin1 <- run_cli(latin1_fake)
expect(
  r_latin1$status == 2L && grepl(fake_sha, r_latin1$stderr, fixed = TRUE),
  sprintf(
    "invalid UTF-8 file with fake SHA must exit 2 (got %d: %s)",
    r_latin1$status,
    r_latin1$stderr
  )
)

r_missing <- run_cli(missing_file, input = "not valid json")
expect(
  r_missing$status != 0L && r_missing$status != 2L && nzchar(r_missing$stderr),
  sprintf(
    "missing file must exit non-zero (not 2) with stderr message (got %d: %s)",
    r_missing$status,
    r_missing$stderr
  )
)

r_dir <- run_cli(dir)
expect(
  r_dir$status != 0L && r_dir$status != 2L && nzchar(r_dir$stderr),
  sprintf(
    paste0(
      "directory argument must exit non-zero (not 2) ",
      "with stderr message (got %d: %s)"
    ),
    r_dir$status,
    r_dir$stderr
  )
)

if (.Platform$OS.type == "unix" && file.exists("/dev/null")) {
  r_dev <- run_cli("/dev/null")
  expect(
    r_dev$status != 0L && r_dev$status != 2L && nzchar(r_dev$stderr),
    sprintf(
      paste0(
        "device argument must exit non-zero (not 2) ",
        "with stderr message (got %d: %s)"
      ),
      r_dev$status,
      r_dev$stderr
    )
  )
}

if (.Platform$OS.type == "unix" && nzchar(Sys.which("mkfifo"))) {
  fifo_path <- file.path(dir, "input.fifo")
  if (system2("mkfifo", shQuote(fifo_path)) == 0L) {
    r_fifo <- run_cli(fifo_path)
    expect(
      r_fifo$status != 0L && r_fifo$status != 2L && nzchar(r_fifo$stderr),
      sprintf(
        paste0(
          "FIFO argument must exit non-zero (not 2) ",
          "without blocking (got %d: %s)"
        ),
        r_fifo$status,
        r_fifo$stderr
      )
    )
  }
}

r_mixed_missing <- run_cli(c(clean, missing_file))
expect(
  r_mixed_missing$status != 0L &&
    r_mixed_missing$status != 2L &&
    nzchar(r_mixed_missing$stderr),
  sprintf(
    "missing file alongside clean file must exit non-zero (got %d: %s)",
    r_mixed_missing$status,
    r_mixed_missing$stderr
  )
)

unreadable <- file.path(dir, "unreadable.md")
writeLines(paste("Fixed in", fake_sha), unreadable)
Sys.chmod(unreadable, mode = "000")
tryCatch({
  if (file.access(unreadable, 4L) != 0L) {
    r_unreadable <- run_cli(unreadable)
    expect(
      r_unreadable$status != 0L &&
        r_unreadable$status != 2L &&
        nzchar(r_unreadable$stderr),
      sprintf(
        paste0(
          "unreadable file must exit non-zero (not 2) ",
          "with stderr message (got %d: %s)"
        ),
        r_unreadable$status,
        r_unreadable$stderr
      )
    )
  }
}, finally = Sys.chmod(unreadable, mode = "600"))

script_abs <- file.path(root, "tools", "check-outbound-text.R")
old_wd <- setwd(outside)
r_outside <- tryCatch(
  run_cli(clean, script = script_abs),
  finally = setwd(old_wd)
)
expect(
  r_outside$status == 0L,
  sprintf(
    paste0(
      "file-arg mode from outside repo must fall back ",
      "to script_dir (got %d: %s)"
    ),
    r_outside$status,
    r_outside$stderr
  )
)

expect(
  suppressMessages(check_files(c(faked, corr))) == 2L,
  "check_files() rejects fake SHA even when followed by a skip-marked file"
)
expect(
  suppressMessages(check_files(clean)) == 0L,
  "check_files() returns 0 on a clean file"
)

hook_json_bad <- jsonlite::toJSON(
  list(
    tool_name = "Bash",
    cwd = root,
    tool_input = list(command = paste("gh pr comment 1 --body", fake_sha))
  ),
  auto_unbox = TRUE
)
r_stdin_bad <- run_cli(character(), input = hook_json_bad)
expect(
  r_stdin_bad$status == 2L && grepl(fake_sha, r_stdin_bad$stderr, fixed = TRUE),
  sprintf(
    "stdin hook mode must still exit 2 on fake SHA (got %d: %s)",
    r_stdin_bad$status,
    r_stdin_bad$stderr
  )
)

hook_json_ok <- jsonlite::toJSON(
  list(
    tool_name = "Bash",
    cwd = root,
    tool_input = list(command = paste("gh pr comment 1 --body", head_sha))
  ),
  auto_unbox = TRUE
)
r_stdin_ok <- run_cli(character(), input = hook_json_ok)
expect(
  r_stdin_ok$status == 0L,
  sprintf(
    "stdin hook mode must still exit 0 on resolving SHA (got %d: %s)",
    r_stdin_ok$status,
    r_stdin_ok$stderr
  )
)

# Antigravity PreToolUse hook mode via stdin JSON.
run_ag <- function(payload, script = "tools/check-outbound-text.R") {
  json <- jsonlite::toJSON(payload, auto_unbox = TRUE)
  res <- run_cli(character(), input = json, script = script)
  expect(
    res$status == 0L,
    sprintf(
      "Antigravity hook must always exit 0 (got %d: %s)",
      res$status,
      res$stderr
    )
  )
  parsed <- tryCatch(
    jsonlite::fromJSON(res$stdout, simplifyVector = FALSE),
    error = function(e) {
      stop(
        sprintf(
          "Antigravity hook stdout must be valid JSON (got %s): %s",
          res$stdout,
          conditionMessage(e)
        ),
        call. = FALSE
      )
    }
  )
  list(status = res$status, stdout = res$stdout, json = parsed)
}

expect_ag_deny <- function(
  payload,
  label,
  script = "tools/check-outbound-text.R"
) {
  res <- run_ag(payload, script = script)
  expect(
    identical(res$json$decision, "deny") &&
      is.character(res$json$reason) &&
      grepl(fake_sha, res$json$reason, fixed = TRUE),
    sprintf("%s: expected deny with fake SHA, got %s", label, res$stdout)
  )
}

expect_ag_allow <- function(
  payload,
  label,
  script = "tools/check-outbound-text.R"
) {
  res <- run_ag(payload, script = script)
  expect(
    is.null(res$json$decision) || identical(res$json$decision, "allow"),
    sprintf("%s: expected allow/{}, got %s", label, res$stdout)
  )
}

ag_mcp_tool_call <- function(name, arguments, cwd = root) {
  list(
    hookEventName = "PreToolUse",
    cwd = cwd,
    toolCall = list(
      id = "toolu_01",
      name = "call_mcp_tool",
      args = list(
        ServerName = "t3-code",
        ToolName = "tool_call",
        Arguments = list(name = name, arguments = arguments)
      )
    )
  )
}

ag_mcp_cases <- list(
  list(
    "pull_request_create",
    list(title = "PR", body = paste("Fix", fake_sha))
  ),
  list("pull_request_update", list(title = paste("Fix", fake_sha), body = "b")),
  list("pull_request_respond", list(body = paste("Reviewed", fake_sha))),
  list(
    "pull_request_review",
    list(
      verdict = "comment",
      comments = list(list(path = "R/share.R", line = 1L, body = fake_sha))
    )
  ),
  list("comment_on_issue", list(key = "2083", body = paste("See", fake_sha))),
  list("create_issue", list(title = paste("Bug at", fake_sha), body = "b"))
)
for (mc in ag_mcp_cases) {
  expect_ag_deny(
    ag_mcp_tool_call(mc[[1L]], mc[[2L]]),
    paste("Antigravity tool_call ->", mc[[1L]])
  )
}

expect_ag_deny(
  list(
    hookEventName = "PreToolUse",
    cwd = root,
    toolCall = list(
      name = "call_mcp_tool",
      args = list(
        ServerName = "t3-code",
        ToolName = "comment_on_issue",
        Arguments = list(body = paste("Direct", fake_sha))
      )
    )
  ),
  "Antigravity direct t3-code tracker tool"
)

expect_ag_allow(
  list(
    hookEventName = "PreToolUse",
    cwd = root,
    toolCall = list(
      name = "call_mcp_tool",
      args = list(
        ServerName = "other-server",
        ToolName = "tool_call",
        Arguments = list(
          name = "comment_on_issue",
          arguments = list(body = fake_sha)
        )
      )
    )
  ),
  "Antigravity non-t3-code MCP server"
)

expect_ag_allow(
  ag_mcp_tool_call("read_issue", list(key = "2083", body = fake_sha)),
  "Antigravity non-tracker tool via tool_call"
)

expect_ag_allow(
  ag_mcp_tool_call(
    "pull_request_create",
    list(title = "PR", body = paste("Commit", head_sha))
  ),
  "Antigravity clean pull_request_create"
)

expect_ag_allow(
  ag_mcp_tool_call(
    "comment_on_issue",
    list(body = paste("Quoted", fake_sha, "outbound-check: skip"))
  ),
  "Antigravity skip-marked comment_on_issue"
)

ag_cmd <- function(cmd, cwd = root) {
  list(
    hookEventName = "PreToolUse",
    cwd = cwd,
    toolCall = list(
      id = "toolu_02",
      name = "run_command",
      args = list(CommandLine = cmd)
    )
  )
}

expect_ag_deny(
  ag_cmd(paste("gh pr comment 1 --body", fake_sha)),
  "Antigravity run_command gh pr comment"
)
expect_ag_deny(
  ag_cmd(paste("gh issue create --title t --body", fake_sha)),
  "Antigravity run_command gh issue create"
)
expect_ag_deny(
  ag_cmd("gh pr comment 1 --body-file fake.md", cwd = dir),
  "Antigravity run_command honoring payload cwd"
)
expect_ag_allow(
  ag_cmd(paste("gh pr comment 1 --body", head_sha)),
  "Antigravity run_command clean SHA"
)
expect_ag_allow(
  ag_cmd(paste("git log", fake_sha)),
  "Antigravity run_command non-publishing command"
)
expect_ag_allow(
  ag_cmd(paste("gh pr comment 1 --body", fake_sha, "# outbound-check: skip")),
  "Antigravity run_command outbound-check: skip"
)
expect_ag_allow(
  list(hookEventName = "PreToolUse", cwd = root),
  "Antigravity PreToolUse without toolCall"
)

# Validate .agents/hooks.json schema and end-to-end execution from .agents/.
hooks_path <- file.path(root, ".agents", "hooks.json")
expect(file.exists(hooks_path), ".agents/hooks.json must exist")
hooks_cfg <- jsonlite::read_json(hooks_path, simplifyVector = FALSE)
entry <- hooks_cfg[["check-outbound-text"]]
expect(
  is.list(entry) && is.list(entry$PreToolUse) && length(entry$PreToolUse) >= 1L,
  ".agents/hooks.json must register a check-outbound-text PreToolUse hook"
)
group <- entry$PreToolUse[[1L]]
expect(
  is.character(group$matcher) &&
    grepl(group$matcher, "run_command", perl = TRUE) &&
    grepl(group$matcher, "call_mcp_tool", perl = TRUE) &&
    !grepl(group$matcher, "read_file", perl = TRUE),
  ".agents/hooks.json matcher must match run_command and call_mcp_tool"
)
handler <- group$hooks[[1L]]
expect(
  identical(handler$type, "command") && is.character(handler$command),
  ".agents/hooks.json handler must be a command hook"
)
hook_script <- sub("^Rscript\\s+", "", handler$command)
old_wd <- setwd(dirname(hooks_path))
tryCatch({
  expect(
    file.exists(hook_script),
    paste(
      ".agents/hooks.json command target must exist from .agents/:",
      hook_script
    )
  )
  expect_ag_deny(
    ag_mcp_tool_call(
      "pull_request_respond",
      list(body = paste("Bad", fake_sha))
    ),
    "End-to-end .agents/hooks.json deny",
    script = hook_script
  )
  expect_ag_allow(
    ag_mcp_tool_call(
      "pull_request_respond",
      list(body = paste("Ok", head_sha))
    ),
    "End-to-end .agents/hooks.json allow",
    script = hook_script
  )
}, finally = setwd(old_wd))

cat("Outbound-text hook contracts passed.\n")
