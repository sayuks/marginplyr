# Exercise routine workflow lifetimes and the trusted close handler's API boundary.
expect <- function(ok, detail) if (!isTRUE(ok)) stop(detail, call. = FALSE)
workflows <- lapply(sort(list.files(".github/workflows", pattern = "[.]yaml$",
  full.names = TRUE)), function(path) yaml::read_yaml(path,
    handlers = list("bool#yes" = identity, "bool#no" = identity)))
names(workflows) <- sort(list.files(".github/workflows", pattern = "[.]yaml$"))
routine <- c("R-CMD-check.yaml", "altdoc.yaml", "document.yaml", "lint.yaml",
  "mssql-portable.yaml", "postgres-transactions.yaml", "release-matrix.yaml",
  "test-coverage.yaml")
for (path in routine) {
  workflow <- workflows[[path]]
  concurrency <- if (path == "altdoc.yaml") workflow$jobs$altdoc$concurrency else workflow$concurrency
  expect(!is.null(concurrency), paste(path, "needs automatic cancellation"))
  expect(grepl("manual-", concurrency$group, fixed = TRUE),
    paste(path, "must isolate manual runs"))
  expect(grepl("github.ref", concurrency$group, fixed = TRUE),
    paste(path, "must preserve existing automatic group identities"))
  expect(identical(concurrency$`cancel-in-progress`,
    "${{ github.event_name != 'workflow_dispatch' }}"), path)
}
cat("Routine concurrency and manual isolation contracts passed.\n")
# `tools/ci-queue.md`'s *Tiers and path filter* owns what these assert.
filtered <- c("R-CMD-check.yaml", "release-matrix.yaml", "test-coverage.yaml")
ignored <- lapply(workflows[filtered], function(workflow) workflow$on$pull_request$`paths-ignore`)
expect(length(ignored[[1L]]) > 0L && all(vapply(ignored, identical, logical(1), ignored[[1L]])),
  "The filtered workflows must share one pull-request path filter")
expect(!any(grepl("^(R|tests|inst|vignettes|man|data|[.]github)/|^tools/[*]|^[*]", unlist(ignored))),
  "The path filter must not ignore a package or workflow path")
for (path in setdiff(routine, filtered)) {
  trigger <- workflows[[path]]$on$pull_request
  expect(is.null(trigger$paths) && is.null(trigger$`paths-ignore`),
    paste(path, "runs for every pull request"))
}
full_tier <- paste0("${{ github.event_name != 'pull_request' ",
  "|| contains(github.event.pull_request.labels.*.name, 'full-ci') }}")
tiered <- list(`R-CMD-check.yaml` = "R-CMD-check-full",
  `release-matrix.yaml` = c("structure", "backend-matrix", "backend"))
for (path in names(tiered)) for (job in tiered[[path]]) {
  expect(identical(workflows[[path]]$jobs[[job]]$`if`, full_tier), paste(job, "belongs to the full tier"))
}
expect(identical(workflows[["release-matrix.yaml"]]$jobs$`structure-verdict`$`if`,
  sub("${{ ", "${{ !cancelled() && (", sub(" }}", ") }}", full_tier, fixed = TRUE), fixed = TRUE)),
  "The verdict concludes over full-tier legs only")
for (path in filtered) for (job in setdiff(names(workflows[[path]]$jobs), c(tiered[[path]],
    "structure-verdict", "checktor"))) {
  expect(is.null(workflows[[path]]$jobs[[job]]$`if`) || job == "test-coverage",
    paste(job, "runs for every pull request the path filter admits"))
}
check <- workflows[["R-CMD-check.yaml"]]$jobs
rows <- function(job) vapply(check[[job]]$strategy$matrix$config, function(row)
  paste(row$os, row$r, if (identical(row$cran_tier, "true")) "CRAN tier" else "complete"), character(1))
expect(identical(rows("R-CMD-check"), c("ubuntu-latest release complete",
  "windows-latest release CRAN tier")), "Pull-request tier rows")
expect(identical(rows("R-CMD-check-full"), c("macos-latest release complete",
  "windows-latest release complete", "ubuntu-latest devel complete",
  "ubuntu-latest oldrel-1 complete")), "Full tier rows")
expect(identical(check$`R-CMD-check-full`$steps, check$`R-CMD-check`$steps) &&
  identical(check$`R-CMD-check-full`$env, check$`R-CMD-check`$env),
  "Both tiers run the same check")
# `check-r-package` names its upload from the platform, R version and `id`, or
# the row's index when the row has no `id`.
uploads <- unlist(lapply(c("R-CMD-check", "R-CMD-check-full"), function(job) {
  config <- check[[job]]$strategy$matrix$config
  vapply(seq_along(config), function(index) paste(config[[index]]$os, config[[index]]$r,
    if (is.null(config[[index]]$id)) index - 1L else config[[index]]$id), character(1))
}))
expect(!anyDuplicated(uploads), "Each check row uploads its results under its own name")
cat("Tier and path-filter contracts passed.\n")
hygiene <- workflows[["lint.yaml"]]$jobs$`repository-hygiene`
expect(!is.null(hygiene), "Base-R hygiene checks must share one job")
expect(identical(hygiene$`runs-on`, "ubuntu-latest"), "Hygiene uses a bare Ubuntu R")
commands <- c("verify-context-budget.R", "verify-doc-references.R", "verify-codex-config.R",
  "verify-agent-network-policy.R", "verify-cran-preflight.R", "verify-cran-release.R",
  "verify-review-ready-check.R")
checks <- Filter(function(step) !is.null(step$run), hygiene$steps)
expect(identical(vapply(checks, `[[`, character(1), "run"),
  paste("Rscript .github/scripts/", commands, sep = "")), "Preserve all seven hygiene checks")
for (step in checks) {
  expect(identical(step$`if`, "${{ !cancelled() && steps.setup-r.outcome == 'success' }}") &&
    is.null(step$`continue-on-error`) && nzchar(step$name),
    "Each check must run after failures, retain its name and fail the job")
}
expect(is.null(hygiene$needs) && !any(vapply(hygiene$steps, function(step)
  !is.null(step$uses) && grepl("setup-r-dependencies", step$uses, fixed = TRUE), logical(1))),
  "Hygiene is independent of package installation")
expect(identical(workflows[["lint.yaml"]]$jobs$lint$`runs-on`, "macos-latest"),
  "Package-aware lint stays separate on macOS")
expect(identical(workflows[["altdoc.yaml"]]$jobs$deploy$concurrency,
  list(group = "pages", `cancel-in-progress` = "false")), "Pages serialization stays independent")
expect(is.null(workflows[["altdoc.yaml"]]$concurrency), "Build cancellation must not cancel Pages deployment")
cat("Independent hygiene step outcomes and failure continuation contracts passed.\n")
policy <- jsonlite::read_json("tools/ci-close-event-policy.json", simplifyVector = TRUE)
expect(identical(policy$conditions$workflow_path$include, ".github/workflows/retire-pr-ci.yaml") &&
  length(policy$conditions$workflow_path$exclude) == 0L &&
  identical(policy$rules$type, "restrict_action_events") &&
  identical(policy$rules$parameters$allowed_events[[1L]], "pull_request_target"),
  "The event-policy allowance must target only the handler")
close <- workflows[["retire-pr-ci.yaml"]]
expect(!is.null(close), "A trusted PR-close handler must exist")
expect(identical(close$on$pull_request_target$types, "closed"), "Close events cover conflicting PRs")
expect(identical(close$permissions, list(actions = "write", `pull-requests` = "read")),
  "Only the handler receives cancellation permission")
expect(length(close$jobs$retire$steps) == 1L &&
  identical(close$jobs$retire$steps[[1L]]$uses, "actions/github-script@v9"),
  "The handler runs API-only default-branch code without checkout, artifacts or caches")
workspace <- tempfile("ci-queue-")
dir.create(workspace)
script <- file.path(workspace, "handler.js")
lifetimes <- file.path(workspace, "lifetimes.json")
writeLines(close$jobs$retire$steps[[1L]]$with$script, script)
jsonlite::write_json(lapply(workflows[routine], function(workflow)
  list(name = workflow$name, events = I(names(workflow$on)), concurrency = if (workflow$name == "altdoc")
    workflow$jobs$altdoc$concurrency else workflow$concurrency)), lifetimes, auto_unbox = TRUE)
result <- processx::run("node", c("tools/fixtures/ci-queue-api.cjs", script, lifetimes),
  error_on_status = FALSE, timeout = 60000, cleanup_tree = TRUE)
cat(result$stdout, result$stderr, sep = "")
unlink(workspace, recursive = TRUE)
expect(result$status == 0L, "PR-close API fixtures failed")
