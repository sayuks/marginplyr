# Exercise routine workflow lifetimes and the close handler's API boundary.
expect <- function(ok, detail) if (!isTRUE(ok)) stop(detail, call. = FALSE)
workflows <- lapply(
  sort(list.files(
    ".github/workflows",
    pattern = "[.]yaml$",
    full.names = TRUE
  )),
  function(path) {
    yaml::read_yaml(
      path,
      handlers = list("bool#yes" = identity, "bool#no" = identity)
    )
  }
)
names(workflows) <- sort(list.files(".github/workflows", pattern = "[.]yaml$"))
routine <- c(
  "R-CMD-check.yaml", "altdoc.yaml", "document.yaml", "lint.yaml",
  "mssql-portable.yaml", "postgres-transactions.yaml", "release-matrix.yaml",
  "review-ready-runner.yaml", "test-coverage.yaml"
)
for (path in routine) {
  workflow <- workflows[[path]]
  concurrency <- if (path == "altdoc.yaml") {
    workflow$jobs$altdoc$concurrency
  } else {
    workflow$concurrency
  }
  expect(!is.null(concurrency), paste(path, "needs automatic cancellation"))
  expect(
    grepl("manual-", concurrency$group, fixed = TRUE),
    paste(path, "must isolate manual runs")
  )
  expect(
    grepl("github.ref", concurrency$group, fixed = TRUE),
    paste(path, "must preserve existing automatic group identities")
  )
  expect(
    identical(
      concurrency$`cancel-in-progress`,
      "${{ github.event_name != 'workflow_dispatch' }}"
    ),
    path
  )
}
cat("Routine concurrency and manual isolation contracts passed.\n")
# `tools/ci-queue.md`'s *Tiers and path filter* owns what these assert.
filtered <- c(
  "R-CMD-check.yaml", "mssql-portable.yaml", "postgres-transactions.yaml",
  "release-matrix.yaml", "test-coverage.yaml"
)
ignored <- lapply(
  workflows[filtered],
  function(workflow) workflow$on$pull_request$`paths-ignore`
)
expect(
  length(ignored[[1L]]) > 0L &&
    all(vapply(ignored, identical, logical(1), ignored[[1L]])),
  "The filtered workflows must share one pull-request path filter"
)
shared_ignored <- ignored[[1L]]
expect(
  !any(startsWith(shared_ignored, "!")),
  "paths-ignore must not use ! negation"
)
for (path in filtered) {
  push <- workflows[[path]]$on$push
  expect(
    is.null(push$paths) && is.null(push$`paths-ignore`),
    paste(path, "must keep push unfiltered")
  )
}
github_glob_to_regex <- function(pattern) {
  chars <- strsplit(pattern, "", fixed = TRUE)[[1L]]
  n <- length(chars)
  i <- 1L
  out <- "^"
  while (i <= n) {
    ch <- chars[[i]]
    if (ch == "*" && i < n && chars[[i + 1L]] == "*") {
      if (i + 2L <= n && chars[[i + 2L]] == "/") {
        out <- paste0(out, "(?:.*/)?")
        i <- i + 3L
      } else {
        out <- paste0(out, ".*")
        i <- i + 2L
      }
    } else if (ch == "*") {
      out <- paste0(out, "[^/]*")
      i <- i + 1L
    } else if (ch == "?") {
      out <- paste0(out, "[^/]")
      i <- i + 1L
    } else if (
      ch %in% c(".", "+", "(", ")", "[", "]", "{", "}", "^", "$", "|", "\\")
    ) {
      out <- paste0(out, "\\", ch)
      i <- i + 1L
    } else {
      out <- paste0(out, ch)
      i <- i + 1L
    }
  }
  paste0(out, "$")
}
postgres_inputs <- sort(
  list.files("tools", pattern = "^postgres-.*[.]R$", full.names = TRUE)
)
workflow_inputs <- sort(
  list.files(".github/workflows", recursive = TRUE, full.names = TRUE)
)
script_inputs <- sort(
  list.files(".github/scripts", recursive = TRUE, full.names = TRUE)
)
expect(
  length(postgres_inputs) > 0L &&
    length(workflow_inputs) > 0L &&
    length(script_inputs) > 0L,
  "Dynamic heavy-workflow input groups must be non-empty"
)
heavy_inputs <- c(
  "tools/coverage-check.R",
  "tools/coverage-check-lib.R",
  "tools/coverage-durations-reporter.R",
  "tools/coverage-shard-durations.tsv",
  "tools/test-coverage-shards.R",
  "tools/required-test-suggests.R",
  "codecov.yml",
  "tools/duckdb-json.R",
  "tools/setup-duckdb-json.R",
  "tools/test-duckdb-json-provision.R",
  "tools/test-local-duckdb-json.R",
  "tools/test-duckdb-floor.R",
  "tools/mssql-portable-summary.R",
  postgres_inputs,
  workflow_inputs,
  script_inputs
)
expect(
  length(heavy_inputs) > 0L && all(file.exists(heavy_inputs)),
  "All enumerated heavy-workflow inputs must exist"
)
ignored_regex <- vapply(shared_ignored, github_glob_to_regex, character(1))
matches_ignored <- function(path) {
  shared_ignored[vapply(
    ignored_regex,
    function(rx) grepl(rx, path, perl = TRUE),
    logical(1)
  )]
}
for (sample in c(
  "tools/review-ready.R",
  "tools/ci-queue.md",
  "tools/fixtures/ci-queue-api.cjs",
  "altdoc/quarto_website.yml",
  ".agents/hooks.json",
  ".lintr.R",
  "jarl.toml"
)) {
  expect(
    length(matches_ignored(sample)) > 0L,
    paste("Expected ignored sample to match paths-ignore:", sample)
  )
}
for (input in heavy_inputs) {
  matched <- matches_ignored(input)
  expect(
    length(matched) == 0L,
    paste0(
      "Heavy-workflow input ", input,
      " must not match paths-ignore: ", paste(matched, collapse = ", ")
    )
  )
}
for (path in setdiff(routine, c(filtered, "review-ready-runner.yaml"))) {
  trigger <- workflows[[path]]$on$pull_request
  expect(
    is.null(trigger$paths) && is.null(trigger$`paths-ignore`),
    paste(path, "runs for every pull request")
  )
}
runner_workflow <- workflows[["review-ready-runner.yaml"]]
expect(!is.null(runner_workflow), "The Review-ready runner workflow must exist")
expect(
  identical(
    runner_workflow$on$push$branches,
    c("main", "master")
  ) &&
    "workflow_dispatch" %in% names(runner_workflow$on) &&
    is.null(runner_workflow$on$pull_request$`paths-ignore`) &&
    identical(
      runner_workflow$on$pull_request$paths,
      c(
        "tools/**",
        ".github/workflows/**",
        ".github/scripts/cran-note-policy.R",
        "inst/suggests/guard.R",
        "tests/testthat.R",
        "tests/testthat/helper-review-timing.R",
        "design/agents/pr.md",
        "DESCRIPTION",
        "!tools/hunt/**"
      )
    ),
  "review-ready-runner.yaml uses the exact push, manual, and PR path triggers"
)
expect(
  identical(runner_workflow$jobs$runner$`runs-on`, "macos-latest"),
  "Review-ready process contracts run on macOS"
)
full_tier <- paste0(
  "${{ github.event_name != 'pull_request' ",
  "|| contains(github.event.pull_request.labels.*.name, 'full-ci') }}"
)
tiered <- list(
  `R-CMD-check.yaml` = "R-CMD-check-full",
  `release-matrix.yaml` = c("structure", "backend-matrix", "backend")
)
for (path in names(tiered)) {
  for (job in tiered[[path]]) {
    expect(
      identical(workflows[[path]]$jobs[[job]]$`if`, full_tier),
      paste(job, "belongs to the full tier")
    )
  }
}
expect(
  identical(
    workflows[["release-matrix.yaml"]]$jobs$`structure-verdict`$`if`,
    sub(
      "${{ ",
      "${{ !cancelled() && (",
      sub(" }}", ") }}", full_tier, fixed = TRUE),
      fixed = TRUE
    )
  ),
  "The verdict concludes over full-tier legs only"
)
for (path in filtered) {
  jobs <- setdiff(
    names(workflows[[path]]$jobs),
    c(tiered[[path]], "structure-verdict", "checktor")
  )
  for (job in jobs) {
    expect(
      is.null(workflows[[path]]$jobs[[job]]$`if`) || job == "test-coverage",
      paste(job, "runs for every pull request the path filter admits")
    )
  }
}
check <- workflows[["R-CMD-check.yaml"]]$jobs
rows <- function(job) {
  vapply(
    check[[job]]$strategy$matrix$config,
    function(row) {
      paste(
        row$os,
        row$r,
        if (identical(row$cran_tier, "true")) "CRAN tier" else "complete"
      )
    },
    character(1)
  )
}
expect(
  identical(
    rows("R-CMD-check"),
    c("ubuntu-latest release complete", "windows-latest release CRAN tier")
  ),
  "Pull-request tier rows"
)
expect(
  identical(
    rows("R-CMD-check-full"),
    c(
      "macos-latest release complete",
      "windows-latest release complete",
      "ubuntu-latest devel complete",
      "ubuntu-latest oldrel-1 complete"
    )
  ),
  "Full tier rows"
)
expect(
  identical(check$`R-CMD-check-full`$steps, check$`R-CMD-check`$steps) &&
    identical(check$`R-CMD-check-full`$env, check$`R-CMD-check`$env),
  "Both tiers run the same check"
)
# `check-r-package` names its upload from the platform, R version and `id`, or
# the row's index when the row has no `id`.
uploads <- unlist(lapply(c("R-CMD-check", "R-CMD-check-full"), function(job) {
  config <- check[[job]]$strategy$matrix$config
  vapply(
    seq_along(config),
    function(index) {
      paste(
        config[[index]]$os,
        config[[index]]$r,
        if (is.null(config[[index]]$id)) index - 1L else config[[index]]$id
      )
    },
    character(1)
  )
}))
expect(
  !anyDuplicated(uploads),
  "Each check row uploads its results under its own name"
)
cat("Tier and path-filter contracts passed.\n")
hygiene <- workflows[["lint.yaml"]]$jobs$`repository-hygiene`
expect(!is.null(hygiene), "Base-R hygiene checks must share one job")
expect(
  identical(hygiene$`runs-on`, "ubuntu-latest"),
  "Hygiene uses a bare Ubuntu R"
)
commands <- c(
  "verify-context-budget.R", "verify-doc-references.R",
  "verify-codex-config.R", "verify-agent-network-policy.R",
  "verify-cran-preflight.R", "verify-cran-release.R",
  "verify-review-ready-check.R"
)
checks <- Filter(function(step) !is.null(step$run), hygiene$steps)
expect(
  identical(
    vapply(checks, `[[`, character(1), "run"),
    paste("Rscript .github/scripts/", commands, sep = "")
  ),
  "Preserve all seven hygiene checks"
)
for (step in checks) {
  expect(
    identical(
      step$`if`,
      "${{ !cancelled() && steps.setup-r.outcome == 'success' }}"
    ) &&
      is.null(step$`continue-on-error`) &&
      nzchar(step$name),
    "Each check must run after failures, retain its name and fail the job"
  )
}
expect(
  is.null(hygiene$needs) &&
    !any(vapply(
      hygiene$steps,
      function(step) {
        !is.null(step$uses) &&
          grepl("setup-r-dependencies", step$uses, fixed = TRUE)
      },
      logical(1)
    )),
  "Hygiene is independent of package installation"
)
expect(
  identical(workflows[["lint.yaml"]]$jobs$lint$`runs-on`, "ubuntu-latest"),
  "Package-aware lint stays separate on Ubuntu"
)
expect(
  identical(
    workflows[["altdoc.yaml"]]$jobs$deploy$concurrency,
    list(group = "pages", `cancel-in-progress` = "false")
  ),
  "Pages serialization stays independent"
)
expect(
  is.null(workflows[["altdoc.yaml"]]$concurrency),
  "Build cancellation must not cancel Pages deployment"
)
cat(
  "Independent hygiene step outcomes and failure continuation contracts ",
  "passed.\n",
  sep = ""
)
policy <- jsonlite::read_json(
  "tools/ci-close-event-policy.json",
  simplifyVector = TRUE
)
expect(
  identical(
    policy$conditions$workflow_path$include,
    ".github/workflows/retire-pr-ci.yaml"
  ) &&
    length(policy$conditions$workflow_path$exclude) == 0L &&
    identical(policy$rules$type, "restrict_action_events") &&
    identical(
      policy$rules$parameters$allowed_events[[1L]],
      "pull_request_target"
    ),
  "The event-policy allowance must target only the handler"
)
close <- workflows[["retire-pr-ci.yaml"]]
expect(!is.null(close), "A trusted PR-close handler must exist")
expect(
  identical(close$on$pull_request_target$types, "closed"),
  "Close events cover conflicting PRs"
)
expect(
  identical(
    close$permissions,
    list(actions = "write", `pull-requests` = "read")
  ),
  "Only the handler receives cancellation permission"
)
expect(
  length(close$jobs$retire$steps) == 1L &&
    identical(close$jobs$retire$steps[[1L]]$uses, "actions/github-script@v9"),
  paste0(
    "The handler runs API-only default-branch code without checkout, ",
    "artifacts or caches"
  )
)
# `upstream-verbs.yaml` runs unreleased upstream code in `verify`, so the write
# token belongs to `report` alone and the job that holds it installs and runs
# nothing `verify` produced. Its header is what these assert.
upstream <- workflows[["upstream-verbs.yaml"]]
expect(!is.null(upstream), "The weekly upstream-verb workflow must exist")
expect(
  identical(sort(names(upstream$on)), c("schedule", "workflow_dispatch")),
  paste0(
    "The upstream-verb workflow is scheduled or manual, ",
    "never a pull-request gate"
  )
)
expect(
  identical(upstream$on$workflow_dispatch$inputs$file$default, "false"),
  "Manual runs file nothing unless asked"
)
expect(
  identical(upstream$permissions, list(contents = "read")),
  "The upstream-verb workflow is read-only by default"
)
expect(
  is.null(upstream$env$GITHUB_PAT) &&
    is.null(upstream$jobs$verify$env$GITHUB_PAT),
  "No token reaches the job that runs unreleased code except on install steps"
)
expect(
  identical(
    upstream$concurrency,
    list(group = "upstream-verbs", `cancel-in-progress` = "false")
  ),
  "Scheduled and manual runs share one non-cancelling group"
)
expect(
  !is.null(upstream$jobs$verify$`timeout-minutes`) &&
    !is.null(upstream$jobs$report$`timeout-minutes`),
  "Both upstream-verb jobs have a timeout"
)
verify_steps <- upstream$jobs$verify$steps
expect(
  is.null(upstream$jobs$verify$permissions),
  "verify holds no permissions of its own"
)
expect(
  identical(verify_steps[[1L]]$with$`persist-credentials`, "false"),
  "verify checks out without persisting credentials"
)
tests_step <- Filter(
  function(step) {
    identical(step$run, "Rscript .github/scripts/verify-upstream-verbs.R")
  },
  verify_steps
)
expect(
  length(tests_step) == 1L && is.null(tests_step[[1L]]$env$GITHUB_PAT),
  "The step that runs the tests has no GITHUB_PAT"
)
uploads <- Filter(
  function(step) {
    uses <- if (is.null(step$uses)) "" else step$uses
    grepl("^actions/upload-artifact@", uses)
  },
  verify_steps
)
expect(
  length(uploads) == 1L && identical(uploads[[1L]]$`if`, "always()"),
  "The artifact is uploaded whether or not the tests pass"
)
report <- upstream$jobs$report
expect(
  identical(report$permissions, list(contents = "read", issues = "write")),
  "Only report writes issues"
)
expect(
  identical(report$needs, "verify") &&
    identical(
      report$`if`,
      "${{ !cancelled() && github.repository == 'sayuks/marginplyr' }}"
    ),
  "report follows verify, pass or fail, and only in this repository"
)
installs <- Filter(
  function(step) {
    uses <- if (is.null(step$uses)) "" else step$uses
    grepl("^r-lib/actions/setup-r-dependencies@", uses)
  },
  report$steps
)
expect(
  length(installs) == 1L && identical(installs[[1L]]$with$cache, "false"),
  "report installs without a dependency cache"
)
expect(
  identical(installs[[1L]]$with$packages, "any::processx, any::jsonlite"),
  "report installs released processx and jsonlite and no upstream head"
)
expect(
  identical(report$steps[[1L]]$with$ref, "${{ github.sha }}") &&
    identical(report$steps[[1L]]$with$`persist-credentials`, "false"),
  paste0(
    "report checks out this repository at the workflow commit ",
    "without credentials"
  )
)
cat("Upstream-verb workflow permission contracts passed.\n")
workspace <- tempfile("ci-queue-")
dir.create(workspace)
script <- file.path(workspace, "handler.js")
lifetimes <- file.path(workspace, "lifetimes.json")
writeLines(close$jobs$retire$steps[[1L]]$with$script, script)
jsonlite::write_json(
  lapply(workflows[routine], function(workflow) {
    list(
      name = workflow$name,
      events = I(names(workflow$on)),
      concurrency = if (workflow$name == "altdoc") {
        workflow$jobs$altdoc$concurrency
      } else {
        workflow$concurrency
      }
    )
  }),
  lifetimes,
  auto_unbox = TRUE
)
result <- processx::run(
  "node",
  c("tools/fixtures/ci-queue-api.cjs", script, lifetimes),
  error_on_status = FALSE,
  timeout = 60000,
  cleanup_tree = TRUE
)
cat(result$stdout, result$stderr, sep = "")
unlink(workspace, recursive = TRUE)
expect(result$status == 0L, "PR-close API fixtures failed")
