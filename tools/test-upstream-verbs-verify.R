# Run `.github/scripts/verify-upstream-verbs.R` in a trimmed copy of the working
# tree whose ledger helper has been edited the way each finding kind needs, and
# hold the JSON it writes to the kind that script's header says that edit makes.
# The copy holds the ledger file and the SQLite family file only, so the
# other families' files are absent from the results; that is itself a *run*
# finding, and each case asserts what it is about rather than the whole file.
#
# This needs the installed backends the family files guard on, so it is a local
# check and not a step of `lint.yaml`. A full local run with nothing edited,
# which writes `status: ok`, is
# `Rscript .github/scripts/verify-upstream-verbs.R`. Run this with:
#
#     Rscript tools/test-upstream-verbs-verify.R
expect <- function(ok, detail) if (!isTRUE(ok)) stop(detail, call. = FALSE)
root <- normalizePath(".")
rscript <- file.path(R.home("bin"), "Rscript")
workspace <- tempfile("upstream-verbs-verify-")
dir.create(workspace)
on.exit(unlink(workspace, recursive = TRUE), add = TRUE)

# A copy of what the script reads: the package, the helpers, the ledger file
# and, when asked, the SQLite family file. `edit` rewrites the helper's text.
fixture <- function(name, family_file = FALSE, edit = identity) {
  tree <- file.path(workspace, name)
  dir.create(file.path(tree, ".github", "scripts"), recursive = TRUE)
  dir.create(file.path(tree, "tests", "testthat"), recursive = TRUE)
  for (path in c("DESCRIPTION", "NAMESPACE", "R", "inst", "data")) {
    file.copy(file.path(root, path), tree, recursive = TRUE)
  }
  for (path in c("ci-helpers.R", "verify-upstream-verbs.R")) {
    file.copy(
      file.path(root, ".github/scripts", path),
      file.path(tree, ".github/scripts", path)
    )
  }
  testthat <- file.path(root, "tests/testthat")
  helpers <- list.files(testthat, pattern = "^helper-.*[.]R$")
  tests <- c(
    "test-upstream-verbs-ledger.R",
    if (family_file) "test-upstream-verbs-sqlite.R"
  )
  for (path in c(helpers, tests)) {
    file.copy(
      file.path(testthat, path),
      file.path(tree, "tests/testthat", path)
    )
  }
  file.copy(
    file.path(root, "tests/testthat/fixtures"),
    file.path(tree, "tests/testthat"),
    recursive = TRUE
  )
  file.copy(file.path(root, "tests/testthat.R"), file.path(tree, "tests"))
  helper <- file.path(tree, "tests/testthat/helper-upstream-verbs.R")
  writeLines(edit(readLines(helper)), helper)
  tree
}

run <- function(tree, env = character()) {
  result_path <- file.path(tree, "result.json")
  result <- processx::run(
    rscript,
    ".github/scripts/verify-upstream-verbs.R",
    wd = tree,
    error_on_status = FALSE,
    timeout = 900000,
    cleanup_tree = TRUE,
    env = c("current", UPSTREAM_VERBS_RESULT = result_path, env)
  )
  expect(
    file.exists(result_path),
    paste("No JSON was written:", result$stdout, result$stderr)
  )
  list(
    status = result$status,
    json = jsonlite::read_json(result_path),
    output = paste(result$stdout, result$stderr)
  )
}
of_kind <- function(json, kind) {
  Filter(function(finding) identical(finding$kind, kind), json$findings)
}
reasons <- function(json) {
  run <- of_kind(json, "run")
  if (length(run) == 0L) return(character())
  vapply(
    run[[1L]]$reasons,
    function(reason) paste(reason$code, reason$subject),
    character(1)
  )
}

# One name removed from a family vector: a generic finding naming the generic,
# its formals and the family. And `upstream_verb_inventory()` made to throw for
# one family: a family finding for it, with no generic finding for that family.
edited <- fixture("edited", family_file = TRUE, edit = function(lines) {
  start <- grep("^upstream_verb_inventory <- function", lines)
  lines <- append(
    lines,
    'if (identical(family, "sqlite")) stop("made to throw")',
    after = start
  )
  at <- grep("^    duckdb = c\\($", lines)
  rest <- seq(at, length(lines))
  filter <- rest[grep('"filter", "filter_out"', lines[rest])[[1L]]]
  lines[[filter]] <- sub('"filter", ', "", lines[[filter]], fixed = TRUE)
  lines
})
found <- run(edited)
expect(
  found$status != 0L && identical(found$json$status, "findings"),
  found$output
)
generics <- of_kind(found$json, "generic")
expect(
  length(generics) == 1L && identical(generics[[1L]]$generic, "filter"),
  found$output
)
expect(
  identical(unlist(generics[[1L]]$families), "duckdb"),
  "The generic finding names its family"
)
expect(
  identical(generics[[1L]]$owner, "dplyr") &&
    ".data" %in% unlist(generics[[1L]]$formals),
  paste(
    "The generic finding carries its owner and formals:",
    jsonlite::toJSON(generics[[1L]], auto_unbox = TRUE)
  )
)
family <- Filter(
  function(finding) identical(finding$family, "sqlite"),
  of_kind(found$json, "family")
)
expect(length(family) == 1L, "A throwing inventory is a family finding")
expect(
  "inventory-threw" %in%
    unlist(lapply(family[[1L]]$tests, function(test) test$tokens)),
  "The family finding names the inventory throw"
)
expect(
  !any(vapply(
    Filter(
      function(finding) identical(finding$family, "duckdb"),
      of_kind(found$json, "family")
    ),
    function(finding) TRUE,
    logical(1)
  )),
  "The duckdb family has no family finding beyond its generic"
)

# A family whose package cannot load is a *run* finding that replaces the
# family's other findings, and not an error: the guard stops for a required
# package it cannot use.
# Hiding a package the script requires makes the guard stop, as an uninstalled
# one would.
unloadable <- run(
  fixture("unloadable", family_file = TRUE),
  c(MARGINPLYR_HIDE_SUGGESTS = "RSQLite")
)
expect(identical(unloadable$json$status, "findings"), unloadable$output)
expect(
  "package-not-loaded RSQLite" %in% reasons(unloadable$json),
  unloadable$output
)
expect(
  length(Filter(
    function(finding) identical(finding$family, "sqlite"),
    of_kind(unloadable$json, "family")
  )) == 0L,
  "The family's own findings are replaced"
)

# A head status naming a package that is not in the head library, and one
# naming an install that failed: *run* findings, and nothing else.
head_library <- file.path(workspace, "heads")
dir.create(head_library)
status_path <- file.path(workspace, "head-status.json")
jsonlite::write_json(
  list(
    library = head_library,
    packages = list(
      list(
        package = "dplyr",
        remote = "tidyverse/dplyr",
        sha = "0123456789abcdef0123456789abcdef01234567",
        error = NULL
      ),
      list(
        package = "dbplyr",
        remote = "tidyverse/dbplyr",
        sha = NULL,
        error = "boom"
      )
    )
  ),
  status_path,
  auto_unbox = TRUE,
  null = "null"
)
heads <- run(fixture("heads"), c(UPSTREAM_VERBS_HEAD_STATUS = status_path))
expect(heads$status != 0L, heads$output)
expect(
  "head-not-loaded dplyr" %in% reasons(heads$json),
  paste(reasons(heads$json), collapse = ", ")
)
expect(
  "head-install-failed dbplyr" %in% reasons(heads$json),
  paste(reasons(heads$json), collapse = ", ")
)
expect(
  !any(vapply(
    heads$json$installed,
    function(entry) isTRUE(entry$head),
    logical(1)
  )),
  "A package that is not the recorded install did not run at head"
)

# A path that was passed and does not exist is a *run* finding.
missing <- run(
  fixture("missing"),
  c(UPSTREAM_VERBS_HEAD_STATUS = file.path(workspace, "absent.json"))
)
expect(
  "head-status-missing head-status" %in% reasons(missing$json),
  "A missing status file is a run finding"
)
cat("Upstream-verb verifier fixtures passed.\n")
