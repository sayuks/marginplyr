# Runs the upstream-verb ledger (#1962) against whatever is installed, and
# writes what it found as one JSON file. It has no remote side effect, as no
# `verify-*.R` has: `report-upstream-verbs.R` turns the file into issues, in a
# job that holds the token this one does not. Run it locally with:
#
#     Rscript .github/scripts/verify-upstream-verbs.R
#
# Environment:
#
#   UPSTREAM_VERBS_RESULT       where the JSON goes. A local run writes it to a
#                               temporary file and prints the path.
#   UPSTREAM_VERBS_HEAD_STATUS  the file `install-upstream-heads.R` wrote: for
#                               each development head the workflow asked for,
#                               the SHA installed or the install error. Unset
#                               on a developer's machine, where the installed
#                               versions are recorded and a released version is
#                               not a finding. A path that was passed and does
#                               not exist is a *run* finding.
#
# This script sets `NOT_CRAN`, `LANGUAGE`, `DUCKPLYR_FALLBACK_COLLECT` and
# `MARGINPLYR_REQUIRED_SUGGESTS` itself, as `verify-duckdb-floor.R` sets its own
# environment, so a local run matches CI. The last is the six packages the
# family files guard on, which makes a package that did not install a failure
# and not a skip.
#
# The JSON's `status` is `ok`, `findings` or `error`, and the script exits
# non-zero unless it is `ok`. `error` is only for the script failing before it
# can classify; nothing is filed then. A finding is one of three kinds:
#
# - *generic*: a generic the registry holds that a family vector lacks. Nothing
#   calls the unseen generic: called with a table alone, a registered generic
#   can return its input (`filter`, `mutate`, `print`), write a table
#   (`compute`) or open a graphics device (sf's `plot`), so a run of it says
#   nothing about support and is not safe.
# - *family*: a result of a family file that failed or errored and that no
#   *generic* finding of the family accounts for, an `upstream_verb_inventory()`
#   call that threw for a reason other than its package not loading, and a name
#   a family vector holds that the registry lacks. A failing `inventory:` test
#   is accounted for only when this script's own call returned a missing
#   generic for that family.
# - *run*: the run could not answer. Each reason is a fixed code and a subject,
#   never an error's text, because the finding's identity is made of them.
#
# A family's package that did not load replaces that family's other findings.
# A package ran at head when the namespace this script loaded comes from the
# head library and its recorded SHA is the one the install step wrote.

source(".github/scripts/ci-helpers.R")

ledger_file <- "test-upstream-verbs-ledger.R"
installed_packages <- c(
  "dplyr", "tidyr", "dbplyr", "dtplyr", "duckplyr",
  "arrow", "duckdb", "sf", "RSQLite", "data.table"
)

# A family's finding kind and the pieces a run is classified from are held in
# plain lists, so that each rule is a function of them and nothing else.
safely <- function(code) {
  tryCatch(list(ok = TRUE, value = code), error = function(condition) {
    list(ok = FALSE, message = conditionMessage(condition))
  })
}

# The formals of a generic as `name` or `name = default` text, `NULL` for a
# primitive.
deparse_formals <- function(generic, owner) {
  fn <- get(generic, envir = asNamespace(owner))
  if (is.primitive(fn)) {
    return(NULL)
  }
  arguments <- formals(fn)
  as.list(vapply(seq_along(arguments), function(index) {
    # An argument with no default is the empty symbol, which cannot be bound
    # to a name and read.
    if (identical(arguments[[index]], quote(expr = ))) {
      names(arguments)[[index]]
    } else {
      paste(
        names(arguments)[[index]], "=",
        paste(deparse(arguments[[index]]), collapse = " ")
      )
    }
  }, character(1)))
}

# The generics `inventories` hold that a family vector lacks, one per generic
# with the families and classes it is registered for.
generic_findings <- function(inventories) {
  rows <- list()
  for (family in names(inventories)) {
    unlisted <- inventories[[family]]$unlisted
    for (index in seq_len(nrow(unlisted))) {
      rows[[length(rows) + 1L]] <- list(
        generic = unlisted$generic[[index]], owner = unlisted$owner[[index]],
        family = family, classes = strsplit(unlisted$classes[[index]], ", ", fixed = TRUE)[[1L]]
      )
    }
  }
  generics <- unique(vapply(rows, function(row) row$generic, character(1)))
  lapply(sort(generics), function(generic) {
    mine <- Filter(function(row) identical(row$generic, generic), rows)
    owner <- mine[[1L]]$owner
    list(
      kind = "generic", generic = generic, owner = owner,
      formals = deparse_formals(generic, owner),
      families = as.list(unique(vapply(mine, function(row) row$family, character(1)))),
      classes = as.list(sort(unique(unlist(lapply(mine, function(row) row$classes)))))
    )
  })
}

# What a failing test's text names, as stable tokens: a cell as generic,
# direction and Margin verb, a node class as its name. A failure that names
# neither is identified by the test's description.
failure_tokens <- function(message, description) {
  cells <- regmatches(message, gregexpr(
    "[a-z]+ `[^`]+` in direction [AB]( under [a-z_]+)?", message, perl = TRUE
  ))[[1L]]
  cells <- vapply(cells, function(cell) {
    parts <- regmatches(cell, regexec(
      "^[a-z]+ `([^`]+)` in direction ([AB])(?: under ([a-z_]+))?$", cell, perl = TRUE
    ))[[1L]]
    paste(c(parts[[2L]], parts[[3L]], if (nzchar(parts[[4L]])) parts[[4L]]), collapse = " ")
  }, character(1), USE.NAMES = FALSE)
  classes <- regmatches(message, gregexpr(
    "`[^`]+` is (?:a node class no written set holds|in the written node classes)", message, perl = TRUE
  ))[[1L]]
  classes <- paste0("node-class ", sub("^`([^`]+)`.*$", "\\1", classes))
  tokens <- sort(unique(c(cells, classes)))
  if (length(tokens) == 0L) description else tokens
}

# The results of one test file, read from testthat's results object as plain
# lists: `description`, `failed`, `skipped`, `message`.
read_results <- function(results) {
  lapply(results, function(item) {
    expectations <- item$results
    failed <- Filter(function(expectation) {
      inherits(expectation, c("expectation_failure", "expectation_error"))
    }, expectations)
    file <- item$file
    description <- if (grepl("^\\(code run outside", item$test)) file else item$test
    list(
      file = file, description = description,
      failed = length(failed) > 0L,
      skipped = any(vapply(expectations, inherits, logical(1), "expectation_skip")),
      message = substr(paste(vapply(failed, conditionMessage, character(1)), collapse = "\n\n"), 1L, 20000L)
    )
  })
}

# The family findings and the run reasons the test results and the inventories
# give. `unavailable` holds the families whose package did not load.
classify_family_results <- function(tests, inventories, thrown, unavailable) {
  findings <- list()
  reasons <- list()
  expected <- c(ledger_file, sprintf("test-upstream-verbs-%s.R", upstream_verb_families()))
  seen <- unique(vapply(tests, function(test) test$file, character(1)))
  for (file in setdiff(expected, seen)) {
    reasons[[length(reasons) + 1L]] <- list(code = "file-missing", subject = file)
  }
  for (test in tests) {
    family <- sub("^test-upstream-verbs-(.*)[.]R$", "\\1", test$file)
    held_back <- family %in% unavailable
    if (test$skipped && !held_back) {
      reasons[[length(reasons) + 1L]] <- list(code = "test-skipped", subject = test$file)
    }
  }
  ledger_failed <- any(vapply(tests, function(test) identical(test$file, ledger_file) && test$failed, logical(1)))
  if (ledger_failed) {
    reasons[[length(reasons) + 1L]] <- list(code = "ledger-failed", subject = ledger_file)
  }
  for (family in setdiff(upstream_verb_families(), unavailable)) {
    file <- sprintf("test-upstream-verbs-%s.R", family)
    accounted <- !is.null(inventories[[family]]) && nrow(inventories[[family]]$unlisted) > 0L
    entries <- list()
    for (test in tests) {
      if (!identical(test$file, file) || !test$failed) {
        next
      }
      if (accounted && startsWith(test$description, "inventory:")) {
        next
      }
      entries[[length(entries) + 1L]] <- list(
        description = test$description,
        tokens = as.list(failure_tokens(test$message, test$description)),
        message = test$message
      )
    }
    if (!is.null(thrown[[family]])) {
      entries[[length(entries) + 1L]] <- list(
        description = "upstream_verb_inventory() threw",
        tokens = list("inventory-threw"), message = thrown[[family]]
      )
    }
    stale <- if (is.null(inventories[[family]])) character() else inventories[[family]]$stale
    if (length(entries) > 0L || length(stale) > 0L) {
      findings[[length(findings) + 1L]] <- list(
        kind = "family", family = family, tests = entries, stale = as.list(stale)
      )
    }
  }
  list(findings = findings, reasons = reasons)
}

read_head_status <- function(path) {
  if (!nzchar(path)) {
    return(NULL)
  }
  parsed <- if (file.exists(path)) safely(jsonlite::read_json(path)) else list(ok = FALSE)
  if (!parsed$ok || is.null(parsed$value$packages)) {
    return(list(missing = TRUE, library = "", packages = list()))
  }
  list(missing = FALSE, library = parsed$value$library, packages = parsed$value$packages)
}

# Whether `package`'s loaded namespace is the install the workflow recorded:
# it comes from the head library, and the SHA that install carries is the one
# the step wrote.
ran_at_head <- function(package, library, sha) {
  loaded <- safely(loadNamespace(package))
  if (!loaded$ok || !nzchar(library) || !dir.exists(library)) {
    return(FALSE)
  }
  path <- normalizePath(getNamespaceInfo(package, "path"), mustWork = FALSE)
  recorded <- suppressWarnings(utils::packageDescription(package, lib.loc = library, fields = "RemoteSha"))
  startsWith(path, paste0(normalizePath(library), .Platform$file.sep)) &&
    identical(as.character(recorded), sha)
}

main <- function() {
  Sys.setenv(
    NOT_CRAN = "true", LANGUAGE = "en", DUCKPLYR_FALLBACK_COLLECT = "0",
    MARGINPLYR_REQUIRED_SUGGESTS = paste(
      c("RSQLite", "duckdb", "dtplyr", "arrow", "duckplyr", "sf"), collapse = ","
    )
  )
  reasons <- list()
  add_reason <- function(code, subject) {
    reasons[[length(reasons) + 1L]] <<- list(code = code, subject = subject)
  }
  helper <- safely(source("tests/testthat/helper-upstream-verbs.R"))
  heads <- read_head_status(Sys.getenv("UPSTREAM_VERBS_HEAD_STATUS", ""))
  if (!is.null(heads) && heads$missing) {
    add_reason("head-status-missing", "head-status")
  }
  package_loaded <- safely(pkgload::load_all(".", quiet = TRUE))
  if (!package_loaded$ok) {
    add_reason("marginplyr-not-loaded", "marginplyr")
  }
  if (!helper$ok) {
    add_reason("helper-not-loaded", "helper-upstream-verbs.R")
  }
  findings <- list()
  if (helper$ok && package_loaded$ok) {
    inventories <- list()
    thrown <- list()
    unavailable <- character()
    for (family in upstream_verb_families()) {
      spec <- upstream_verb_family_spec(family)
      # Only the family's own package is a Suggest the guard knows; the others
      # it loads are Imports of marginplyr or of dplyr. The guard stops, rather
      # than returns `FALSE`, for a package `MARGINPLYR_REQUIRED_SUGGESTS` names
      # and cannot use, and that stop is the package not loading.
      absent <- Filter(function(package) {
        usable <- !identical(package, spec$package) ||
          isTRUE(safely(suggest_available(package))$value)
        !isTRUE(safely({
          loadNamespace(package)
          usable
        })$value)
      }, unique(c(spec$package, spec$loads)))
      if (length(absent) > 0L) {
        unavailable <- c(unavailable, family)
        add_reason("package-not-loaded", absent[[1L]])
        next
      }
      inventory <- safely(upstream_verb_inventory(family))
      if (inventory$ok) {
        inventories[[family]] <- inventory$value
      } else {
        thrown[[family]] <- inventory$message
      }
    }
    results <- safely(testthat::test_local(
      filter = "^upstream-verbs-", stop_on_failure = FALSE
    ))
    if (!results$ok) {
      stop("The upstream-verb tests could not run: ", results$message, call. = FALSE)
    }
    classified <- classify_family_results(
      read_results(results$value), inventories, thrown, unavailable
    )
    findings <- c(generic_findings(inventories), classified$findings)
    reasons <- c(reasons, classified$reasons)
  }
  installed <- list()
  recorded <- if (is.null(heads)) list() else heads$packages
  for (package in installed_packages) {
    version <- safely(as.character(utils::packageVersion(package)))
    entry <- Find(function(candidate) identical(candidate$package, package), recorded)
    asked <- !is.null(entry)
    head <- FALSE
    if (asked && !is.null(entry$error)) {
      add_reason("head-install-failed", package)
    } else if (asked) {
      head <- ran_at_head(package, heads$library, entry$sha)
      if (!head) {
        add_reason("head-not-loaded", package)
      }
    }
    if (version$ok) {
      installed[[length(installed) + 1L]] <- list(
        package = package, version = version$value, head = head,
        remote = if (head) entry$remote, sha = if (head) entry$sha
      )
    }
  }
  # An install that failed is a finding even where the package is absent from
  # the list above.
  for (entry in recorded) {
    if (!entry$package %in% installed_packages && !is.null(entry$error)) {
      add_reason("head-install-failed", entry$package)
    }
  }
  if (length(reasons) > 0L) {
    unique_reasons <- unique(lapply(reasons, function(reason) c(reason$code, reason$subject)))
    findings[[length(findings) + 1L]] <- list(
      kind = "run",
      reasons = lapply(unique_reasons, function(reason) list(code = reason[[1L]], subject = reason[[2L]]))
    )
  }
  list(
    status = if (length(findings) > 0L) "findings" else "ok",
    installed = installed, findings = findings
  )
}

write_result <- function(result, path) {
  jsonlite::write_json(result, path, auto_unbox = TRUE, null = "null", pretty = TRUE)
}

path <- Sys.getenv("UPSTREAM_VERBS_RESULT", "")
if (!nzchar(path)) {
  path <- tempfile("upstream-verbs-", fileext = ".json")
}
result <- tryCatch(main(), error = function(condition) {
  list(
    status = "error", installed = list(), findings = list(),
    message = conditionMessage(condition)
  )
})
write_result(result, path)
cat(sprintf("Upstream-verb status: %s (%s)\n", result$status, path))
if (!identical(result$status, "ok")) {
  for (finding in result$findings) {
    cat(sprintf("- %s finding\n", finding$kind))
  }
  if (!is.null(result$message)) {
    message(result$message)
  }
  quit(status = 1L)
}
