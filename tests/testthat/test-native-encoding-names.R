# A session whose native encoding cannot represent a column's name reads that
# name's symbol back as an escape (`<U+5730><U+57DF>`), while the input's names
# stay marked UTF-8, as a name read from a file or a database is (#1855). A
# locale cannot be changed reliably inside a running process, so this file
# reruns itself in one started under `LC_ALL=C`: under `test_local()` where the
# package is a source tree, and against the installed package otherwise.
if (identical(Sys.getenv("MARGINPLYR_NATIVE_ENCODING_PROCESS"), "true")) {
  region <- intToUtf8(c(0x5730, 0x57df))
  region_sym <- rlang::sym(region)
  region_data <- function() {
    data <- data.frame(x = c("a", "a", "b"), g = c("p", "q", "p"), v = 1:3)
    names(data)[[1L]] <- region
    data
  }
  # R warns wherever it translates the name to the native encoding, which
  # tidyselect does for every selection; that warning is the session, not
  # what these tests are about.
  untranslatable <- function(expr) {
    withCallingHandlers(expr, warning = function(cnd) {
      if (grepl("unable to translate", conditionMessage(cnd), fixed = TRUE)) {
        invokeRestart("muffleWarning")
      }
    })
  }
  summarize_in_c <- function(...) untranslatable(summarize_with_margins(...))
  nest_by_in_c <- function(...) untranslatable(nest_by_with_margins(...))

  test_that("the session cannot represent the column name", {
    expect_false(l10n_info()[["UTF-8"]])
    expect_false(identical(as.character(region_sym), region))
  })

  test_that("grouping helpers find a dimension the session cannot spell", {
    result <- summarize_in_c(
      region_data(), n = sum(v), gb = grouping_bit(!!region_sym),
      gi = grouping_id(!!region_sym), gi0 = grouping_id(),
      .grouping = rollup(dplyr::all_of(region))
    )
    expect_identical(result$n, c(3L, 3L, 6L))
    expect_identical(result$gb, c(0L, 0L, 1L))
    expect_identical(result$gi, c(0L, 0L, 1L))
    expect_identical(result$gi0, c(0L, 0L, 1L))
  })

  test_that("grouping_bit() finds a fixed .by key the session cannot spell", {
    result <- summarize_in_c(
      region_data(), n = sum(v), gb = grouping_bit(!!region_sym),
      .by = dplyr::all_of(region), .grouping = rollup(g)
    )
    expect_identical(result$n, c(1L, 2L, 3L, 3L, 3L))
    expect_identical(result$gb, rep(0L, 5L))
  })

  test_that("grouping helpers find the dimension on an Arrow table", {
    skip_if_suggest_absent("arrow")
    result <- summarize_in_c(
      arrow::arrow_table(region_data()), n = sum(v),
      gb = grouping_bit(!!region_sym), gi = grouping_id(!!region_sym),
      gi0 = grouping_id(), .grouping = rollup(dplyr::all_of(region))
    )
    result <- dplyr::collect(result)
    result <- result[order(result$gi, result[[region]]), ]
    expect_identical(as.integer(result$n), c(3L, 3L, 6L))
    expect_identical(as.integer(result$gb), c(0L, 0L, 1L))
    expect_identical(as.integer(result$gi), c(0L, 0L, 1L))
    expect_identical(as.integer(result$gi0), c(0L, 0L, 1L))
  })

  test_that("grouping_bit() finds a fixed .by key on an Arrow table", {
    skip_if_suggest_absent("arrow")
    result <- summarize_in_c(
      arrow::arrow_table(region_data()), n = sum(v),
      gb = grouping_bit(!!region_sym), .by = dplyr::all_of(region),
      .grouping = rollup(g)
    )
    result <- dplyr::collect(result)
    expect_identical(sort(as.integer(result$n)), c(1L, 2L, 3L, 3L, 3L))
    expect_identical(as.integer(result$gb), rep(0L, 5L))
  })

  # ADR 0018's `.sort = "none"` amendment keeps the input's window order.
  test_that("a window order over such a column survives `.sort = \"none\"`", {
    skip_if_suggest_absent("RSQLite")
    con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
    on.exit(DBI::dbDisconnect(con), add = TRUE)
    DBI::dbWriteTable(con, "regions", region_data())
    ordered <- dbplyr::window_order(dplyr::tbl(con, "regions"), !!region_sym)
    result <- summarize_in_c(
      ordered, n = sum(v), .by = dplyr::all_of(c(region, "g")), .sort = "none"
    )
    expect_identical(dbplyr::op_sort(result), dbplyr::op_sort(ordered))
  })

  # The formal is compared with `all.names()` of the earlier statements, which
  # spell it as the session does; a function rebinding it is no identity.
  test_that("a caller function returning such a formal is read in one spelling", {
    args <- rlang::pairlist2(x = , other = )
    suppressWarnings(names(args)[[1L]] <- region)
    caller <- rlang::env(
      ident = rlang::new_function(args, region_sym),
      swap = rlang::new_function(
        args, rlang::expr({
          !!region_sym <- other
          !!region_sym
        })
      )
    )
    lookup <- list(env = caller)
    expect_identical(
      caller_identity_argument(quote(ident(one, two)), list(), lookup),
      quote(one)
    )
    expect_null(caller_identity_argument(quote(swap(one, two)), list(), lookup))
  })

  test_that("a helper column the plan does not hold is still refused", {
    year <- intToUtf8(0x5e74)
    error <- expect_error(
      summarize_in_c(
        region_data(), n = sum(v), gb = grouping_bit(!!rlang::sym(year)),
        .grouping = rollup(dplyr::all_of(region))
      ),
      class = "marginplyr_error"
    )
    message <- conditionMessage(error)
    expect_match(message, "Column is not part of `.by` or `.grouping`",
                 fixed = TRUE)
    # The condition holds the name the caller wrote, which the session prints
    # as it can.
    expect_match(message, year, fixed = TRUE)
  })

  test_that("a computed selection over such a column is the package refusal", {
    computed <- rlang::expr(toupper(!!region_sym))
    expect_error(
      summarize_in_c(
        region_data(), n = sum(v), .by = !!computed, .grouping = rollup(v)
      ),
      "`.by` selects existing columns, not computed expressions.",
      fixed = TRUE, class = "marginplyr_error"
    )
    expect_error(
      nest_by_in_c(region_data(), .by = !!computed, .grouping = rollup(v)),
      "`.by` selects existing columns, not computed expressions.",
      fixed = TRUE, class = "marginplyr_error"
    )
    expect_error(
      summarize_in_c(
        region_data(), n = sum(v), .grouping = rollup(!!computed)
      ),
      paste0("Grouping specification arguments select existing columns, ",
             "not computed expressions."),
      fixed = TRUE, class = "marginplyr_error"
    )
  })

  # The binding is made from the UTF-8 string, as `assign()` or `list2env()`
  # over names read from data would make it; R warns that it cannot translate
  # the name, which is the session this file is about.
  summarize_with_binding <- function(spec, binding) {
    suppressWarnings(assign(region, binding))
    summarize_in_c(region_data(), n = sum(v), .grouping = !!spec)
  }
  both_readings <- "is both a column of the input and a name bound to a"

  test_that("a nested name that is also a bound specification is refused", {
    for (constructor in c("grouping_sets", "grouping_spec")) {
      spec <- rlang::call2(constructor, region_sym)
      expect_error(summarize_with_binding(spec, rollup(g)), both_readings,
                   fixed = TRUE, class = "marginplyr_error")
    }
    for (constructor in c("rollup", "cube")) {
      spec <- rlang::call2(constructor, region_sym)
      expect_error(summarize_with_binding(spec, grouping_set(g)),
                   both_readings, fixed = TRUE, class = "marginplyr_error")
    }
  })

  test_that("a nested name bound to another kind selects the column", {
    for (constructor in c("rollup", "cube")) {
      result <- summarize_with_binding(
        rlang::call2(constructor, region_sym), rollup(g)
      )
      expect_identical(result[[region]], c("a", "b", "Total"))
      expect_identical(result$n, c(3L, 3L, 6L))
    }
  })

  test_that("grouping_set() does not read a binding of the column's name", {
    read_binding <- function() {
      suppressWarnings(delayedAssign(region, stop("the binding was read")))
      summarize_in_c(
        region_data(), n = sum(v),
        .grouping = grouping_sets(grouping_set(!!region_sym))
      )
    }
    result <- read_binding()
    expect_identical(result[[region]], c("a", "b"))
    expect_identical(result$n, c(3L, 3L))
  })

  # The column is also an unevaluated argument of the caller's, and the
  # selection reads it as the column; the argument it reads as itself is the
  # one the remedy names.
  test_that("an across() reading such a column names the argument it reads", {
    args <- rlang::pairlist2(data = , measures = , column = )
    suppressWarnings(names(args)[[3L]] <- region)
    by_region <- rlang::new_function(args, rlang::expr(summarize_with_margins(
      data, n = dplyr::n(),
      dplyr::across(c(!!region_sym, dplyr::all_of(measures)), sum,
                    .names = "{.col}_t"),
      share = share_of_total(v_t), .grouping = rollup(g)
    )))
    cols <- "v"
    unused <- 1
    error <- expect_error(
      untranslatable(by_region(region_data(), cols, unused)),
      "unknown preceding ordinary summary `v_t`",
      fixed = TRUE, class = "marginplyr_error"
    )
    expect_match(conditionMessage(error), "reads `measures`", fixed = TRUE)
  })
} else {
  test_that("names the session cannot spell are checked under LC_ALL=C", {
    rscript <- file.path(R.home("bin"), "Rscript")
    # Some platforms keep a UTF-8 native encoding whatever `LC_ALL` says, and
    # there the child would have nothing to show.
    probe <- suppressWarnings(system2(
      rscript, c("--vanilla", "-e", shQuote("cat(l10n_info()[['UTF-8']])")),
      stdout = TRUE, stderr = TRUE, env = "LC_ALL=C"
    ))
    if (!identical(probe, "FALSE")) {
      skip("An LC_ALL=C session keeps a UTF-8 native encoding here.")
    }
    package <- getNamespaceInfo(asNamespace("marginplyr"), "path")
    test <- normalizePath(testthat::test_path("test-native-encoding-names.R"))
    helper <- normalizePath(testthat::test_path("helper-optional-backends.R"))
    bootstrap <- paste(
      "args <- commandArgs(trailingOnly = TRUE)",
      paste0("Sys.setenv(TESTTHAT_PARALLEL = 'false', ",
             "MARGINPLYR_NATIVE_ENCODING_PROCESS = 'true')"),
      "if (file.exists(file.path(args[[1L]], 'Meta', 'package.rds'))) {",
      ".libPaths(c(dirname(args[[1L]]), .libPaths()))",
      "library(marginplyr)",
      "source(args[[3L]])",
      paste0("testthat::test_file(args[[2L]], package = 'marginplyr', ",
             "reporter = 'summary', stop_on_failure = TRUE)"),
      "} else {",
      paste0("testthat::test_local(args[[1L]], ",
             "filter = '^native-encoding-names$', reporter = 'summary', ",
             "stop_on_failure = TRUE)"),
      "}", sep = "\n"
    )
    log <- suppressWarnings(system2(
      rscript,
      c("--vanilla", "-e", shQuote(bootstrap), shQuote(package), shQuote(test),
        shQuote(helper)),
      stdout = TRUE, stderr = TRUE, env = c("LC_ALL=C", "LANGUAGE=en")
    ))
    expect_identical(attr(log, "status") %||% 0L, 0L,
                     info = paste(log, collapse = "\n"))
  })
}
