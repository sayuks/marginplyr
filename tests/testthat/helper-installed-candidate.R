# The library a child process loads marginplyr from: the one this session
# loaded it from, or, under `pkgload::load_all()`, a private install of that
# source made once per test process, since a copy installed elsewhere on
# `.libPaths()` can predate the source under test.
installed_candidate_library <- local({
  installed <- NULL
  function() {
    path <- getNamespaceInfo(asNamespace("marginplyr"), "path")
    if (file.exists(file.path(path, "Meta", "package.rds"))) {
      return(dirname(path))
    }
    if (is.null(installed)) {
      target <- tempfile("marginplyr-candidate-")
      dir.create(target)
      status <- system2(
        file.path(R.home("bin"), "R"),
        c("CMD", "INSTALL", "--no-docs", "--no-multiarch", "--no-test-load",
          "-l", shQuote(target), shQuote(path)),
        stdout = FALSE, stderr = FALSE
      )
      if (status != 0L) {
        stop("Installing the loaded marginplyr source failed.", call. = FALSE)
      }
      installed <<- target
    }
    installed
  }
})
