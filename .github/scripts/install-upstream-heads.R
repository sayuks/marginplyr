# Installs the development heads `upstream-verbs.yaml` runs the ledger against
# into a library of their own, and writes what happened to a status file.
#
#   UPSTREAM_VERBS_HEAD_LIBRARY  the library. It is a sibling of `R_LIBS_USER`
#                                and not under it, so the cache save that takes
#                                `R_LIBS_USER` alone never holds a head.
#   UPSTREAM_VERBS_HEAD_STATUS   the status file, which
#                                `verify-upstream-verbs.R` reads.
#
# One head at a time, each inside `tryCatch()`, in dependency order: dplyr and
# tidyr first, then the packages built on them. None of the five declares a
# `Remotes` field, so each is requested by its own repository. The file holds,
# per package, the SHA installed or the install error; a head that did not
# install is a *run* finding there, and this script exits zero so that the step
# that runs the tests still runs and records it.

heads <- c(
  dplyr = "tidyverse/dplyr", tidyr = "tidyverse/tidyr",
  dbplyr = "tidyverse/dbplyr", dtplyr = "tidyverse/dtplyr",
  duckplyr = "tidyverse/duckplyr"
)
library <- Sys.getenv("UPSTREAM_VERBS_HEAD_LIBRARY")
status_path <- Sys.getenv("UPSTREAM_VERBS_HEAD_STATUS")
if (!nzchar(library) || !nzchar(status_path)) {
  stop("UPSTREAM_VERBS_HEAD_LIBRARY and UPSTREAM_VERBS_HEAD_STATUS must be set.", call. = FALSE)
}
dir.create(library, recursive = TRUE, showWarnings = FALSE)
.libPaths(c(library, .libPaths()))

recorded <- lapply(names(heads), function(package) {
  outcome <- tryCatch({
    pak::pkg_install(heads[[package]], lib = library, ask = FALSE)
    sha <- utils::packageDescription(package, lib.loc = library, fields = "RemoteSha")
    if (is.na(sha) || !nzchar(sha)) {
      stop("The install recorded no commit.", call. = FALSE)
    }
    list(sha = as.character(sha), error = NULL)
  }, error = function(condition) {
    list(sha = NULL, error = conditionMessage(condition))
  })
  list(package = package, remote = heads[[package]], sha = outcome$sha, error = outcome$error)
})
jsonlite::write_json(
  list(library = normalizePath(library), packages = recorded), status_path,
  auto_unbox = TRUE, null = "null", pretty = TRUE
)
for (entry in recorded) {
  cat(sprintf(
    "%s: %s\n", entry$package,
    if (is.null(entry$error)) paste0(entry$remote, "@", entry$sha) else paste("failed:", entry$error)
  ))
}
