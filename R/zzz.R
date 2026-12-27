# With dplyr's data-frame methods bound here, a dplyr verb this package calls on
# a data frame runs dplyr's own also while duckplyr's are the registered ones
# (ADR 0044's amendment for #2152). `getS3method()` finds dplyr's then too,
# since it looks in `envir` before it looks among the registered ones.
#
# A generic called from another package's function, as in
# `lapply(x, dplyr::ungroup)`, does not find these.
.onLoad <- function(libname, pkgname) {
  ns <- parent.env(environment())
  dplyr <- asNamespace("dplyr")
  for (name in ls(dplyr, pattern = "[.]data[.]frame$")) {
    method <- utils::getS3method(
      sub("[.]data[.]frame$", "", name), "data.frame",
      optional = TRUE, envir = dplyr
    )
    if (!is.null(method)) assign(name, method, envir = ns)
  }
}
