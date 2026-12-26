# `library(duckplyr)` registers duckplyr's methods for every data frame.
# `UseMethod()` and `NextMethod()` look for a method in the namespace a generic
# is called from before they look among the registered ones, so a dplyr verb
# this package calls on a data frame finds dplyr's own method here (ADR 0044's
# amendment for #2152). `getS3method()` finds it in dplyr's namespace the same
# way, also once duckplyr's is the registered one.
#
# A generic passed as a value, as in `lapply(x, dplyr::ungroup)`, is called
# from the function it is passed to and finds the registered method.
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
