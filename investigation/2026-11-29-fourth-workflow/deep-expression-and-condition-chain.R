# Investigated SHA: c59cc558e92c72ee279c3ca2c2c00875f5294378
# Run from the repository root: Rscript <this file>. Prints observed behaviour.
# A summary expression nested hundreds of calls deep, and a caller's error under
# thousands of parents, overflow R's stacks in the package's own walks (#1860).
# pkgload loads uncompiled closures, which overflow sooner than the installed
# build the hunt measured; tools/hunt/depth-sweep.R measures the installed one.
suppressMessages(pkgload::load_all(".", quiet = TRUE))
wide <- tibble::as_tibble(c(list(g = c("a", "a", "b")),
  stats::setNames(rep(list(c(1, 2, 4)), 801), paste0("c", 1:801))))
total <- Reduce(function(left, right) call("+", left, right), rlang::syms(names(wide)[-1]))
print(dplyr::summarise(wide, t = sum(!!total), .by = g)$t)
print(tryCatch(summarize_with_margins(wide, t = sum(!!total), .grouping = rollup(g)), error = function(e) c(class(e)[1], inherits(e, "marginplyr_error"))))
d <- tibble::tibble(g = c("a", "a", "b"), v = c(1, 2, 4))
cnd <- rlang::error_cnd("my_error", message = "mine")
for (i in 1:5000) cnd <- rlang::error_cnd(message = "layer", parent = cnd)
fail <- function(x) stop(cnd)
print(tryCatch(dplyr::summarise(d, t = fail(v), .by = g), error = class))
print(tryCatch(summarize_with_margins(d, t = fail(v), .grouping = rollup(g)), error = class))
