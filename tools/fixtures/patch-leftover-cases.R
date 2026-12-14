# Shared inputs for local and CI command seams of the patch-leftover contract.
# An edit force-adds its file so the case does not depend on what `.gitignore`
# lists in the repository it runs in.
patch_leftover_cases <- function() {
  track <- function(...) {
    function(root) {
      for (relative in c(...)) {
        path <- file.path(root, relative)
        dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
        writeLines("leftover", path)
        status <- system2(
          "git",
          c("-C", shQuote(root), "add", "-f", shQuote(relative))
        )
        stopifnot(identical(status, 0L))
      }
    }
  }
  leftover <- "Patch leftover contract"
  list(
    tracked_orig = list(
      edit = track("x.R.orig"),
      diagnostic = leftover,
      names = "x.R.orig"
    ),
    tracked_nested_rej = list(
      edit = track("a/b.rej"),
      diagnostic = leftover,
      names = "a/b.rej"
    ),
    tracked_in_dot_directory = list(
      edit = track(".hidden/c.orig"),
      diagnostic = leftover,
      names = ".hidden/c.orig"
    ),
    untracked_orig = list(
      edit = function(root) {
        # An ignored, untracked leftover is a working-tree fact, not a
        # revision's.
        cat(
          "x.R.orig\n",
          file = file.path(root, ".git", "info", "exclude"),
          append = TRUE
        )
        writeLines("leftover", file.path(root, "x.R.orig"))
      },
      diagnostic = NULL
    ),
    similar_names = list(
      edit = track("x.origin", "y.rejected", "orig", "rej"),
      diagnostic = NULL
    )
  )
}
