# Locate the repository root so tests can source project files with the same
# relative paths ("R/...") that the pipelines use.
find_repo_root <- function(start = getwd()) {
  dir <- normalizePath(start, mustWork = TRUE)
  repeat {
    if (dir.exists(file.path(dir, "R", "core")) && dir.exists(file.path(dir, "scripts"))) {
      return(dir)
    }
    parent <- dirname(dir)
    if (identical(parent, dir)) stop("Could not find repository root from ", start)
    dir <- parent
  }
}

REPO_ROOT <- find_repo_root()

# Evaluate code with the repository root as working directory.
with_repo_root <- function(code) {
  old <- setwd(REPO_ROOT)
  on.exit(setwd(old), add = TRUE)
  force(code)
}
