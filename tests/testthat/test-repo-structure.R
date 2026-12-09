# Static checks: every R file parses, and every hard-coded source("...") target exists.

r_files <- with_repo_root(list.files(".", pattern = "\\.R$", recursive = TRUE))

test_that("every R file in the repository parses", {
  expect_gt(length(r_files), 0)
  for (f in r_files) {
    res <- tryCatch({
      suppressWarnings(parse(file.path(REPO_ROOT, f), encoding = "UTF-8"))
      NULL
    }, error = function(e) conditionMessage(e))
    expect_null(res, info = f)
  }
})

test_that("every literal source() path points to an existing file", {
  for (f in r_files) {
    lines <- readLines(file.path(REPO_ROOT, f), warn = FALSE, encoding = "UTF-8")
    code <- lines[!grepl("^\\s*#", lines)]
    hits <- regmatches(code, gregexpr('source\\("[^"]+"', code))
    targets <- sub('^source\\("', "", sub('"$', "", unlist(hits)))
    for (t in targets) {
      expect_true(file.exists(file.path(REPO_ROOT, t)),
                  info = sprintf("%s sources missing file %s", f, t))
    }
  }
})

test_that("plot/prep modules listed in the main pipeline exist", {
  pipeline <- readLines(file.path(REPO_ROOT, "scripts/pipelines/09_run_all_plots.R"),
                        warn = FALSE, encoding = "UTF-8")
  paths <- unlist(regmatches(pipeline, gregexpr('"R/[^"]+\\.R"', pipeline)))
  paths <- gsub('"', "", paths)
  expect_gt(length(paths), 0)
  for (p in paths) expect_true(file.exists(file.path(REPO_ROOT, p)), info = p)
})
