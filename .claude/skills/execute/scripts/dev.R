# Development commands for the /execute skill.
#
# Run from the package root with an Rscript that has testthat, pkgload,
# roxygen2 and rcmdcheck installed:
#
#   Rscript .claude/skills/execute/scripts/dev.R test-file tests/testthat/test-pair.R
#   Rscript .claude/skills/execute/scripts/dev.R test-file tests/testthat/test-pair.R "pattern"
#   Rscript .claude/skills/execute/scripts/dev.R test
#   Rscript .claude/skills/execute/scripts/dev.R document
#   Rscript .claude/skills/execute/scripts/dev.R check
#
# Each command exits non-zero when it fails, so the caller can rely on the
# exit code rather than parsing the output.

args <- commandArgs(trailingOnly = TRUE)
cmd <- if (length(args) > 0) args[[1]] else ""

need <- function(pkgs) {
  missing <- pkgs[!vapply(pkgs, requireNamespace, logical(1), quietly = TRUE)]
  if (length(missing) > 0) {
    message(
      "Missing packages in this R (", R.version.string, "): ",
      paste(missing, collapse = ", "),
      ". Use the R installation that has them, or install them."
    )
    quit(status = 2)
  }
}

if (!file.exists("DESCRIPTION")) {
  message("Run this from the package root (no DESCRIPTION in ", getwd(), ").")
  quit(status = 2)
}

# Vignettes need pandoc. On machines with Quarto but no standalone pandoc,
# point rmarkdown at Quarto's bundled copy so check() doesn't report a
# spurious vignette WARNING.
use_quarto_pandoc <- function() {
  if (nzchar(Sys.which("pandoc")) || nzchar(Sys.getenv("RSTUDIO_PANDOC"))) {
    return(invisible())
  }
  quarto <- Sys.which("quarto")
  candidates <- c(
    if (nzchar(quarto)) file.path(dirname(quarto), "tools"),
    "C:/Program Files/Quarto/bin/tools",
    "/Applications/quarto/bin/tools",
    "/opt/quarto/bin/tools"
  )
  for (dir in candidates) {
    exe <- file.path(dir, c("pandoc.exe", "pandoc"))
    if (any(file.exists(exe))) {
      Sys.setenv(RSTUDIO_PANDOC = dir)
      message("Using Quarto's pandoc in ", dir)
      return(invisible())
    }
  }
}

switch(cmd,
  "test-file" = {
    need(c("testthat", "pkgload"))
    if (length(args) < 2) {
      message("Usage: dev.R test-file <path> [filter regex on test names]")
      quit(status = 2)
    }
    path <- args[[2]]
    desc <- if (length(args) >= 3) args[[3]] else NULL
    # testthat only accepts an exact test description, so resolve a partial
    # one (a regex) to the single test_that() it matches.
    if (!is.null(desc)) {
      calls <- as.list(parse(path))
      descs <- unlist(lapply(calls, function(e) {
        if (is.call(e) && identical(e[[1]], as.name("test_that")) &&
            is.character(e[[2]])) e[[2]]
      }))
      if (!desc %in% descs) {
        hits <- descs[grepl(desc, descs)]
        if (length(hits) != 1) {
          message(
            length(hits), " tests in ", path, " match '", desc, "'",
            if (length(hits) > 1) ":\n  " else ". Tests in the file:\n  ",
            paste(if (length(hits) > 1) hits else descs, collapse = "\n  ")
          )
          quit(status = 2)
        }
        desc <- hits
      }
    }
    # load_package = "source" runs pkgload::load_all() first, so the test
    # sees the current R/ code, internal functions included.
    res <- testthat::test_file(
      path,
      desc = desc,
      load_package = "source",
      reporter = "progress",
      stop_on_failure = FALSE
    )
    df <- as.data.frame(res)
    if (any(df$failed > 0) || any(df$error)) quit(status = 1)
  },

  "test" = {
    need(c("testthat", "pkgload"))
    res <- testthat::test_local(".", stop_on_failure = FALSE, reporter = "check")
    df <- as.data.frame(res)
    if (any(df$failed > 0) || any(df$error)) quit(status = 1)
  },

  "document" = {
    need(c("roxygen2", "pkgload"))
    roxygen2::roxygenise()
  },

  "check" = {
    need(c("rcmdcheck", "roxygen2"))
    use_quarto_pandoc()
    # pkgbuild refuses to build without Rtools/a compiler even when the
    # package has no src/. This package is pure R (ADR 0002: any future
    # native code is Rust), so skip that check unless src/ exists.
    if (!dir.exists("src")) options(buildtools.check = function(action) TRUE)
    roxygen2::roxygenise()
    # --as-cran also limits the check to 2 cores (_R_CHECK_LIMIT_CORES_),
    # as CRAN does. --no-manual skips the PDF manual, which needs LaTeX.
    res <- rcmdcheck::rcmdcheck(
      args = c("--as-cran", "--no-manual"),
      build_args = "--no-manual",
      error_on = "never"
    )
    # Warnings caused by this machine's missing tools, not by the package.
    # GitHub CI has these tools, so it still catches anything real here.
    env_pattern <- "'qpdf' is needed|[Pp]andoc"
    is_env <- grepl(env_pattern, res$warnings)
    real_warnings <- res$warnings[!is_env]

    show <- function(title, items) {
      if (length(items) == 0) return(invisible())
      cat("\n==", title, "==\n")
      for (item in items) cat(trimws(item), "\n\n")
    }
    show("ERRORS", res$errors)
    show("WARNINGS", real_warnings)
    show("WARNINGS FROM THIS MACHINE'S SETUP (ignored)", res$warnings[is_env])
    show("NOTES", res$notes)

    cat(sprintf(
      "\nR CMD check: %d errors | %d warnings (+%d from machine setup) | %d notes\n",
      length(res$errors), length(real_warnings), sum(is_env), length(res$notes)
    ))
    if (length(res$errors) > 0 || length(real_warnings) > 0) quit(status = 1)
  },

  {
    message("Unknown command '", cmd, "'. Use one of: test-file, test, document, check.")
    quit(status = 2)
  }
)
