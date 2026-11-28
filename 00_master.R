# 00_master.R -- select one stage; no arguments only display help.

main <- function() {
  file_arg <- grep("^--file=", commandArgs(trailingOnly = FALSE), value = TRUE)
  if (length(file_arg) != 1L) {
    stop("Launch this entry point with Rscript --vanilla.", call. = FALSE)
  }
  master_file <- normalizePath(
    sub("^--file=", "", file_arg), winslash = "/", mustWork = TRUE
  )
  PACKAGE_ROOT <- dirname(master_file)
  source(file.path(PACKAGE_ROOT, "config.R"), local = TRUE, encoding = "UTF-8")

  args <- commandArgs(trailingOnly = TRUE)
  if (length(args) == 0L || identical(args, "--help")) {
    cat("Usage: Rscript --vanilla 00_master.R STAGE [--design-reviewed]\n\n")
    cat("Available stages (choose exactly one):\n")
    for (name in names(STAGES)) {
      cat("  ", name, ": ", paste(STAGES[[name]], collapse = " -> "), "\n", sep = "")
    }
    cat(
      "\nNo stage means no research execution. There is no all-stage option.\n",
      "The design stage stops after sample-contract and design preflight production.\n",
      "Before functional-form or figure3, independently review the current design\n",
      "contract (90 keys; 86 non-exception values exactly equal) and preflight\n",
      "audit (65 keys; 61 non-exception values exactly equal). Verify the four\n",
      "exceptions in each, including the new design-contract SHA in the audit.\n",
      "--design-reviewed is a user acknowledgment, not an automated PASS.\n",
      "Set REPLICATION_PYTHON to the Python executable path for a figure stage.\n",
      "On Windows, resolve inherited C.UTF-8 locale settings before starting R.\n",
      "Frozen inputs and pre_reference files are not rebuilt by this launcher.\n",
      sep = ""
    )
    return(invisible(NULL))
  }

  stage <- args[[1L]]
  if (!stage %in% names(STAGES) || length(args) > 2L ||
      (length(args) == 2L && args[[2L]] != "--design-reviewed")) {
    stop("Select one available stage; use --help for the list.", call. = FALSE)
  }
  if (stage %in% DESIGN_REVIEW_STAGES &&
      !"--design-reviewed" %in% args) {
    stop("Independent design/preflight comparison is required; see --help.", call. = FALSE)
  }

  locale_vars <- c("LANG", "LC_ALL", "LC_CTYPE")
  if (.Platform$OS.type == "windows" && any(grepl(
    "^C\\.UTF-?8$", Sys.getenv(locale_vars, unset = ""), ignore.case = TRUE
  ))) {
    stop("Resolve inherited C.UTF-8 locale variables before starting R; no stage was run.",
         call. = FALSE)
  }

  scripts <- STAGES[[stage]]
  missing <- scripts[!file.exists(file.path(ROOT, scripts))]
  if (length(missing)) {
    stop("Missing producer: ", paste(missing, collapse = ", "), call. = FALSE)
  }
  is_python <- endsWith(scripts, ".py")
  if (any(!is_python) && !file.exists(RSCRIPT)) {
    stop("Rscript executable not found: ", RSCRIPT, call. = FALSE)
  }
  if (any(is_python) && (!nzchar(PYTHON) || !file.exists(PYTHON))) {
    stop("Set REPLICATION_PYTHON to an existing Python executable path.", call. = FALSE)
  }

  previous_wd <- getwd()
  on.exit(setwd(previous_wd), add = TRUE)
  setwd(ROOT)
  env <- STAGE_ENV[[stage]]
  if (length(env)) {
    previous_env <- Sys.getenv(names(env), unset = NA_character_)
    on.exit({
      Sys.unsetenv(names(env))
      keep <- !is.na(previous_env)
      if (any(keep)) do.call(Sys.setenv, as.list(previous_env[keep]))
    }, add = TRUE)
    do.call(Sys.setenv, as.list(env))
  }

  if (any(is_python) && !dir.exists(DIR_FIGURES)) {
    if (!dir.create(DIR_FIGURES, recursive = FALSE)) {
      stop("Could not create the figure output directory.", call. = FALSE)
    }
  }
  for (i in seq_along(scripts)) {
    script <- scripts[[i]]
    cat("\nRunning ", script, "\n", sep = "")
    status <- if (is_python[[i]]) {
      system2(PYTHON, c("-B", shQuote(script)), stdout = "", stderr = "")
    } else {
      system2(RSCRIPT, c("--vanilla", shQuote(script)), stdout = "", stderr = "")
    }
    if (!identical(status, 0L)) {
      stop("Stage stopped: ", script, " exited with status ", status,
           ". Existing and partial outputs were left in place.", call. = FALSE)
    }
  }

  if (identical(stage, "design")) {
    cat(
      "\nSTOP: design production ended; no downstream stage was started.\n",
      "Independent review is still required: design 90 keys / 86 exact values;\n",
      "preflight audit 65 keys / 61 exact values, plus each specified exception\n",
      "and the actual new design-contract SHA. Exit code 0 is not this review.\n",
      sep = ""
    )
    return(invisible(NULL))
  }
  cat("\nSelected stage finished. Other stages were not started.\n")
  invisible(NULL)
}

main()
