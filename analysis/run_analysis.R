# MAIN. Analysis pipeline ----
# Run data preparation, training, evaluation and reporting in one environment.

# MAIN.01  Initialise Windows text encoding --------

if (.Platform$OS.type == "windows" && !isTRUE(l10n_info()[["UTF-8"]])) try(Sys.setlocale("LC_CTYPE",
    "English_United States.utf8"), silent = TRUE)

# MAIN.02  Keep the pipeline in a local environment --------

local({

    # MAIN.03  Locate the project from source() or Rscript --------

    frames <- sys.frames()
    paths <- unlist(lapply(frames, function(f) if (!is.null(f$ofile))
        f$ofile
    else NULL))
    args <- grep("^--file=", commandArgs(FALSE), value = TRUE)
    start <- if (length(paths))
        dirname(normalizePath(tail(paths, 1)))
    else if (length(args))
        dirname(normalizePath(sub("^--file=", "", args[1])))
    else getwd()
    root <- normalizePath(start, winslash = "/", mustWork = TRUE)

    # MAIN.04  Find the project root --------

    while (!file.exists(file.path(root, "BreastMass.Rproj"))) {
        parent <- dirname(root)
        if (identical(parent, root))
            stop("Open BreastMass.Rproj before running this script.")
        root <- parent
    }

    # MAIN.05  Create an isolated analysis environment --------

    analysis_env <- new.env(parent = globalenv())
    analysis_env$project_root <- root

    # MAIN.06  List tasks 00-07 in execution order --------

    steps <- c("00_setup.R", "01_audit_prepare.R", "02_train_select.R", "03_test_evaluate.R",
        "04_interpret.R", "05_figures.R", "06_handoff_verify.R", "07_render_reports.R")

    # MAIN.07  Run each task in the shared analysis environment --------

    for (step in steps) {
        cat("\n===", step, "===\n")
        sys.source(file.path(root, "R", step), envir = analysis_env)
    }

    # MAIN.08  Print the output locations --------

    cat("\nANALYSIS COMPLETE. Open reports/A_analysis.html and START_HERE.html.\n")
})
