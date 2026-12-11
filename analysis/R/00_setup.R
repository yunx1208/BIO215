# 00. Environment setup ----
# Load the shared functions and record the software environment.

# 00.01  Initialise text encoding ----

if (.Platform$OS.type == "windows" && !isTRUE(l10n_info()[["UTF-8"]])) try(Sys.setlocale("LC_CTYPE",
    "English_United States.utf8"), silent = TRUE)

# 00.02  Check the project directory ----

if (!exists("project_root")) {
    project_root <- normalizePath(getwd(), winslash = "/")
    if (!file.exists(file.path(project_root, "BreastMass.Rproj")))
        stop("Please open BreastMass.Rproj and run run_analysis.R.")
}

# 00.03  Check required packages ----

required <- c("randomForest", "fastshap", "ggplot2", "rmarkdown", "knitr", "jsonlite", "patchwork")
missing <- required[!vapply(required, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing)) stop("Install these packages first: ", paste(missing, collapse = ", "),
    ". See install_packages.R.")

# 00.04  Create output folders ----

for (d in c("data", "models", "results/tables", "results/figures", "results/logs", "reports",
    "handoff/examples")) dir.create(file.path(project_root, d), recursive = TRUE, showWarnings = FALSE)

# 00.05  Define shared path and table writers ----

out <- function(...) file.path(project_root, ...)
save_table <- function(x, name) utils::write.csv(x, out("results/tables", paste0(name, ".csv")),
    row.names = FALSE, na = "")

# 00.06  Load prediction and modelling functions ----

source(out("R/predict_api.R"), local = TRUE, encoding = "UTF-8")
source(out("R/functions.R"), local = TRUE, encoding = "UTF-8")

# 00.07  Fix the seed and display options ----

set.seed(2152026)
options(stringsAsFactors = FALSE, width = 120)

# 00.08  Record software versions and session ----

versions <- data.frame(package = required, version = vapply(required, function(p) as.character(utils::packageVersion(p)),
    character(1)))
save_table(versions, "package_versions")
capture.output(sessionInfo(), file = out("results/logs/sessionInfo.txt"))
cat("Environment ready:", R.version.string, "\nProject:", project_root, "\n")
