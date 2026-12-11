# Dependencies ----
# Install packages that are missing from the current R library.

# INSTALL.01  List required packages ----

packages <- c("randomForest", "fastshap", "ggplot2", "rmarkdown", "knitr", "jsonlite", "patchwork")

# INSTALL.02  Detect missing packages ----

needed <- packages[!vapply(packages, requireNamespace, logical(1), quietly = TRUE)]

# INSTALL.03  Install only missing packages ----

if (length(needed)) install.packages(needed, repos = "https://cloud.r-project.org")

# INSTALL.04  Report completion ----

cat("Required packages are available.\n")
