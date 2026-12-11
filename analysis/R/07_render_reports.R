# 07. Report rendering ----
# Render the analysis and project overview from saved results.

# 07.01  Check Pandoc availability ----

if (!rmarkdown::pandoc_available()) stop("Pandoc was not found. Run inside RStudio or install Pandoc.")

# 07.02  Render the English analysis page ----

rmarkdown::render(out("reports/A_analysis.Rmd"), output_format = "html_document", output_dir = out("reports"),
    knit_root_dir = project_root, params = list(project_root = project_root), envir = new.env(parent = globalenv()),
    quiet = TRUE)

# 07.03  Render the Chinese walkthrough ----

rmarkdown::render(out("START_HERE.Rmd"), output_format = "html_document", output_dir = project_root,
    knit_root_dir = project_root, params = list(project_root = project_root), envir = new.env(parent = globalenv()),
    quiet = TRUE)

# 07.04  Print the generated report locations ----

cat("REPORT RENDERING COMPLETE: reports/A_analysis.html and START_HERE.html.\n")
