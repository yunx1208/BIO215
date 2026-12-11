Breast mass classification from nuclear measurements

This project compares full and compact ridge-logistic classifiers with
random-forest alternatives using the WDBC dataset.

Run from RStudio:
  Open BreastMass.Rproj.
  source("run_analysis.R", encoding = "UTF-8")

Install missing dependencies with install_packages.R. HTML rendering requires
Pandoc, which is included with RStudio.

Files and directories
  archive/data.csv         Original source data, retained unchanged.
  R/                      Numbered analysis scripts and shared functions.
  data/                   Prepared data, split identifiers and analysis objects.
  models/                 Frozen model bundles and parameter exports.
  results/tables/         Evaluation and interpretation tables.
  results/figures/        Analysis figures.
  handoff/                Shared models, prediction API, dictionary and examples.
  reports/A_analysis.Rmd  English analysis report source.
  START_HERE.Rmd          Project overview source.

The compact model is a secondary candidate; it did not satisfy the primary
training-CV selection criterion. No external clinical validation was performed.
