Breast Mass Classification: BIO215 Group 34
================

`breastmasspractice` classifies one or more breast-mass samples as `B`
(benign) or `M` (malignant) from WDBC-compatible nuclear measurements.
The primary model requires 30 measurements; the compact secondary
candidate requires 10. These are laboratory/image-derived measurements,
not age, symptoms, lifestyle answers or raw images.

## Install from GitHub

``` r
install.packages("remotes") # once, if needed
remotes::install_github("yunx1208/BIO215")
```

The complete package source must be at the repository root. For local
source installation, run `R CMD INSTALL path/to/breastmasspractice` in a
terminal.

## Predict a batch or a single sample

``` r
library(breastmasspractice)
example_file <- system.file("extdata", "examples", "primary_batch.csv",
                            package = "breastmasspractice", mustWork = TRUE)
samples <- read.csv(example_file, check.names = FALSE)
predict_breast_mass(samples)                 # one B/M label per row
```

    ## [1] "B" "M" "B" "M" "B" "M"

``` r
predict_breast_mass(samples[1, , drop=FALSE]) # one sample
```

    ## [1] "B"

``` r
compact_file <- system.file("extdata", "examples", "compact_batch.csv",
                            package = "breastmasspractice", mustWork = TRUE)
compact_samples <- read.csv(compact_file, check.names = FALSE)
predict_breast_mass(compact_samples, model = "compact")
```

    ## [1] "B" "M" "B" "M" "B" "M"

The exported function returns a character vector of **class labels**, in
input row order. It does not return probabilities or model scores. The
Shiny website also displays scores and thresholds through the underlying
shared interface.

## Input format and templates

Each row represents one sample. Use the exact required column names,
numeric finite non-negative values, no missing values, and the original
WDBC scale. Extra columns are ignored; ID and diagnosis are never
predictors.

``` r
dictionary <- read.csv(system.file("extdata", "data_dictionary.csv",
                                   package = "breastmasspractice", mustWork=TRUE))
names(dictionary)
```

    ## [1] "feature"          "description"      "summary"          "summary_meaning" 
    ## [5] "scale"            "required_primary" "required_compact"

``` r
head(dictionary, 3)
```

    ##          feature                                    description summary
    ## 1    radius_mean Mean distance from the centre to the perimeter    mean
    ## 2   texture_mean           Variation in image grey-scale values    mean
    ## 3 perimeter_mean                              Nuclear perimeter    mean
    ##   summary_meaning
    ## 1            Mean
    ## 2            Mean
    ## 3            Mean
    ##                                                                     scale
    ## 1 Use the original WDBC measurement scale; do not convert or invent units
    ## 2 Use the original WDBC measurement scale; do not convert or invent units
    ## 3 Use the original WDBC measurement scale; do not convert or invent units
    ##   required_primary required_compact
    ## 1             TRUE            FALSE
    ## 2             TRUE            FALSE
    ## 3             TRUE            FALSE

CSV templates are available as `primary_template.csv` and
`compact_template.csv` in the same examples directory. See
`?predict_breast_mass` for the 10 compact fields and all 30 primary
fields. Missing columns, non-numeric values, missing/infinite values and
negative measurements produce explanatory errors. Inputs outside the
observed training range require particular caution; a finite score does
not validate such inputs.

## Internal model performance

Training used 456 samples; a separate test set contained 113 samples (42
malignant and 71 benign). Thresholds were frozen from training OOF
scores.

| Model | Inputs | Threshold | AUROC | AP | Accuracy | Sensitivity | Specificity |  |
|----|---:|---:|---:|---:|---:|---:|---:|---:|
| Primary | 30 | 0.4606 | 0.9990 | 0.9983 | 97.35% | 92.86% | 100.00% |  |
| Compact candidate | 10 | 0.3153 | 0.9987 | 0.9978 | 97.35% | 100.00% | 95.77% |  |

Both classified 110/113 samples correctly. The primary model missed
three malignant samples; the compact candidate flagged three benign
samples as malignant. AP is average precision, used here to summarise
the PR curve. The 10-input candidate did not meet the pre-specified CV
selection cutoff: performance preservation was **not established**. The
dataset is small and historical, with no external validation; model
scores are not calibrated clinical probabilities. Neither interface is
intended for medical decisions.

## Website and provenance

[Use the Shiny database and prediction
website](https://zhuochenli.shinyapps.io/BIO215_G34_BreastMass/). It
supports database browsing, visualisation, downloads, manual input and
CSV prediction using the same frozen models.

[Kaggle
dataset](https://www.kaggle.com/datasets/uciml/breast-cancer-wisconsin-data);
[original UCI dataset and citation](https://doi.org/10.24432/C5DW2B).
Code: MIT. Dataset-derived examples: CC BY 4.0, with attribution in
`inst/extdata/DATA_LICENSE.txt`.

## Analysis source

The [analysis directory](analysis/) contains the modelling code,
original data, fixed split, frozen models, evaluation tables and
analysis figures. It is kept outside the installed package through
`.Rbuildignore`.

To reproduce the analysis, open `analysis/BreastMass.Rproj` in RStudio
and run `source("run_analysis.R", encoding = "UTF-8")`. The numbered
scripts cover data preparation, training, held-out evaluation,
interpretation and reporting.

## Contributors

A: modelling and Methods/Results. B: R package and
Abstract/Discussion/Conclusion. C: Shiny and Introduction/Website Usage.
Names A/B/C and the example.org maintainer email are temporary: the
group must replace them with approved real names and a working contact
before submission.
