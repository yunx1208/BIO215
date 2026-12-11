\name{predict_breast_mass}
\alias{predict_breast_mass}
\title{Classify Breast Mass Samples}
\description{Classify compatible nuclear measurements with frozen ridge logistic models.}
\usage{predict_breast_mass(newdata, model = c("primary", "compact"))}
\arguments{
\item{newdata}{A data.frame with one sample per row and all measurements required
by the selected model, on the original WDBC scale. Values must be numeric,
finite, non-missing and non-negative. Extra columns are ignored.}
\item{model}{\code{"primary"} selects the default 30-input model;
\code{"compact"} selects the secondary 10-input candidate.}
}
\value{A character vector in input row order: \code{"B"} for benign or
\code{"M"} for malignant. No probabilities are returned.}
\details{
The primary model requires the following columns:
\code{radius_mean}, \code{texture_mean}, \code{perimeter_mean}, \code{area_mean}, \code{smoothness_mean}, \code{compactness_mean}, \code{concavity_mean}, \code{concave_points_mean}, \code{symmetry_mean}, \code{fractal_dimension_mean}, \code{radius_se}, \code{texture_se}, \code{perimeter_se}, \code{area_se}, \code{smoothness_se}, \code{compactness_se}, \code{concavity_se}, \code{concave_points_se}, \code{symmetry_se}, \code{fractal_dimension_se}, \code{radius_worst}, \code{texture_worst}, \code{perimeter_worst}, \code{area_worst}, \code{smoothness_worst}, \code{compactness_worst}, \code{concavity_worst}, \code{concave_points_worst}, \code{symmetry_worst}, \code{fractal_dimension_worst}.

The compact model requires:
\code{perimeter_worst}, \code{concave_points_worst}, \code{concave_points_mean}, \code{concavity_mean}, \code{concavity_worst}, \code{area_se}, \code{compactness_mean}, \code{compactness_worst}, \code{perimeter_se}, \code{texture_worst}.

The saved thresholds are 0.4606317004 (primary) and 0.3153492467 (compact).
Features are standardised by the saved training means and standard deviations;
do not standardise inputs yourself. ID and diagnosis are not predictors.
The function raises an error for invalid required inputs. Valid numeric values
outside the training range may still be unsuitable for inference.
Performance preservation with ten inputs was not established by the training
selection rule. This educational tool has no external clinical validation.
}
\examples{
f <- system.file("extdata", "examples", "primary_batch.csv",
                 package = "breastmasspractice", mustWork = TRUE)
x <- read.csv(f, check.names = FALSE)
predict_breast_mass(x)
predict_breast_mass(x[1, , drop = FALSE])
f10 <- system.file("extdata", "examples", "compact_batch.csv",
                   package = "breastmasspractice", mustWork = TRUE)
predict_breast_mass(read.csv(f10, check.names = FALSE), model = "compact")
}
\references{Wolberg et al. (1993), Breast Cancer Wisconsin (Diagnostic),
UCI Machine Learning Repository. \doi{10.24432/C5DW2B}.}
