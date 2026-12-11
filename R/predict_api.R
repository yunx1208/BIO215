# P. Prediction functions ----
# Apply saved preprocessing and model parameters to compatible measurement data.

# P.01  Normalise column-name aliases ----

# The randomForest package is required only for random-forest model bundles.
# Accept the original CSV aliases, such as concave points_mean.
normalise_feature_names <- function(nms) gsub("[ .]+", "_", trimws(nms))

# P.02  Validate required fields and preserve model input order ----

# Use only the required predictors; ignore IDs and labels and do not impute missing inputs.
prepare_input <- function(bundle, newdata) {
    if (!is.data.frame(newdata) || nrow(newdata) < 1L)
        stop("Input must be a non-empty data.frame; each row represents one sample.", call. = FALSE)
    names(newdata) <- normalise_feature_names(names(newdata))
    if (anyDuplicated(names(newdata)))
        stop("Duplicate column names after normalisation.", call. = FALSE)
    missing <- setdiff(bundle$features, names(newdata))
    if (length(missing))
        stop("Missing required column(s): ", paste(missing, collapse = ", "), call. = FALSE)
    x <- newdata[, bundle$features, drop = FALSE]
    for (nm in bundle$features) {
        if (!is.numeric(x[[nm]]))
            stop(nm, " must be numeric. Check the CSV template.", call. = FALSE)
        if (anyNA(x[[nm]]) || any(!is.finite(x[[nm]])))
            stop(nm, " contains missing or non-finite values.", call. = FALSE)
        if (any(x[[nm]] < 0))
            stop(nm, " cannot be negative on this dataset's scale.", call. = FALSE)
    }
    x
}

# P.03  Apply saved preprocessing and the frozen model ----

predict_score <- function(bundle, newdata) {
    x <- prepare_input(bundle, newdata)
    if (bundle$family == "RandomForest") {
        if (!requireNamespace("randomForest", quietly = TRUE))
            stop("Install randomForest first.")
        p <- as.numeric(stats::predict(bundle$fit, x, type = "prob")[, "M"])
    }
    else if (bundle$family == "RidgeLogistic") {
        z <- sweep(sweep(as.matrix(x), 2, bundle$center, "-"), 2, bundle$scale, "/")
        p <- as.numeric(stats::plogis(cbind(1, z) %*% bundle$coefficients))
    }
    else stop("Unknown model family.")
    if (length(p) != nrow(x) || any(!is.finite(p)) || any(p < 0 | p > 1))
        stop("Model returned invalid scores.")
    p
}

# P.04  Return B/M labels using the frozen threshold ----

# Return the class label at the saved decision threshold.
predict_class <- function(bundle, newdata) {
    ifelse(predict_score(bundle, newdata) >= bundle$threshold, "M", "B")
}

# P.05  Return website-ready results and training-range flags ----

# Include scores and training-range flags for the app output.
predict_details <- function(bundle, newdata) {
    x <- prepare_input(bundle, newdata)
    p <- predict_score(bundle, x)
    outside <- vapply(seq_len(nrow(x)), function(i) {
        f <- bundle$features[vapply(bundle$features, function(nm) x[[nm]][i] < bundle$training_ranges$minimum[match(nm,
            bundle$training_ranges$feature)] || x[[nm]][i] > bundle$training_ranges$maximum[match(nm,
            bundle$training_ranges$feature)], logical(1))]
        paste(f, collapse = "; ")
    }, character(1))
    data.frame(input_row = seq_len(nrow(x)), predicted_class = ifelse(p >= bundle$threshold,
        "M", "B"), predicted_label = ifelse(p >= bundle$threshold, "Malignant", "Benign"),
        malignancy_score = p, decision_threshold = bundle$threshold, outside_training_range = outside,
        stringsAsFactors = FALSE)
}
