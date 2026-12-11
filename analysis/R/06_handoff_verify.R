# 06. Model export and interface checks ----
# Export the model files, data dictionary and examples used by the package and app.

# 06.01  Copy frozen models, shared API and database ----

for (nm in c("selected_model.rds", "compact_model.rds", "shap_background.rds")) file.copy(out("models",
    nm), out("handoff", nm), overwrite = TRUE)
file.copy(out("R/predict_api.R"), out("handoff/predict_api.R"), overwrite = TRUE)
file.copy(out("data/database.csv"), out("handoff/database.csv"), overwrite = TRUE)

# 06.02  Build the measurement dictionary ----

measurement_names <- c(radius = "Mean distance from the centre to the perimeter", texture = "Variation in image grey-scale values",
    perimeter = "Nuclear perimeter", area = "Nuclear area", smoothness = "Local variation in radius lengths",
    compactness = "Perimeter squared / area - 1", concavity = "Severity of concave contour portions",
    concave_points = "Number of concave contour portions", symmetry = "Nuclear symmetry",
    fractal_dimension = "Contour complexity")
dict <- do.call(rbind, lapply(features, function(nm) {
    suffix <- sub(".*_", "", nm)
    base <- sub("_(mean|se|worst)$", "", nm)
    data.frame(feature = nm, description = unname(measurement_names[base]), summary = suffix,
        summary_meaning = switch(suffix, mean = "Mean", se = "Standard error", worst = "Mean of the three largest values"),
        scale = "Use the original WDBC measurement scale; do not convert or invent units",
        required_primary = nm %in% selected_model$features, required_compact = nm %in% compact_model$features)
}))
utils::write.csv(dict, out("handoff/data_dictionary.csv"), row.names = FALSE)

# 06.03  Export single/batch examples and empty templates ----

# Use mixed training examples for demonstration, not for estimating accuracy.
for (kind in c("primary", "compact")) {
    b <- if (kind == "primary")
        selected_model
    else compact_model
    demo_rows <- as.vector(rbind(which(train$diagnosis == "B")[1:3], which(train$diagnosis ==
        "M")[1:3]))
    xx <- train[demo_rows, b$features, drop = FALSE]
    utils::write.csv(train[1, b$features, drop = FALSE], out("handoff/examples", paste0(kind,
        "_single.csv")), row.names = FALSE)
    utils::write.csv(xx, out("handoff/examples", paste0(kind, "_batch.csv")), row.names = FALSE)
    utils::write.csv(xx[FALSE, , drop = FALSE], out("handoff/examples", paste0(kind, "_template.csv")),
        row.names = FALSE)
    utils::write.csv(predict_details(b, xx), out("handoff/examples", paste0(kind, "_expected_predictions.csv")),
        row.names = FALSE)
}

# 06.04  Prepare invalid-input checks ----

rejects <- function(expr) inherits(tryCatch(force(expr), error = identity), "error")
checks <- list()

# 06.05  Verify both model interfaces and input handling ----

for (kind in c("primary", "compact")) {
    b <- if (kind == "primary")
        selected_model
    else compact_model
    xx <- train[1:6, b$features, drop = FALSE]
    p <- predict_score(b, xx)
    z <- predict_details(b, xx)
    saved <- readRDS(out("handoff", if (kind == "primary")
        "selected_model.rds"
    else "compact_model.rds"))
    alias <- xx
    names(alias) <- sub("concave_points", "concave points", names(alias))
    add <- xx
    add$diagnosis <- rep("M", nrow(xx))
    add$id <- seq_len(nrow(xx))
    bad <- xx
    bad[1, 1] <- NA_real_
    neg <- xx
    neg[1, 1] <- -1
    txt <- xx
    txt[[1]] <- as.character(txt[[1]])
    range_test <- xx
    range_test[1, 1] <- max(b$training_ranges$maximum) * 100
    res <- c(score_range = all(p >= 0 & p <= 1), saved_roundtrip = identical(p, predict_score(saved,
        xx)), batch_equals_single = isTRUE(all.equal(p, vapply(seq_len(nrow(xx)), function(i) predict_score(b,
        xx[i, , drop = FALSE]), numeric(1)))), class_output = identical(predict_class(b,
        xx), ifelse(p >= b$threshold, "M", "B")), raw_alias_accepted = identical(p, predict_score(b,
        alias)), outcome_and_id_ignored = identical(p, predict_score(b, add)), missing_column_rejected = rejects(predict_score(b,
        xx[, -1, drop = FALSE])), missing_value_rejected = rejects(predict_score(b, bad)),
        negative_rejected = rejects(predict_score(b, neg)), text_rejected = rejects(predict_score(b,
            txt)), out_of_range_flagged = nzchar(predict_details(b, range_test)$outside_training_range[1]))
    checks[[kind]] <- data.frame(model = kind, check = names(res), passed = unname(res))
}

# 06.06  Assert interface checks and train/test separation ----

check_table <- do.call(rbind, checks)
save_table(check_table, "integration_checks")
stopifnot(all(check_table$passed), !length(intersect(train$id, test$id)), !any(c("id", "diagnosis",
    "y") %in% selected_model$features))

# 06.07  Export the model specification and file checksums ----

meta <- list(project = "Breast mass classification from nuclear measurements", dataset = "WDBC, Kaggle uciml mirror",
    primary = list(file = "selected_model.rds", family = selected_model$family, n_features = length(selected_model$features),
        features = selected_model$features, threshold = selected_model$threshold), compact = list(file = "compact_model.rds",
        family = compact_model$family, n_features = length(compact_model$features), features = compact_model$features,
        threshold = compact_model$threshold, meets_primary_oneSE_rule = compact_model$selection$meets_primary_oneSE_rule),
    labels = list(B = "Benign", M = "Malignant"), default_model = "primary", purpose = "Educational and research demonstration using compatible nuclear measurements; not a validated clinical diagnostic service")
jsonlite::write_json(meta, out("handoff/model_specification.json"), pretty = TRUE, auto_unbox = TRUE)
save_table(data.frame(file = c("selected_model.rds", "compact_model.rds", "predict_api.R"),
    md5 = unname(tools::md5sum(out("handoff", c("selected_model.rds", "compact_model.rds",
        "predict_api.R"))))), "handoff_checksums")

# 06.08  Export portable ridge parameters ----

for (nm in c("primary", "compact")) {
    b <- if (nm == "primary")
        selected_model
    else compact_model
    if (b$family == "RidgeLogistic")
        jsonlite::write_json(list(features = b$features, coefficients = unname(b$coefficients),
            center = unname(b$center), scale = unname(b$scale), lambda = b$parameters$lambda,
            threshold = b$threshold), out("models", paste0(nm, "_parameters.json")), auto_unbox = TRUE,
            pretty = TRUE, digits = 16)
}

# 06.09  Print the number of successful handoff checks ----

cat("HANDOFF CHECKS COMPLETE:", sum(check_table$passed), "checks passed.\n")
