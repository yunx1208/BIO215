# 02. Model training and selection ----
# Compare model families and input counts using training-only cross-validation.

# 02.01  Prepare training predictors and candidate input counts ----

x <- train[, features]
y <- train$y
sizes <- c(3L, 5L, 8L, 10L, 30L)

# 02.02  Build the 20-configuration comparison grid ----

grid <- rbind(do.call(rbind, lapply(c(0.1, 1, 10), function(a) data.frame(family = "RidgeLogistic",
    k = sizes, lambda = a))), data.frame(family = "RandomForest", k = sizes, lambda = NA_real_))
grid$config_id <- seq_len(nrow(grid))
grid$config_name <- ifelse(grid$family == "RandomForest", paste0("RF_", grid$k), paste0("Ridge_",
    grid$k, "_lambda", grid$lambda))

# 02.03  Initialise CV result containers ----

scores <- list()
predictions <- list()
selected_features <- list()
z <- 0L

# 02.04  Run three repeats of five-fold CV ----

for (rep_id in 1:3) {

    # 02.04.01  Generate identical stratified folds for all candidates ----

    fold <- stratified_folds(y, 5, 215300 + rep_id)
    for (fold_id in 1:5) {

        # 02.04.02  Separate this fold into fitting and validation rows ----

        a <- which(fold != fold_id)
        v <- which(fold == fold_id)

        # 02.04.03  Rank and filter features inside the fitting fold ----

        ranking <- rank_features(x[a, ], y[a])
        if (length(ranking$eligible) < 10L)
            stop("Correlation filter left fewer than 10 features.")
        for (g in seq_len(nrow(grid))) {

            # 02.04.04  Fit each configuration on its chosen inputs ----

            cfg <- grid[g, ]
            f <- if (cfg$k == 30L)
                features
            else head(ranking$eligible, cfg$k)
            fit <- fit_bundle(x[a, f, drop = FALSE], y[a], cfg$family, cfg$lambda, seed = 215000 +
                rep_id * 100 + fold_id * 10 + cfg$k)

            # 02.04.05  Predict the held-out fold and compute metrics ----

            p <- predict_score(fit, x[v, f, drop = FALSE])
            m <- metric_values(y[v], p)
            z <- z + 1L

            # 02.04.06  Retain metrics, OOF scores and selected features ----

            scores[[z]] <- data.frame(config_id = g, repeat_id = rep_id, fold_id = fold_id,
                AUROC = m["AUROC"], AUPRC_AP = m["AUPRC_AP"], Brier = m["Brier"])
            predictions[[z]] <- data.frame(config_id = g, repeat_id = rep_id, fold_id = fold_id,
                train_row = v, y = y[v], score = p)
            selected_features[[z]] <- data.frame(config_id = g, repeat_id = rep_id, fold_id = fold_id,
                feature = f)
        }
        cat("Completed repeat", rep_id, "fold", fold_id, "of 15 resamples.\n")
    }
}

# 02.05  Aggregate all 15 resamples per configuration ----

cv <- do.call(rbind, scores)
oof <- do.call(rbind, predictions)
fold_features <- do.call(rbind, selected_features)
summary <- do.call(rbind, lapply(seq_len(nrow(grid)), function(g) {
    z <- cv[cv$config_id == g, ]
    data.frame(config_id = g, mean_AUROC = mean(z$AUROC), sd_AUROC = stats::sd(z$AUROC),
        se_AUROC = stats::sd(z$AUROC)/sqrt(nrow(z)), mean_AUPRC_AP = mean(z$AUPRC_AP), mean_Brier = mean(z$Brier))
}))
summary <- merge(grid, summary, by = "config_id", sort = FALSE)

# 02.06  Identify the highest mean training-CV AUROC ----

best <- summary[order(-summary$mean_AUROC, summary$k, summary$config_id), ][1, ]

# 02.07  Apply the predeclared one-SE primary selection rule ----

# Within one SE of the best mean AUROC, prefer fewer inputs.
# CV folds overlap; this SE is a selection heuristic, not a population confidence interval.
cutoff <- best$mean_AUROC - best$se_AUROC
eligible <- summary[summary$mean_AUROC >= cutoff, ]
chosen <- eligible[order(eligible$k, -eligible$mean_AUROC, eligible$mean_Brier, eligible$config_id),
    ][1, ]
full <- summary[summary$k == 30L, ]
full <- full[order(-full$mean_AUROC, full$mean_Brier, full$config_id), ][1, ]

# 02.08  Select a separate candidate with at most ten inputs ----

# Select the best training-CV candidate among models with at most ten inputs.
# Keep the primary selection fixed before inspecting test performance.
compact <- summary[summary$k <= 10L, ]
compact <- compact[order(-compact$mean_AUROC, compact$k, compact$config_id), ][1, ]

# 02.09  Refit selected configurations on all training rows ----

final_ranking <- rank_features(x, y)
fit_config <- function(cfg) {
    f <- if (cfg$k == 30L)
        features
    else head(final_ranking$eligible, cfg$k)
    fit_bundle(x[, f, drop = FALSE], y, cfg$family, cfg$lambda, seed = 215999 + cfg$k)
}

selected_model <- fit_config(chosen)
full_model <- fit_config(full)
compact_model <- fit_config(compact)

# 02.10  Average OOF scores across repeats ----

average_oof <- function(g) {
    z <- oof[oof$config_id == g, ]
    z <- stats::aggregate(score ~ train_row + y, z, mean)
    z[order(z$train_row), ]
}

selected_oof <- average_oof(chosen$config_id)
full_oof <- average_oof(full$config_id)
compact_oof <- average_oof(compact$config_id)

# 02.11  Freeze thresholds using training OOF sensitivity ----

selected_model$threshold <- choose_threshold(selected_oof$y, selected_oof$score, target = 0.95)
full_model$threshold <- choose_threshold(full_oof$y, full_oof$score, target = 0.95)
compact_model$threshold <- choose_threshold(compact_oof$y, compact_oof$score, target = 0.95)

# 02.12  Attach selection rules and compact-candidate status ----

selected_model$selection <- list(config_id = chosen$config_id, config_name = chosen$config_name,
    rule = "smallest k within one SE of best mean AUROC; within k highest AUROC", best_cv_mean = best$mean_AUROC,
    cutoff = cutoff, selected_cv_mean = chosen$mean_AUROC, correlation_cutoff = 0.95, target_oof_sensitivity = 0.95)
full_model$selection <- list(config_id = full$config_id, config_name = full$config_name)
compact_model$selection <- list(config_id = compact$config_id, config_name = compact$config_name,
    rule = "highest training-only repeated-CV AUROC among candidates with at most 10 inputs",
    mean_cv_AUROC = compact$mean_AUROC, primary_oneSE_cutoff = cutoff, meets_primary_oneSE_rule = compact$mean_AUROC >=
        cutoff, status = "secondary usability candidate; not selected by test-set performance")

# 02.13  Save frozen models and detailed training results ----

saveRDS(selected_model, out("models/selected_model.rds"))
saveRDS(full_model, out("models/full_model.rds"))
saveRDS(compact_model, out("models/compact_model.rds"))
saveRDS(list(grid = grid, summary = summary, cv = cv, oof = oof, selected_oof = selected_oof,
    full_oof = full_oof, compact_oof = compact_oof, chosen = chosen, full = full, compact = compact,
    best = best, cutoff = cutoff, selected_features = fold_features), out("data/training_results.rds"))

# 02.14  Export comparison, features and stability tables ----

save_table(summary[order(summary$k, -summary$mean_AUROC), ], "cv_comparison")
save_table(cv, "cv_resamples")
save_table(oof, "oof_predictions")
save_table(final_ranking$table, "training_feature_ranking")
save_table(data.frame(feature = selected_model$features, input_order = seq_along(selected_model$features)),
    "selected_features")
save_table(data.frame(feature = compact_model$features, input_order = seq_along(compact_model$features)),
    "compact_features")
freq <- as.data.frame(table(fold_features$feature[fold_features$config_id == chosen$config_id]))
names(freq) <- c("feature", "resamples_selected")
freq$fraction_of_15 <- freq$resamples_selected/15
save_table(freq[order(-freq$resamples_selected), ], "selection_stability")
save_table(data.frame(model = c("Primary", "Compact"), config_name = c(chosen$config_name,
    compact$config_name), features = c(length(selected_model$features), length(compact_model$features)),
    threshold = c(selected_model$threshold, compact_model$threshold), oof_sensitivity = c(mean(selected_oof$score[selected_oof$y ==
        1] >= selected_model$threshold), mean(compact_oof$score[compact_oof$y == 1] >= compact_model$threshold))),
    "frozen_models")

# 02.15  Print the frozen model decisions ----

print(chosen)
print(full)
cat("MODEL FROZEN:", chosen$config_name, "with", length(selected_model$features), "features.\n")
cat("Features:", paste(selected_model$features, collapse = ", "), "\nThreshold:", selected_model$threshold,
    "\n")
cat("COMPACT CANDIDATE:", compact$config_name, "; meets primary one-SE rule:", compact_model$selection$meets_primary_oneSE_rule,
    "\n")
