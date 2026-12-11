# 03. Held-out evaluation ----
# Evaluate the frozen models and quantify uncertainty on the test set.

# 03.01  Prepare the two frozen models ----

models <- list(Primary = selected_model, Compact = compact_model)
test_predictions <- list()
test_metrics <- list()
confidence <- list()

# 03.02  Evaluate fixed thresholds and the 0.5 reference ----

for (nm in names(models)) {
    b <- models[[nm]]
    p <- predict_score(b, test[, b$features, drop = FALSE])
    test_predictions[[nm]] <- data.frame(id = test$id, y = test$y, diagnosis = test$diagnosis,
        model = nm, score = p, threshold = b$threshold, predicted_class = ifelse(p >= b$threshold,
            "M", "B"))
    for (point in c("OOF_sensitivity95", "default_0.5")) {
        threshold <- if (point == "default_0.5")
            0.5
        else b$threshold
        m <- metric_values(test$y, p, threshold)
        test_metrics[[paste(nm, point)]] <- data.frame(model = nm, operating_point = point,
            n = nrow(test), positive = sum(test$y), n_features = length(b$features), threshold = threshold,
            as.list(m), check.names = FALSE)
    }
}

# 03.03  Combine and save test predictions and metrics ----

test_predictions <- do.call(rbind, test_predictions)
test_metrics <- do.call(rbind, test_metrics)
save_table(test_predictions, "test_predictions")
save_table(test_metrics, "test_metrics")

# 03.04  Paired class-stratified bootstrap: 2000 resamples ----

# Evaluate both frozen models on the same class-stratified bootstrap sample.
# These intervals condition on the fitted models and exclude retraining uncertainty.
set.seed(215440)
p1 <- test_predictions$score[test_predictions$model == "Primary"]
p2 <- test_predictions$score[test_predictions$model == "Compact"]
boot <- replicate(2000, {
    ids <- unlist(lapply(split(seq_len(nrow(test)), test$y), function(i) sample(i, length(i),
        replace = TRUE)))
    a <- metric_values(test$y[ids], p1[ids], selected_model$threshold)
    b <- metric_values(test$y[ids], p2[ids], compact_model$threshold)
    c(setNames(a[c("AUROC", "AUPRC_AP", "Brier")], paste0("Primary_", c("AUROC", "AUPRC_AP",
        "Brier"))), setNames(b[c("AUROC", "AUPRC_AP", "Brier")], paste0("Compact_", c("AUROC",
        "AUPRC_AP", "Brier"))), difference_AUROC = unname(b["AUROC"] - a["AUROC"]), difference_AUPRC_AP = unname(b["AUPRC_AP"] -
        a["AUPRC_AP"]), difference_Sensitivity = unname(b["Sensitivity"] - a["Sensitivity"]))
})

# 03.05  Summarise bootstrap 95% intervals ----

intervals <- data.frame(metric = rownames(boot), low = apply(boot, 1, stats::quantile, probs = 0.025,
    na.rm = TRUE), high = apply(boot, 1, stats::quantile, probs = 0.975, na.rm = TRUE), method = "2000 paired class-stratified bootstrap resamples",
    row.names = NULL)
save_table(intervals, "test_bootstrap_intervals")

# 03.06  Compute Wilson intervals for classification rates ----

chosen_test <- test_metrics[test_metrics$model == "Primary" & test_metrics$operating_point ==
    "OOF_sensitivity95", ]
rates <- do.call(rbind, lapply(c("Primary", "Compact"), function(nm) {
    m <- test_metrics[test_metrics$model == nm & test_metrics$operating_point == "OOF_sensitivity95",
        ]
    data.frame(model = nm, metric = c("Sensitivity", "Specificity", "Accuracy", "Precision"),
        success = c(m$TP, m$TN, m$TP + m$TN, m$TP), n = c(m$TP + m$FN, m$TN + m$FP, nrow(test),
            m$TP + m$FP))
}))
ci <- t(vapply(seq_len(nrow(rates)), function(i) wilson(rates$success[i], rates$n[i]), numeric(2)))
save_table(cbind(rates, estimate = rates$success/rates$n, ci), "test_rate_intervals")

# 03.07  Describe score reliability in five ordered groups ----

# Group ordered scores into five bins and summarise the observed malignant fraction.
bins <- cut(rank(p1, ties.method = "first"), breaks = seq(0, nrow(test), length.out = 6),
    include.lowest = TRUE)
calibration <- do.call(rbind, lapply(split(seq_along(p1), bins), function(i) {
    ci <- wilson(sum(test$y[i]), length(i))
    data.frame(n = length(i), mean_score = mean(p1[i]), observed_fraction = mean(test$y[i]),
        low = ci[1], high = ci[2])
}))
save_table(calibration, "calibration_bins")

# 03.08  Save the evaluation bundle and print results ----

saveRDS(list(predictions = test_predictions, metrics = test_metrics, intervals = intervals),
    out("data/evaluation_results.rds"))
print(test_metrics)
cat("TEST EVALUATION COMPLETE; configuration and thresholds remain frozen.\n")
