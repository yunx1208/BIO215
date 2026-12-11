# 05. Analysis figures ----
# Plot model selection, test performance and feature contributions.

# 05.01  Set a consistent theme, colours and export helper ----

library(ggplot2)
library(patchwork)
theme_set(theme_minimal(base_size = 12) + theme(panel.grid.minor = element_blank(), plot.title = element_text(face = "bold",
    size = 12), plot.subtitle = element_text(size = 9), legend.position = "bottom", plot.margin = margin(8,
    12, 8, 8)))
cols <- c(Primary = "#205781", Compact = "#C27137")
save_fig <- function(p, name, width = 8, height = 4) {
    ggsave(out("results/figures", paste0(name, ".png")), p, width = width, height = height,
        dpi = 220, bg = "white")
    ggsave(out("results/figures", paste0(name, ".pdf")), p, width = width, height = height,
        device = grDevices::cairo_pdf)
}

# 05.02  Figure 1: methodological workflow ----

workflow <- data.frame(x = c(0, 1, 2, 3, 4), label = c("569 samples\n30 features", "Fixed split\nTrain 456\nTest 113",
    "Train only\n3 x 5-fold CV\nFeature selection", "Freeze models\nand thresholds", "Held-out test\nROC / PR / errors\nImportance / SHAP"))
p <- ggplot(workflow, aes(x, 0)) + geom_segment(data = data.frame(x = 0:3 + 0.43, xe = 1:4 -
    0.43), aes(x = x, xend = xe, y = 0, yend = 0), inherit.aes = FALSE, arrow = grid::arrow(length = grid::unit(0.08,
    "inches")), colour = "#205781") + geom_rect(aes(xmin = x - 0.43, xmax = x + 0.43, ymin = -0.25,
    ymax = 0.25), fill = "#EDF3F7", colour = "#A0B6C8", linewidth = 0.35) + geom_text(aes(label = label),
    colour = "#163C58", size = 3.6, lineheight = 1.1) + coord_cartesian(xlim = c(-0.5, 4.5),
    ylim = c(-0.4, 0.4), clip = "off") + theme_void() + labs(title = "Figure 1. Analysis workflow",
    subtitle = "No test-set information is used to select features, models or thresholds.")
save_fig(p, "fig01_workflow", 8, 2)

# 05.03  Figure 2: input-count and CV performance trade-off ----

cv_summary <- readRDS(out("data/training_results.rds"))$summary
p <- ggplot(cv_summary, aes(k, mean_AUROC, colour = family, group = interaction(family, lambda,
    drop = TRUE))) + geom_hline(yintercept = selected_model$selection$cutoff, linetype = 2,
    colour = "grey55") + geom_line(data = subset(cv_summary, family == "RidgeLogistic"),
    aes(linetype = factor(lambda)), linewidth = 0.6) + geom_line(data = subset(cv_summary,
    family == "RandomForest"), aes(group = 1), linewidth = 0.7) + geom_errorbar(aes(ymin = mean_AUROC -
    se_AUROC, ymax = mean_AUROC + se_AUROC), width = 0.3, alpha = 0.65) + geom_point(size = 1.7) +
    scale_x_continuous(breaks = c(3, 5, 8, 10, 30)) + scale_colour_manual(values = c(RidgeLogistic = "#205781",
    RandomForest = "#C27137")) + labs(title = "Figure 2. Training-only model comparison",
    x = "Number of input measurements", y = "Mean cross-validation AUROC", colour = "Model",
    linetype = "Ridge lambda", subtitle = "Bars: resample SE (selection heuristic). Dashed: best mean minus one SE; folds are dependent.")
save_fig(p, "fig02_cv_tradeoff", 8.4, 4.3)

# 05.04  Figure 3: test ROC and precision-recall curves ----

curves <- do.call(rbind, lapply(c("Primary", "Compact"), function(nm) {
    z <- test_predictions[test_predictions$model == nm, ]
    cbind(model = nm, curve_data(z$y, z$score))
}))
a <- ggplot(curves, aes(FPR, TPR, colour = model)) + geom_path(linewidth = 0.8) + geom_abline(linetype = 2,
    colour = "grey65") + scale_colour_manual(values = cols) + coord_equal() + labs(title = "ROC curve",
    x = "False positive rate", y = "Sensitivity", colour = "Model")
c <- ggplot(curves, aes(recall, precision, colour = model)) + geom_step(direction = "vh",
    linewidth = 0.8) + geom_hline(yintercept = mean(test$y), linetype = 2, colour = "grey60") +
    scale_colour_manual(values = cols) + coord_cartesian(xlim = c(0, 1), ylim = c(0, 1)) +
    labs(title = "Precision-recall curve", x = "Recall", y = "Precision", colour = "Model")
save_fig((a + c) + plot_annotation(title = "Figure 3. Held-out discrimination (113 samples)",
    subtitle = "PR area is computed as average precision, grouping tied scores. Dashed PR line: test prevalence."),
    "fig03_roc_pr", 9, 4.2)

# 05.05  Figure 4: confusion matrix and score reliability ----

cm <- data.frame(actual = rep(c("Malignant", "Benign"), each = 2), predicted = rep(c("Malignant",
    "Benign"), 2), n = as.numeric(chosen_test[, c("TP", "FN", "FP", "TN")]))
a <- ggplot(cm, aes(predicted, actual, fill = n)) + geom_tile(colour = "white", linewidth = 1) +
    geom_text(aes(label = n), size = 6, colour = "#142B3C") + scale_fill_gradient(low = "#EFF4F7",
    high = "#6EA6CB") + guides(fill = "none") + labs(title = "Primary-model confusion matrix",
    subtitle = "Threshold fixed from training OOF predictions", x = "Predicted class", y = "Actual class")
cal <- utils::read.csv(out("results/tables/calibration_bins.csv"))
c <- ggplot(cal, aes(mean_score, observed_fraction)) + geom_abline(linetype = 2, colour = "grey60") +
    geom_errorbar(aes(ymin = low, ymax = high), width = 0.03, colour = "#205781") + geom_point(aes(size = n),
    colour = "#205781") + coord_cartesian(xlim = c(0, 1), ylim = c(0, 1)) + guides(size = "none") +
    labs(title = "Score reliability (five ordered groups)", subtitle = "Intervals: Wilson 95%; small groups give broad uncertainty",
        x = "Mean model score", y = "Observed malignant fraction")
save_fig((a + c) + plot_annotation(title = "Figure 4. Threshold-dependent errors and score reliability"),
    "fig04_errors_calibration", 9, 4)

# 05.06  Figure 5: primary permutation importance ----

imp <- utils::read.csv(out("results/tables/permutation_importance.csv"))
imp <- head(imp[order(-imp$mean_AUROC_drop), ], 12)
p <- ggplot(imp, aes(reorder(feature, mean_AUROC_drop), mean_AUROC_drop)) + geom_col(fill = "#205781") +
    geom_errorbar(aes(ymin = mean_AUROC_drop - sd_AUROC_drop, ymax = mean_AUROC_drop + sd_AUROC_drop),
        width = 0.25) + coord_flip() + labs(title = "Figure 5. Primary-model permutation importance",
    x = NULL, y = "Mean test AUROC decrease after shuffling", subtitle = "Top 12; bars show +/- one permutation SD (30 shuffles), not population confidence intervals.")
save_fig(p, "fig05_permutation", 8.4, 4.5)

# 05.07  Figure 6: primary SHAP magnitude and direction ----

sh <- readRDS(out("data/interpretation.rds"))
top <- head(shap_summary$feature, 10)
long <- do.call(rbind, lapply(top, function(nm) {
    values <- sh$features[[nm]]
    r <- range(values)
    data.frame(feature = nm, SHAP = sh$values[, nm], scaled_value = (values - r[1])/max(diff(r),
        1e-10))
}))
long$feature <- factor(long$feature, levels = rev(top))
a <- ggplot(head(shap_summary, 10), aes(reorder(feature, mean_abs_SHAP), mean_abs_SHAP)) +
    geom_col(fill = "#205781") + coord_flip() + labs(title = "Global contribution magnitude",
    x = NULL, y = "Mean absolute SHAP value")
set.seed(215660)
c <- ggplot(long, aes(SHAP, feature, colour = scaled_value)) + geom_vline(xintercept = 0,
    colour = "grey65") + geom_point(position = position_jitter(height = 0.16, width = 0),
    size = 1.2, alpha = 0.7) + scale_colour_gradient(low = "#276FBF", high = "#BE3A4B", name = "Feature value\n(low to high)") +
    labs(title = "Direction across test samples", x = "SHAP contribution to model score",
        y = NULL)
save_fig((a + c) + plot_annotation(title = "Figure 6. Primary-model SHAP summary (top 10 of 30 features)",
    subtitle = "All 113 test samples; 128 Monte Carlo simulations; 100 training background samples. Contributions are not causal effects."),
    "fig06_shap", 9.5, 5.2)

# 05.08  Figure 7: signed contributions for the error case ----

local <- utils::read.csv(out("results/tables/local_case_explanation.csv"))
local <- head(local, 12)
local$direction <- ifelse(local$SHAP >= 0, "Increase score", "Decrease score")
p <- ggplot(local, aes(reorder(feature, SHAP), SHAP, fill = direction)) + geom_col() + coord_flip() +
    scale_fill_manual(values = c(`Increase score` = "#BE3A4B", `Decrease score` = "#276FBF")) +
    labs(title = "Figure 7. Local explanation of the largest test-score error", x = NULL,
        y = "SHAP contribution", fill = NULL, subtitle = paste0("Sample ", local_case$id,
            ": actual ", local_case$actual, ", predicted ", local_case$predicted_class, "; score ",
            sprintf("%.3f", local_case$score), "; threshold ", sprintf("%.3f", local_case$threshold),
            ". Top 12 contributions shown."))
save_fig(p, "fig07_local_case", 8.4, 4.7)

# 05.09  Figure 8: compact-candidate SHAP importance ----

ic <- utils::read.csv(out("results/tables/compact_shap_importance.csv"))
p <- ggplot(ic, aes(reorder(feature, mean_abs_SHAP), mean_abs_SHAP)) + geom_col(fill = "#C27137") +
    coord_flip() + labs(title = "Figure 8. Compact-candidate SHAP importance", x = NULL,
    y = "Mean absolute SHAP value", subtitle = "A separate ten-input candidate; explanations belong to this model only.")
save_fig(p, "fig08_compact_shap", 8.4, 4.5)

# 05.10  Report figure output completion ----

cat("FIGURES COMPLETE: eight figures saved as PNG and PDF.\n")
