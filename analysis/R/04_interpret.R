# 04. Model interpretation ----
# Estimate feature contributions for the frozen models and inspect a prediction error.

# 04.01  Prepare primary-model inputs and reference AUROC ----

b <- selected_model
xt <- test[, b$features, drop = FALSE]
yy <- test$y
base_auc <- roc_auc(yy, predict_score(b, xt))

# 04.02  Measure permutation importance: 30 shuffles per feature ----

set.seed(215551)
permutation <- do.call(rbind, lapply(b$features, function(nm) {
    drops <- replicate(30, {
        xp <- xt
        xp[[nm]] <- sample(xp[[nm]])
        base_auc - roc_auc(yy, predict_score(b, xp))
    })
    data.frame(feature = nm, mean_AUROC_drop = mean(drops), sd_AUROC_drop = stats::sd(drops),
        permutations = 30)
}))
save_table(permutation[order(-permutation$mean_AUROC_drop), ], "permutation_importance")

# 04.03  Explain all test rows with primary-model SHAP ----

set.seed(215552)
background <- train[sample(seq_len(nrow(train)), min(100L, nrow(train))), b$features, drop = FALSE]
wrapper <- function(object, newdata) predict_score(object, as.data.frame(newdata))
baseline <- mean(predict_score(b, background))
cat("Computing Monte Carlo SHAP for all", nrow(xt), "test samples; 128 simulations; 100 training background rows.\n")
set.seed(215553)
shap <- fastshap::explain(b, X = background, newdata = xt, pred_wrapper = wrapper, nsim = 128,
    adjust = TRUE, baseline = baseline)
shap <- as.matrix(shap)

# 04.04  Summarise and save primary SHAP contributions ----

shap_summary <- data.frame(feature = colnames(shap), mean_abs_SHAP = colMeans(abs(shap)))
shap_summary <- shap_summary[order(-shap_summary$mean_abs_SHAP), ]
save_table(shap_summary, "shap_importance")
save_table(cbind(data.frame(id = test$id, actual = test$diagnosis), as.data.frame(shap)),
    "shap_values")

# 04.05  Inspect the largest absolute test-score error ----

# Select the largest absolute test-score error for inspection; do not refit the model.
local_id <- which.max(abs(yy - p1))
local_explanation <- data.frame(feature = b$features, value = as.numeric(xt[local_id, ]),
    SHAP = as.numeric(shap[local_id, ]))
local_explanation <- local_explanation[order(-abs(local_explanation$SHAP)), ]
save_table(local_explanation, "local_case_explanation")
local_case <- data.frame(id = test$id[local_id], actual = test$diagnosis[local_id], score = p1[local_id],
    predicted_class = ifelse(p1[local_id] >= b$threshold, "M", "B"), threshold = b$threshold,
    baseline = baseline, shap_sum = sum(shap[local_id, ]), note = "Largest absolute probability-score error in held-out test set")
save_table(local_case, "local_case")

# 04.06  Check SHAP reconstruction and save interpretation ----

additivity_error <- max(abs(baseline + rowSums(shap) - p1))
save_table(data.frame(n_test_explained = nrow(xt), nsim = 128, n_training_background = nrow(background),
    baseline = baseline, max_additivity_error = additivity_error), "shap_checks")
saveRDS(list(values = shap, features = xt, baseline = baseline, local_id = local_id), out("data/interpretation.rds"))
print(shap_summary)
print(local_case)
cat("INTERPRETATION COMPLETE; maximum SHAP additivity error:", additivity_error, "\n")

# 04.07  Explain the compact model using its own background ----

# Explain the compact candidate using its own features and background sample.
bc <- compact_model
xc <- test[, bc$features, drop = FALSE]
set.seed(215554)
bgc <- train[sample(seq_len(nrow(train)), 100L), bc$features, drop = FALSE]
basec <- mean(predict_score(bc, bgc))
set.seed(215555)
shapc <- as.matrix(fastshap::explain(bc, X = bgc, newdata = xc, pred_wrapper = wrapper, nsim = 128,
    adjust = TRUE, baseline = basec))
sumc <- data.frame(feature = colnames(shapc), mean_abs_SHAP = colMeans(abs(shapc)))
save_table(sumc[order(-sumc$mean_abs_SHAP), ], "compact_shap_importance")
save_table(cbind(data.frame(id = test$id), as.data.frame(shapc)), "compact_shap_values")
saveRDS(list(values = shapc, features = xc, baseline = basec), out("data/compact_interpretation.rds"))
saveRDS(list(primary = background, compact = bgc), out("models/shap_background.rds"))

# 04.08  Check compact-model SHAP reconstruction ----

stopifnot(max(abs(basec + rowSums(shapc) - p2)) < 1e-05)
cat("COMPACT INTERPRETATION COMPLETE.\n")
