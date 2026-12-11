# F. Modelling and evaluation functions ----
# Shared functions for metrics, feature selection, fitting and threshold selection.

# F.01  roc_auc(): rank-based ROC area ----

roc_auc <- function(y, p) {
    n1 <- sum(y == 1)
    n0 <- sum(y == 0)
    if (!n1 || !n0)
        return(NA_real_)
    (sum(rank(p, ties.method = "average")[y == 1]) - n1 * (n1 + 1)/2)/(n1 * n0)
}

# F.02  curve_data(): combine tied scores into ROC/PR coordinates ----

curve_data <- function(y, p) {
    o <- order(p, decreasing = TRUE)
    yy <- y[o]
    pp <- p[o]
    end <- c(which(diff(pp) != 0), length(pp))
    tp <- cumsum(yy)[end]
    fp <- end - tp
    data.frame(threshold = c(Inf, pp[end]), TPR = c(0, tp/sum(y)), FPR = c(0, fp/sum(y ==
        0)), recall = c(0, tp/sum(y)), precision = c(1, tp/(tp + fp)))
}

# F.03  pr_auc(): stepwise average precision ----

# Compute average precision by stepwise integration, grouping tied scores.
pr_auc <- function(y, p) {
    c <- curve_data(y, p)
    sum(diff(c$recall) * c$precision[-1])
}

# F.04  metric_values(): classification metrics and confusion counts ----

metric_values <- function(y, p, threshold = 0.5) {
    z <- p >= threshold
    tp <- sum(z & y == 1)
    fn <- sum(!z & y == 1)
    tn <- sum(!z & y == 0)
    fp <- sum(z & y == 0)
    precision <- if (tp + fp)
        tp/(tp + fp)
    else NA_real_
    sens <- tp/(tp + fn)
    spec <- tn/(tn + fp)
    c(AUROC = roc_auc(y, p), AUPRC_AP = pr_auc(y, p), Accuracy = mean(z == y), Sensitivity = sens,
        Specificity = spec, Precision = precision, F1 = if (2 * tp + fp + fn) 2 * tp/(2 *
            tp + fp + fn) else 0, Balanced_accuracy = mean(c(sens, spec)), Brier = mean((p -
            y)^2), TP = tp, FN = fn, TN = tn, FP = fp)
}

# F.05  wilson(): 95% intervals for a classification rate ----

wilson <- function(success, n) {
    z <- stats::qnorm(0.975)
    phat <- success/n
    center <- (phat + z^2/(2 * n))/(1 + z^2/n)
    half <- z * sqrt(phat * (1 - phat)/n + z^2/(4 * n^2))/(1 + z^2/n)
    c(low = center - half, high = center + half)
}

# F.06  stratified_folds(): reproducible class-balanced CV folds ----

stratified_folds <- function(y, k, seed) {
    set.seed(seed)
    f <- integer(length(y))
    for (v in sort(unique(y))) {
        ids <- which(y == v)
        f[ids] <- sample(rep(seq_len(k), length.out = length(ids)))
    }
    f
}

# F.07  rank_features(): training-only ranking and correlation filter ----

# Recompute feature ranks within each fitting fold and filter highly correlated inputs.
# x contains numeric measurement columns only.
rank_features <- function(x, y, correlation_cutoff = 0.95) {
    auc <- vapply(x, function(z) roc_auc(y, z), numeric(1))
    score <- pmax(auc, 1 - auc)
    ordered <- names(sort(score, decreasing = TRUE))
    cor_m <- abs(stats::cor(x, method = "spearman"))
    kept <- character()
    for (nm in ordered) {
        if (!length(kept) || all(cor_m[nm, kept] < correlation_cutoff))
            kept <- c(kept, nm)
    }
    list(eligible = kept, table = data.frame(feature = ordered, univariate_AUROC = auc[ordered],
        discrimination = score[ordered], kept_after_correlation_filter = ordered %in% kept,
        row.names = NULL))
}

# F.08  fit_bundle(): fit ridge or random forest with preprocessing ----

# Estimate scaling from the fitting data and save it with the model coefficients.
fit_bundle <- function(x, y, family, lambda = 1, seed = 1, threshold = 0.5) {
    ranges <- data.frame(feature = names(x), minimum = vapply(x, min, numeric(1)), maximum = vapply(x,
        max, numeric(1)))
    b <- list(version = "breastmass-1.0", family = family, features = names(x), threshold = threshold,
        training_ranges = ranges, positive_class = "M")
    if (family == "RandomForest") {
        set.seed(seed)
        b$fit <- randomForest::randomForest(x = x, y = factor(ifelse(y == 1, "M", "B"), levels = c("B",
            "M")), ntree = 500, mtry = max(1, floor(sqrt(ncol(x)))), nodesize = 3, importance = FALSE)
        b$parameters <- list(ntree = 500, mtry = max(1, floor(sqrt(ncol(x)))), nodesize = 3)
    }
    else {
        b$center <- vapply(x, mean, numeric(1))
        b$scale <- vapply(x, stats::sd, numeric(1))
        b$scale[b$scale == 0] <- 1
        z <- cbind(1, sweep(sweep(as.matrix(x), 2, b$center, "-"), 2, b$scale, "/"))
        objective <- function(beta) {
            eta <- as.vector(z %*% beta)
            sum(pmax(eta, 0) + log1p(exp(-abs(eta))) - y * eta) + lambda * sum(beta[-1]^2)/2
        }
        gradient <- function(beta) {
            as.vector(crossprod(z, stats::plogis(z %*% beta) - y)) + c(0, lambda * beta[-1])
        }
        opt <- stats::optim(rep(0, ncol(z)), objective, gradient, method = "BFGS", control = list(maxit = 1000,
            reltol = 1e-10))
        if (opt$convergence != 0)
            stop("Ridge logistic optimisation did not converge.")
        b$coefficients <- opt$par
        b$parameters <- list(lambda = lambda, convergence = opt$convergence)
    }
    b
}

# F.09  choose_threshold(): highest threshold meeting sensitivity target ----

choose_threshold <- function(y, p, target = 0.95) {
    candidates <- sort(unique(c(0, p)), decreasing = TRUE)
    recall <- vapply(candidates, function(t) mean(p[y == 1] >= t), numeric(1))
    candidates[which(recall >= target)[1]]
}
