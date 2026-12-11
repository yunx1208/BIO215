# 01. Data audit and preparation ----
# Check the source data and create a fixed class-stratified train/test split.

# 01.01  Read the untouched source CSV ----

raw <- utils::read.csv(out("archive/data.csv"), check.names = FALSE)

# 01.02  Remove empty export columns and normalise names ----

empty_columns <- names(raw)[vapply(raw, function(z) all(is.na(z)), logical(1))]
raw_kept <- raw[, setdiff(names(raw), empty_columns), drop = FALSE]
names(raw_kept) <- normalise_feature_names(names(raw_kept))

# 01.03  Define predictors and verify data integrity ----

features <- setdiff(names(raw_kept), c("id", "diagnosis"))
stopifnot(nrow(raw_kept) == 569L, length(features) == 30L, all(raw_kept$diagnosis %in% c("B",
    "M")), !anyNA(raw_kept), !anyDuplicated(raw_kept$id), !anyDuplicated(raw_kept[, features]),
    all(vapply(raw_kept[, features], is.numeric, logical(1))))

# 01.04  Create the binary outcome: M=1, B=0 ----

d <- raw_kept
d$y <- as.integer(d$diagnosis == "M")

# 01.05  Create the fixed class-stratified split ----

set.seed(2152026)
test_ids <- sort(unlist(lapply(split(seq_len(nrow(d)), d$diagnosis), function(i) sample(i,
    floor(length(i) * 0.2)))))
train_ids <- setdiff(seq_len(nrow(d)), test_ids)

# 01.06  Record row identities and split membership ----

split_map <- data.frame(source_row = seq_len(nrow(d)), id = d$id, diagnosis = d$diagnosis,
    split = ifelse(seq_len(nrow(d)) %in% test_ids, "test", "train"))
train <- d[train_ids, ]
test <- d[test_ids, ]

# 01.07  Save reproducible data and split files ----

saveRDS(list(train = train, test = test, features = features, split = split_map), out("data/analysis_data.rds"))
utils::write.csv(raw_kept, out("data/database.csv"), row.names = FALSE)
utils::write.csv(split_map, out("data/split_manifest.csv"), row.names = FALSE)

# 01.08  Summarise data quality and class counts ----

audit <- data.frame(item = c("samples", "measurement_features", "benign", "malignant", "missing_measurements",
    "duplicate_ids", "duplicate_profiles", "removed_empty_columns"), value = c(nrow(d), length(features),
    sum(d$y == 0), sum(d$y == 1), sum(is.na(d[, features])), sum(duplicated(d$id)), sum(duplicated(d[,
        features])), length(empty_columns)))
save_table(audit, "data_audit")

# 01.09  Summarise training and test subsets ----

split_summary <- do.call(rbind, lapply(c("train", "test"), function(s) {
    z <- split_map[split_map$split == s, ]
    data.frame(split = s, n = nrow(z), benign = sum(z$diagnosis == "B"), malignant = sum(z$diagnosis ==
        "M"), malignant_fraction = mean(z$diagnosis == "M"))
}))
save_table(split_summary, "split_summary")

# 01.10  Record source checksum and measurement ranges ----

utils::write.csv(data.frame(input_file = "archive/data.csv", md5 = unname(tools::md5sum(out("archive/data.csv"))),
    removed_column = paste(empty_columns, collapse = ";")), out("data/source_manifest.csv"),
    row.names = FALSE)
save_table(data.frame(feature = features, min = vapply(d[, features], min, numeric(1)), median = vapply(d[,
    features], stats::median, numeric(1)), max = vapply(d[, features], max, numeric(1))),
    "measurement_ranges")

# 01.11  Print the audit summary ----

print(audit)
print(split_summary)
cat("AUDIT COMPLETE: ID and diagnosis are excluded from predictor columns.\n")
