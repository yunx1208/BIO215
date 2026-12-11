predict_breast_mass <- function(newdata, model = c("primary", "compact")) {
  model <- match.arg(model)
  
  filename <- switch(
    model,
    primary = "selected_model.rds",
    compact = "compact_model.rds"
  )
  
  path <- system.file(
    "extdata", filename,
    package = "breastmasspractice",
    mustWork = TRUE
  )
  
  bundle <- readRDS(path)
  predict_class(bundle, newdata)
}