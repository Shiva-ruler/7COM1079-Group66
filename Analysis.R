# Group 66 | Apple quality | Stage 1: data preparation and summary
# Run from the project root with: Rscript Analysis_stage1.R

# 1. Import the CSV and check that the expected columns are present.
dataset_path <- file.path("data", "apple_quality.csv")
expected_columns <- c(
  "A_id", "Size", "Weight", "Sweetness", "Crunchiness", "Juiciness",
  "Ripeness", "Acidity", "Quality"
)

raw_apples <- read.csv(
  dataset_path, colClasses = "character", na.strings = "", strip.white = TRUE
)
if (!identical(names(raw_apples), expected_columns)) {
  stop("The CSV columns do not match the expected apple-quality dataset.")
}

# 2. Remove the creator-credit row and validate the apple records.
credit_columns <- setdiff(expected_columns, "Acidity")
credit_row <- grepl("^Created_by_", raw_apples$Acidity) &
  rowSums(!is.na(raw_apples[credit_columns])) == 0L
apples <- raw_apples[!credit_row, ]

numeric_columns <- setdiff(expected_columns, "Quality")
apples[numeric_columns] <- lapply(apples[numeric_columns], function(column) {
  suppressWarnings(as.numeric(column))
})
if (!all(vapply(apples[numeric_columns], function(column) {
  all(is.finite(column))
}, logical(1)))) {
  stop("An apple record has a missing or invalid numeric value.")
}
if (anyDuplicated(apples$A_id)) {
  stop("Apple IDs must be unique.")
}

quality_levels <- c("good", "bad")
if (!all(apples$Quality %in% quality_levels)) {
  stop("Each apple must have a quality label of 'good' or 'bad'.")
}
apples$Quality <- factor(apples$Quality, levels = quality_levels)
juiciness_by_quality <- split(apples$Juiciness, apples$Quality)
group_counts <- lengths(juiciness_by_quality)
if (any(group_counts < 2L)) {
  stop("At least two apples are required in each quality group.")
}

# 3. Summarise juiciness by quality group.
group_summary <- data.frame(
  Quality = quality_levels,
  Count = unname(group_counts),
  Mean = unname(vapply(juiciness_by_quality, mean, numeric(1))),
  SD = unname(vapply(juiciness_by_quality, sd, numeric(1))),
  Median = unname(vapply(juiciness_by_quality, median, numeric(1))),
  IQR = unname(vapply(juiciness_by_quality, IQR, numeric(1)))
)

cat("Rows read:", nrow(raw_apples), "\n")
cat("Creator-credit rows removed:", sum(credit_row), "\n")
cat("Apple records analysed:", nrow(apples), "\n\n")
cat("Juiciness by quality group\n")
print(group_summary, row.names = FALSE, digits = 5)
