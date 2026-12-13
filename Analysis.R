# Group 66 | Apple quality | Complete analysis
# Run from the project root with: Rscript Analysis.R

# 1. Import the CSV and check that the expected columns are present.
dataset_path <- file.path("data", "apple_quality.csv")
expected_columns <- c(
  "A_id", "Size", "Weight", "Sweetness", "Crunchiness", "Juiciness",
  "Ripeness", "Acidity", "Quality"
)

raw_apples <- read.csv(
  dataset_path, colClasses = "character", na.strings = "",
  strip.white = TRUE, check.names = FALSE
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

# 4. Test whether mean juiciness differs between good and bad apples.
# H0: The mean juiciness scores are equal for the two quality groups.
# H1: The mean juiciness scores differ between the two quality groups.
# Welch's test assumes independent observations and allows unequal variances.
alpha <- 0.05
welch_test <- t.test(
  juiciness_by_quality[["good"]], juiciness_by_quality[["bad"]],
  alternative = "two.sided", var.equal = FALSE, conf.level = 1 - alpha
)
test_summary <- data.frame(
  Comparison = "good minus bad",
  Mean_difference = welch_test$estimate[[1]] - welch_test$estimate[[2]],
  CI_lower = welch_test$conf.int[1],
  CI_upper = welch_test$conf.int[2],
  T_statistic = unname(welch_test$statistic),
  Degrees_of_freedom = unname(welch_test$parameter),
  P_value = welch_test$p.value,
  Alpha = alpha,
  Decision = if (welch_test$p.value < alpha) "Reject H0" else "Do not reject H0"
)

cat("\nWelch two-sample t-test (good minus bad)\n")
print(welch_test)
cat(sprintf("Mean difference (good minus bad): %.4f score points\n",
            test_summary$Mean_difference))
cat(sprintf("p-value (scientific notation): %.6e\n", test_summary$P_value))
cat(sprintf("Decision at alpha = %.2f: %s\n", alpha, test_summary$Decision))

# Write the numeric results used in the report.
figures_dir <- file.path("outputs", "figures")
tables_dir <- file.path("outputs", "tables")
dir.create(figures_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(tables_dir, recursive = TRUE, showWarnings = FALSE)
write.csv(group_summary, file.path(tables_dir, "juiciness_summary.csv"), row.names = FALSE)
write.csv(test_summary, file.path(tables_dir, "welch_test.csv"), row.names = FALSE)

# 5. Export figures directly from R. Mark the group means to match the study question.
group_colours <- c(good = "#6CB6CA", bad = "#E9A17F")
group_labels <- setNames(
  sprintf("%s (n = %d)", c("Good", "Bad"), group_counts), quality_levels
)
group_means <- setNames(group_summary$Mean, quality_levels)

png(file.path(figures_dir, "juiciness_boxplot.png"),
    width = 7, height = 4.5, units = "in", res = 300)
par(mar = c(4.4, 4.5, 3, 1))
boxplot(
  Juiciness ~ Quality, data = apples,
  names = group_labels, col = group_colours,
  main = "Juiciness by apple quality", xlab = "Quality label", ylab = "Juiciness score"
)
points(seq_along(quality_levels), group_means, pch = 23, bg = "white", cex = 1.3)
legend(
  "top", legend = c("Mean", "Median"), pch = c(23, NA), pt.bg = "white",
  lty = c(0, 1), lwd = c(1, 2), horiz = TRUE, bty = "n", inset = 0.02
)
invisible(dev.off())

# Shared bins and axis limits make the histogram panels comparable.
bin_edges <- hist(apples$Juiciness, breaks = "FD", plot = FALSE)$breaks
group_histograms <- lapply(juiciness_by_quality, hist, breaks = bin_edges, plot = FALSE)
curve_scores <- seq(min(bin_edges), max(bin_edges), length.out = 401)
bin_width <- diff(bin_edges)[1]

# Scale each fitted normal density to the histogram's count axis.
normal_counts <- lapply(quality_levels, function(quality) {
  scores <- juiciness_by_quality[[quality]]
  dnorm(curve_scores, mean = group_means[[quality]], sd = sd(scores)) *
    length(scores) * bin_width
})
names(normal_counts) <- quality_levels
max_count <- max(unlist(lapply(group_histograms, function(x) x$counts)),
                 unlist(normal_counts))
count_limit <- ceiling(1.05 * max_count / 50) * 50

png(file.path(figures_dir, "juiciness_histograms.png"),
    width = 8, height = 4.5, units = "in", res = 300)
par(mfrow = c(1, 2), mar = c(4.4, 4.2, 2.4, 0.8), oma = c(0, 0, 1.8, 0))
for (quality in quality_levels) {
  plot(
    group_histograms[[quality]],
    col = group_colours[[quality]], border = "white",
    xlim = range(bin_edges), ylim = c(0, count_limit),
    main = group_labels[[quality]],
    xlab = "Juiciness score", ylab = "Number of apples"
  )
  mean_score <- group_means[[quality]]
  segments(mean_score, 0, mean_score, count_limit, lty = 2, lwd = 2)
  lines(curve_scores, normal_counts[[quality]], col = "#17365D", lwd = 2.5)
  legend("topright", legend = c("Mean", "Fitted normal"),
         col = c("black", "#17365D"), lty = c(2, 1),
         lwd = c(2, 2.5), cex = 0.8, bty = "n")
}
mtext("Distribution of juiciness scores by quality", side = 3, outer = TRUE, font = 2)
invisible(dev.off())

cat("\nFigures saved in", figures_dir, "\n")
cat("Tables saved in", tables_dir, "\n")

