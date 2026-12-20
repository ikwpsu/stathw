# Consumer sentiment and retail sales
# Run from the project root: Rscript Final_Project_Code.R
# Base R only; no downloads or additional packages needed.
options(stringsAsFactors = FALSE)
dir.create("results", showWarnings = FALSE)

# 1. Read and audit the original series (FRED table observations).
sentiment_raw <- read.csv("data/raw/UMCSENT.csv", na.strings = c("", ".", "NA"))
sales_raw <- read.csv("data/raw/RSXFS.csv", na.strings = c("", ".", "NA"))
stopifnot(all(c("observation_date", "UMCSENT") %in% names(sentiment_raw)),
          all(c("observation_date", "RSXFS") %in% names(sales_raw)))
print(dim(sentiment_raw)); str(sentiment_raw)
print(dim(sales_raw)); str(sales_raw)
expected <- seq(as.Date("2016-01-01"), as.Date("2026-11-01"), by = "month")

prepare <- function(raw, value_name) {
  date <- as.Date(raw$observation_date, format = "%Y-%m-%d")
  value <- as.numeric(raw[[value_name]])
  stopifnot(!anyNA(date), all(format(date, "%d") == "01"))
  data.frame(date = date, value = value)
}
sentiment <- prepare(sentiment_raw, "UMCSENT")
sales <- prepare(sales_raw, "RSXFS")
names(sentiment)[2] <- "sentiment"
names(sales)[2] <- "sales_millions"

# Counts are calculated before joining; fail rather than silently dropping rows.
pair <- function(a, b) paste(a, b, sep = " / ")
audit <- data.frame(
  Check = c("Rows (sentiment / sales)", "Missing values",
    "Duplicate dates", "Months missing from planned period",
    "Dates outside planned period", "Unmatched dates",
    "Nonpositive or nonfinite nonmissing values"),
  Result = c(pair(nrow(sentiment), nrow(sales)),
    pair(sum(is.na(sentiment$sentiment)), sum(is.na(sales$sales_millions))),
    pair(sum(duplicated(sentiment$date)), sum(duplicated(sales$date))),
    pair(sum(!expected %in% sentiment$date), sum(!expected %in% sales$date)),
    pair(sum(!sentiment$date %in% expected), sum(!sales$date %in% expected)),
    pair(sum(!sentiment$date %in% sales$date), sum(!sales$date %in% sentiment$date)),
    pair(sum(!is.na(sentiment$sentiment) & (!is.finite(sentiment$sentiment) | sentiment$sentiment <= 0)),
         sum(!is.na(sales$sales_millions) & (!is.finite(sales$sales_millions) | sales$sales_millions <= 0)))))
print(audit, row.names = FALSE)
stopifnot(all(audit$Result[-1] == "0 / 0"))
joined <- merge(sentiment, sales, by = "date", all = FALSE, sort = TRUE)
stopifnot(nrow(joined) == length(expected), all(joined$date == expected))
joined$sales_billions <- joined$sales_millions / 1000
joined$month_index <- seq_len(nrow(joined)) - 1L
audit <- rbind(audit, data.frame(Check = c("Joined months", "Excluded months"),
                                Result = c(nrow(joined), 0)))
write.csv(audit, "results/data_checks.csv", row.names = FALSE)

# 2. Explore the joined data.
describe <- function(v) c(Minimum = min(v), Median = median(v),
                           Mean = mean(v), Maximum = max(v), SD = sd(v))
descriptive <- rbind("Sentiment (index points)" = describe(joined$sentiment),
                     "Retail sales ($ billions)" = describe(joined$sales_billions))
write.csv(descriptive, "results/descriptive_summary.csv")
correlation <- cor(joined$sentiment, joined$sales_billions)

# 3. Model monthly sales, controlling for a linear time trend.
fit <- lm(sales_billions ~ sentiment + month_index, data = joined)
trend_only <- lm(sales_billions ~ month_index, data = joined)
joined$fitted_sales <- fitted(fit)
joined$residual <- residuals(fit)

# Newey-West covariance (Bartlett weights; no prewhitening).
# Four monthly lags, with n/(n-k) finite-sample adjustment.
# Also calculate a 12-lag sensitivity check.
nw <- function(model, lag) {
  X <- model.matrix(model)
  e <- residuals(model)
  n <- nrow(X); k <- ncol(X)
  stopifnot(lag >= 0, lag < n)
  z <- X * e
  meat <- crossprod(z)
  for (j in seq_len(lag)) {
    g <- crossprod(z[(j + 1):n, , drop = FALSE], z[1:(n-j), , drop = FALSE])
    meat <- meat + (1 - j/(lag + 1)) * (g + t(g))
  }
  bread <- solve(crossprod(X))
  vcov <- (n/(n-k)) * bread %*% meat %*% bread
  se <- sqrt(diag(vcov))
  est <- coef(model)
  critical <- qt(0.975, df = n-k)
  data.frame(Term = names(est), Estimate = unname(est), NW_SE = unname(se),
             Lower_95 = unname(est - critical * se),
             Upper_95 = unname(est + critical * se),
             P_value = unname(2 * pt(-abs(est/se), df = n-k)))
}
coefficients <- nw(fit, 4)
sensitivity <- nw(fit, 12)
metrics <- data.frame(Measure = c("Months", "Pearson correlation", "R-squared",
                                  "Trend-only R-squared", "RMSE ($ billions)",
                                  "Residual ACF at lag 1", "Correlation of monthly changes"),
                      Value = c(nrow(joined), correlation, summary(fit)$r.squared,
                                summary(trend_only)$r.squared,
                                sqrt(mean(joined$residual^2)),
                                as.numeric(acf(joined$residual, lag.max = 1, plot = FALSE)$acf[2]),
                                cor(diff(joined$sentiment), diff(joined$sales_billions))))
write.csv(coefficients, "results/model_coefficients.csv", row.names = FALSE)
write.csv(sensitivity, "results/model_coefficients_lag12.csv", row.names = FALSE)
write.csv(metrics, "results/model_metrics.csv", row.names = FALSE)
write.csv(joined, "results/joined_data.csv", row.names = FALSE)
write.csv(head(joined[order(-abs(joined$residual)), ], 3),
          "results/largest_residuals.csv", row.names = FALSE)
print(descriptive); print(coefficients); print(metrics)
writeLines(capture.output(sessionInfo()), "results/R_session_info.txt")

# 4. Figures for the report.
teal <- "#176D78"; orange <- "#B65C34"
start_plot <- function(name, height = 3.4) {
  png(file.path("results", name), width = 7.2, height = height,
      units = "in", res = 220)
  par(mar = c(4.2, 4.8, 1.8, 1), las = 1, family = "sans")
}
start_plot("time_series.png", 4.7)
par(mfrow = c(2,1), mar = c(3.5,4.8,1.3,1))
plot(joined$date, joined$sentiment, type = "l", lwd = 2, col = teal,
     xlab = "", ylab = "Sentiment (index)", main = "Consumer sentiment")
plot(joined$date, joined$sales_billions, type = "l", lwd = 2, col = teal,
     xlab = "Month", ylab = "Sales ($ billions)", main = "Retail sales")
dev.off()

start_plot("scatterplot.png", 3.3)
plot(joined$sentiment, joined$sales_billions, pch = 19, cex = .7, col = teal,
     xlab = "Consumer sentiment (index points)", ylab = "Retail sales ($ billions)")
abline(lm(sales_billions ~ sentiment, data = joined), col = orange, lwd = 2)
dev.off()

# Partial regression plot: removes the linear trend from both variables.
sentiment_adjusted <- residuals(lm(sentiment ~ month_index, data = joined))
sales_adjusted <- residuals(trend_only)
start_plot("adjusted_relationship.png", 3.3)
plot(sentiment_adjusted, sales_adjusted, pch = 19, cex = .7, col = teal,
     xlab = "Sentiment after removing trend (points)",
     ylab = "Sales after trend ($ billions)")
abline(lm(sales_adjusted ~ sentiment_adjusted), col = orange, lwd = 2)
dev.off()

start_plot("diagnostics.png", 4.8)
par(mfrow = c(2,1), mar = c(3.5,4.8,1.7,1))
plot(joined$date, joined$residual, type = "l", lwd = 1.6, col = teal,
     xlab = "Month", ylab = "Residual ($ billions)", main = "Residuals over time")
abline(h = 0, lty = 2, col = "grey50")
acf(joined$residual, lag.max = 24, main = "Residual autocorrelation", col = teal,
    xlab = "Lag (months)")
dev.off()
