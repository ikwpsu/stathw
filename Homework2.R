# Homework 2
# Complete script for Problems 1--3

library(dplyr)
library(tidyr)
library(tibble)
library(readr)
library(stringr)
library(forcats)
library(purrr)

# ============================================================
# Problem 1: Clean, validate, and summarize
# ============================================================

sales_raw <- tibble(
  sale_id = 1:8,
  customer_id = c("C1", "C2", "C1", "C3", "C2", "C4", "C5", "C2"),
  item_raw = c(" Pen", "PEN ", "Notebook", " pen ", "FOLDER", "Folder ", " ERASER ", "pen"),
  amount_raw = c("$10.00", "$20.00", NA, "$15.00", "$30.00", "$25.00", NA, "$20.00"),
  discount_raw = c("0%", "10%", "5%", "0%", "20%", "10%", "0%", "0%"),
  code_raw = c("ST-101", "ON-102", "ST-103", "ON-104", "bad", "ST-106", "ON-107X", "on-108"),
  tags = c("gift;urgent", "online", "gift", "member", "online;member", "gift", "member", "gift;member")
)

# Part A
sales_clean <- sales_raw %>%
  mutate(
    item_clean = item_raw %>% str_squish() %>% str_to_lower(),
    amount = parse_number(amount_raw),
    discount_rate = parse_number(discount_raw) / 100,
    net_amount = amount * (1 - discount_rate),
    size = case_when(
      is.na(net_amount) ~ "unrecorded",
      net_amount >= 20 ~ "large",
      TRUE ~ "small"
    )
  )

sales_clean %>%
  select(sale_id, item_clean, amount, discount_rate, net_amount, size) %>%
  print()
# item_clean is trimmed, internal whitespace is reduced, and letters are lowercase.
# discount_rate is stored as a proportion, so net_amount is the post-discount amount.

# Part B
sales_codes <- sales_clean %>%
  mutate(
    code_clean = code_raw %>% str_trim() %>% str_to_upper(),
    valid_code = str_detect(code_clean, "^(ST|ON)-[0-9]{3}$")
  )

invalid_codes <- sales_codes %>%
  filter(!valid_code) %>%
  select(sale_id, code_raw, code_clean)
invalid_codes %>% print()

valid_code_parts <- sales_codes %>%
  filter(valid_code) %>%
  select(sale_id, code_clean) %>%
  separate_wider_delim(code_clean, delim = "-", names = c("channel", "number"))
valid_code_parts %>% print()

sale_tags <- sales_clean %>%
  select(sale_id, tags) %>%
  separate_longer_delim(tags, delim = ";")
sale_tags %>% print()
# separate_wider_delim creates multiple columns from one delimited value,
# while separate_longer_delim creates multiple rows from one delimited value.

# Part C
customer_summary <- sales_clean %>%
  summarise(
    sales_n = n(),
    known_n = sum(!is.na(net_amount)),
    large_n = sum(!is.na(net_amount) & net_amount >= 20),
    large_share = if (sum(!is.na(net_amount)) == 0) NA_real_
                  else sum(!is.na(net_amount) & net_amount >= 20) /
                       sum(!is.na(net_amount)),
    .by = customer_id
  ) %>%
  arrange(customer_id)
customer_summary %>% print()
# For C1, large_share's numerator is the number of C1 sales with known
# net_amount >= 20; its denominator is the number of C1 sales with known net_amount.

sales_factors <- sales_clean %>%
  mutate(
    item_factor = fct_infreq(factor(item_clean)),
    item_group = fct_lump_n(factor(item_clean), n = 2, other_level = "Other")
  )

levels(sales_factors$item_factor) %>% print()
count(sales_factors, item_factor) %>% print()
levels(sales_factors$item_group) %>% print()
count(sales_factors, item_group) %>% print()
# fct_infreq changes the ordering of existing levels by frequency.
# fct_lump_n combines less frequent levels into one "Other" category.

# ============================================================
# Problem 2: Missing values and joins
# ============================================================

reports_raw <- tibble(
  form = c("A", "A", "A", "B", "B", "B"),
  line = c(1, 2, 3, 1, 2, 3),
  customer_id = c("C1", NA, "C2", "C3", NA, "C4"),
  round = c(1, 3, 1, 1, 2, 1),
  primary_amount = c(10, -999, 20, NA, 0, 30),
  backup_amount = c(NA, 15, 25, NA, 99, NA)
)

customers <- tibble(
  customer_id = c("C1", "C2", "C3", "C5"),
  region = c("North", "South", NA, "West")
)

# Part A
reports_labeled <- reports_raw %>%
  arrange(form, line) %>%
  group_by(form) %>%
  fill(customer_id, .direction = "down") %>%
  ungroup()
reports_labeled %>% print()

reports_clean <- reports_labeled %>%
  mutate(
    primary_clean = na_if(primary_amount, -999),
    amount = coalesce(primary_clean, backup_amount)
  )
reports_clean %>%
  select(form, line, customer_id, round, primary_amount, backup_amount, amount) %>%
  print()
# coalesce keeps a recorded primary value, including zero, because zero is not NA.
# The backup is used only when primary_clean is actually missing.

reports_marked <- reports_clean %>%
  select(customer_id, round, amount) %>%
  mutate(recorded_row = TRUE)

reports_complete <- reports_marked %>%
  complete(customer_id, round = 1:3) %>%
  mutate(recorded_row = replace_na(recorded_row, FALSE))
reports_complete %>% print()

original_rows <- nrow(reports_marked)
added_rows <- nrow(reports_complete) - original_rows
missing_before <- sum(is.na(reports_marked$amount))
missing_after <- sum(is.na(reports_complete$amount))
tibble(original_rows, added_rows, missing_before, missing_after) %>% print()
# An explicit missing amount before completion is C3, round 1.
# An implicit missing customer-round row before completion is C1, round 2.

# Part B
customer_id_check <- tibble(
  missing_customer_ids = sum(is.na(customers$customer_id)),
  duplicate_customer_ids = sum(duplicated(customers$customer_id))
)
customer_id_check %>% print()

report_key_check <- reports_clean %>%
  count(customer_id, round, name = "n") %>%
  filter(n > 1)
report_key_check %>% print()

customers_marked <- customers %>% mutate(customer_found = TRUE)
reports_joined <- reports_clean %>%
  left_join(
    customers_marked,
    by = join_by(customer_id),
    relationship = "many-to-one",
    na_matches = "never"
  ) %>%
  mutate(customer_found = replace_na(customer_found, FALSE))
reports_joined %>%
  select(customer_id, round, amount, region, customer_found) %>%
  print()

only_in_reports <- reports_clean %>%
  distinct(customer_id) %>%
  anti_join(customers, by = join_by(customer_id), na_matches = "never")
only_in_customers <- customers %>%
  distinct(customer_id) %>%
  anti_join(reports_clean, by = join_by(customer_id), na_matches = "never")
only_in_reports %>% print()
only_in_customers %>% print()
# customer_found distinguishes an absent customer record from a customer record
# whose region is missing. Thus C3 is found despite its NA region, while C4 is not found.

# Part C: create an intentionally conflicting duplicate customer record for the check.
customers_bad <- bind_rows(
  customers,
  tibble(customer_id = "C2", region = "East")
)

reports_duplicated <- reports_clean %>%
  left_join(
    customers_bad,
    by = join_by(customer_id),
    relationship = "many-to-many"
  )

comparison <- tibble(
  rows_before = nrow(reports_clean),
  rows_after = nrow(reports_duplicated),
  total_before = sum(reports_clean$amount, na.rm = TRUE),
  total_after = sum(reports_duplicated$amount, na.rm = TRUE)
) %>%
  mutate(total_change = total_after - total_before)
comparison %>% print()
reports_duplicated %>% count(customer_id, round) %>% filter(n > 1) %>% print()
# The C2 reports are repeated because customers_bad has two C2 records.
# The duplicated rows increase both the row count and the nonmissing total.
# relationship = "many-to-one" would raise an error because C2 matches twice.
# Allowing many-to-many permits the join but does not resolve the conflicting metadata.

reports_wide <- reports_complete %>%
  select(customer_id, round, amount) %>%
  pivot_wider(
    names_from = round,
    values_from = amount,
    names_glue = "round_{round}"
  )
reports_wide %>% print()

reports_long_nonmissing <- reports_wide %>%
  pivot_longer(
    cols = starts_with("round_"),
    names_to = "round",
    values_to = "amount",
    values_drop_na = TRUE
  )
reports_long_nonmissing %>% print()
# Six customer rows remain after pivoting wide. With values_drop_na = TRUE,
# only the known amounts remain; dropping NA cannot reconstruct unknown amounts.

# ============================================================
# Problem 3: Two-sample t-tests and simulation
# ============================================================

two_sample_t <- function(x, y, equal_var = FALSE, alpha = 0.05) {
  nx <- length(x)
  ny <- length(y)
  x_bar <- mean(x)
  y_bar <- mean(y)
  s2x <- var(x)
  s2y <- var(y)

  if (equal_var) {
    sp2 <- ((nx - 1) * s2x + (ny - 1) * s2y) / (nx + ny - 2)
    se <- sqrt(sp2 * (1 / nx + 1 / ny))
    df <- nx + ny - 2
    method <- "Pooled"
  } else {
    se <- sqrt(s2x / nx + s2y / ny)
    df <- (s2x / nx + s2y / ny)^2 /
      ((s2x / nx)^2 / (nx - 1) + (s2y / ny)^2 / (ny - 1))
    method <- "Welch"
  }

  t_stat <- (x_bar - y_bar) / se
  p_value <- 2 * pt(abs(t_stat), df = df, lower.tail = FALSE)

  list(
    method = method,
    t_stat = t_stat,
    df = df,
    p_value = p_value,
    reject = p_value < alpha
  )
}

x_check <- c(12, 15, 14, 10, 13)
y_check <- c(9, 11, 8, 10, 7, 12, 9, 8)

check_welch <- two_sample_t(x_check, y_check)
check_pooled <- two_sample_t(x_check, y_check, equal_var = TRUE)
check_welch %>% print()
check_pooled %>% print()

ref_welch <- t.test(x_check, y_check, var.equal = FALSE)
ref_pooled <- t.test(x_check, y_check, var.equal = TRUE)
verification <- tibble(
  method = c("Welch", "Pooled"),
  abs_t_difference = c(abs(check_welch$t_stat - unname(ref_welch$statistic)),
                       abs(check_pooled$t_stat - unname(ref_pooled$statistic))),
  abs_df_difference = c(abs(check_welch$df - unname(ref_welch$parameter)),
                        abs(check_pooled$df - unname(ref_pooled$parameter))),
  abs_p_difference = c(abs(check_welch$p_value - ref_welch$p.value),
                       abs(check_pooled$p_value - ref_pooled$p.value))
) %>%
  mutate(all_below_1e_8 = abs_t_difference < 1e-8 &
                         abs_df_difference < 1e-8 &
                         abs_p_difference < 1e-8)
verification %>% print()
# t.test() is used only for verification; the constructed function computes the test.

# Part B
B <- 1000
n_x <- 20
n_y <- 40
alpha <- 0.05
scenarios <- data.frame(
  scenario = c("equal_null", "unequal_null", "equal_shift", "unequal_shift"),
  mean_x = c(0, 0, 0, 0),
  mean_y = c(0, 0, 1, 1),
  sd_x = c(1, 3, 1, 3),
  sd_y = c(1, 1, 1, 1)
)

set.seed(2026)
simulation_results <- data.frame(
  scenario = character(8 * B), replicate = integer(8 * B),
  method = character(8 * B), t_stat = numeric(8 * B),
  df = numeric(8 * B), p_value = numeric(8 * B),
  reject = logical(8 * B), stringsAsFactors = FALSE
)

row_id <- 1L
for (s in seq_len(nrow(scenarios))) {
  for (b in seq_len(B)) {
    sc <- scenarios[s, ]
    x <- rnorm(n_x, mean = sc$mean_x, sd = sc$sd_x)
    y <- rnorm(n_y, mean = sc$mean_y, sd = sc$sd_y)
    result_welch <- two_sample_t(x, y, equal_var = FALSE, alpha = alpha)
    result_pooled <- two_sample_t(x, y, equal_var = TRUE, alpha = alpha)

    for (result in list(result_welch, result_pooled)) {
      simulation_results[row_id, ] <- list(
        sc$scenario, b, result$method, result$t_stat, result$df,
        result$p_value, result$reject
      )
      row_id <- row_id + 1L
    }
  }
}

head(simulation_results) %>% print()
nrow(simulation_results) %>% print()

simulation_summary <- simulation_results %>%
  group_by(scenario, method) %>%
  summarise(
    mean_t = mean(t_stat),
    sd_t = sd(t_stat),
    rejection_rate = mean(reject),
    .groups = "drop"
  )
round(simulation_summary, 3) %>% print()

# Optional plot requested by the assignment.
plot(
  interaction(simulation_summary$scenario, simulation_summary$method),
  simulation_summary$rejection_rate,
  las = 2,
  ylab = "Rejection rate",
  xlab = "Scenario and method",
  main = "Two-sample t-test rejection rates",
  ylim = c(0, 1)
)
abline(h = alpha, lty = 2, col = "red")

# Short report: Under the null scenarios, rejection rates should be near 0.05,
# although unequal variances can make the pooled test's Type I error differ from 0.05.
# When the means differ, rejection rates increase because the tests have greater power.
# Higher power alone is not enough to judge a test: a test that rejects too often under
# the null has inflated Type I error, so both calibration and power must be considered.
