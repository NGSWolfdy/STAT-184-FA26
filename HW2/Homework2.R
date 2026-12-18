# STAT 184 - Homework 2
# Andrew Whalen


library(dplyr); library(tidyr); library(tibble)
library(readr); library(stringr); library(forcats); library(purrr)


# =====================================================================
# Problem 1: Clean, validate, and summarize
# =====================================================================

sales_raw <- tibble(
  sale_id = 1:8,
  customer_id = c("C1", "C2", "C1", "C3", "C2", "C4", "C5", "C2"),
  item_raw = c(" Pen ", "PEN ", "Notebook", " pen ",
               "FOLDER", "Folder ", " ERASER ", "pen"),
  amount_raw = c("$10.00", "$20.00", NA, "$15.00",
                 "$30.00", "$25.00", NA, "$20.00"),
  discount_raw = c("0%", "10%", "5%", "0%", "20%", "10%", "0%", "0%"),
  code_raw = c("ST-101", "ON-102", "ST-103", "ON-104",
               "bad", "ST-106", "ON-107X", "on-108"),
  tags = c("gift;urgent", "online", "gift", "member",
           "online;member", "gift", "member", "gift;member")
)


# ---- Part A: Text and numerical transformations ----

sales_clean <- sales_raw %>%
  mutate(
    item_clean = str_to_lower(str_squish(item_raw)),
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
  print(n = Inf)

# ANSWER:
#
# str_squish() does both jobs at once: it trims the leading and trailing spaces and collapses any run of internal spaces down to one, so " Pen " and "pen" both become "pen" after str_to_lower().
#
# parse_number() pulls the number out of "$10.00" and "10%" and ignores the symbol, and it returns NA for an NA input, so the two unrecorded amounts stay missing instead of becoming zero.
#
# Because amount is NA for sales 3 and 7, net_amount is NA for those rows too, which is why the is.na() line has to come first in case_when() - it is checked in order, and a later condition like net_amount >= 20 would return NA rather than a label.


# ---- Part B: Validate codes and split strings ----

sales_codes <- sales_clean %>%
  mutate(
    code_clean = str_to_upper(str_trim(code_raw)),
    valid_code = str_detect(code_clean, "^(ST|ON)-\\d{3}$")
  )

invalid_codes <- sales_codes %>%
  filter(!valid_code) %>%
  select(sale_id, code_raw, code_clean)

invalid_codes

# ANSWER:
#
# The regular expression anchors both ends with ^ and $, so the whole string has to match and nothing is allowed before or after.
#
# (ST|ON) permits exactly those two channels, - is the literal dash, and \\d{3} is exactly three digits.
#
# "bad" fails because it has no channel or dash, and "ON-107X" fails because the trailing X sits outside the three digits and $ will not allow it. "on-108" passes only because str_to_upper() ran first.

valid_code_parts <- sales_codes %>%
  filter(valid_code) %>%
  separate_wider_delim(
    code_clean,
    delim = "-",
    names = c("channel", "number"),
    cols_remove = FALSE
  )

valid_code_parts %>%
  select(sale_id, code_clean, channel, number)

sale_tags <- sales_clean %>%
  select(sale_id, tags) %>%
  separate_longer_delim(tags, delim = ";")

sale_tags %>% print(n = Inf)

# ANSWER:
#
# separate_wider_delim() splits one column into several new columns, so the table keeps the same number of rows and gets wider, while separate_longer_delim() splits one value into several rows, so the table keeps the same columns and gets longer.


# ---- Part C: Grouped proportions and factor categories ----

# This uses the unsplit sales_clean (all eight sale rows), not sale_tags.
customer_summary <- sales_clean %>%
  summarise(
    sales_n = n(),
    known_n = sum(!is.na(net_amount)),
    large_n = sum(net_amount >= 20, na.rm = TRUE),
    large_share = if_else(known_n > 0, large_n / known_n, NA_real_),
    .by = customer_id
  ) %>%
  arrange(customer_id)

customer_summary

# ANSWER:
#
# For C1 the numerator of large_share is the number of C1's known net amounts that are at least 20, which is 0, and the denominator is known_n, the number of C1's non-missing net amounts, which is 1.
#
# The denominator is not sales_n: C1 has two sales, but sale 3 has no recorded amount, so it cannot count toward a share that is only about known amounts.
#
# C5 has no known amounts at all, so large_n is 0 and large_share is NA_real_ rather than 0, because a share of nothing is undefined, not zero.

sales_factors <- sales_clean %>%
  mutate(
    item_factor = fct_infreq(factor(item_clean)),
    item_group = fct_lump_n(factor(item_clean), n = 2, other_level = "Other")
  )

levels(sales_factors$item_factor)
levels(sales_factors$item_group)

count(sales_factors, item_factor)
count(sales_factors, item_group)

# ANSWER:
#
# fct_infreq() only reorders the levels, putting the most common item first, so every row keeps the category it had and the counts are unchanged - it changes the order the categories are listed in, not what they are.
#
# fct_lump_n() actually combines categories: it keeps the two most frequent items and rewrites the rest as "Other", so the number of levels drops and the counts change because two separate items are now pooled into one group.
#
# Reordering is a display decision and is reversible, while lumping throws information away - once notebook and eraser are both "Other" you cannot tell them apart again from item_group alone.


# =====================================================================
# Problem 2: Missing Values and Joins
# =====================================================================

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


# ---- Part A: Clean and Add missing reports ----

reports_labeled <- reports_raw %>%
  arrange(form, line) %>%
  group_by(form) %>%
  fill(customer_id, .direction = "down") %>%
  ungroup()

reports_labeled

# ANSWER:
#
# Grouping by form before fill() is what stops an ID from leaking across forms: the blank on form B line 2 is filled from C3 on form B line 1, not from C4 at the bottom of form A's block.
#
# Only customer_id is filled. The amount columns are left alone because a blank amount is an unknown measurement, not a label that continues down the page.

reports_clean <- reports_labeled %>%
  mutate(
    primary_clean = na_if(primary_amount, -999),
    amount = coalesce(primary_clean, backup_amount)
  )

reports_clean %>%
  select(form, line, customer_id, round, primary_amount, backup_amount, amount)

# ANSWER:
#
# coalesce() takes the first non-missing value, so it only reaches for backup_amount when primary_clean is NA - the backup is a fallback, not a correction.
#
# Line 2 of form B is the case that shows this: the primary amount is a recorded 0 and the backup is 99, and amount stays 0, because 0 is a real measurement that happens to be zero, not a missing value.
#
# Treating 0 as missing would silently replace a measured zero with an unrelated 99 and inflate every total that row feeds into. The -999 code is different - na_if() turns it into a true NA first, because it is a placeholder standing in for "no value", not a measurement.

reports_complete <- reports_clean %>%
  select(customer_id, round, amount) %>%
  mutate(recorded_row = TRUE) %>%
  complete(customer_id, round = 1:3, fill = list(recorded_row = FALSE))

reports_complete %>% print(n = Inf)

n_original <- sum(reports_complete$recorded_row)
n_added <- sum(!reports_complete$recorded_row)
missing_before <- sum(is.na(reports_clean$amount))
missing_after <- sum(is.na(reports_complete$amount))

n_original
n_added
missing_before
missing_after

# ANSWER:
#
# There are 6 original rows and 6 newly added rows, for 12 in total, which is the 4 customers in reports_clean times the 3 rounds.
#
# Missing amounts go from 1 before completion to 7 after, because every added row has an unknown amount by construction.
#
# C3 round 1 is an explicit missing value: the report was filed, the row exists, and the amount is recorded as NA. C1 round 2 is an implicit missing row: before complete() there was no row for it at all, so the gap was invisible until the grid was filled in.
#
# recorded_row has to be set before complete() runs, because afterwards there is no way to tell which rows were filed and which ones complete() invented.


# ---- Part B: Join and check ----

sum(duplicated(customers$customer_id))
sum(is.na(customers$customer_id))

reports_clean %>%
  count(customer_id, round) %>%
  filter(n > 1)

# ANSWER:
#
# customers has no duplicate and no missing customer_id, so it is a clean lookup table with one row per customer.
#
# No customer_id-round combination appears more than once in reports_clean either, so each report is a distinct customer-round pair. That is what makes the many-to-one join in the next step safe.

customers_marked <- customers %>%
  mutate(customer_found = TRUE)

reports_joined <- reports_clean %>%
  left_join(
    customers_marked,
    by = join_by(customer_id),
    relationship = "many-to-one",
    na_matches = "never"
  ) %>%
  mutate(customer_found = coalesce(customer_found, FALSE))

reports_joined %>%
  select(customer_id, round, amount, region, customer_found)

only_in_reports <- reports_clean %>%
  anti_join(customers, by = join_by(customer_id), na_matches = "never") %>%
  distinct(customer_id)

only_in_customers <- customers %>%
  anti_join(reports_clean, by = join_by(customer_id), na_matches = "never") %>%
  distinct(customer_id)

only_in_reports
only_in_customers

# ANSWER:
#
# C4 appears only in reports_clean and C5 appears only in customers.
#
# C3 and C4 both end up with a missing region, but for opposite reasons, and customer_found is what separates them. C3 has customer_found = TRUE: the customer exists in the table and its region simply was not recorded, so the NA is a real missing value.
#
# C4 has customer_found = FALSE: there is no row for C4 in customers at all, so its NA region was manufactured by the failed join rather than read from the data.
#
# Looking at region alone cannot tell those apart, which is why the TRUE flag has to be added to the lookup table before joining rather than inferred afterwards.


# ---- Part C: Check and reshape reports ----

# NOTE: the assignment references customers_bad in this part but never defines it;
# the setup code only creates reports_raw and customers. The version below is built
# to match what the questions ask for - a duplicated customer_id carrying a
# conflicting region, which is what creates the many-to-many join and the repeated
# report. If an official definition is posted, substitute it here; the code below
# works unchanged.
customers_bad <- tibble(
  customer_id = c("C1", "C2", "C2", "C3", "C5"),
  region = c("North", "South", "East", NA, "West")
)

rows_before <- nrow(reports_clean)
total_before <- sum(reports_clean$amount, na.rm = TRUE)

reports_duplicated <- reports_clean %>%
  left_join(
    customers_bad,
    by = join_by(customer_id),
    relationship = "many-to-many"
  )

rows_after <- nrow(reports_duplicated)
total_after <- sum(reports_duplicated$amount, na.rm = TRUE)

rows_before
rows_after
total_before
total_after

reports_duplicated %>%
  count(customer_id, round) %>%
  filter(n > 1)

# ANSWER:
#
# The row count goes from 6 to 7 and the total amount goes from 75 to 95.
#
# The repeated report is C2 round 1. customers_bad holds two rows for C2, so the single C2 report matches both of them and comes back twice, and its amount of 20 is counted twice in the total.
#
# Nothing was added to the reports - the duplication came entirely from the lookup table, which is why a join that silently changes the row count is dangerous for any sum computed afterwards.

# ANSWER:
#
# With relationship = "many-to-one" the join would fail with an error instead of returning a table, because dplyr checks that claim before joining and the duplicate C2 key violates it. That error is the useful outcome: it catches the problem at the join.
#
# Allowing "many-to-many" does not fix the conflicting customer information, it only switches the warning off. C2 still carries two different regions, the report is still duplicated, and the total is still wrong by 20.
#
# The actual fix is upstream, in the customer table - decide which region for C2 is correct and keep one row per customer - rather than widening the join until it stops complaining.

reports_wide <- reports_complete %>%
  select(customer_id, round, amount) %>%
  pivot_wider(
    names_from = round,
    values_from = amount,
    names_prefix = "round_"
  )

reports_wide

# ANSWER:
#
# Pivoting these columns back to long form with values_drop_na = TRUE would leave 5 rows, one for each non-missing amount: C1 round 1, C1 round 3, C2 round 1, C3 round 2, and C4 round 1.
#
# Dropping missing values does not recover the unknown amounts, it just deletes the rows that were holding them. The amounts are still unknown; the table simply stops mentioning them.
#
# It also destroys the distinction Part A built: C3 round 1 was an explicit missing value from a report that really was filed, while the other six NAs were rows complete() created. After the drop both kinds are gone and look identical, so the 12-row grid can no longer be rebuilt from the data.


# =====================================================================
# Problem 3: Two-sample t-tests and simulation
# =====================================================================

# ---- Part A: Write a t-test function ----

two_sample_t <- function(x, y, equal_var = FALSE, alpha = 0.05) {

  n_x <- length(x)
  n_y <- length(y)
  mean_x <- mean(x)
  mean_y <- mean(y)
  var_x <- var(x)
  var_y <- var(y)

  if (equal_var) {
    method <- "Pooled"
    s_p2 <- ((n_x - 1) * var_x + (n_y - 1) * var_y) / (n_x + n_y - 2)
    se <- sqrt(s_p2 * (1 / n_x + 1 / n_y))
    df <- n_x + n_y - 2
  } else {
    method <- "Welch"
    se <- sqrt(var_x / n_x + var_y / n_y)
    df <- (var_x / n_x + var_y / n_y)^2 /
      ((var_x / n_x)^2 / (n_x - 1) + (var_y / n_y)^2 / (n_y - 1))
  }

  t_stat <- (mean_x - mean_y) / se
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

mine_welch <- two_sample_t(x_check, y_check)
mine_pooled <- two_sample_t(x_check, y_check, equal_var = TRUE)

mine_welch
mine_pooled

ref_welch <- t.test(x_check, y_check, var.equal = FALSE)
ref_pooled <- t.test(x_check, y_check, var.equal = TRUE)

welch_diffs <- c(
  t_stat = abs(mine_welch$t_stat - unname(ref_welch$statistic)),
  df = abs(mine_welch$df - unname(ref_welch$parameter)),
  p_value = abs(mine_welch$p_value - ref_welch$p.value)
)

pooled_diffs <- c(
  t_stat = abs(mine_pooled$t_stat - unname(ref_pooled$statistic)),
  df = abs(mine_pooled$df - unname(ref_pooled$parameter)),
  p_value = abs(mine_pooled$p_value - ref_pooled$p.value)
)

welch_diffs
pooled_diffs

all(welch_diffs < 1e-8)
all(pooled_diffs < 1e-8)

# ANSWER:
#
# Both methods match t.test() to well under 1e-8 on every quantity - t_stat, df, and p_value - for the Welch branch and the pooled branch.
#
# The two branches differ only in the standard error and the degrees of freedom. The pooled version averages the two sample variances into one number weighted by sample size and spends n_x + n_y - 2 degrees of freedom, while Welch keeps the two variances separate and pays for that with fractional degrees of freedom from the Welch-Satterthwaite formula.
#
# Nothing is rounded along the way, especially the Welch degrees of freedom, because rounding df would change the p-value in the last decimal places and break the 1e-8 comparison.


# ---- Part B: Perform simulation loop ----

B <- 1000
n_x <- 20
n_y <- 40
alpha <- 0.05

scenarios <- data.frame(
  scenario = c("equal_null", "unequal_null",
               "equal_shift", "unequal_shift"),
  mean_x = c(0, 0, 0, 0),
  mean_y = c(0, 0, 1, 1),
  sd_x = c(1, 3, 1, 3),
  sd_y = c(1, 1, 1, 1)
)

# Run once immediately before the simulation, not inside a loop.
set.seed(2026)

n_rows <- nrow(scenarios) * B * 2

out_scenario <- character(n_rows)
out_replicate <- integer(n_rows)
out_method <- character(n_rows)
out_t_stat <- numeric(n_rows)
out_df <- numeric(n_rows)
out_p_value <- numeric(n_rows)
out_reject <- logical(n_rows)

row_i <- 1

for (s in seq_len(nrow(scenarios))) {
  for (b in seq_len(B)) {

    x <- rnorm(n_x, mean = scenarios$mean_x[s], sd = scenarios$sd_x[s])
    y <- rnorm(n_y, mean = scenarios$mean_y[s], sd = scenarios$sd_y[s])

    for (ev in c(FALSE, TRUE)) {
      res <- two_sample_t(x, y, equal_var = ev, alpha = alpha)

      out_scenario[row_i] <- scenarios$scenario[s]
      out_replicate[row_i] <- b
      out_method[row_i] <- res$method
      out_t_stat[row_i] <- res$t_stat
      out_df[row_i] <- res$df
      out_p_value[row_i] <- res$p_value
      out_reject[row_i] <- res$reject

      row_i <- row_i + 1
    }
  }
}

simulation_results <- data.frame(
  scenario = out_scenario,
  replicate = out_replicate,
  method = out_method,
  t_stat = out_t_stat,
  df = out_df,
  p_value = out_p_value,
  reject = out_reject,
  stringsAsFactors = FALSE
)

head(simulation_results)
nrow(simulation_results)

# ANSWER:
#
# The seed is set once, immediately before the loops, so the whole run is reproducible while each repetition still draws fresh samples. Putting set.seed() inside the loop would reset the generator every pass and produce the same sample 1000 times over.
#
# Both methods are applied to the same x and y inside each repetition, so the only thing that differs between the Welch row and the Pooled row is the formula, not the data.
#
# Storage is allocated in advance as vectors of length 8000 (4 scenarios x 1000 repetitions x 2 methods) and assembled into the data frame once at the end, which avoids regrowing an object 8000 times.

simulation_summary <- simulation_results %>%
  summarise(
    mean_t = round(mean(t_stat), 3),
    sd_t = round(sd(t_stat), 3),
    rejection_rate = round(mean(reject), 3),
    .by = c(scenario, method)
  ) %>%
  arrange(scenario, method)

simulation_summary

rate_matrix <- matrix(
  simulation_summary$rejection_rate,
  nrow = 2,
  dimnames = list(
    sort(unique(simulation_summary$method)),
    unique(simulation_summary$scenario)
  )
)

barplot(
  rate_matrix,
  beside = TRUE,
  ylim = c(0, 1),
  ylab = "Rejection rate",
  main = "Rejection rate by scenario and method",
  legend.text = rownames(rate_matrix)
)
abline(h = alpha, lty = 2)

# SHORT REPORT:
#
# Under equal_null both tests land near the nominal 0.05 (Pooled 0.038, Welch 0.044), but under unequal_null the pooled test rejects 0.139 of the time while Welch holds at 0.061, so the pooled test's Type I error is almost three times the stated level exactly when its equal-variance assumption fails - and it fails in the dangerous direction here because the smaller sample (n_x = 20) carries the larger standard deviation.
#
# When the means differ by one unit both tests reject far more often, which is power: 0.957 and 0.956 in equal_shift, dropping to 0.497 and 0.282 in unequal_shift because the larger spread in x makes the same one-unit difference harder to detect.
#
# Higher power alone is not enough to judge a test, because the pooled test's apparent advantage in unequal_shift (0.497 against Welch's 0.282) comes from the same inflated tendency to reject that produced its 0.139 false-positive rate under the null - power is only meaningful once a test actually holds its Type I error near alpha, and the pooled test does not.
#
# With B = 1000 the Monte Carlo standard error for a rate near 0.05 is about 0.007, so gaps of roughly 0.015 or less are simulation noise: the 0.038 against 0.044 in equal_null is not a real difference, while the 0.139 against 0.061 in unequal_null plainly is.
