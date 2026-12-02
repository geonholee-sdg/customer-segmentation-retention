# build_customers.R
# Part 1 and 2 of project 3. Turns the transaction sample into one row per
# household and saves it as data/customers.rds, which the report reads.
# Feature period: Jan 1 to Sep 30, 2017. Holdout period: Oct 1 to Dec 31, 2017.
# Run from the project folder: source("R/build_customers.R")

library(completejourney)
library(tidyverse)

data(transactions_sample)
data(products)
data(demographics)

# ---- Part 1: observation period and holdout period ----
feature_end <- as.Date("2017-09-30")
holdout_start <- as.Date("2017-10-01")

# the timestamps are in New York time, so the date is taken in that time zone
# (as.Date() would otherwise use UTC and move evening trips to the next day)
transactions <- transactions_sample |>
  mutate(purchase_date = as.Date(transaction_timestamp, tz = "America/New_York"))

feature_period <- transactions |> filter(purchase_date <= feature_end)
holdout_period <- transactions |> filter(purchase_date >= holdout_start)

# ---- Part 2: one row per household ----
# department, brand and category come from the products table, and the
# departments are rolled up into four groups
feature_period <- feature_period |>
  left_join(
    products |> select(product_id, department, brand, product_category),
    by = "product_id"
  ) |>
  mutate(
    department_group = case_when(
      department %in% c("PRODUCE", "MEAT", "MEAT-PCKGD", "DELI", "SEAFOOD",
                        "SEAFOOD-PCKGD", "SALAD BAR", "PASTRY", "CHEF SHOPPE") ~ "fresh",
      department %in% c("DRUG GM", "COSMETICS", "NUTRITION") ~ "drug_gm",
      department == "FUEL" ~ "fuel",
      TRUE ~ "grocery"
    ),
    total_discount = retail_disc + coupon_disc + coupon_match_disc
  )

customers <- feature_period |>
  group_by(household_id) |>
  summarise(
    recency = as.numeric(feature_end - max(purchase_date)),
    frequency = n_distinct(basket_id),
    monetary = sum(sales_value),
    avg_basket = monetary / frequency,
    product_diversity = n_distinct(product_id),
    category_count = n_distinct(product_category, na.rm = TRUE),
    weeks_active = n_distinct(week),
    fresh_share = sum(sales_value[department_group == "fresh"]) / monetary,
    drug_gm_share = sum(sales_value[department_group == "drug_gm"]) / monetary,
    fuel_share = sum(sales_value[department_group == "fuel"]) / monetary,
    private_label_share = sum(sales_value[brand == "Private"], na.rm = TRUE) / monetary,
    discount_share = sum(total_discount) / (monetary + sum(total_discount)),
    .groups = "drop"
  ) |>
  mutate(
    retained = as.integer(household_id %in% holdout_period$household_id)
  ) |>
  left_join(
    demographics |> select(household_id, household_size),
    by = "household_id"
  )

# households with zero sales would divide by zero in the shares
customers <- customers |>
  filter(monetary > 0)

dir.create("data", showWarnings = FALSE)
saveRDS(customers, "data/customers.rds")

print(dim(customers))
glimpse(customers)
