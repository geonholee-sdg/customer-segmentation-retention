# analysis.R
# Part 3 to 7 of project 3: PCA, k-means, segments, logistic regression and
# the budget numbers. Reads data/customers.rds (made by R/build_customers.R).
# The report runs this whole file first and then shows each section next to
# its results. The "## ---- name ----" lines mark those sections.

## ---- setup ----
library(tidyverse)
library(tidymodels)
library(cluster)
library(factoextra)
library(car)

customers <- readRDS("data/customers.rds")

## ---- pca-variables ----
# frequency, spend, basket size and product counts are very right skewed,
# so they go in on the log scale. Everything is standardized inside prcomp().
customers <- customers |>
  mutate(
    log_frequency = log(frequency),
    log_monetary = log(monetary),
    log_avg_basket = log(avg_basket),
    log_diversity = log(product_diversity)
  )

pca_variables <- c(
  "recency", "log_frequency", "log_monetary", "log_avg_basket",
  "log_diversity", "category_count", "weeks_active",
  "fresh_share", "drug_gm_share", "fuel_share",
  "private_label_share", "discount_share"
)

## ---- pca ----
customer_pca <- prcomp(customers[pca_variables], scale. = TRUE)

# the sign of a component is arbitrary and can come out flipped on another
# computer, so it is fixed here: PC1 goes up with frequency, PC2 with fuel
# share, PC3 with drug and general merchandise share, PC4 with fresh share
sign_variables <- c("log_frequency", "fuel_share", "drug_gm_share", "fresh_share")
for (i in 1:4) {
  if (customer_pca$rotation[sign_variables[i], i] < 0) {
    customer_pca$rotation[, i] <- -customer_pca$rotation[, i]
    customer_pca$x[, i] <- -customer_pca$x[, i]
  }
}

pca_variance <- tibble(
  component = paste0("PC", seq_along(customer_pca$sdev)),
  variance = customer_pca$sdev^2 / sum(customer_pca$sdev^2),
  cumulative = cumsum(variance)
)

pca_loadings <- as_tibble(customer_pca$rotation[, 1:4], rownames = "variable")

# the first four components have eigenvalues above 1
pca_scores <- as_tibble(customer_pca$x[, 1:4])
customers <- bind_cols(customers, pca_scores)

## ---- choose-k ----
set.seed(5146)

k_comparison <- map_dfr(2:6, function(k) {
  km <- kmeans(pca_scores, centers = k, nstart = 25)
  tibble(
    k = k,
    total_within_ss = km$tot.withinss,
    average_silhouette = mean(silhouette(km$cluster, dist(pca_scores))[, 3]),
    smallest_cluster = min(km$size),
    largest_cluster = max(km$size)
  )
})

## ---- stability ----
# adjusted Rand index: 1 means two runs put every customer in the same groups
adjusted_rand <- function(a, b) {
  tab <- table(a, b)
  n <- sum(tab)
  sum_cells <- sum(choose(tab, 2))
  sum_rows <- sum(choose(rowSums(tab), 2))
  sum_cols <- sum(choose(colSums(tab), 2))
  expected <- sum_rows * sum_cols / choose(n, 2)
  (sum_cells - expected) / ((sum_rows + sum_cols) / 2 - expected)
}

# ten different seeds for each k, once with a single random start and once
# with 25 starts (the setting used for the final model)
stability_for <- function(k, starts) {
  runs <- map(1:10, function(seed) {
    set.seed(seed)
    kmeans(pca_scores, centers = k, nstart = starts)$cluster
  })
  pairs <- combn(10, 2)
  median(map_dbl(seq_len(ncol(pairs)), function(i) {
    adjusted_rand(runs[[pairs[1, i]]], runs[[pairs[2, i]]])
  }))
}

stability <- tibble(k = 2:6) |>
  mutate(
    rand_index_one_start = map_dbl(k, stability_for, starts = 1),
    rand_index_25_starts = map_dbl(k, stability_for, starts = 25)
  )

k_comparison <- k_comparison |> left_join(stability, by = "k")

## ---- kmeans-final ----
set.seed(5146)
customer_kmeans <- kmeans(pca_scores, centers = 4, nstart = 25)
customers$cluster <- customer_kmeans$cluster

## ---- segment-profile ----
total_spend <- sum(customers$monetary)
total_customers <- nrow(customers)

cluster_profile <- customers |>
  group_by(cluster) |>
  summarise(
    customers = n(),
    share_of_customers = n() / total_customers,
    median_recency = median(recency),
    median_frequency = median(frequency),
    median_monetary = median(monetary),
    median_avg_basket = median(avg_basket),
    median_weeks_active = median(weeks_active),
    fresh_share = mean(fresh_share),
    drug_gm_share = mean(drug_gm_share),
    fuel_share = mean(fuel_share),
    private_label_share = mean(private_label_share),
    discount_share = mean(discount_share),
    share_of_spend = sum(monetary) / total_spend,
    PC1 = mean(PC1),
    PC2 = mean(PC2),
    PC3 = mean(PC3),
    PC4 = mean(PC4),
    return_rate = mean(retained),
    .groups = "drop"
  )

# names come from the profile, not from the cluster number, so a different
# random start cannot swap them
cluster_profile <- cluster_profile |>
  mutate(
    segment = case_when(
      fuel_share == max(fuel_share) ~ "Fuel and store-brand shoppers",
      median_recency == max(median_recency) ~ "Drifting occasional shoppers",
      median_frequency == max(median_frequency) ~ "Weekly regulars",
      TRUE ~ "Steady middle"
    )
  )

customers <- customers |>
  left_join(cluster_profile |> select(cluster, segment), by = "cluster") |>
  mutate(segment = factor(segment, levels = c(
    "Weekly regulars", "Steady middle",
    "Fuel and store-brand shoppers", "Drifting occasional shoppers"
  )))

## ---- split ----
# tidymodels wants the outcome as a factor. glm() models the second level,
# so "yes" goes second, and the yardstick functions below are told that the
# second level is the one that counts as an event.
customers <- customers |>
  mutate(returned = factor(if_else(retained == 1, "yes", "no"), levels = c("no", "yes")))

set.seed(5146)
customer_split <- initial_split(customers, prop = 0.75, strata = returned)
train_data <- training(customer_split)
test_data <- testing(customer_split)

## ---- models ----
# average basket is left out of every model: log(avg_basket) is exactly
# log(monetary) - log(frequency), so glm() cannot estimate it
model_formulas <- list(
  "RFM (recency, frequency, monetary)" =
    returned ~ recency + log_frequency + log_monetary,
  "All behavior variables" =
    returned ~ recency + log_frequency + log_monetary + log_diversity +
      category_count + weeks_active + fresh_share + drug_gm_share +
      fuel_share + private_label_share + discount_share,
  "PCA scores (PC1 to PC4)" =
    returned ~ PC1 + PC2 + PC3 + PC4,
  "RFM plus segment" =
    returned ~ recency + log_frequency + log_monetary + segment
)

logistic_model <- logistic_reg() |>
  set_engine("glm")

fitted_models <- map(model_formulas, function(model_formula) {
  logistic_model |> fit(model_formula, data = train_data)
})

model_comparison <- imap_dfr(fitted_models, function(model_fit, name) {
  probability <- predict(model_fit, new_data = test_data, type = "prob")$.pred_yes
  glm_fit <- extract_fit_engine(model_fit)
  fit_vif <- as.matrix(vif(glm_fit))
  tibble(
    model = name,
    terms = length(coef(glm_fit)) - 1,
    aic = AIC(glm_fit),
    test_auc = roc_auc_vec(test_data$returned, probability, event_level = "second"),
    largest_vif = max(fit_vif[, ncol(fit_vif)])
  )
})

retention_model <- fitted_models[["RFM (recency, frequency, monetary)"]]

## ---- family-size-check ----
# household size (family_size in the instructions) is only known for the
# households with demographics, so it is tested on those households alone
train_with_size <- train_data |>
  filter(!is.na(household_size))

rfm_without_size <- logistic_model |>
  fit(returned ~ recency + log_frequency + log_monetary, data = train_with_size) |>
  extract_fit_engine()

rfm_with_size <- logistic_model |>
  fit(returned ~ recency + log_frequency + log_monetary + household_size, data = train_with_size) |>
  extract_fit_engine()

family_size_test <- anova(rfm_without_size, rfm_with_size, test = "Chisq")

## ---- evaluation ----
test_data <- test_data |>
  mutate(probability = predict(retention_model, new_data = test_data, type = "prob")$.pred_yes)

cutoff_metrics <- metric_set(accuracy, sens, spec, precision)

classification_at <- function(cutoff) {
  predictions <- test_data |>
    mutate(predicted = factor(if_else(probability >= cutoff, "yes", "no"), levels = c("no", "yes")))
  counts <- conf_mat(predictions, truth = returned, estimate = predicted)$table
  cutoff_metrics(predictions, truth = returned, estimate = predicted, event_level = "second") |>
    select(.metric, .estimate) |>
    pivot_wider(names_from = .metric, values_from = .estimate) |>
    rename(sensitivity = sens, specificity = spec) |>
    mutate(
      cutoff = cutoff,
      true_positive = counts["yes", "yes"],
      false_positive = counts["yes", "no"],
      true_negative = counts["no", "no"],
      false_negative = counts["no", "yes"],
      .before = 1
    )
}

cutoff_table <- map_dfr(c(0.5, 0.7, 0.8, 0.86, 0.9), classification_at)

roc_points <- roc_curve(test_data, truth = returned, probability, event_level = "second")

calibration <- test_data |>
  mutate(probability_group = ntile(probability, 10)) |>
  group_by(probability_group) |>
  summarise(
    customers = n(),
    mean_predicted = mean(probability),
    observed_return = mean(retained),
    .groups = "drop"
  )

segment_performance <- test_data |>
  group_by(segment) |>
  summarise(
    customers = n(),
    non_returners = sum(retained == 0),
    observed_return = mean(retained),
    mean_predicted = mean(probability),
    auc = if (n_distinct(retained) == 2) roc_auc_vec(returned, probability, event_level = "second") else NA_real_,
    .groups = "drop"
  )

## ---- budget-inputs ----
customers <- customers |>
  mutate(probability = predict(retention_model, new_data = customers, type = "prob")$.pred_yes)

high_value_at_risk <- customers |>
  filter(monetary >= median(monetary), probability < 0.8)

segment_budget_inputs <- customers |>
  group_by(segment) |>
  summarise(
    customers = n(),
    predicted_return = mean(probability),
    median_spend = median(monetary),
    share_of_spend = sum(monetary) / total_spend,
    spend_at_risk = sum(monetary * (1 - probability)),
    .groups = "drop"
  ) |>
  mutate(share_of_spend_at_risk = spend_at_risk / sum(spend_at_risk))
