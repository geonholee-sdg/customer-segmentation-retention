# Who comes back, and where the marketing money should go
Geonho Lee
2026-12-02

- [Executive summary](#executive-summary)
- [Marketing strategy and the \$1 million budget
  allocation](#marketing-strategy-and-the-1-million-budget-allocation)
  - [My strategy: long-term customer
    value](#my-strategy-long-term-customer-value)
  - [The budget table](#the-budget-table)
  - [Why the money is split this way](#why-the-money-is-split-this-way)
- [Data and customer-level feature
  construction](#data-and-customer-level-feature-construction)
- [PCA and interpretation of customer-behavior
  dimensions](#pca-and-interpretation-of-customer-behavior-dimensions)
  - [What the four components mean](#what-the-four-components-mean)
- [K-means clustering and selection of
  k](#k-means-clustering-and-selection-of-k)
  - [My choice: k = 4](#my-choice-k--4)
- [From clusters to meaningful business
  segments](#from-clusters-to-meaningful-business-segments)
  - [Is there a lapsed high-value
    group?](#is-there-a-lapsed-high-value-group)
  - [Demographics and household size](#demographics-and-household-size)
- [Logistic regression for future
  return](#logistic-regression-for-future-return)
  - [Do PCA scores, segments or household size help? Is there
    multicollinearity?](#do-pca-scores-segments-or-household-size-help-is-there-multicollinearity)
  - [Confusion matrix and the cutoff](#confusion-matrix-and-the-cutoff)
  - [Does the model work for every
    segment?](#does-the-model-work-for-every-segment)
- [Answers to the ten questions](#answers-to-the-ten-questions)
- [Limitations](#limitations)
- [Packages](#packages)

## Executive summary

I built one row per household from the first nine months of 2017 and
asked who shops again in the last three. 2,325 households bought
something in the first nine months and 86% of them came back.

The households split into four groups. **Weekly regulars** (31% of
households) bring in 65% of the spending and almost all of them come
back. The **steady middle** (41%) shops every few weeks and has the most
room to grow. A small group of **fuel and store-brand shoppers** (7%)
mostly buys gas and private label items. **Drifting occasional
shoppers** (21%) bought once or twice and had not been back for months.

A logistic regression with just recency, frequency and spending ranks
households by their chance of returning with a test AUC of 0.87. Adding
the other behavior variables, the PCA scores or the segments barely
changes that.

The goal I chose for the budget is long-term customer value. My
recommendation is to put the largest share of the \$1 million into the
steady middle, protect the regulars without paying them for trips they
would make anyway, test fuel rewards on the fuel shoppers, and keep the
drifting group on cheap automated contact. Every segment keeps a random
control group so the campaign can show whether it caused any extra
purchases.

## Marketing strategy and the \$1 million budget allocation

### My strategy: long-term customer value

The instructions list three goals to choose from: maximize long-term
customer value, reduce customer churn, or minimize marketing costs. My
goal is long-term customer value, which here means more future spending
from the households that already bring the store money. I did not make
the other two the main goal. Reducing churn would send most of the money
to the drifting group, because they are the least likely to come back,
but they bring in only 2% of the spending. Minimizing marketing cost
does not fit a budget that is already set at \$1 million. The question
is where the money does the most good, not how little of it to spend.
Both still shape the plan: the regulars’ budget is there to keep them,
and the drifting group only gets cheap automated contact.

### The budget table

``` r
allocation <- tibble(
  segment = segment_order,
  allocation = c(250000, 550000, 100000, 100000),
  marketing_action = c(
    "Recognition, early access, personal offers; no blanket discounts",
    "Cross-sell into new departments, trip-frequency rewards",
    "Fuel rewards that unlock with an in-store purchase",
    "Automated email and app reminders, one reactivation offer"
  ),
  justification = c(
    "Two thirds of the spending, but almost all return anyway",
    "Biggest group, largest spend at risk, room to shop more often",
    "Largest baskets, already at the store, untested lever",
    "Lowest value and least likely to return; keep contact cheap"
  )
)

budget_table <- segment_budget_inputs |>
  left_join(allocation, by = "segment") |>
  mutate(percent_of_budget = allocation / sum(allocation))

budget_table |>
  transmute(
    Segment = segment,
    Customers = customers,
    `Predicted return rate` = pct(predicted_return),
    `Value measure` = pct(share_of_spend),
    `Marketing action` = marketing_action,
    Allocation = dollar(allocation),
    `Percent of budget` = pct(percent_of_budget),
    Justification = justification
  ) |>
  bind_rows(tibble(
    Segment = "**Total**",
    Customers = sum(budget_table$customers),
    Allocation = "**$1,000,000**",
    `Percent of budget` = "**100%**"
  )) |>
  kable()
```

| Segment | Customers | Predicted return rate | Value measure | Marketing action | Allocation | Percent of budget | Justification |
|:---|---:|:---|:---|:---|:---|:---|:---|
| Weekly regulars | 721 | 96% | 65% | Recognition, early access, personal offers; no blanket discounts | \$250,000 | 25% | Two thirds of the spending, but almost all return anyway |
| Steady middle | 957 | 89% | 23% | Cross-sell into new departments, trip-frequency rewards | \$550,000 | 55% | Biggest group, largest spend at risk, room to shop more often |
| Fuel and store-brand shoppers | 158 | 90% | 10% | Fuel rewards that unlock with an in-store purchase | \$100,000 | 10% | Largest baskets, already at the store, untested lever |
| Drifting occasional shoppers | 489 | 63% | 2% | Automated email and app reminders, one reactivation offer | \$100,000 | 10% | Lowest value and least likely to return; keep contact cheap |
| **Total** | 2325 |  |  |  | **\$1,000,000** | **100%** |  |

The value measure is each segment’s share of all the spending in the
nine month feature period. The data is a sample of transaction lines, so
the dollar amounts are small, but the shares between groups are what
matter here.

``` r
budget_table |>
  transmute(
    Segment = segment,
    `Median 9-month spend` = dollar(median_spend),
    `Share of spend at risk` = pct(share_of_spend_at_risk),
    `Budget per household` = dollar(allocation / customers, accuracy = 1)
  ) |>
  kable()
```

| Segment | Median 9-month spend | Share of spend at risk | Budget per household |
|:---|:---|:---|:---|
| Weekly regulars | \$132.82 | 37% | \$347 |
| Steady middle | \$36.34 | 38% | \$575 |
| Fuel and store-brand shoppers | \$93.17 | 11% | \$633 |
| Drifting occasional shoppers | \$6.95 | 13% | \$204 |

“Spend at risk” is each household’s spending times its predicted chance
of not coming back, added up by segment. It is a rough way to see where
lost revenue would come from.

### Why the money is split this way

**1. Why each segment got its share.** The steady middle gets \$550,000.
It is the largest group (957 households), it carries 38% of the spend at
risk, and its median household shops 9 times in nine months against 27
for the regulars, so there is a clear gap to close. The weekly regulars
get \$250,000 because they carry 65% of the spending and losing even a
few of them is expensive, but the money goes to recognition and relevant
offers rather than discounts. The fuel shoppers get \$100,000 for one
specific idea, fuel rewards that only unlock with an in-store purchase.
Per household that is the most of any group (\$633), because the group
is small and each household already spends a lot. Fuel rewards also cost
money every time they are used, so if the holdout comparison shows they
do not bring people inside, this is the first line I would cut. The
drifting group gets \$100,000 for automated reminders and one
reactivation offer.

**2. Why not equal.** An equal split would give each group \$250,000,
which is \$511 per drifting household and \$261 per steady middle
household. The drifting group brings in 2% of the spending, so that
would put the most money per person where the least revenue is. The
groups differ in value, in how likely they are to return and in what
would change their behavior, so the budget should differ too.

**3. Why the group most likely to return did not get the most.** The
weekly regulars have the highest predicted return rate, 96%. That is the
reason they should not get the most money. Almost all of them would shop
in the fourth quarter with no campaign at all, so most discounts sent to
them would pay for trips that were going to happen anyway. A high chance
of returning is not the same as a high chance that marketing changes
something.

**4. Actions.** These are in the table. The regulars get things that
feel like recognition, early access to sales and offers built from their
own baskets. The middle gets cross-selling into departments they do not
buy from yet, plus rewards for an extra trip a month. The fuel group
gets fuel points that are only good after an in-store purchase. The
drifting group gets low-cost email and app reminders and one well-timed
offer.

**5. How success is measured.** For each segment I would compare the
campaign group with its control group over the next quarter. Regulars:
return rate and spending per household, with discount cost subtracted.
Middle: trips per household and number of departments bought. Fuel
shoppers: share of households with at least one in-store basket.
Drifting: share of households that make any purchase within 60 days, and
cost per reactivated household.

**6. How to tell if the spending caused the purchases.** Randomly hold
out 10% of the households in every segment and send them nothing. After
the quarter, the difference between the campaign group and the holdout
group in return rate and spending is the effect of the campaign. Without
that holdout, the regulars would look like a huge success simply because
they always come back.

## Data and customer-level feature construction

The data is the Complete Journey sample from the `completejourney`
package: 75,000 transaction lines from 2017, the `products` table and
`demographics`. The unit of analysis is the household.

| Element | My definition |
|----|----|
| Unit of analysis | One household |
| Observation period | Jan 1 to Sep 30, 2017 |
| Holdout period | Oct 1 to Dec 31, 2017 |
| Outcome | `retained = 1` if the household has at least one transaction line in the holdout period |

``` r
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
```

The features, one row per household:

| Feature | How it is built |
|----|----|
| `recency` | days from the last purchase to Sep 30 |
| `frequency` | number of distinct baskets (shopping trips) |
| `monetary` | total sales value |
| `avg_basket` | monetary divided by frequency |
| `product_diversity` | distinct products |
| `category_count` | distinct product categories |
| `weeks_active` | distinct weeks with a purchase |
| `fresh_share`, `drug_gm_share`, `fuel_share` | share of spending in three department groups |
| `private_label_share` | share of spending on store brands |
| `discount_share` | discounts as a share of the full price paid |

For the product roll-up I grouped the departments into fresh food
(produce, meat, deli, seafood, salad bar, bakery and the small Chef
Shoppe department), drug and general merchandise (drug GM, cosmetics,
nutrition), fuel, and everything else as grocery. I used the `brand`
column to split national brands from the store’s private label.
Manufacturer IDs are just numbers with no names, so they do not say
anything a marketer could use.

``` r
customers |>
  select(recency, frequency, monetary, avg_basket, product_diversity, category_count, weeks_active) |>
  pivot_longer(everything(), names_to = "feature") |>
  group_by(feature) |>
  summarise(minimum = min(value), median = median(value), mean = mean(value), maximum = max(value)) |>
  kable(digits = 1)
```

| feature           | minimum | median | mean | maximum |
|:------------------|--------:|-------:|-----:|--------:|
| avg_basket        |     0.2 |    4.2 |  4.7 |    64.0 |
| category_count    |     1.0 |   14.0 | 17.1 |    78.0 |
| frequency         |     1.0 |   11.0 | 15.2 |   133.0 |
| monetary          |     0.3 |   47.7 | 74.3 |   796.5 |
| product_diversity |     1.0 |   16.0 | 22.5 |   142.0 |
| recency           |     0.0 |   16.0 | 38.7 |   270.0 |
| weeks_active      |     1.0 |   10.0 | 11.8 |    38.0 |

Two things about the data shaped what I could do:

- **It is a sample of lines, not of households.** The full data has 1.47
  million lines and the package sample has 75,000, about 5%. So a
  household’s “frequency” here is the number of its trips that made it
  into the sample, and a household that really did shop in October can
  look like it did not if none of its lines were sampled. I checked the
  full transactions file once with the code below (it downloads about 13
  MB, so it is not run in this report): there, 94% of households come
  back in the last quarter, compared with 86% in the sample. I kept the
  sample because the project is built on it, and because with 94%
  returning there would be very few non-returners to learn from. The
  thing being predicted is best read as “shows up in the sample again”,
  which is closely tied to how much a household shops.
- **Demographics cover only 801 of the 2,325 households.** Leaving out
  everyone without them would throw away two thirds of the data, so the
  PCA, the clusters and the model use only purchase behavior. Household
  size (the `family_size` in the instructions) is used below to describe
  the segments, and the logistic regression section checks whether it
  would help the model. The households with demographics are also not a
  random third: they are mostly the active shoppers (see the table at
  the end of the segment section).

``` r
full_transactions <- completejourney::get_transactions()

full_households <- full_transactions |>
  mutate(purchase_date = as.Date(transaction_timestamp, tz = "America/New_York")) |>
  group_by(household_id) |>
  summarise(
    in_feature_period = any(purchase_date <= as.Date("2017-09-30")),
    in_holdout = any(purchase_date >= as.Date("2017-10-01"))
  ) |>
  filter(in_feature_period)

mean(full_households$in_holdout)
```

## PCA and interpretation of customer-behavior dimensions

The skewed counts and dollars go in on the log scale, and every variable
is standardized so that dollars and shares are on the same footing.

``` r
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
```

``` r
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
```

``` r
factoextra::fviz_eig(customer_pca, addlabels = TRUE, ncp = 8) +
  labs(title = "Variance explained by each component")
```

<div id="fig-scree">

![](customer_segmentation_retention_files/figure-commonmark/fig-scree-1.png)

Figure 1: Share of variance explained by each principal component.

</div>

``` r
pca_variance |>
  slice_head(n = 6) |>
  mutate(variance = pct(variance), cumulative = pct(cumulative)) |>
  kable()
```

| component | variance | cumulative |
|:----------|:---------|:-----------|
| PC1       | 43%      | 43%        |
| PC2       | 14%      | 57%        |
| PC3       | 12%      | 69%        |
| PC4       | 9%       | 78%        |
| PC5       | 6%       | 84%        |
| PC6       | 5%       | 89%        |

``` r
pca_loadings |>
  kable(digits = 2)
```

| variable            |   PC1 |   PC2 |   PC3 |   PC4 |
|:--------------------|------:|------:|------:|------:|
| recency             | -0.29 |  0.09 |  0.03 |  0.00 |
| log_frequency       |  0.42 | -0.08 | -0.04 | -0.11 |
| log_monetary        |  0.42 |  0.07 |  0.07 |  0.11 |
| log_avg_basket      |  0.19 |  0.32 |  0.24 |  0.49 |
| log_diversity       |  0.43 | -0.08 | -0.02 | -0.05 |
| category_count      |  0.40 | -0.07 |  0.01 | -0.08 |
| weeks_active        |  0.41 | -0.08 | -0.01 | -0.14 |
| fresh_share         |  0.03 | -0.28 | -0.33 |  0.66 |
| drug_gm_share       | -0.02 | -0.04 |  0.66 | -0.27 |
| fuel_share          |  0.08 |  0.65 | -0.12 | -0.03 |
| private_label_share |  0.02 |  0.49 | -0.45 | -0.25 |
| discount_share      |  0.00 | -0.34 | -0.41 | -0.37 |

``` r
factoextra::fviz_pca_var(customer_pca, repel = TRUE, col.var = "steelblue") +
  labs(title = "How the variables load on PC1 and PC2")
```

<div id="fig-pca-variables">

![](customer_segmentation_retention_files/figure-commonmark/fig-pca-variables-1.png)

Figure 2: Loadings of the variables on the first two components.

</div>

The first four components have eigenvalues above 1 and explain 78% of
the variance, so I keep four. The sign of a component means nothing by
itself, so the code turns each one the same way every time: a high PC1
means more trips, a high PC2 more fuel, a high PC3 more drug and general
merchandise, and a high PC4 more fresh food.

### What the four components mean

- **PC1, engagement (43%).** Frequency, spending, product counts,
  categories and weeks active all load between 0.40 and 0.43, and
  recency loads -0.29. A household with a high PC1 shops often, recently
  and broadly. A household with a very negative PC1 barely shops. This
  is the “how much does this household use the store” axis, and it is
  why the raw variables say the same thing several times.
- **PC2, fuel and store brands (14%).** Fuel share (+0.65), private
  label share (+0.49) and average basket (+0.32) on one side, discount
  share (-0.34) and fresh share (-0.28) on the other. In the `products`
  table every fuel item is listed under the store’s private label, so
  fuel and store brands move together.
- **PC3, drug and general merchandise (12%).** Drug GM share loads
  +0.66, against private label (-0.45), discount (-0.41) and fresh share
  (-0.33).
- **PC4, fresh food and larger baskets (9%).** Fresh share (+0.66) and
  average basket (+0.49) on one side, discount share (-0.37) on the
  other.

PCA does not say which customers are good. PC1 is close to it, but only
because engagement and value happen to line up in this data.

## K-means clustering and selection of k

K-means runs on the four PCA scores. Using the scores instead of the
twelve raw variables keeps the engagement variables from being counted
five times.

``` r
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
```

``` r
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
```

``` r
k_comparison |>
  kable(
    digits = 3,
    col.names = c("k", "Total within SS", "Average silhouette", "Smallest cluster", "Largest cluster", "Rand index, 1 start", "Rand index, 25 starts")
  )
```

| k | Total within SS | Average silhouette | Smallest cluster | Largest cluster | Rand index, 1 start | Rand index, 25 starts |
|---:|---:|---:|---:|---:|---:|---:|
| 2 | 13767.889 | 0.325 | 1073 | 1252 | 1.000 | 1.000 |
| 3 | 11662.869 | 0.240 | 506 | 1022 | 1.000 | 1.000 |
| 4 | 9801.147 | 0.263 | 158 | 957 | 0.628 | 1.000 |
| 5 | 8521.951 | 0.267 | 158 | 894 | 0.632 | 0.996 |
| 6 | 7555.798 | 0.252 | 153 | 820 | 0.926 | 1.000 |

``` r
k_comparison |>
  select(k, `Total within SS` = total_within_ss, `Average silhouette` = average_silhouette) |>
  pivot_longer(-k) |>
  ggplot(aes(k, value)) +
  geom_line(color = "steelblue") +
  geom_point(color = "steelblue", size = 2) +
  facet_wrap(~name, scales = "free_y") +
  labs(title = "Elbow and silhouette", x = "k", y = NULL) +
  theme_minimal()
```

<div id="fig-elbow">

![](customer_segmentation_retention_files/figure-commonmark/fig-elbow-1.png)

Figure 3: Total within-cluster sum of squares and average silhouette for
k = 2 to 6.

</div>

### My choice: k = 4

- k = 2 has the best silhouette (0.325), but it only splits active from
  inactive households, which PC1 already does. Two groups cannot get
  four different actions.
- k = 4 has a higher silhouette than k = 3 and almost the same as k = 5
  (0.263 against 0.267). The elbow plot has no sharp bend. The within
  sum of squares drops by 2,105 from 2 to 3 clusters and by 1,862 from 3
  to 4, then by only 1,279 and 966, so the gain from each extra cluster
  gets clearly smaller after 4.
- The new group at k = 4 is the fuel and store-brand shoppers, which is
  a group with its own obvious action. At k = 5 the extra split pulls
  out a drug and general merchandise group (table below) with low
  spending and low return, which would get the same cheap treatment as
  the drifting group anyway.
- Every k = 4 cluster has at least 158 households (7%).
- With a single random start, k = 4 and k = 5 are the least stable
  (median adjusted Rand index about 0.63), so one start can land in a
  different local solution. With 25 starts, every seed I tried gave the
  same k = 4 grouping (index 1). The final model uses 25 starts.

``` r
set.seed(5146)
k5 <- kmeans(pca_scores, centers = 5, nstart = 25)

customers |>
  mutate(k5_cluster = k5$cluster) |>
  group_by(k5_cluster) |>
  summarise(
    households = n(),
    drug_gm_share = mean(drug_gm_share),
    median_spend = median(monetary),
    return_rate = mean(retained)
  ) |>
  arrange(desc(drug_gm_share)) |>
  kable(digits = 2, col.names = c("k = 5 cluster", "Households", "Drug GM share", "Median spend", "Return rate"))
```

| k = 5 cluster | Households | Drug GM share | Median spend | Return rate |
|--------------:|-----------:|--------------:|-------------:|------------:|
|             4 |        213 |          0.47 |        16.17 |        0.67 |
|             1 |        671 |          0.15 |       139.80 |        0.99 |
|             5 |        894 |          0.10 |        40.87 |        0.90 |
|             2 |        158 |          0.08 |        93.17 |        0.91 |
|             3 |        389 |          0.04 |         6.83 |        0.63 |

``` r
set.seed(5146)
customer_kmeans <- kmeans(pca_scores, centers = 4, nstart = 25)
customers$cluster <- customer_kmeans$cluster
```

``` r
customers |>
  ggplot(aes(PC1, PC2, color = segment)) +
  geom_point(alpha = 0.5, size = 1) +
  labs(
    title = "The four segments in PCA space",
    x = "PC1 (high = more engaged)",
    y = "PC2 (high = more fuel and store brands)",
    color = NULL
  ) +
  theme_minimal() +
  theme(legend.position = "bottom")
```

<div id="fig-clusters">

![](customer_segmentation_retention_files/figure-commonmark/fig-clusters-1.png)

Figure 4: Households on the first two principal components, colored by
segment.

</div>

## From clusters to meaningful business segments

``` r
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
```

``` r
household_sizes <- customers |>
  filter(!is.na(household_size)) |>
  group_by(segment) |>
  summarise(
    households_with_demographics = n(),
    one_person_households = mean(household_size == "1"),
    .groups = "drop"
  )

segment_table <- cluster_profile |>
  mutate(segment = factor(segment, levels = segment_order)) |>
  arrange(segment) |>
  left_join(household_sizes, by = "segment")

segment_table |>
  transmute(
    Segment = segment,
    Cluster = cluster,
    Customers = paste0(customers, " (", pct(share_of_customers), ")"),
    `Median recency (days)` = median_recency,
    `Median frequency (trips)` = median_frequency,
    `Median spend` = dollar(median_monetary),
    `Median basket` = dollar(median_avg_basket),
    `Fuel share` = pct(fuel_share),
    `Store-brand share` = pct(private_label_share),
    `Mean PC1` = round(PC1, 2),
    `Mean PC2` = round(PC2, 2),
    `Share of spend` = pct(share_of_spend),
    `Return rate` = pct(return_rate)
  ) |>
  kable()
```

| Segment | Cluster | Customers | Median recency (days) | Median frequency (trips) | Median spend | Median basket | Fuel share | Store-brand share | Mean PC1 | Mean PC2 | Share of spend | Return rate |
|:---|---:|:---|---:|---:|:---|:---|:---|:---|---:|---:|:---|:---|
| Weekly regulars | 1 | 721 (31%) | 6 | 27.0 | \$132.82 | \$4.89 | 4% | 26% | 2.46 | -0.29 | 65% | 99% |
| Steady middle | 3 | 957 (41%) | 20 | 9.0 | \$36.34 | \$3.98 | 0% | 24% | -0.36 | -0.33 | 23% | 87% |
| Fuel and store-brand shoppers | 2 | 158 (7%) | 11 | 14.5 | \$93.17 | \$6.81 | 45% | 60% | 0.99 | 3.40 | 10% | 91% |
| Drifting occasional shoppers | 4 | 489 (21%) | 89 | 2.0 | \$6.95 | \$2.87 | 0% | 25% | -3.23 | -0.02 | 2% | 62% |

| Segment | Evidence for the name | Likely needs and behavior | Proposed action |
|----|----|----|----|
| **Weekly regulars** | Most trips (median 27), active in a median of 21 of the roughly 39 weeks even in a 5% sample, last trip 6 days before the cutoff, highest PC1, 65% of all spending, 99% came back | This is their main store; they want it to stay easy and relevant | Recognition and early access, personal offers; avoid general discounts |
| **Steady middle** | Median 9 trips and \$36.34, PC1 close to average (-0.36), 87% came back | Use the store for part of their shopping and probably buy the rest elsewhere | Cross-sell into new departments, rewards for an extra trip |
| **Fuel and store-brand shoppers** | 45% of spending on fuel, 60% on store brands, largest baskets (\$6.81), highest PC2 | Come for gas, and close to half of their spending stays at the pump | Fuel rewards that unlock with an in-store purchase |
| **Drifting occasional shoppers** | Median 2 trips and \$6.95, last trip 89 days before the cutoff, lowest PC1, only 62% came back | Tried the store and did not make it a habit | Cheap automated reminders and one reactivation offer |

I named the segments from the profiles, and the code assigns the names
from the numbers (highest fuel share, highest recency, highest
frequency) rather than from the cluster number, so a different random
start cannot swap them.

### Is there a lapsed high-value group?

The project instructions list “lapsed high-potential customers” as one
possible segment. I looked for it directly: households with above-median
spending and a predicted return probability under 0.8. There are only 6
of them, spread across 3 segments, so in this data that group is not big
enough to fund on its own. They are handled inside their segments.

### Demographics and household size

The demographics, for the households that have them:

``` r
segment_table |>
  transmute(
    Segment = segment,
    `Households with demographics` = households_with_demographics,
    `Share of the segment` = pct(households_with_demographics / customers),
    `One-person households` = pct(one_person_households)
  ) |>
  kable()
```

| Segment | Households with demographics | Share of the segment | One-person households |
|:---|---:|:---|:---|
| Weekly regulars | 475 | 66% | 29% |
| Steady middle | 243 | 25% | 40% |
| Fuel and store-brand shoppers | 72 | 46% | 26% |
| Drifting occasional shoppers | 11 | 2% | 36% |

Demographics exist for 66% of the weekly regulars but only 2% of the
drifting group, so they say very little about the households that matter
most for retention. That is the other reason they are not in the model.

## Logistic regression for future return

The question: with what is known on Sep 30, what is the probability that
a household buys anything between Oct 1 and Dec 31? I split the
households 75/25 into training and test sets with `initial_split()`,
stratified by whether they returned, fit every model on the training set
with `logistic_reg()` and the `glm` engine, and scored it on the test
set.

``` r
# tidymodels wants the outcome as a factor. glm() models the second level,
# so "yes" goes second, and the yardstick functions below are told that the
# second level is the one that counts as an event.
customers <- customers |>
  mutate(returned = factor(if_else(retained == 1, "yes", "no"), levels = c("no", "yes")))

set.seed(5146)
customer_split <- initial_split(customers, prop = 0.75, strata = returned)
train_data <- training(customer_split)
test_data <- testing(customer_split)
```

``` r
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
```

``` r
model_comparison |>
  kable(digits = 3, col.names = c("Model", "Terms", "AIC", "Test AUC", "Largest VIF"))
```

| Model                              | Terms |      AIC | Test AUC | Largest VIF |
|:-----------------------------------|------:|---------:|---------:|------------:|
| RFM (recency, frequency, monetary) |     3 | 1165.440 |    0.871 |       4.891 |
| All behavior variables             |    11 | 1153.005 |    0.868 |      21.338 |
| PCA scores (PC1 to PC4)            |     4 | 1161.759 |    0.867 |       1.029 |
| RFM plus segment                   |     6 | 1150.545 |    0.873 |       2.214 |

``` r
tidy(retention_model) |>
  kable(digits = 4)
```

| term          | estimate | std.error | statistic | p.value |
|:--------------|---------:|----------:|----------:|--------:|
| (Intercept)   |   0.4720 |    0.2627 |    1.7965 |  0.0724 |
| recency       |  -0.0049 |    0.0014 |   -3.5259 |  0.0004 |
| log_frequency |   0.9514 |    0.1646 |    5.7819 |  0.0000 |
| log_monetary  |  -0.0536 |    0.1234 |   -0.4346 |  0.6639 |

### Do PCA scores, segments or household size help? Is there multicollinearity?

- The three-variable RFM model does as well as anything else on the test
  set (AUC 0.871).
- Putting in all eleven behavior variables does not help, and the
  variance inflation factors show why: frequency, product diversity,
  category count and weeks active measure the same thing, with VIFs up
  to 21.3. Average basket cannot go in at all, because log(average
  basket) is exactly log(spend) minus log(frequency), and `glm()`
  returns NA for it.
- Even in the RFM model, spending is not significant once frequency is
  in (VIF about 4.9). How often a household shops matters more for
  returning than how much it spends.
- The PCA scores fix the multicollinearity (largest VIF 1.03) but do not
  predict better.
- Adding the segment gives the lowest AIC and a test AUC of 0.873, a
  gain I would not trust with a test set of 582 households.
- Household size is only known for 801 households. On the 584 training
  households that have it, adding it to the RFM model raises the AIC
  from 115.7 to 118.1, and a likelihood ratio test gives p = 0.23. It
  does not help.

``` r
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
```

I use the RFM model to score households, since it is the simplest and
every coefficient is easy to explain.

``` r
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
```

### Confusion matrix and the cutoff

``` r
cutoff_table |>
  kable(
    digits = 3,
    col.names = c("Cutoff", "True positive", "False positive", "True negative", "False negative", "Accuracy", "Sensitivity", "Specificity", "Precision")
  )
```

| Cutoff | True positive | False positive | True negative | False negative | Accuracy | Sensitivity | Specificity | Precision |
|---:|---:|---:|---:|---:|---:|---:|---:|---:|
| 0.50 | 488 | 64 | 19 | 11 | 0.871 | 0.978 | 0.229 | 0.884 |
| 0.70 | 464 | 37 | 46 | 35 | 0.876 | 0.930 | 0.554 | 0.926 |
| 0.80 | 431 | 23 | 60 | 68 | 0.844 | 0.864 | 0.723 | 0.949 |
| 0.86 | 391 | 14 | 69 | 108 | 0.790 | 0.784 | 0.831 | 0.965 |
| 0.90 | 334 | 9 | 74 | 165 | 0.701 | 0.669 | 0.892 | 0.974 |

86% of the test households came back, so a cutoff of 0.5 calls almost
everyone a returner: accuracy is high, but only 19 of the 83
non-returners are caught (specificity 0.23). For marketing the costly
mistake is missing a household that is about to leave, so I would use a
cutoff near 0.8. There, 0.86 of returners and 0.72 of non-returners are
classified correctly, and when the model says a household will return it
is right 95% of the time. The 0.86 row uses the overall return rate as
the cutoff.

The confusion matrix at 0.8:

``` r
at_08 <- cutoff_table |> filter(cutoff == 0.8)
tibble(
  ` ` = c("Predicted to return", "Predicted not to return"),
  `Actually returned` = c(at_08$true_positive, at_08$false_negative),
  `Did not return` = c(at_08$false_positive, at_08$true_negative)
) |>
  kable()
```

|                         | Actually returned | Did not return |
|:------------------------|------------------:|---------------:|
| Predicted to return     |               431 |             23 |
| Predicted not to return |                68 |             60 |

``` r
autoplot(roc_points) +
  labs(title = paste0("ROC curve, test AUC = ", round(rfm_auc, 3)))
```

<div id="fig-roc">

![](customer_segmentation_retention_files/figure-commonmark/fig-roc-1.png)

Figure 5: ROC curve for the RFM model on the test set.

</div>

``` r
calibration |>
  ggplot(aes(mean_predicted, observed_return)) +
  geom_abline(linetype = "dashed", color = "grey60") +
  geom_point(aes(size = customers), color = "firebrick") +
  geom_line(color = "firebrick") +
  coord_equal(xlim = c(0.3, 1), ylim = c(0.3, 1)) +
  labs(title = "Calibration", x = "Mean predicted probability", y = "Observed return rate", size = "Households") +
  theme_minimal()
```

<div id="fig-calibration">

![](customer_segmentation_retention_files/figure-commonmark/fig-calibration-1.png)

Figure 6: Mean predicted probability against the observed return rate,
test households in ten groups of predicted probability.

</div>

The calibration is reasonable. The lowest group is predicted at 47% and
returned at 37%, so the model is a little too hopeful about the least
active households. In the top half the predictions are slightly low.

### Does the model work for every segment?

``` r
segment_performance |>
  mutate(observed_return = pct(observed_return), mean_predicted = pct(mean_predicted)) |>
  kable(digits = 3, col.names = c("Segment", "Test households", "Non-returners", "Observed return", "Mean predicted", "AUC within segment"))
```

| Segment | Test households | Non-returners | Observed return | Mean predicted | AUC within segment |
|:---|---:|---:|:---|:---|---:|
| Weekly regulars | 187 | 2 | 99% | 96% | 0.697 |
| Steady middle | 233 | 24 | 90% | 89% | 0.783 |
| Fuel and store-brand shoppers | 39 | 4 | 90% | 91% | 0.564 |
| Drifting occasional shoppers | 123 | 53 | 57% | 61% | 0.736 |

The predicted and observed return rates are close in every segment. The
biggest gap is in the drifting group, 61% predicted against 57%
observed. Inside a segment the ranking is weaker, because most of the
difference between households is already the difference between
segments. Within the weekly regulars only 2 test households failed to
return, so their AUC is based on almost nothing. Within the drifting
group, where the model matters most, the AUC is 0.74. The fuel shoppers
have 4 non-returners in the test set, which is too few to judge.

## Answers to the ten questions

1.  **What does PC1 represent?** Engagement. Frequency, spending,
    product counts, categories and active weeks all load between 0.40
    and 0.43, recency loads -0.29, and the weekly regulars have the
    highest average PC1 while the drifting shoppers have the lowest.
2.  **Why k = 4?** Better silhouette than 3, about the same as 5, stable
    with 25 starts, smallest group 158 households, and four groups that
    each get a different action.
3.  **How are the segments different from the clusters?** The clusters
    are groups of points in PCA space. The segments add a name, the
    value and return numbers, and an action, and I checked whether a
    group that k-means did not find (high value but likely to leave) was
    worth its own line. It was not.
4.  **Most valuable, most growth?** The weekly regulars bring in 65% of
    the spending. The steady middle has the most room to grow.
5.  **Who is most likely to return?** Households that shopped recently
    and often: the weekly regulars, predicted at 96%.
6.  **Why not spend the most on them?** Because they would come back
    anyway, so the extra money buys very little.
7.  **Why not equal?** The segments differ in value, risk and what would
    change their behavior. Equal shares would put the most money per
    household into the group that spends the least.
8.  **Assumptions.** That the middle responds to cross-selling, that
    fuel rewards can pull people inside, that the sample’s patterns hold
    for the full customer base, and that a dollar of marketing costs
    about the same to deliver in every segment.
9.  **What would help.** Campaign response history, profit margins
    instead of sales, demographics for every household, and the full
    transaction data for the final scoring.
10. **Experiment.** A random 10% holdout in every segment, compared with
    the campaign group after one quarter on return rate and spending.

## Limitations

- The transactions are a 5% sample of lines, so “returned” partly
  measures how much a household shops. With the full data, 94% of
  households return.
- Spending is sales value, not profit. A segment that buys mostly fuel
  and store brands may have very different margins.
- Demographics cover a third of the households, so they describe the
  segments but are not in the model.
- The budget split is a judgment based on the evidence above, not an
  optimization. The holdout groups are what would show whether it was
  right.

## Packages

``` r
package_names <- c("completejourney", "tidyverse", "tidymodels", "rsample", "parsnip", "yardstick", "factoextra", "cluster", "car", "knitr", "scales")
package_versions <- map_chr(package_names, function(package) {
  if (requireNamespace(package, quietly = TRUE)) as.character(packageVersion(package)) else "not installed"
})
tibble(package = package_names, version = package_versions) |>
  kable(col.names = c("Package", "Version"))
```

| Package         | Version |
|:----------------|:--------|
| completejourney | 1.1.1   |
| tidyverse       | 2.0.0   |
| tidymodels      | 1.5.0   |
| rsample         | 1.3.2   |
| parsnip         | 1.7.0   |
| yardstick       | 1.5.0   |
| factoextra      | 2.2.0   |
| cluster         | 2.1.8.2 |
| car             | 3.1.5   |
| knitr           | 1.51    |
| scales          | 1.4.0   |

From tidymodels, `rsample` does the training and test split, `parsnip`
fits the logistic regression with the `glm` engine, and `yardstick`
computes the confusion matrix, sensitivity, specificity, precision and
the ROC curve. `cluster` and `car` are the two packages beyond the
project’s list: `cluster` has `silhouette()` for the average silhouette
width, and `car` has `vif()` for the variance inflation factors. R
4.6.1.
