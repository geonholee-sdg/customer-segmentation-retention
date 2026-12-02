# Who comes back, and where the marketing money should go

Math 167R, Project 3. Geonho Lee.

**What kinds of customers does a grocery retailer have, which of them will shop again, and how should it split a \$1,000,000 marketing budget between them?**

**[Read the full report](customer_segmentation_retention.md)** (renders right here on GitHub, with every table and figure). The same report as one self contained HTML file is [`customer_segmentation_retention.html`](customer_segmentation_retention.html); download it to view it in a browser.

## Executive summary

2,325 households bought something between January and September 2017, and 86% of them bought again between October and December. PCA and k-means split them into four segments. Weekly regulars are 31% of households and 65% of the spending, and almost all of them come back. The steady middle is the largest group and has the most room to grow. A small group mostly buys fuel and store brands, and about a fifth of households are drifting away. The goal I chose is long-term customer value, so the biggest share of the budget goes to the steady middle, not to the regulars, because the regulars would come back without it.

## Main findings

1. **Being likely to return is not the same as being worth more marketing.** The weekly regulars have a 96% predicted return rate. Discounts sent to them mostly pay for trips they were going to make anyway, so they get recognition and personal offers, not the biggest budget.
2. **How often a household shops predicts returning better than how much it spends.** In the logistic regression, recency and frequency carry the model and spending adds nothing once frequency is in. Three variables do as well as eleven (test AUC 0.87).
3. **The "lapsed big spender" is rare here.** Only 6 households spent above the median and had a predicted return probability below 0.8, too few for their own budget line.

## The \$1,000,000 budget

| Segment | Households | Predicted return | Share of spending | Action | Budget |
|:---|---:|---:|---:|:---|---:|
| Weekly regulars | 721 | 96% | 65% | Recognition, early access, personal offers; no blanket discounts | \$250,000 |
| Steady middle | 957 | 89% | 23% | Cross-sell into new departments, trip-frequency rewards | \$550,000 |
| Fuel and store-brand shoppers | 158 | 90% | 10% | Fuel rewards that unlock with an in-store purchase | \$100,000 |
| Drifting occasional shoppers | 489 | 63% | 2% | Automated email and app reminders, one reactivation offer | \$100,000 |
| **Total** | **2,325** | | | | **\$1,000,000** |

Every segment keeps a random 10% holdout that gets no campaign, so the result can be measured as the difference between the two groups.

![The four segments on the first two principal components](customer_segmentation_retention_files/figure-commonmark/fig-clusters-1.png)

## What the report does

1. Builds one row per household from the first nine months of 2017 (`R/build_customers.R`): recency, frequency, spending, basket size, product and category counts, weeks active, and spending shares for fresh food, drug and general merchandise, fuel and store brands. A household counts as retained if it buys anything from October to December.
2. Runs PCA on twelve behavior variables and keeps four components: engagement, fuel and store brands, drug and general merchandise, and fresh food with larger baskets.
3. Compares k-means for k = 2 to 6 on the elbow, the average silhouette, cluster sizes and stability across random starts, and picks k = 4.
4. Turns the four clusters into named segments, with the evidence for each name and an action for each segment.
5. Fits four logistic regressions with tidymodels, checks whether PCA scores, segments or household size help and whether there is multicollinearity, and evaluates the chosen model on held-out households.
6. Splits the \$1,000,000 budget and explains how to tell whether the spending caused any extra purchases.

## Data

The data comes from the [`completejourney`](https://cran.r-project.org/package=completejourney) R package: the 75,000-line `transactions_sample`, `products` and `demographics`. Nothing has to be downloaded by hand. The report explains two limits of the data: the transactions are a 5% sample of lines, and demographics exist for only 801 households.

## Files

| Path | What it is |
|:---|:---|
| `customer_segmentation_retention.qmd` | the report source |
| `customer_segmentation_retention.md` | the rendered report, readable on GitHub |
| `customer_segmentation_retention.html` | the rendered report as one self contained HTML file |
| `customer_segmentation_retention_files/` | the figures the rendered report uses |
| `R/build_customers.R` | builds the household table from the transactions and saves `data/customers.rds` |
| `R/analysis.R` | PCA, k-means, segment profiles, logistic regression and budget inputs |
| `data/customers.rds` | the household table, one row per household |
| `customer-segmentation-retention.Rproj` | the RStudio project |
| `.gitignore` | GitHub Desktop's R template, plus `.DS_Store` and `.quarto/` |

## How to run it

1. Open `customer-segmentation-retention.Rproj` in RStudio.
2. Install the packages once:

   ```r
   install.packages(c("completejourney", "tidyverse", "tidymodels", "factoextra", "car"))
   ```

3. Build the household table (takes a few seconds). `data/customers.rds` is already committed, so this step is only needed to rebuild it:

   ```r
   source("R/build_customers.R")
   ```

4. In the Terminal, render the report. This writes both the `.md` and the `.html`:

   ```
   quarto render customer_segmentation_retention.qmd
   ```

The report runs `R/analysis.R` at the start, so the numbers in the text, the tables and the figures all come from the same run. The k-means starts and the training and test split use `set.seed(5146)`, so a new render gives the same numbers.

## How the git history is organized

There is one branch, `main`. After the first commit, which GitHub Desktop makes when the repository is created, the commits follow the order of the work:

1. **set up project and build household table**: the RStudio project, `.gitignore`, `R/build_customers.R` and `data/customers.rds`
2. **add pca, k-means, logistic regression and report**: `R/analysis.R`, the `.qmd` and the rendered `.md`, `.html` and figures
3. **add readme**: this file

The code that does the work lives in `R/`, and the report only shows and explains its results, so a change to the analysis happens in one place.
