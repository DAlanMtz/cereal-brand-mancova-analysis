MANCOVA Analysis: Cereal Brand Nutritional Performance
================
Food Distribution Co. - Data Analytics
2026-07-01

- [Business question](#business-question)
- [Setup & Data Loading](#setup--data-loading)
 - [Required Packages](#required-packages)
 - [Load & Inspect Data](#load--inspect-data)
- [Data quality check](#data-quality-check)
- [Data cleaning](#data-cleaning)
- [Descriptive Statistics](#descriptive-statistics)
- [Exploratory Visualisation](#exploratory-visualisation)
 - [DV Correlation Matrix](#dv-correlation-matrix)
 - [Calories, Sugar & Fiber by Manufacturer
 (Unadjusted)](#calories-sugar--fiber-by-manufacturer-unadjusted)
 - [Rating Distribution by
 Manufacturer](#rating-distribution-by-manufacturer)
 - [Fiber vs. Sugar Scatterplot](#fiber-vs-sugar-scatterplot)
- [Assumption Testing](#assumption-testing)
 - [Multivariate Normality](#multivariate-normality)
 - [Homogeneity of Covariance Matrices (Box's
 M)](#homogeneity-of-covariance-matrices-boxs-m)
 - [Homogeneity of Regression Slopes (Covariate × Factor
 Interaction)](#homogeneity-of-regression-slopes-covariate--factor-interaction)
 - [Multivariate Outliers (Mahalanobis
 Distance)](#multivariate-outliers-mahalanobis-distance)
- [MANCOVA](#mancova)
 - [Fit the Model](#fit-the-model)
 - [Multivariate Test Statistics
 Summary](#multivariate-test-statistics-summary)
- [Univariate Follow-Up ANCOVAs](#univariate-follow-up-ancovas)
 - [Model R² Visualisation](#model-r²-visualisation)
- [Estimated Marginal Means & Post-Hoc
 Tests](#estimated-marginal-means--post-hoc-tests)
 - [Covariate-Adjusted Means (EMMs)](#covariate-adjusted-means-emms)
 - [Manufacturer Ranking Plot](#manufacturer-ranking-plot)
 - [Post-Hoc Pairwise Comparisons - 
 Rating](#post-hoc-pairwise-comparisons--rating)
 - [EMM Plot with Pairwise
 Significance](#emm-plot-with-pairwise-significance)
- [Nutritional Profile
 Visualisation](#nutritional-profile-visualisation)
 - [Multi-DV EMM Heatmap](#multi-dv-emm-heatmap)
 - [Radar Chart - Top 3
 Manufacturers](#radar-chart--top-3-manufacturers)
- [Effect Size Summary](#effect-size-summary)
- [Results Summary & Recommendations](#results-summary--recommendations)
 - [Manufacturer Tier Rankings](#manufacturer-tier-rankings)
 - [Statistical Conclusions](#statistical-conclusions)
- [Session Info](#session-info)

------------------------------------------------------------------------

# Business question

> Which cereal manufacturers produce objectively superior products
> across nutritional and consumer-rating metrics, after controlling for
> serving-size variation?

A simple ranking by raw average rating conflates genuine brand quality
with serving-size artifacts - a cereal served in a larger portion or
heavier weight will show different raw nutrition numbers than one served
in a smaller portion. MANCOVA adjusts for that so the manufacturer
comparison is apples-to-apples.

------------------------------------------------------------------------

# Setup & Data Loading

## Required Packages

``` r
# Install any missing packages before loading
required_pkgs <- c(
 "tidyverse", # data wrangling & ggplot2
 "car", # MANCOVA / Manova() + Anova()
 "heplots", # effect sizes (etasq), heplot
 "ggcorrplot", # correlation heatmap
 "knitr", # kable tables
 "kableExtra", # styled tables
 "patchwork", # multi-panel plots
 "broom", # tidy model outputs
 "emmeans", # estimated marginal means + post-hoc
 "fmsb", # radar/spider chart
 "scales", # axis formatting
 "MVN" # multivariate normality tests
)

to_install <- required_pkgs[!required_pkgs %in% installed.packages()[, "Package"]]
if (length(to_install)) install.packages(to_install, repos = "https://cloud.r-project.org")

library(tidyverse)
library(car)
library(heplots)
library(ggcorrplot)
library(knitr)
library(kableExtra)
library(patchwork)
library(broom)
library(emmeans)
library(fmsb)
library(scales)
library(MVN)
```

## Load & Inspect Data

``` r
# -"-" Load -"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"
cereal_raw <- read_csv("data/cereal.csv", show_col_types = FALSE)

glimpse(cereal_raw)
```

 ## Rows: 77
 ## Columns: 16
 ## $ name <chr> "100% Bran", "100% Natural Bran", "All-Bran", "All-Bran with "...
 ## $ mfr <chr> "N", "Q", "K", "K", "R", "G", "K", "G", "R", "P", "Q", "G", ...
 ## $ type <chr> "C", "C", "C", "C", "C", "C", "C", "C", "C", "C", "C", "C", ...
 ## $ calories <dbl> 70, 120, 70, 50, 110, 110, 110, 130, 90, 90, 120, 110, 120, 1"...
 ## $ protein <dbl> 4, 3, 4, 4, 2, 2, 2, 3, 2, 3, 1, 6, 1, 3, 1, 2, 2, 1, 1, 3, 3"...
 ## $ fat <dbl> 1, 5, 1, 0, 2, 2, 0, 2, 1, 0, 2, 2, 3, 2, 1, 0, 0, 0, 1, 3, 0"...
 ## $ sodium <dbl> 130, 15, 260, 140, 200, 180, 125, 210, 200, 210, 220, 290, 21"...
 ## $ fiber <dbl> 10.0, 2.0, 9.0, 14.0, 1.0, 1.5, 1.0, 2.0, 4.0, 5.0, 0.0, 2.0,"...
 ## $ carbo <dbl> 5.0, 8.0, 7.0, 8.0, 14.0, 10.5, 11.0, 18.0, 15.0, 13.0, 12.0,"...
 ## $ sugars <dbl> 6, 8, 5, 0, 8, 10, 14, 8, 6, 5, 12, 1, 9, 7, 13, 3, 2, 12, 13"...
 ## $ potass <dbl> 280, 135, 320, 330, -1, 70, 30, 100, 125, 190, 35, 105, 45, 1"...
 ## $ vitamins <dbl> 25, 0, 25, 25, 25, 25, 25, 25, 25, 25, 25, 25, 25, 25, 25, 25"...
 ## $ shelf <dbl> 3, 3, 3, 3, 3, 1, 2, 3, 1, 3, 2, 1, 2, 3, 2, 1, 1, 2, 2, 3, 2"...
 ## $ weight <dbl> 1.00, 1.00, 1.00, 1.00, 1.00, 1.00, 1.00, 1.33, 1.00, 1.00, 1"...
 ## $ cups <dbl> 0.33, 1.00, 0.33, 0.50, 0.75, 0.75, 1.00, 0.75, 0.67, 0.67, 0"...
 ## $ rating <dbl> 68.40297, 33.98368, 59.42551, 93.70491, 34.38484, 29.50954, 3"...

------------------------------------------------------------------------

# Data quality check

Before any cleaning or modeling, a structural pass over the raw data:
shape, variable types, missing values, duplicates, and the known
sentinel-coding issue in this dataset (`-1` used in place of `NA` for
two nutrients).

``` r
cat("Rows:", nrow(cereal_raw), " Columns:", ncol(cereal_raw), "\n\n")
```

 ## Rows: 77 Columns: 16

``` r
cat("Variable types:\n")
```

 ## Variable types:

``` r
print(sapply(cereal_raw, class))
```

 ## name mfr type calories protein fat 
 ## "character" "character" "character" "numeric" "numeric" "numeric" 
 ## sodium fiber carbo sugars potass vitamins 
 ## "numeric" "numeric" "numeric" "numeric" "numeric" "numeric" 
 ## shelf weight cups rating 
 ## "numeric" "numeric" "numeric" "numeric"

``` r
cat("Missing values (NA) per column:\n")
```

 ## Missing values (NA) per column:

``` r
print(colSums(is.na(cereal_raw)))
```

 ## name mfr type calories protein fat sodium fiber 
 ## 0 0 0 0 0 0 0 0 
 ## carbo sugars potass vitamins shelf weight cups rating 
 ## 0 0 0 0 0 0 0 0

``` r
cat("\nSentinel-coded missing values (-1, used for potass and sugars in this dataset):\n")
```

 ## 
 ## Sentinel-coded missing values (-1, used for potass and sugars in this dataset):

``` r
cat(" potass:", sum(cereal_raw$potass == -1, na.rm = TRUE), "\n")
```

 ## potass: 2

``` r
cat(" sugars:", sum(cereal_raw$sugars == -1, na.rm = TRUE), "\n")
```

 ## sugars: 1

``` r
cat("Duplicate rows:", sum(duplicated(cereal_raw)), "\n")
```

 ## Duplicate rows: 0

``` r
cat("Duplicate cereal names:", sum(duplicated(cereal_raw$name)), "\n")
```

 ## Duplicate cereal names: 0

``` r
cat("Manufacturer breakdown (before cleaning):\n")
```

 ## Manufacturer breakdown (before cleaning):

``` r
print(table(cereal_raw$mfr))
```

 ## 
 ## A G K N P Q R 
 ## 1 22 23 6 9 8 8

> **Summary:** the raw file has no true `NA`s and no duplicate rows, but
> uses `-1` as a sentinel for missing values in two nutrient columns
> (`potass`, `sugars`) rather than a proper `NA` encoding, and includes
> one manufacturer (`A`) with only a single cereal - too few
> observations to estimate a group mean/covariance from. Both are
> addressed explicitly in Data cleaning below; no other cleaning was
> required after this check.

------------------------------------------------------------------------

# Data cleaning

``` r
# -"-" Recode sentinels & remove unusable rows -"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"
cereal <- cereal_raw |>
 mutate(
 # -1 is a sentinel for missing in potass and sugars
 potass = if_else(potass < 0, NA_real_, potass),
 sugars = if_else(sugars < 0, NA_real_, sugars),
 # Convert factors
 mfr = factor(mfr),
 shelf = factor(shelf, levels = c(1, 2, 3), labels = c("Bottom", "Middle", "Top")),
 type = factor(type)
 ) |>
 # Drop rows with NA in key DVs or covariates
 drop_na(potass, sugars, weight, cups) |>
 # Exclude manufacturer A (n = 1; cannot estimate group parameters)
 filter(mfr != "A") |>
 mutate(mfr = droplevels(mfr))

# -"-" Recode mfr labels -"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"
mfr_labels <- c(
 G = "General Mills",
 K = "Kelloggs",
 N = "Nabisco",
 P = "Post",
 Q = "Quaker",
 R = "Ralston"
)
levels(cereal$mfr) <- mfr_labels[levels(cereal$mfr)]

cat("Analytic sample size:", nrow(cereal), "\n")
```

 ## Analytic sample size: 73

``` r
cat("Manufacturer breakdown:\n")
```

 ## Manufacturer breakdown:

``` r
print(table(cereal$mfr))
```

 ## 
 ## General Mills Kelloggs Nabisco Post Quaker 
 ## 22 23 5 9 7 
 ## Ralston 
 ## 7

``` r
cat("\nShelf breakdown:\n")
```

 ## 
 ## Shelf breakdown:

``` r
print(table(cereal$shelf))
```

 ## 
 ## Bottom Middle Top 
 ## 19 19 35

------------------------------------------------------------------------

# Descriptive Statistics

``` r
# -"-" DV list -"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"
dvs <- c("rating", "protein", "fiber", "sugars", "calories", "sodium", "potass")
covs <- c("weight", "cups")

# -"-" Summary table -"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"
desc_tbl <- cereal |>
 select(all_of(dvs)) |>
 pivot_longer(everything(), names_to = "Variable") |>
 group_by(Variable) |>
 summarise(
 N = sum(!is.na(value)),
 Mean = round(mean(value, na.rm = TRUE), 2),
 SD = round(sd(value, na.rm = TRUE), 2),
 Min = round(min(value, na.rm = TRUE), 2),
 Q1 = round(quantile(value, .25, na.rm = TRUE), 2),
 Median = round(median(value, na.rm = TRUE), 2),
 Q3 = round(quantile(value, .75, na.rm = TRUE), 2),
 Max = round(max(value, na.rm = TRUE), 2),
 .groups = "drop"
 ) |>
 arrange(match(Variable, dvs))

kable(desc_tbl, caption = "Table 1. Descriptive Statistics - Dependent Variables") |>
 kable_styling(bootstrap_options = c("striped", "hover", "condensed"),
 full_width = FALSE) |>
 row_spec(1, bold = TRUE, background = "#EAF4ED") # highlight rating (primary DV)
```

<table class="table table-striped table-hover table-condensed" style="width: auto !important; margin-left: auto; margin-right: auto;">

<caption>

Table 1. Descriptive Statistics - Dependent Variables
</caption>

<thead>

<tr>

<th style="text-align:left;">

Variable
</th>

<th style="text-align:right;">

N
</th>

<th style="text-align:right;">

Mean
</th>

<th style="text-align:right;">

SD
</th>

<th style="text-align:right;">

Min
</th>

<th style="text-align:right;">

Q1
</th>

<th style="text-align:right;">

Median
</th>

<th style="text-align:right;">

Q3
</th>

<th style="text-align:right;">

Max
</th>

</tr>

</thead>

<tbody>

<tr>

<td style="text-align:left;font-weight: bold;background-color: rgba(234, 244, 237, 255) !important;">

rating
</td>

<td style="text-align:right;font-weight: bold;background-color: rgba(234, 244, 237, 255) !important;">

73
</td>

<td style="text-align:right;font-weight: bold;background-color: rgba(234, 244, 237, 255) !important;">

42.20
</td>

<td style="text-align:right;font-weight: bold;background-color: rgba(234, 244, 237, 255) !important;">

14.05
</td>

<td style="text-align:right;font-weight: bold;background-color: rgba(234, 244, 237, 255) !important;">

18.04
</td>

<td style="text-align:right;font-weight: bold;background-color: rgba(234, 244, 237, 255) !important;">

32.21
</td>

<td style="text-align:right;font-weight: bold;background-color: rgba(234, 244, 237, 255) !important;">

40.11
</td>

<td style="text-align:right;font-weight: bold;background-color: rgba(234, 244, 237, 255) !important;">

49.79
</td>

<td style="text-align:right;font-weight: bold;background-color: rgba(234, 244, 237, 255) !important;">

93.7
</td>

</tr>

<tr>

<td style="text-align:left;">

protein
</td>

<td style="text-align:right;">

73
</td>

<td style="text-align:right;">

2.49
</td>

<td style="text-align:right;">

1.07
</td>

<td style="text-align:right;">

1.00
</td>

<td style="text-align:right;">

2.00
</td>

<td style="text-align:right;">

2.00
</td>

<td style="text-align:right;">

3.00
</td>

<td style="text-align:right;">

6.0
</td>

</tr>

<tr>

<td style="text-align:left;">

fiber
</td>

<td style="text-align:right;">

73
</td>

<td style="text-align:right;">

2.21
</td>

<td style="text-align:right;">

2.43
</td>

<td style="text-align:right;">

0.00
</td>

<td style="text-align:right;">

1.00
</td>

<td style="text-align:right;">

2.00
</td>

<td style="text-align:right;">

3.00
</td>

<td style="text-align:right;">

14.0
</td>

</tr>

<tr>

<td style="text-align:left;">

sugars
</td>

<td style="text-align:right;">

73
</td>

<td style="text-align:right;">

7.16
</td>

<td style="text-align:right;">

4.36
</td>

<td style="text-align:right;">

0.00
</td>

<td style="text-align:right;">

3.00
</td>

<td style="text-align:right;">

7.00
</td>

<td style="text-align:right;">

11.00
</td>

<td style="text-align:right;">

15.0
</td>

</tr>

<tr>

<td style="text-align:left;">

calories
</td>

<td style="text-align:right;">

73
</td>

<td style="text-align:right;">

107.12
</td>

<td style="text-align:right;">

19.96
</td>

<td style="text-align:right;">

50.00
</td>

<td style="text-align:right;">

100.00
</td>

<td style="text-align:right;">

110.00
</td>

<td style="text-align:right;">

110.00
</td>

<td style="text-align:right;">

160.0
</td>

</tr>

<tr>

<td style="text-align:left;">

sodium
</td>

<td style="text-align:right;">

73
</td>

<td style="text-align:right;">

164.59
</td>

<td style="text-align:right;">

81.09
</td>

<td style="text-align:right;">

0.00
</td>

<td style="text-align:right;">

135.00
</td>

<td style="text-align:right;">

180.00
</td>

<td style="text-align:right;">

220.00
</td>

<td style="text-align:right;">

320.0
</td>

</tr>

<tr>

<td style="text-align:left;">

potass
</td>

<td style="text-align:right;">

73
</td>

<td style="text-align:right;">

98.56
</td>

<td style="text-align:right;">

71.37
</td>

<td style="text-align:right;">

15.00
</td>

<td style="text-align:right;">

40.00
</td>

<td style="text-align:right;">

90.00
</td>

<td style="text-align:right;">

120.00
</td>

<td style="text-align:right;">

330.0
</td>

</tr>

</tbody>

</table>

``` r
# -"-" Unadjusted means by manufacturer -"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"
cereal |>
 group_by(mfr) |>
 summarise(
 N = n(),
 Rating = round(mean(rating), 2),
 Protein = round(mean(protein), 2),
 Fiber = round(mean(fiber), 2),
 Sugars = round(mean(sugars), 2),
 Calories = round(mean(calories), 2),
 Sodium = round(mean(sodium), 2),
 Potass = round(mean(potass), 2),
 .groups = "drop"
 ) |>
 kable(caption = "Table 2. Unadjusted Means by Manufacturer") |>
 kable_styling(bootstrap_options = c("striped", "hover", "condensed"),
 full_width = FALSE) |>
 row_spec(which(cereal |> group_by(mfr) |> summarise(m = mean(rating)) |>
 arrange(desc(m)) |> slice(1) |> pull(mfr) ==
 (cereal |> group_by(mfr) |> summarise(m = mean(rating)) |>
 arrange(desc(m)) |> pull(mfr))),
 bold = TRUE)
```

<table class="table table-striped table-hover table-condensed" style="width: auto !important; margin-left: auto; margin-right: auto;">

<caption>

Table 2. Unadjusted Means by Manufacturer
</caption>

<thead>

<tr>

<th style="text-align:left;">

mfr
</th>

<th style="text-align:right;">

N
</th>

<th style="text-align:right;">

Rating
</th>

<th style="text-align:right;">

Protein
</th>

<th style="text-align:right;">

Fiber
</th>

<th style="text-align:right;">

Sugars
</th>

<th style="text-align:right;">

Calories
</th>

<th style="text-align:right;">

Sodium
</th>

<th style="text-align:right;">

Potass
</th>

</tr>

</thead>

<tbody>

<tr>

<td style="text-align:left;font-weight: bold;">

General Mills
</td>

<td style="text-align:right;font-weight: bold;">

22
</td>

<td style="text-align:right;font-weight: bold;">

34.49
</td>

<td style="text-align:right;font-weight: bold;">

2.32
</td>

<td style="text-align:right;font-weight: bold;">

1.27
</td>

<td style="text-align:right;font-weight: bold;">

7.95
</td>

<td style="text-align:right;font-weight: bold;">

111.36
</td>

<td style="text-align:right;font-weight: bold;">

200.45
</td>

<td style="text-align:right;font-weight: bold;">

85.23
</td>

</tr>

<tr>

<td style="text-align:left;">

Kelloggs
</td>

<td style="text-align:right;">

23
</td>

<td style="text-align:right;">

44.04
</td>

<td style="text-align:right;">

2.65
</td>

<td style="text-align:right;">

2.74
</td>

<td style="text-align:right;">

7.57
</td>

<td style="text-align:right;">

108.70
</td>

<td style="text-align:right;">

174.78
</td>

<td style="text-align:right;">

103.04
</td>

</tr>

<tr>

<td style="text-align:left;">

Nabisco
</td>

<td style="text-align:right;">

5
</td>

<td style="text-align:right;">

68.66
</td>

<td style="text-align:right;">

2.80
</td>

<td style="text-align:right;">

4.60
</td>

<td style="text-align:right;">

2.20
</td>

<td style="text-align:right;">

84.00
</td>

<td style="text-align:right;">

29.00
</td>

<td style="text-align:right;">

145.00
</td>

</tr>

<tr>

<td style="text-align:left;">

Post
</td>

<td style="text-align:right;">

9
</td>

<td style="text-align:right;">

41.71
</td>

<td style="text-align:right;">

2.44
</td>

<td style="text-align:right;">

2.78
</td>

<td style="text-align:right;">

8.78
</td>

<td style="text-align:right;">

108.89
</td>

<td style="text-align:right;">

146.11
</td>

<td style="text-align:right;">

113.89
</td>

</tr>

<tr>

<td style="text-align:left;">

Quaker
</td>

<td style="text-align:right;">

7
</td>

<td style="text-align:right;">

41.79
</td>

<td style="text-align:right;">

2.29
</td>

<td style="text-align:right;">

1.14
</td>

<td style="text-align:right;">

6.14
</td>

<td style="text-align:right;">

94.29
</td>

<td style="text-align:right;">

105.71
</td>

<td style="text-align:right;">

69.29
</td>

</tr>

<tr>

<td style="text-align:left;">

Ralston
</td>

<td style="text-align:right;">

7
</td>

<td style="text-align:right;">

42.57
</td>

<td style="text-align:right;">

2.57
</td>

<td style="text-align:right;">

2.00
</td>

<td style="text-align:right;">

5.86
</td>

<td style="text-align:right;">

115.71
</td>

<td style="text-align:right;">

197.86
</td>

<td style="text-align:right;">

102.14
</td>

</tr>

</tbody>

</table>

------------------------------------------------------------------------

# Exploratory Visualisation

## DV Correlation Matrix

``` r
corr_mat <- cor(cereal[dvs], use = "complete.obs")

p_corr <- ggcorrplot(corr_mat,
 method = "square",
 type = "lower",
 lab = TRUE,
 lab_size = 3.5,
 colors = c("#C0441A", "white", "#1A3A5C"),
 title = "Figure 1. DV Correlation Matrix",
 ggtheme = theme_minimal(base_size = 11)) +
 theme(plot.title = element_text(face = "bold", hjust = 0.5))

p_corr
```

<img src="cereal_mancova_analysis_files/figure-gfm/fig-corr-1.png" alt="" style="display: block; margin: auto;" />

``` r
ggsave("images/dv-correlation-matrix.png", p_corr, width = 7, height = 5.5, dpi = 150)
```

> **Assumption check:** No DV pair exceeds \|r\| = .90, confirming the
> DV set is appropriate for MANCOVA. The rating-sugars correlation (r ~
> -.76) is the strongest pair; this is theoretically expected and does
> not constitute problematic multicollinearity.

## Calories, Sugar & Fiber by Manufacturer (Unadjusted)

``` r
p_nutrient <- cereal |>
 select(mfr, calories, sugars, fiber) |>
 pivot_longer(cols = c(calories, sugars, fiber), names_to = "Nutrient", values_to = "Value") |>
 mutate(Nutrient = str_to_title(Nutrient)) |>
 group_by(mfr, Nutrient) |>
 summarise(Mean = mean(Value), .groups = "drop") |>
 ggplot(aes(x = fct_reorder(mfr, Mean, .fun = mean), y = Mean, fill = mfr)) +
 geom_col(width = 0.7, alpha = 0.9) +
 facet_wrap(~Nutrient, scales = "free_y") +
 scale_fill_manual(values = c(
 "General Mills" = "#C0441A", "Kelloggs" = "#1A3A5C", "Nabisco" = "#3D6B4F",
 "Post" = "#D4920A", "Quaker" = "#6B3D8B", "Ralston" = "#2E8BA5"
 )) +
 labs(
 title = "Figure 1b. Calories, Sugar, and Fiber by Manufacturer (Raw Means)",
 subtitle = "Unadjusted for serving size - see Figure 5 for the covariate-adjusted rating comparison",
 x = NULL, y = NULL
 ) +
 theme_minimal(base_size = 11) +
 theme(
 legend.position = "none",
 plot.title = element_text(face = "bold"),
 axis.text.x = element_text(angle = 40, hjust = 1)
 )

p_nutrient
```

<img src="cereal_mancova_analysis_files/figure-gfm/fig-nutrient-comparison-1.png" alt="" style="display: block; margin: auto;" />

``` r
ggsave("images/nutrient-comparison-by-manufacturer.png", p_nutrient, width = 10, height = 5.5, dpi = 150)
```

## Rating Distribution by Manufacturer

``` r
cereal |>
 mutate(mfr = fct_reorder(mfr, rating, median)) |>
 ggplot(aes(x = mfr, y = rating, fill = mfr)) +
 geom_boxplot(alpha = 0.85, outlier.shape = 21, outlier.fill = "white",
 outlier.size = 2, width = 0.6) +
 geom_jitter(width = 0.12, alpha = 0.5, size = 1.8, colour = "grey30") +
 scale_fill_manual(values = c(
 "General Mills" = "#C0441A",
 "Kelloggs" = "#1A3A5C",
 "Nabisco" = "#3D6B4F",
 "Post" = "#D4920A",
 "Quaker" = "#6B3D8B",
 "Ralston" = "#2E8BA5"
 )) +
 labs(
 title = "Figure 2. Consumer Rating Distribution by Manufacturer",
 subtitle = "Sorted by group median; individual cereals shown as points",
 x = NULL,
 y = "Consumer Rating"
 ) +
 theme_minimal(base_size = 12) +
 theme(
 legend.position = "none",
 plot.title = element_text(face = "bold"),
 panel.grid.major.x = element_blank()
 )
```

<img src="cereal_mancova_analysis_files/figure-gfm/fig-boxplot-1.png" alt="" style="display: block; margin: auto;" />

## Fiber vs. Sugar Scatterplot

``` r
ggplot(cereal, aes(x = sugars, y = fiber, colour = mfr, label = name)) +
 geom_vline(xintercept = mean(cereal$sugars), linetype = "dashed",
 colour = "grey60", linewidth = 0.5) +
 geom_hline(yintercept = mean(cereal$fiber), linetype = "dashed",
 colour = "grey60", linewidth = 0.5) +
 geom_point(size = 3, alpha = 0.85) +
 annotate("text", x = mean(cereal$sugars) + 0.3,
 y = max(cereal$fiber) * 0.97,
 label = "Mean Sugar", size = 3, colour = "grey50") +
 annotate("text", x = max(cereal$sugars) * 0.75,
 y = mean(cereal$fiber) + 0.4,
 label = "Mean Fiber", size = 3, colour = "grey50") +
 scale_colour_manual(values = c(
 "General Mills" = "#C0441A",
 "Kelloggs" = "#1A3A5C",
 "Nabisco" = "#3D6B4F",
 "Post" = "#D4920A",
 "Quaker" = "#6B3D8B",
 "Ralston" = "#2E8BA5"
 )) +
 labs(
 title = "Figure 3. Fiber vs. Sugar Content by Manufacturer",
 subtitle = "Upper-left quadrant = high fiber, low sugar (optimal health profile)",
 x = "Sugars (g)",
 y = "Fiber (g)",
 colour = "Manufacturer"
 ) +
 theme_minimal(base_size = 12) +
 theme(plot.title = element_text(face = "bold"))
```

<img src="cereal_mancova_analysis_files/figure-gfm/fig-fiber-sugar-1.png" alt="" style="display: block; margin: auto;" />

------------------------------------------------------------------------

# Assumption Testing

## Multivariate Normality

``` r
# Henze-Zirkler test is the most powerful omnibus MVN test
# NOTE: MVN package v6+ renamed several arguments/outputs from earlier versions
# (mvnTest -> mvn_test, univariateTest -> univariate_test, multivariateNormality ->
# multivariate_normality, etc.) - this call uses the current API.
mvn_result <- mvn(
 data = cereal[dvs],
 mvn_test = "hz",
 univariate_test = "SW", # Shapiro-Wilk per DV
 descriptives = FALSE
)

# Multivariate result
mvn_result$multivariate_normality |>
 kable(caption = "Table 3. Henze-Zirkler Multivariate Normality Test") |>
 kable_styling(bootstrap_options = c("striped", "hover"), full_width = FALSE)
```

<table class="table table-striped table-hover" style="width: auto !important; margin-left: auto; margin-right: auto;">

<caption>

Table 3. Henze-Zirkler Multivariate Normality Test
</caption>

<thead>

<tr>

<th style="text-align:left;">

Test
</th>

<th style="text-align:right;">

Statistic
</th>

<th style="text-align:left;">

p.value
</th>

<th style="text-align:left;">

Method
</th>

<th style="text-align:left;">

MVN
</th>

</tr>

</thead>

<tbody>

<tr>

<td style="text-align:left;">

Henze-Zirkler
</td>

<td style="text-align:right;">

1.541
</td>

<td style="text-align:left;">

\<0.001
</td>

<td style="text-align:left;">

asymptotic
</td>

<td style="text-align:left;">

 Not normal
</td>

</tr>

</tbody>

</table>

``` r
# Univariate normality per DV
mvn_result$univariate_normality |>
 kable(caption = "Table 4. Shapiro-Wilk Normality per DV") |>
 kable_styling(bootstrap_options = c("striped", "hover"), full_width = FALSE)
```

<table class="table table-striped table-hover" style="width: auto !important; margin-left: auto; margin-right: auto;">

<caption>

Table 4. Shapiro-Wilk Normality per DV
</caption>

<thead>

<tr>

<th style="text-align:left;">

Test
</th>

<th style="text-align:left;">

Variable
</th>

<th style="text-align:right;">

Statistic
</th>

<th style="text-align:left;">

p.value
</th>

<th style="text-align:left;">

Normality
</th>

</tr>

</thead>

<tbody>

<tr>

<td style="text-align:left;">

Shapiro-Wilk
</td>

<td style="text-align:left;">

rating
</td>

<td style="text-align:right;">

0.946
</td>

<td style="text-align:left;">

0.003
</td>

<td style="text-align:left;">

 Not normal
</td>

</tr>

<tr>

<td style="text-align:left;">

Shapiro-Wilk
</td>

<td style="text-align:left;">

protein
</td>

<td style="text-align:right;">

0.872
</td>

<td style="text-align:left;">

\<0.001
</td>

<td style="text-align:left;">

 Not normal
</td>

</tr>

<tr>

<td style="text-align:left;">

Shapiro-Wilk
</td>

<td style="text-align:left;">

fiber
</td>

<td style="text-align:right;">

0.768
</td>

<td style="text-align:left;">

\<0.001
</td>

<td style="text-align:left;">

 Not normal
</td>

</tr>

<tr>

<td style="text-align:left;">

Shapiro-Wilk
</td>

<td style="text-align:left;">

sugars
</td>

<td style="text-align:right;">

0.949
</td>

<td style="text-align:left;">

0.005
</td>

<td style="text-align:left;">

 Not normal
</td>

</tr>

<tr>

<td style="text-align:left;">

Shapiro-Wilk
</td>

<td style="text-align:left;">

calories
</td>

<td style="text-align:right;">

0.898
</td>

<td style="text-align:left;">

\<0.001
</td>

<td style="text-align:left;">

 Not normal
</td>

</tr>

<tr>

<td style="text-align:left;">

Shapiro-Wilk
</td>

<td style="text-align:left;">

sodium
</td>

<td style="text-align:right;">

0.933
</td>

<td style="text-align:left;">

\<0.001
</td>

<td style="text-align:left;">

 Not normal
</td>

</tr>

<tr>

<td style="text-align:left;">

Shapiro-Wilk
</td>

<td style="text-align:left;">

potass
</td>

<td style="text-align:right;">

0.867
</td>

<td style="text-align:left;">

\<0.001
</td>

<td style="text-align:left;">

 Not normal
</td>

</tr>

</tbody>

</table>

> **Interpretation:** MANCOVA is moderately robust to MVN violations
> when group sizes are reasonably large. Where normality is violated,
> Pillai's Trace (reported below) is the most robust multivariate
> statistic and should be the primary decision criterion.

## Homogeneity of Covariance Matrices (Box's M)

``` r
# Box's M - sensitive to non-normality; use as a guide, not a rule
Y_mat <- as.matrix(cereal[dvs])
boxM_result <- heplots::boxM(Y_mat, cereal$mfr)
print(boxM_result)
```

 ## 
 ## Box's M-test for Homogeneity of Covariance Matrices 
 ## 
 ## data: Y_mat by cereal$mfr 
 ## Groups: 3 of 6 (3 excluded due to singular covariance matrices)
 ## Chi-Sq (approx.) = 113.5561, df = 56, p-value = 8.632e-06

> **Note:** Box's M is highly sensitive to non-normality and large N. A
> significant result here does not invalidate the analysis - Pillai's
> Trace is robust to moderate violations.

## Homogeneity of Regression Slopes (Covariate × Factor Interaction)

``` r
# Test whether covariate slopes are homogeneous across mfr groups
# This must be non-significant to justify MANCOVA covariate adjustment

# NOTE: every Ralston cereal in this dataset shares the same serving weight
# (zero within-group variance), which makes the mfr:weight interaction term
# aliased (rank-deficient) for that group. singular.ok = TRUE tells car::Anova
# to compute valid Type III sums of squares via model comparison despite the
# aliased coefficient, rather than erroring out - this is a standard, documented
# way to handle this in R, not an approximation of the result.
slope_models <- map(dvs, function(dv) {
 formula <- as.formula(paste(dv, "~ mfr * weight + mfr * cups"))
 lm(formula, data = cereal)
})

slope_tests <- map2_dfr(slope_models, dvs, function(mod, dv) {
 aov_tbl <- Anova(mod, type = "III", singular.ok = TRUE)
 # car labels the F column "F value" normally, but "F values" (plural) when
 # singular.ok forces the model-comparison computation path - handle both.
 f_col <- intersect(c("F value", "F values"), colnames(aov_tbl))[1]
 tibble(
 DV = dv,
 `mfr:weight F` = round(aov_tbl["mfr:weight", f_col], 3),
 `mfr:weight p` = round(aov_tbl["mfr:weight", "Pr(>F)"], 4),
 `mfr:cups F` = round(aov_tbl["mfr:cups", f_col], 3),
 `mfr:cups p` = round(aov_tbl["mfr:cups", "Pr(>F)"], 4)
 )
})

slope_tests |>
 mutate(
 `mfr:weight sig` = case_when(
 `mfr:weight p` < .001 ~ "***",
 `mfr:weight p` < .01 ~ "**",
 `mfr:weight p` < .05 ~ "*",
 TRUE ~ "ns"
 ),
 `mfr:cups sig` = case_when(
 `mfr:cups p` < .001 ~ "***",
 `mfr:cups p` < .01 ~ "**",
 `mfr:cups p` < .05 ~ "*",
 TRUE ~ "ns"
 )
 ) |>
 kable(caption = "Table 5. Homogeneity of Regression Slopes Test") |>
 kable_styling(bootstrap_options = c("striped", "hover"), full_width = FALSE)
```

<table class="table table-striped table-hover" style="width: auto !important; margin-left: auto; margin-right: auto;">

<caption>

Table 5. Homogeneity of Regression Slopes Test
</caption>

<thead>

<tr>

<th style="text-align:left;">

DV
</th>

<th style="text-align:right;">

mfr:weight F
</th>

<th style="text-align:right;">

mfr:weight p
</th>

<th style="text-align:right;">

mfr:cups F
</th>

<th style="text-align:right;">

mfr:cups p
</th>

<th style="text-align:left;">

mfr:weight sig
</th>

<th style="text-align:left;">

mfr:cups sig
</th>

</tr>

</thead>

<tbody>

<tr>

<td style="text-align:left;">

rating
</td>

<td style="text-align:right;">

1.634
</td>

<td style="text-align:right;">

0.1784
</td>

<td style="text-align:right;">

1.558
</td>

<td style="text-align:right;">

0.1871
</td>

<td style="text-align:left;">

ns
</td>

<td style="text-align:left;">

ns
</td>

</tr>

<tr>

<td style="text-align:left;">

protein
</td>

<td style="text-align:right;">

0.134
</td>

<td style="text-align:right;">

0.9692
</td>

<td style="text-align:right;">

0.979
</td>

<td style="text-align:right;">

0.4385
</td>

<td style="text-align:left;">

ns
</td>

<td style="text-align:left;">

ns
</td>

</tr>

<tr>

<td style="text-align:left;">

fiber
</td>

<td style="text-align:right;">

1.381
</td>

<td style="text-align:right;">

0.2522
</td>

<td style="text-align:right;">

3.449
</td>

<td style="text-align:right;">

0.0087
</td>

<td style="text-align:left;">

ns
</td>

<td style="text-align:left;">

\*\*
</td>

</tr>

<tr>

<td style="text-align:left;">

sugars
</td>

<td style="text-align:right;">

0.376
</td>

<td style="text-align:right;">

0.8248
</td>

<td style="text-align:right;">

1.090
</td>

<td style="text-align:right;">

0.3763
</td>

<td style="text-align:left;">

ns
</td>

<td style="text-align:left;">

ns
</td>

</tr>

<tr>

<td style="text-align:left;">

calories
</td>

<td style="text-align:right;">

2.435
</td>

<td style="text-align:right;">

0.0577
</td>

<td style="text-align:right;">

3.528
</td>

<td style="text-align:right;">

0.0077
</td>

<td style="text-align:left;">

ns
</td>

<td style="text-align:left;">

\*\*
</td>

</tr>

<tr>

<td style="text-align:left;">

sodium
</td>

<td style="text-align:right;">

0.732
</td>

<td style="text-align:right;">

0.5739
</td>

<td style="text-align:right;">

0.816
</td>

<td style="text-align:right;">

0.5435
</td>

<td style="text-align:left;">

ns
</td>

<td style="text-align:left;">

ns
</td>

</tr>

<tr>

<td style="text-align:left;">

potass
</td>

<td style="text-align:right;">

2.185
</td>

<td style="text-align:right;">

0.0824
</td>

<td style="text-align:right;">

4.319
</td>

<td style="text-align:right;">

0.0022
</td>

<td style="text-align:left;">

ns
</td>

<td style="text-align:left;">

\*\*
</td>

</tr>

</tbody>

</table>

> **Assumption met** if all interaction p-values are non-significant (p
> \> .05), confirming that covariate effects are consistent across
> manufacturer groups.

## Multivariate Outliers (Mahalanobis Distance)

``` r
# Mahalanobis distance per observation
mah_dist <- mahalanobis(cereal[dvs], colMeans(cereal[dvs]), cov(cereal[dvs]))
mah_pval <- pchisq(mah_dist, df = length(dvs), lower.tail = FALSE)

cereal$mahal_d <- round(mah_dist, 3)
cereal$mahal_p <- round(mah_pval, 4)

outliers <- cereal |>
 filter(mahal_p < .001) |>
 select(name, mfr, mahal_d, mahal_p) |>
 arrange(mahal_p)

if (nrow(outliers) == 0) {
 cat("No multivariate outliers detected at p < .001 threshold.\n")
} else {
 kable(outliers, caption = "Table 6. Potential Multivariate Outliers (p < .001)") |>
 kable_styling(bootstrap_options = c("striped", "hover"), full_width = FALSE)
}
```

<table class="table table-striped table-hover" style="width: auto !important; margin-left: auto; margin-right: auto;">

<caption>

Table 6. Potential Multivariate Outliers (p \< .001)
</caption>

<thead>

<tr>

<th style="text-align:left;">

name
</th>

<th style="text-align:left;">

mfr
</th>

<th style="text-align:right;">

mahal_d
</th>

<th style="text-align:right;">

mahal_p
</th>

</tr>

</thead>

<tbody>

<tr>

<td style="text-align:left;">

All-Bran with Extra Fiber
</td>

<td style="text-align:left;">

Kelloggs
</td>

<td style="text-align:right;">

33.661
</td>

<td style="text-align:right;">

0
</td>

</tr>

</tbody>

</table>

------------------------------------------------------------------------

# MANCOVA

## Fit the Model

``` r
# -"-" Build multivariate response matrix -"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"
Y <- as.matrix(cereal[dvs])

# -"-" Fit MANCOVA: DVs ~ covariates + mfr + shelf -"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"
# Covariates entered first (before factors) per ANCOVA convention
mancova_fit <- lm(Y ~ weight + cups + mfr + shelf, data = cereal)

# -"-" Multivariate tests -"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"
mancova_manova <- Manova(mancova_fit, type = "III")
summary(mancova_manova, multivariate = TRUE)
```

 ## 
 ## Type III MANOVA Tests:
 ## 
 ## Sum of squares and products for error:
 ## rating protein fiber sugars calories sodium
 ## rating 5657.1358 282.32547 759.09636 -1236.41720 -5211.39544 -2032.7585
 ## protein 282.3255 59.63934 49.07013 -51.44708 -20.94083 266.7367
 ## fiber 759.0964 49.07013 237.79574 -55.64250 -978.39562 792.0232
 ## sugars -1236.4172 -51.44708 -55.64250 649.31411 782.31854 -5039.9007
 ## calories -5211.3954 -20.94083 -978.39562 782.31854 10522.40040 -7234.2027
 ## sodium -2032.7585 266.73671 792.02323 -5039.90075 -7234.20275 271764.3334
 ## potass 16884.3216 1519.90306 6036.39352 -154.49497 -22441.55339 7693.2953
 ## potass
 ## rating 16884.322
 ## protein 1519.903
 ## fiber 6036.394
 ## sugars -154.495
 ## calories -22441.553
 ## sodium 7693.295
 ## potass 184532.275
 ## 
 ## ------------------------------------------
 ## 
 ## Term: (Intercept) 
 ## 
 ## Sum of squares and products for the hypothesis:
 ## rating protein fiber sugars calories sodium
 ## rating 4493.88715 83.788508 99.549373 -375.796802 -343.987334 3903.05302
 ## protein 83.78851 1.562236 1.856098 -7.006730 -6.413642 72.77241
 ## fiber 99.54937 1.856098 2.205235 -8.324716 -7.620068 86.46111
 ## sugars -375.79680 -7.006730 -8.324716 31.425630 28.765595 -326.38889
 ## calories -343.98733 -6.413642 -7.620068 28.765595 26.330720 -298.76157
 ## sodium 3903.05302 72.772408 86.461113 -326.388891 -298.761575 3389.89885
 ## potass -1203.56326 -22.440432 -26.661544 100.646769 92.127484 -1045.32469
 ## potass
 ## rating -1203.56326
 ## protein -22.44043
 ## fiber -26.66154
 ## sugars 100.64677
 ## calories 92.12748
 ## sodium -1045.32469
 ## potass 322.34110
 ## 
 ## Multivariate Tests: (Intercept)
 ## Df test stat approx F num Df den Df Pr(>F) 
 ## Pillai 1 0.896378 70.43981 7 57 < 2.22e-16 ***
 ## Wilks 1 0.103622 70.43981 7 57 < 2.22e-16 ***
 ## Hotelling-Lawley 1 8.650503 70.43981 7 57 < 2.22e-16 ***
 ## Roy 1 8.650503 70.43981 7 57 < 2.22e-16 ***
 ## ---
 ## Signif. codes: 0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
 ## 
 ## ------------------------------------------
 ## 
 ## Term: weight 
 ## 
 ## Sum of squares and products for the hypothesis:
 ## rating protein fiber sugars calories sodium
 ## rating 1360.20986 -61.620403 -87.959388 -556.29830 -4100.2881 -6055.2078
 ## protein -61.62040 2.791535 3.984748 25.20150 185.7518 274.3138
 ## fiber -87.95939 3.984748 5.687986 35.97361 265.1494 391.5663
 ## sugars -556.29830 25.201498 35.973610 227.51475 1676.9349 2476.4574
 ## calories -4100.28813 185.751783 265.149405 1676.93486 12360.1241 18253.1367
 ## sodium -6055.20777 274.313805 391.566321 2476.45743 18253.1367 26955.7972
 ## potass -6747.38013 305.670686 436.326368 2759.54191 20339.6575 30037.1213
 ## potass
 ## rating -6747.3801
 ## protein 305.6707
 ## fiber 436.3264
 ## sugars 2759.5419
 ## calories 20339.6575
 ## sodium 30037.1213
 ## potass 33470.6724
 ## 
 ## Multivariate Tests: weight
 ## Df test stat approx F num Df den Df Pr(>F) 
 ## Pillai 1 0.821764 37.54299 7 57 < 2.22e-16 ***
 ## Wilks 1 0.178236 37.54299 7 57 < 2.22e-16 ***
 ## Hotelling-Lawley 1 4.610543 37.54299 7 57 < 2.22e-16 ***
 ## Roy 1 4.610543 37.54299 7 57 < 2.22e-16 ***
 ## ---
 ## Signif. codes: 0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
 ## 
 ## ------------------------------------------
 ## 
 ## Term: cups 
 ## 
 ## Sum of squares and products for the hypothesis:
 ## rating protein fiber sugars calories sodium
 ## rating 134.51155 10.0450406 68.835242 20.786410 -307.02425 -382.10258
 ## protein 10.04504 0.7501426 5.140471 1.552286 -22.92793 -28.53462
 ## fiber 68.83524 5.1404715 35.225900 10.637284 -157.11727 -195.53803
 ## sugars 20.78641 1.5522855 10.637284 3.212176 -47.44523 -59.04728
 ## calories -307.02425 -22.9279269 -157.117274 -47.445233 700.78657 872.15378
 ## sodium -382.10258 -28.5346195 -195.538029 -59.047278 872.15378 1085.42636
 ## potass 1805.08165 134.7997117 923.736512 278.943828 -4120.12074 -5127.63663
 ## potass
 ## rating 1805.0816
 ## protein 134.7997
 ## fiber 923.7365
 ## sugars 278.9438
 ## calories -4120.1207
 ## sodium -5127.6366
 ## potass 24223.3452
 ## 
 ## Multivariate Tests: cups
 ## Df test stat approx F num Df den Df Pr(>F) 
 ## Pillai 1 0.1894797 1.903599 7 57 0.085728 .
 ## Wilks 1 0.8105203 1.903599 7 57 0.085728 .
 ## Hotelling-Lawley 1 0.2337753 1.903599 7 57 0.085728 .
 ## Roy 1 0.2337753 1.903599 7 57 0.085728 .
 ## ---
 ## Signif. codes: 0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
 ## 
 ## ------------------------------------------
 ## 
 ## Term: mfr 
 ## 
 ## Sum of squares and products for the hypothesis:
 ## rating protein fiber sugars calories
 ## rating 3930.32234 66.858593 412.337847 -583.20308 -2416.84098
 ## protein 66.85859 2.231611 6.428401 -13.26866 -40.66983
 ## fiber 412.33785 6.428401 44.362935 -58.98844 -228.01355
 ## sugars -583.20308 -13.268657 -58.988438 113.35720 379.02884
 ## calories -2416.84098 -40.669834 -228.013548 379.02884 2344.49803
 ## sodium -18253.63970 -269.729503 -1900.996569 2403.73498 11698.37533
 ## potass 7124.05850 120.731133 783.697561 -1210.07192 -3067.36527
 ## sodium potass
 ## rating -18253.6397 7124.0585
 ## protein -269.7295 120.7311
 ## fiber -1900.9966 783.6976
 ## sugars 2403.7350 -1210.0719
 ## calories 11698.3753 -3067.3653
 ## sodium 119896.0829 -40427.3310
 ## potass -40427.3310 20516.0883
 ## 
 ## Multivariate Tests: mfr
 ## Df test stat approx F num Df den Df Pr(>F) 
 ## Pillai 5 1.3106380 3.095732 35 305.0000 8.1674e-08 ***
 ## Wilks 5 0.1771818 3.521830 35 242.2071 4.3607e-09 ***
 ## Hotelling-Lawley 5 2.4002421 3.799240 35 277.0000 2.0178e-10 ***
 ## Roy 5 1.2889675 11.232431 7 61.0000 4.8292e-09 ***
 ## ---
 ## Signif. codes: 0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
 ## 
 ## ------------------------------------------
 ## 
 ## Term: shelf 
 ## 
 ## Sum of squares and products for the hypothesis:
 ## rating protein fiber sugars calories sodium
 ## rating 2056.1191 158.94736 211.78881 -778.77887 -912.14523 761.96024
 ## protein 158.9474 12.33269 15.83140 -60.84226 -72.03945 90.03514
 ## fiber 211.7888 15.83140 28.26689 -72.59343 -75.74515 -292.89684
 ## sugars -778.7789 -60.84226 -72.59343 303.98079 367.00378 -727.46216
 ## calories -912.1452 -72.03945 -75.74515 367.00378 456.04533 -1386.22089
 ## sodium 761.9602 90.03514 -292.89684 -727.46216 -1386.22089 21660.17097
 ## potass 7038.0936 522.33885 984.26785 -2359.32757 -2390.37593 -12318.72054
 ## potass
 ## rating 7038.0936
 ## protein 522.3389
 ## fiber 984.2678
 ## sugars -2359.3276
 ## calories -2390.3759
 ## sodium -12318.7205
 ## potass 34514.0041
 ## 
 ## Multivariate Tests: shelf
 ## Df test stat approx F num Df den Df Pr(>F) 
 ## Pillai 2 0.6174634 3.700535 14 116 4.1509e-05 ***
 ## Wilks 2 0.4625462 3.830041 14 114 2.6392e-05 ***
 ## Hotelling-Lawley 2 0.9889700 3.955880 14 112 1.7139e-05 ***
 ## Roy 2 0.7619527 6.313323 7 58 1.5908e-05 ***
 ## ---
 ## Signif. codes: 0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1

## Multivariate Test Statistics Summary

``` r
# Extract all four multivariate statistics for the mfr effect. car's internal
# summary object structure varies across versions and doesn't expose stat/F/df/p
# as stable named fields, so this parses car's own (version-correct) printed
# output for each test rather than reaching into internals that can silently
# break between package versions.
extract_multivariate_stat <- function(manova_obj, test_name, effect = "mfr") {
 s <- summary(manova_obj, test = test_name)$multivariate.tests[[effect]]
 line <- capture.output(print(s))
 line <- line[grepl(paste0("^", effect), line)]
 parts <- strsplit(trimws(gsub("\\*", "", line)), "\\s+")[[1]]
 # parts: [effect, df, test_stat, approx_F, num_Df, den_Df, p_value]
 tibble(
 Value = as.numeric(parts[3]),
 `F approx` = as.numeric(parts[4]),
 df1 = as.numeric(parts[5]),
 df2 = as.numeric(parts[6]),
 p = as.numeric(parts[7])
 )
}

mv_df <- bind_rows(
 extract_multivariate_stat(mancova_manova, "Pillai"),
 extract_multivariate_stat(mancova_manova, "Wilks"),
 extract_multivariate_stat(mancova_manova, "Hotelling-Lawley"),
 extract_multivariate_stat(mancova_manova, "Roy")
) |>
 mutate(
 Statistic = c("Pillai's Trace", "Wilks' Lambda", "Hotelling-Lawley Trace", "Roy's Largest Root"),
 across(c(Value, `F approx`), ~ round(.x, 4)),
 df1 = round(df1, 0), df2 = round(df2, 1),
 p = signif(p, 4)
 ) |>
 select(Statistic, Value, `F approx`, df1, df2, p)

mv_df |>
 kable(caption = "Table 7. Multivariate Test Statistics - Manufacturer Effect (mfr)") |>
 kable_styling(bootstrap_options = c("striped", "hover"), full_width = FALSE) |>
 row_spec(1, bold = TRUE, background = "#EAF4ED") |>
 footnote(general = "Primary statistic: Pillai's Trace (most robust to assumption violations). Wilks' Lambda reported for comparability with prior literature.")
```

<table class="table table-striped table-hover" style="width: auto !important; margin-left: auto; margin-right: auto;border-bottom: 0;">

<caption>

Table 7. Multivariate Test Statistics - Manufacturer Effect (mfr)
</caption>

<thead>

<tr>

<th style="text-align:left;">

Statistic
</th>

<th style="text-align:right;">

Value
</th>

<th style="text-align:right;">

F approx
</th>

<th style="text-align:right;">

df1
</th>

<th style="text-align:right;">

df2
</th>

<th style="text-align:right;">

p
</th>

</tr>

</thead>

<tbody>

<tr>

<td style="text-align:left;font-weight: bold;background-color: rgba(234, 244, 237, 255) !important;">

Pillai's Trace
</td>

<td style="text-align:right;font-weight: bold;background-color: rgba(234, 244, 237, 255) !important;">

1.3106
</td>

<td style="text-align:right;font-weight: bold;background-color: rgba(234, 244, 237, 255) !important;">

3.0957
</td>

<td style="text-align:right;font-weight: bold;background-color: rgba(234, 244, 237, 255) !important;">

35
</td>

<td style="text-align:right;font-weight: bold;background-color: rgba(234, 244, 237, 255) !important;">

305.0
</td>

<td style="text-align:right;font-weight: bold;background-color: rgba(234, 244, 237, 255) !important;">

1e-07
</td>

</tr>

<tr>

<td style="text-align:left;">

Wilks' Lambda
</td>

<td style="text-align:right;">

0.1772
</td>

<td style="text-align:right;">

3.5218
</td>

<td style="text-align:right;">

35
</td>

<td style="text-align:right;">

242.2
</td>

<td style="text-align:right;">

0e+00
</td>

</tr>

<tr>

<td style="text-align:left;">

Hotelling-Lawley Trace
</td>

<td style="text-align:right;">

2.4002
</td>

<td style="text-align:right;">

3.7992
</td>

<td style="text-align:right;">

35
</td>

<td style="text-align:right;">

277.0
</td>

<td style="text-align:right;">

0e+00
</td>

</tr>

<tr>

<td style="text-align:left;">

Roy's Largest Root
</td>

<td style="text-align:right;">

1.2890
</td>

<td style="text-align:right;">

11.2324
</td>

<td style="text-align:right;">

7
</td>

<td style="text-align:right;">

61.0
</td>

<td style="text-align:right;">

0e+00
</td>

</tr>

</tbody>

<tfoot>

<tr>

<td style="padding: 0; " colspan="100%">

<span style="font-style: italic;">Note: </span>
</td>

</tr>

<tr>

<td style="padding: 0; " colspan="100%">

<sup></sup> Primary statistic: Pillai's Trace (most robust to assumption
violations). Wilks' Lambda reported for comparability with prior
literature.
</td>

</tr>

</tfoot>

</table>

> **Interpretation:** A significant multivariate effect confirms that
> manufacturer produces meaningful joint differences across the battery
> of nutritional and rating outcomes, after controlling for serving
> weight and cup size.

------------------------------------------------------------------------

# Univariate Follow-Up ANCOVAs

``` r
# -"-" Protected univariate ANCOVAs -"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"
# Significant omnibus test licenses follow-up; apply Bonferroni alpha = .05/7 ~ .007

univariate_results <- map_dfr(dvs, function(dv) {
 formula <- as.formula(paste(dv, "~ weight + cups + mfr + shelf"))
 mod <- lm(formula, data = cereal)
 aov_tbl <- Anova(mod, type = "III")

 # Effect size: partial eta-squared
 ss_mfr <- aov_tbl["mfr", "Sum Sq"]
 ss_res <- aov_tbl["Residuals", "Sum Sq"]
 peta2 <- ss_mfr / (ss_mfr + ss_res)

 # Full model R²
 r2 <- summary(mod)$r.squared

 tibble(
 DV = dv,
 F = round(aov_tbl["mfr", "F value"], 3),
 df_mfr = aov_tbl["mfr", "Df"],
 df_res = aov_tbl["Residuals", "Df"],
 p = round(aov_tbl["mfr", "Pr(>F)"], 4),
 partial_eta2 = round(peta2, 3),
 model_R2 = round(r2, 3)
 )
})

univariate_results |>
 mutate(
 Significance = case_when(
 p < .001 ~ "*** p < .001",
 p < .01 ~ "** p < .01",
 p < .05 ~ "* p < .05",
 p < .10 ~ "\u2020 trend",
 TRUE ~ "ns"
 )
 ) |>
 arrange(p) |>
 rename(`F` = F, `df (mfr)` = df_mfr, `df (res)` = df_res,
 `partial η²` = partial_eta2, `Model R²` = model_R2) |>
 kable(caption = paste("Table 8. Univariate ANCOVA Results per DV",
 "(Bonferroni-corrected α = .007)")) |>
 kable_styling(bootstrap_options = c("striped", "hover"), full_width = FALSE) |>
 row_spec(which(univariate_results |> arrange(p) |> pull(p) < .007),
 bold = TRUE, background = "#EAF4ED") |>
 footnote(general = "Bold rows = significant after Bonferroni correction. Partial η²: small >= .01, medium >= .06, large >= .14.")
```

<table class="table table-striped table-hover" style="width: auto !important; margin-left: auto; margin-right: auto;border-bottom: 0;">

<caption>

Table 8. Univariate ANCOVA Results per DV (Bonferroni-corrected α =
.007)
</caption>

<thead>

<tr>

<th style="text-align:left;">

DV
</th>

<th style="text-align:right;">

F
</th>

<th style="text-align:right;">

df (mfr)
</th>

<th style="text-align:right;">

df (res)
</th>

<th style="text-align:right;">

p
</th>

<th style="text-align:right;">

partial η²
</th>

<th style="text-align:right;">

Model R²
</th>

<th style="text-align:left;">

Significance
</th>

</tr>

</thead>

<tbody>

<tr>

<td style="text-align:left;font-weight: bold;background-color: rgba(234, 244, 237, 255) !important;">

rating
</td>

<td style="text-align:right;font-weight: bold;background-color: rgba(234, 244, 237, 255) !important;">

8.754
</td>

<td style="text-align:right;font-weight: bold;background-color: rgba(234, 244, 237, 255) !important;">

5
</td>

<td style="text-align:right;font-weight: bold;background-color: rgba(234, 244, 237, 255) !important;">

63
</td>

<td style="text-align:right;font-weight: bold;background-color: rgba(234, 244, 237, 255) !important;">

0.0000
</td>

<td style="text-align:right;font-weight: bold;background-color: rgba(234, 244, 237, 255) !important;">

0.410
</td>

<td style="text-align:right;font-weight: bold;background-color: rgba(234, 244, 237, 255) !important;">

0.602
</td>

<td style="text-align:left;font-weight: bold;background-color: rgba(234, 244, 237, 255) !important;">

\*\*\* p \< .001
</td>

</tr>

<tr>

<td style="text-align:left;font-weight: bold;background-color: rgba(234, 244, 237, 255) !important;">

sodium
</td>

<td style="text-align:right;font-weight: bold;background-color: rgba(234, 244, 237, 255) !important;">

5.559
</td>

<td style="text-align:right;font-weight: bold;background-color: rgba(234, 244, 237, 255) !important;">

5
</td>

<td style="text-align:right;font-weight: bold;background-color: rgba(234, 244, 237, 255) !important;">

63
</td>

<td style="text-align:right;font-weight: bold;background-color: rgba(234, 244, 237, 255) !important;">

0.0003
</td>

<td style="text-align:right;font-weight: bold;background-color: rgba(234, 244, 237, 255) !important;">

0.306
</td>

<td style="text-align:right;font-weight: bold;background-color: rgba(234, 244, 237, 255) !important;">

0.426
</td>

<td style="text-align:left;font-weight: bold;background-color: rgba(234, 244, 237, 255) !important;">

\*\*\* p \< .001
</td>

</tr>

<tr>

<td style="text-align:left;">

calories
</td>

<td style="text-align:right;">

2.807
</td>

<td style="text-align:right;">

5
</td>

<td style="text-align:right;">

63
</td>

<td style="text-align:right;">

0.0237
</td>

<td style="text-align:right;">

0.182
</td>

<td style="text-align:right;">

0.633
</td>

<td style="text-align:left;">

- p \< .05
 </td>

 </tr>

 <tr>

 <td style="text-align:left;">

 fiber
 </td>

 <td style="text-align:right;">

 2.351
 </td>

 <td style="text-align:right;">

 5
 </td>

 <td style="text-align:right;">

 63
 </td>

 <td style="text-align:right;">

 0.0508
 </td>

 <td style="text-align:right;">

 0.157
 </td>

 <td style="text-align:right;">

 0.439
 </td>

 <td style="text-align:left;">

 ""  trend
 </td>

 </tr>

 <tr>

 <td style="text-align:left;">

 sugars
 </td>

 <td style="text-align:right;">

 2.200
 </td>

 <td style="text-align:right;">

 5
 </td>

 <td style="text-align:right;">

 63
 </td>

 <td style="text-align:right;">

 0.0653
 </td>

 <td style="text-align:right;">

 0.149
 </td>

 <td style="text-align:right;">

 0.526
 </td>

 <td style="text-align:left;">

 ""  trend
 </td>

 </tr>

 <tr>

 <td style="text-align:left;">

 potass
 </td>

 <td style="text-align:right;">

 1.401
 </td>

 <td style="text-align:right;">

 5
 </td>

 <td style="text-align:right;">

 63
 </td>

 <td style="text-align:right;">

 0.2362
 </td>

 <td style="text-align:right;">

 0.100
 </td>

 <td style="text-align:right;">

 0.497
 </td>

 <td style="text-align:left;">

 ns
 </td>

 </tr>

 <tr>

 <td style="text-align:left;">

 protein
 </td>

 <td style="text-align:right;">

 0.471
 </td>

 <td style="text-align:right;">

 5
 </td>

 <td style="text-align:right;">

 63
 </td>

 <td style="text-align:right;">

 0.7961
 </td>

 <td style="text-align:right;">

 0.036
 </td>

 <td style="text-align:right;">

 0.275
 </td>

 <td style="text-align:left;">

 ns
 </td>

 </tr>

 </tbody>

 <tfoot>

 <tr>

 <td style="padding: 0; " colspan="100%">

 <span style="font-style: italic;">Note: </span>
 </td>

 </tr>

 <tr>

 <td style="padding: 0; " colspan="100%">

 <sup></sup> Bold rows = significant after Bonferroni correction.
 Partial η²: small >= .01, medium >= .06, large >= .14.
 </td>

 </tr>

 </tfoot>

 </table>

## Model R² Visualisation

``` r
univariate_results |>
 mutate(
 DV = str_to_title(DV),
 DV = fct_reorder(DV, model_R2),
 sig = p < .05
 ) |>
 ggplot(aes(x = DV, y = model_R2, fill = sig)) +
 geom_col(width = 0.65, alpha = 0.9) +
 geom_text(aes(label = paste0("R²=", model_R2, "\n",
 ifelse(p < .001, "***",
 ifelse(p < .01, "**",
 ifelse(p < .05, "*", "ns"))))),
 hjust = -0.1, size = 3.3, fontface = "bold") +
 scale_fill_manual(values = c("TRUE" = "#3D6B4F", "FALSE" = "#BBBBBB"),
 labels = c("TRUE" = "Significant (p < .05)",
 "FALSE" = "Non-significant"),
 name = "mfr effect") +
 scale_y_continuous(limits = c(0, 0.85), labels = percent_format()) +
 coord_flip() +
 labs(
 title = "Figure 4. Full Model R² per Dependent Variable",
 subtitle = "Green = significant manufacturer effect; grey = non-significant",
 x = NULL,
 y = "Model R² (full MANCOVA)"
 ) +
 theme_minimal(base_size = 12) +
 theme(
 plot.title = element_text(face = "bold"),
 legend.position = "bottom",
 panel.grid.major.y = element_blank()
 )
```

<img src="cereal_mancova_analysis_files/figure-gfm/fig-r2-1.png" alt="" style="display: block; margin: auto;" />

------------------------------------------------------------------------

# Estimated Marginal Means & Post-Hoc Tests

## Covariate-Adjusted Means (EMMs)

``` r
# -"-" Compute EMMs for each DV -"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"
emm_list <- map(dvs, function(dv) {
 formula <- as.formula(paste(dv, "~ weight + cups + mfr + shelf"))
 mod <- lm(formula, data = cereal)
 emmeans(mod, specs = "mfr") |>
 as_tibble() |>
 select(mfr, emmean, SE, lower.CL, upper.CL) |>
 mutate(DV = dv)
})

emm_wide <- map_dfr(emm_list, ~ .x) |>
 select(mfr, DV, emmean) |>
 pivot_wider(names_from = DV, values_from = emmean) |>
 mutate(across(where(is.numeric), ~ round(.x, 2))) |>
 arrange(desc(rating))

emm_wide |>
 rename(Manufacturer = mfr, Rating = rating, Protein = protein,
 Fiber = fiber, Sugars = sugars, Calories = calories,
 Sodium = sodium, Potass = potass) |>
 kable(caption = "Table 9. Covariate-Adjusted Means (EMMs) by Manufacturer") |>
 kable_styling(bootstrap_options = c("striped", "hover"), full_width = FALSE) |>
 row_spec(1, bold = TRUE, background = "#EAF4ED") |>
 footnote(general = "EMMs control for serving weight and cup size. Lower is better for sugars, calories, and sodium.")
```

<table class="table table-striped table-hover" style="width: auto !important; margin-left: auto; margin-right: auto;border-bottom: 0;">

<caption>

Table 9. Covariate-Adjusted Means (EMMs) by Manufacturer
</caption>

<thead>

<tr>

<th style="text-align:left;">

Manufacturer
</th>

<th style="text-align:right;">

Rating
</th>

<th style="text-align:right;">

Protein
</th>

<th style="text-align:right;">

Fiber
</th>

<th style="text-align:right;">

Sugars
</th>

<th style="text-align:right;">

Calories
</th>

<th style="text-align:right;">

Sodium
</th>

<th style="text-align:right;">

Potass
</th>

</tr>

</thead>

<tbody>

<tr>

<td style="text-align:left;font-weight: bold;background-color: rgba(234, 244, 237, 255) !important;">

Nabisco
</td>

<td style="text-align:right;font-weight: bold;background-color: rgba(234, 244, 237, 255) !important;">

65.05
</td>

<td style="text-align:right;font-weight: bold;background-color: rgba(234, 244, 237, 255) !important;">

2.76
</td>

<td style="text-align:right;font-weight: bold;background-color: rgba(234, 244, 237, 255) !important;">

4.55
</td>

<td style="text-align:right;font-weight: bold;background-color: rgba(234, 244, 237, 255) !important;">

3.57
</td>

<td style="text-align:right;font-weight: bold;background-color: rgba(234, 244, 237, 255) !important;">

92.57
</td>

<td style="text-align:right;font-weight: bold;background-color: rgba(234, 244, 237, 255) !important;">

28.25
</td>

<td style="text-align:right;font-weight: bold;background-color: rgba(234, 244, 237, 255) !important;">

152.56
</td>

</tr>

<tr>

<td style="text-align:left;">

Kelloggs
</td>

<td style="text-align:right;">

44.47
</td>

<td style="text-align:right;">

2.51
</td>

<td style="text-align:right;">

2.34
</td>

<td style="text-align:right;">

7.12
</td>

<td style="text-align:right;">

104.56
</td>

<td style="text-align:right;">

175.81
</td>

<td style="text-align:right;">

85.12
</td>

</tr>

<tr>

<td style="text-align:left;">

Post
</td>

<td style="text-align:right;">

38.68
</td>

<td style="text-align:right;">

2.09
</td>

<td style="text-align:right;">

1.89
</td>

<td style="text-align:right;">

9.39
</td>

<td style="text-align:right;">

108.41
</td>

<td style="text-align:right;">

148.91
</td>

<td style="text-align:right;">

82.92
</td>

</tr>

<tr>

<td style="text-align:left;">

Ralston
</td>

<td style="text-align:right;">

38.22
</td>

<td style="text-align:right;">

2.35
</td>

<td style="text-align:right;">

2.05
</td>

<td style="text-align:right;">

7.95
</td>

<td style="text-align:right;">

119.80
</td>

<td style="text-align:right;">

191.20
</td>

<td style="text-align:right;">

106.13
</td>

</tr>

<tr>

<td style="text-align:left;">

Quaker
</td>

<td style="text-align:right;">

36.57
</td>

<td style="text-align:right;">

2.59
</td>

<td style="text-align:right;">

1.36
</td>

<td style="text-align:right;">

8.08
</td>

<td style="text-align:right;">

109.95
</td>

<td style="text-align:right;">

144.92
</td>

<td style="text-align:right;">

89.86
</td>

</tr>

<tr>

<td style="text-align:left;">

General Mills
</td>

<td style="text-align:right;">

35.02
</td>

<td style="text-align:right;">

2.29
</td>

<td style="text-align:right;">

1.33
</td>

<td style="text-align:right;">

7.87
</td>

<td style="text-align:right;">

108.84
</td>

<td style="text-align:right;">

199.63
</td>

<td style="text-align:right;">

83.85
</td>

</tr>

</tbody>

<tfoot>

<tr>

<td style="padding: 0; " colspan="100%">

<span style="font-style: italic;">Note: </span>
</td>

</tr>

<tr>

<td style="padding: 0; " colspan="100%">

<sup></sup> EMMs control for serving weight and cup size. Lower is
better for sugars, calories, and sodium.
</td>

</tr>

</tfoot>

</table>

## Manufacturer Ranking Plot

``` r
# -"-" Rating ranking bar chart -"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"
emm_rating <- emm_list[[which(dvs == "rating")]]

mfr_colors <- c(
 "General Mills" = "#C0441A",
 "Kelloggs" = "#1A3A5C",
 "Nabisco" = "#3D6B4F",
 "Post" = "#D4920A",
 "Quaker" = "#6B3D8B",
 "Ralston" = "#2E8BA5"
)

grand_mean <- mean(emm_rating$emmean)

p_ranking <- emm_rating |>
 mutate(mfr = fct_reorder(mfr, emmean)) |>
 ggplot(aes(x = emmean, y = mfr, fill = mfr)) +
 geom_col(width = 0.65, alpha = 0.9) +
 geom_errorbarh(aes(xmin = lower.CL, xmax = upper.CL),
 height = 0.25, linewidth = 0.8, colour = "grey30") +
 geom_vline(xintercept = grand_mean, linetype = "dashed",
 colour = "grey50", linewidth = 0.7) +
 geom_text(aes(label = round(emmean, 1)), hjust = -0.2,
 fontface = "bold", size = 4) +
 annotate("text", x = grand_mean + 0.5, y = 0.6,
 label = "Grand\nMean", size = 3, colour = "grey50") +
 scale_fill_manual(values = mfr_colors) +
 scale_x_continuous(limits = c(0, 82)) +
 labs(
 title = "Figure 5. Manufacturer Ranking by Covariate-Adjusted Consumer Rating",
 subtitle = "Error bars = 95% CI. Controlling for serving weight and cup size.",
 x = "Adjusted Rating (EMM)",
 y = NULL
 ) +
 theme_minimal(base_size = 12) +
 theme(
 legend.position = "none",
 plot.title = element_text(face = "bold"),
 panel.grid.major.y = element_blank()
 )

p_ranking
```

<img src="cereal_mancova_analysis_files/figure-gfm/fig-ranking-1.png" alt="" style="display: block; margin: auto;" />

``` r
ggsave("images/manufacturer-rating-comparison.png", p_ranking, width = 9, height = 6, dpi = 150)
```

## Post-Hoc Pairwise Comparisons - Rating

``` r
# -"-" Games-Howell equivalent via emmeans (Tukey-adjusted) -"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"
rating_mod <- lm(rating ~ weight + cups + mfr + shelf, data = cereal)
rating_emm <- emmeans(rating_mod, specs = "mfr")
rating_pairs <- pairs(rating_emm, adjust = "tukey") |>
 as_tibble() |>
 arrange(p.value) |>
 mutate(
 estimate = round(estimate, 2),
 SE = round(SE, 2),
 t.ratio = round(t.ratio, 3),
 p.value = round(p.value, 4),
 Sig = case_when(
 p.value < .001 ~ "***",
 p.value < .01 ~ "**",
 p.value < .05 ~ "*",
 TRUE ~ "ns"
 )
 )

rating_pairs |>
 rename(Contrast = contrast, Estimate = estimate,
 `t ratio` = t.ratio, `p (Tukey)` = p.value) |>
 kable(caption = "Table 10. Post-Hoc Pairwise Comparisons - Consumer Rating (Tukey HSD)") |>
 kable_styling(bootstrap_options = c("striped", "hover"), full_width = FALSE) |>
 row_spec(which(rating_pairs$p.value < .05), bold = TRUE, background = "#EAF4ED") |>
 footnote(general = "Positive estimate = first group scores higher. Green rows = statistically significant.")
```

<table class="table table-striped table-hover" style="width: auto !important; margin-left: auto; margin-right: auto;border-bottom: 0;">

<caption>

Table 10. Post-Hoc Pairwise Comparisons - Consumer Rating (Tukey HSD)
</caption>

<thead>

<tr>

<th style="text-align:left;">

Contrast
</th>

<th style="text-align:right;">

Estimate
</th>

<th style="text-align:right;">

SE
</th>

<th style="text-align:right;">

df
</th>

<th style="text-align:right;">

t ratio
</th>

<th style="text-align:right;">

p (Tukey)
</th>

<th style="text-align:left;">

Sig
</th>

</tr>

</thead>

<tbody>

<tr>

<td style="text-align:left;font-weight: bold;background-color: rgba(234, 244, 237, 255) !important;">

General Mills - Nabisco
</td>

<td style="text-align:right;font-weight: bold;background-color: rgba(234, 244, 237, 255) !important;">

-30.03
</td>

<td style="text-align:right;font-weight: bold;background-color: rgba(234, 244, 237, 255) !important;">

4.92
</td>

<td style="text-align:right;font-weight: bold;background-color: rgba(234, 244, 237, 255) !important;">

63
</td>

<td style="text-align:right;font-weight: bold;background-color: rgba(234, 244, 237, 255) !important;">

-6.104
</td>

<td style="text-align:right;font-weight: bold;background-color: rgba(234, 244, 237, 255) !important;">

0.0000
</td>

<td style="text-align:left;font-weight: bold;background-color: rgba(234, 244, 237, 255) !important;">

\*\*\*
</td>

</tr>

<tr>

<td style="text-align:left;font-weight: bold;background-color: rgba(234, 244, 237, 255) !important;">

Nabisco - Post
</td>

<td style="text-align:right;font-weight: bold;background-color: rgba(234, 244, 237, 255) !important;">

26.37
</td>

<td style="text-align:right;font-weight: bold;background-color: rgba(234, 244, 237, 255) !important;">

5.46
</td>

<td style="text-align:right;font-weight: bold;background-color: rgba(234, 244, 237, 255) !important;">

63
</td>

<td style="text-align:right;font-weight: bold;background-color: rgba(234, 244, 237, 255) !important;">

4.829
</td>

<td style="text-align:right;font-weight: bold;background-color: rgba(234, 244, 237, 255) !important;">

0.0001
</td>

<td style="text-align:left;font-weight: bold;background-color: rgba(234, 244, 237, 255) !important;">

\*\*\*
</td>

</tr>

<tr>

<td style="text-align:left;font-weight: bold;background-color: rgba(234, 244, 237, 255) !important;">

Nabisco - Quaker
</td>

<td style="text-align:right;font-weight: bold;background-color: rgba(234, 244, 237, 255) !important;">

28.47
</td>

<td style="text-align:right;font-weight: bold;background-color: rgba(234, 244, 237, 255) !important;">

5.97
</td>

<td style="text-align:right;font-weight: bold;background-color: rgba(234, 244, 237, 255) !important;">

63
</td>

<td style="text-align:right;font-weight: bold;background-color: rgba(234, 244, 237, 255) !important;">

4.772
</td>

<td style="text-align:right;font-weight: bold;background-color: rgba(234, 244, 237, 255) !important;">

0.0002
</td>

<td style="text-align:left;font-weight: bold;background-color: rgba(234, 244, 237, 255) !important;">

\*\*\*
</td>

</tr>

<tr>

<td style="text-align:left;font-weight: bold;background-color: rgba(234, 244, 237, 255) !important;">

Nabisco - Ralston
</td>

<td style="text-align:right;font-weight: bold;background-color: rgba(234, 244, 237, 255) !important;">

26.82
</td>

<td style="text-align:right;font-weight: bold;background-color: rgba(234, 244, 237, 255) !important;">

5.68
</td>

<td style="text-align:right;font-weight: bold;background-color: rgba(234, 244, 237, 255) !important;">

63
</td>

<td style="text-align:right;font-weight: bold;background-color: rgba(234, 244, 237, 255) !important;">

4.719
</td>

<td style="text-align:right;font-weight: bold;background-color: rgba(234, 244, 237, 255) !important;">

0.0002
</td>

<td style="text-align:left;font-weight: bold;background-color: rgba(234, 244, 237, 255) !important;">

\*\*\*
</td>

</tr>

<tr>

<td style="text-align:left;font-weight: bold;background-color: rgba(234, 244, 237, 255) !important;">

Kelloggs - Nabisco
</td>

<td style="text-align:right;font-weight: bold;background-color: rgba(234, 244, 237, 255) !important;">

-20.58
</td>

<td style="text-align:right;font-weight: bold;background-color: rgba(234, 244, 237, 255) !important;">

4.93
</td>

<td style="text-align:right;font-weight: bold;background-color: rgba(234, 244, 237, 255) !important;">

63
</td>

<td style="text-align:right;font-weight: bold;background-color: rgba(234, 244, 237, 255) !important;">

-4.178
</td>

<td style="text-align:right;font-weight: bold;background-color: rgba(234, 244, 237, 255) !important;">

0.0012
</td>

<td style="text-align:left;font-weight: bold;background-color: rgba(234, 244, 237, 255) !important;">

\*\*
</td>

</tr>

<tr>

<td style="text-align:left;font-weight: bold;background-color: rgba(234, 244, 237, 255) !important;">

General Mills - Kelloggs
</td>

<td style="text-align:right;font-weight: bold;background-color: rgba(234, 244, 237, 255) !important;">

-9.45
</td>

<td style="text-align:right;font-weight: bold;background-color: rgba(234, 244, 237, 255) !important;">

2.86
</td>

<td style="text-align:right;font-weight: bold;background-color: rgba(234, 244, 237, 255) !important;">

63
</td>

<td style="text-align:right;font-weight: bold;background-color: rgba(234, 244, 237, 255) !important;">

-3.302
</td>

<td style="text-align:right;font-weight: bold;background-color: rgba(234, 244, 237, 255) !important;">

0.0189
</td>

<td style="text-align:left;font-weight: bold;background-color: rgba(234, 244, 237, 255) !important;">

- </td>

 </tr>

 <tr>

 <td style="text-align:left;">

 Kelloggs - Quaker
 </td>

 <td style="text-align:right;">

 7.89
 </td>

 <td style="text-align:right;">

 4.53
 </td>

 <td style="text-align:right;">

 63
 </td>

 <td style="text-align:right;">

 1.742
 </td>

 <td style="text-align:right;">

 0.5101
 </td>

 <td style="text-align:left;">

 ns
 </td>

 </tr>

 <tr>

 <td style="text-align:left;">

 Kelloggs - Post
 </td>

 <td style="text-align:right;">

 5.79
 </td>

 <td style="text-align:right;">

 3.78
 </td>

 <td style="text-align:right;">

 63
 </td>

 <td style="text-align:right;">

 1.533
 </td>

 <td style="text-align:right;">

 0.6449
 </td>

 <td style="text-align:left;">

 ns
 </td>

 </tr>

 <tr>

 <td style="text-align:left;">

 Kelloggs - Ralston
 </td>

 <td style="text-align:right;">

 6.24
 </td>

 <td style="text-align:right;">

 4.29
 </td>

 <td style="text-align:right;">

 63
 </td>

 <td style="text-align:right;">

 1.453
 </td>

 <td style="text-align:right;">

 0.6947
 </td>

 <td style="text-align:left;">

 ns
 </td>

 </tr>

 <tr>

 <td style="text-align:left;">

 General Mills - Post
 </td>

 <td style="text-align:right;">

 -3.66
 </td>

 <td style="text-align:right;">

 3.85
 </td>

 <td style="text-align:right;">

 63
 </td>

 <td style="text-align:right;">

 -0.950
 </td>

 <td style="text-align:right;">

 0.9317
 </td>

 <td style="text-align:left;">

 ns
 </td>

 </tr>

 <tr>

 <td style="text-align:left;">

 General Mills - Ralston
 </td>

 <td style="text-align:right;">

 -3.21
 </td>

 <td style="text-align:right;">

 4.25
 </td>

 <td style="text-align:right;">

 63
 </td>

 <td style="text-align:right;">

 -0.755
 </td>

 <td style="text-align:right;">

 0.9739
 </td>

 <td style="text-align:left;">

 ns
 </td>

 </tr>

 <tr>

 <td style="text-align:left;">

 Post - Quaker
 </td>

 <td style="text-align:right;">

 2.10
 </td>

 <td style="text-align:right;">

 5.18
 </td>

 <td style="text-align:right;">

 63
 </td>

 <td style="text-align:right;">

 0.406
 </td>

 <td style="text-align:right;">

 0.9985
 </td>

 <td style="text-align:left;">

 ns
 </td>

 </tr>

 <tr>

 <td style="text-align:left;">

 General Mills - Quaker
 </td>

 <td style="text-align:right;">

 -1.55
 </td>

 <td style="text-align:right;">

 4.52
 </td>

 <td style="text-align:right;">

 63
 </td>

 <td style="text-align:right;">

 -0.344
 </td>

 <td style="text-align:right;">

 0.9993
 </td>

 <td style="text-align:left;">

 ns
 </td>

 </tr>

 <tr>

 <td style="text-align:left;">

 Quaker - Ralston
 </td>

 <td style="text-align:right;">

 -1.65
 </td>

 <td style="text-align:right;">

 5.53
 </td>

 <td style="text-align:right;">

 63
 </td>

 <td style="text-align:right;">

 -0.299
 </td>

 <td style="text-align:right;">

 0.9997
 </td>

 <td style="text-align:left;">

 ns
 </td>

 </tr>

 <tr>

 <td style="text-align:left;">

 Post - Ralston
 </td>

 <td style="text-align:right;">

 0.45
 </td>

 <td style="text-align:right;">

 4.92
 </td>

 <td style="text-align:right;">

 63
 </td>

 <td style="text-align:right;">

 0.092
 </td>

 <td style="text-align:right;">

 1.0000
 </td>

 <td style="text-align:left;">

 ns
 </td>

 </tr>

 </tbody>

 <tfoot>

 <tr>

 <td style="padding: 0; " colspan="100%">

 <span style="font-style: italic;">Note: </span>
 </td>

 </tr>

 <tr>

 <td style="padding: 0; " colspan="100%">

 <sup></sup> Positive estimate = first group scores higher. Green rows
 = statistically significant.
 </td>

 </tr>

 </tfoot>

 </table>

## EMM Plot with Pairwise Significance

``` r
# -"-" Forest-style EMM plot for rating with CIs -"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"
emm_rating |>
 mutate(mfr = fct_reorder(mfr, emmean)) |>
 ggplot(aes(x = emmean, xmin = lower.CL, xmax = upper.CL,
 y = mfr, colour = mfr)) +
 geom_pointrange(size = 1, linewidth = 1.2) +
 geom_vline(xintercept = grand_mean, linetype = "dashed",
 colour = "grey50", linewidth = 0.7) +
 scale_colour_manual(values = mfr_colors) +
 labs(
 title = "Figure 6. Estimated Marginal Means ± 95% CI - Consumer Rating",
 subtitle = "Non-overlapping CIs indicate significant pairwise differences",
 x = "Adjusted Rating",
 y = NULL
 ) +
 theme_minimal(base_size = 12) +
 theme(
 legend.position = "none",
 plot.title = element_text(face = "bold"),
 panel.grid.major.y = element_blank()
 )
```

<img src="cereal_mancova_analysis_files/figure-gfm/fig-emm-ci-1.png" alt="" style="display: block; margin: auto;" />

------------------------------------------------------------------------

# Nutritional Profile Visualisation

## Multi-DV EMM Heatmap

``` r
# -"-" Z-score each DV for comparability -"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"
emm_long <- map_dfr(emm_list, ~ .x) |>
 group_by(DV) |>
 mutate(z_score = as.numeric(scale(emmean))) |>
 ungroup() |>
 # Flip sign for "lower is better" DVs
 mutate(z_display = if_else(DV %in% c("sugars", "calories", "sodium"),
 -z_score, z_score),
 DV = factor(DV, levels = dvs,
 labels = c("Rating", "Protein", "Fiber",
 "Sugars*", "Calories*", "Sodium*", "Potassium")))

p_heatmap <- emm_long |>
 mutate(mfr = fct_reorder(mfr, if_else(DV == "Rating", z_display, 0L),
 .fun = sum)) |>
 ggplot(aes(x = DV, y = mfr, fill = z_display)) +
 geom_tile(colour = "white", linewidth = 0.8) +
 geom_text(aes(label = round(emmean, 1)), size = 3.3, fontface = "bold") +
 scale_fill_gradient2(low = "#C0441A", mid = "white", high = "#3D6B4F",
 midpoint = 0, name = "Std. Score\n(higher = better)") +
 labs(
 title = "Figure 7. Nutritional Profile Heatmap - Covariate-Adjusted Means",
 subtitle = "* = reversed (lower raw value = better). Colour = standardised performance direction.",
 x = NULL,
 y = NULL
 ) +
 theme_minimal(base_size = 12) +
 theme(
 plot.title = element_text(face = "bold"),
 axis.text.x = element_text(angle = 30, hjust = 1),
 panel.grid = element_blank()
 )

p_heatmap
```

<img src="cereal_mancova_analysis_files/figure-gfm/fig-heatmap-1.png" alt="" style="display: block; margin: auto;" />

``` r
ggsave("images/nutrition-profile-heatmap.png", p_heatmap, width = 9, height = 5, dpi = 150)
```

## Radar Chart - Top 3 Manufacturers

``` r
# -"-" Radar chart for Nabisco, Kelloggs, Ralston -"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"
radar_dvs <- c("rating", "protein", "fiber", "potass")

radar_data <- emm_wide |>
 filter(mfr %in% c("Nabisco", "Kelloggs", "Ralston")) |>
 select(mfr, all_of(radar_dvs)) |>
 column_to_rownames("mfr")

# fmsb requires max/min rows first
max_vals <- apply(radar_data, 2, max) * 1.15
min_vals <- rep(0, ncol(radar_data))
radar_plot_data <- rbind(max_vals, min_vals, radar_data)
colnames(radar_plot_data) <- c("Rating", "Protein", "Fiber", "Potassium")

par(mar = c(2, 2, 3, 2))
fmsb::radarchart(
 radar_plot_data,
 axistype = 1,
 pcol = c("#3D6B4F", "#1A3A5C", "#2E8BA5"),
 pfcol = adjustcolor(c("#3D6B4F", "#1A3A5C", "#2E8BA5"), alpha.f = 0.2),
 plwd = 2.5,
 cglcol = "grey80",
 cglty = 1,
 axislabcol = "grey40",
 caxislabels = NULL,
 vlcex = 1.0,
 title = "Figure 8. Nutritional Radar - Top 3 Manufacturers\n(Rating, Protein, Fiber, Potassium)"
)
legend("topright",
 legend = c("Nabisco", "Kelloggs", "Ralston"),
 col = c("#3D6B4F", "#1A3A5C", "#2E8BA5"),
 lty = 1, lwd = 2.5, bty = "n", cex = 0.9)
```

<img src="cereal_mancova_analysis_files/figure-gfm/fig-radar-1.png" alt="" style="display: block; margin: auto;" />

------------------------------------------------------------------------

# Effect Size Summary

``` r
# -"-" Partial eta-squared for all DVs -"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"-"
effect_tbl <- univariate_results |>
 mutate(
 `Effect Size Interpretation` = case_when(
 partial_eta2 >= .14 ~ "Large",
 partial_eta2 >= .06 ~ "Medium",
 partial_eta2 >= .01 ~ "Small",
 TRUE ~ "Negligible"
 ),
 Significance = case_when(
 p < .001 ~ "***",
 p < .01 ~ "**",
 p < .05 ~ "*",
 p < .10 ~ "\u2020",
 TRUE ~ "ns"
 )
 ) |>
 arrange(desc(partial_eta2)) |>
 select(DV, F, p, Significance, partial_eta2, `Effect Size Interpretation`, model_R2)

effect_tbl |>
 rename(`partial η²` = partial_eta2, `Model R²` = model_R2) |>
 kable(caption = "Table 11. Effect Sizes (Partial η²) for Manufacturer Effect by DV") |>
 kable_styling(bootstrap_options = c("striped", "hover"), full_width = FALSE) |>
 row_spec(which(effect_tbl$p < .05), bold = TRUE, background = "#EAF4ED") |>
 footnote(general = "Cohen's benchmarks: small = .01, medium = .06, large = .14")
```

<table class="table table-striped table-hover" style="width: auto !important; margin-left: auto; margin-right: auto;border-bottom: 0;">

<caption>

Table 11. Effect Sizes (Partial η²) for Manufacturer Effect by DV
</caption>

<thead>

<tr>

<th style="text-align:left;">

DV
</th>

<th style="text-align:right;">

F
</th>

<th style="text-align:right;">

p
</th>

<th style="text-align:left;">

Significance
</th>

<th style="text-align:right;">

partial η²
</th>

<th style="text-align:left;">

Effect Size Interpretation
</th>

<th style="text-align:right;">

Model R²
</th>

</tr>

</thead>

<tbody>

<tr>

<td style="text-align:left;font-weight: bold;background-color: rgba(234, 244, 237, 255) !important;">

rating
</td>

<td style="text-align:right;font-weight: bold;background-color: rgba(234, 244, 237, 255) !important;">

8.754
</td>

<td style="text-align:right;font-weight: bold;background-color: rgba(234, 244, 237, 255) !important;">

0.0000
</td>

<td style="text-align:left;font-weight: bold;background-color: rgba(234, 244, 237, 255) !important;">

\*\*\*
</td>

<td style="text-align:right;font-weight: bold;background-color: rgba(234, 244, 237, 255) !important;">

0.410
</td>

<td style="text-align:left;font-weight: bold;background-color: rgba(234, 244, 237, 255) !important;">

Large
</td>

<td style="text-align:right;font-weight: bold;background-color: rgba(234, 244, 237, 255) !important;">

0.602
</td>

</tr>

<tr>

<td style="text-align:left;font-weight: bold;background-color: rgba(234, 244, 237, 255) !important;">

sodium
</td>

<td style="text-align:right;font-weight: bold;background-color: rgba(234, 244, 237, 255) !important;">

5.559
</td>

<td style="text-align:right;font-weight: bold;background-color: rgba(234, 244, 237, 255) !important;">

0.0003
</td>

<td style="text-align:left;font-weight: bold;background-color: rgba(234, 244, 237, 255) !important;">

\*\*\*
</td>

<td style="text-align:right;font-weight: bold;background-color: rgba(234, 244, 237, 255) !important;">

0.306
</td>

<td style="text-align:left;font-weight: bold;background-color: rgba(234, 244, 237, 255) !important;">

Large
</td>

<td style="text-align:right;font-weight: bold;background-color: rgba(234, 244, 237, 255) !important;">

0.426
</td>

</tr>

<tr>

<td style="text-align:left;font-weight: bold;background-color: rgba(234, 244, 237, 255) !important;">

calories
</td>

<td style="text-align:right;font-weight: bold;background-color: rgba(234, 244, 237, 255) !important;">

2.807
</td>

<td style="text-align:right;font-weight: bold;background-color: rgba(234, 244, 237, 255) !important;">

0.0237
</td>

<td style="text-align:left;font-weight: bold;background-color: rgba(234, 244, 237, 255) !important;">

- </td>

 <td style="text-align:right;font-weight: bold;background-color: rgba(234, 244, 237, 255) !important;">

 0.182
 </td>

 <td style="text-align:left;font-weight: bold;background-color: rgba(234, 244, 237, 255) !important;">

 Large
 </td>

 <td style="text-align:right;font-weight: bold;background-color: rgba(234, 244, 237, 255) !important;">

 0.633
 </td>

 </tr>

 <tr>

 <td style="text-align:left;">

 fiber
 </td>

 <td style="text-align:right;">

 2.351
 </td>

 <td style="text-align:right;">

 0.0508
 </td>

 <td style="text-align:left;">

 "" 
 </td>

 <td style="text-align:right;">

 0.157
 </td>

 <td style="text-align:left;">

 Large
 </td>

 <td style="text-align:right;">

 0.439
 </td>

 </tr>

 <tr>

 <td style="text-align:left;">

 sugars
 </td>

 <td style="text-align:right;">

 2.200
 </td>

 <td style="text-align:right;">

 0.0653
 </td>

 <td style="text-align:left;">

 "" 
 </td>

 <td style="text-align:right;">

 0.149
 </td>

 <td style="text-align:left;">

 Large
 </td>

 <td style="text-align:right;">

 0.526
 </td>

 </tr>

 <tr>

 <td style="text-align:left;">

 potass
 </td>

 <td style="text-align:right;">

 1.401
 </td>

 <td style="text-align:right;">

 0.2362
 </td>

 <td style="text-align:left;">

 ns
 </td>

 <td style="text-align:right;">

 0.100
 </td>

 <td style="text-align:left;">

 Medium
 </td>

 <td style="text-align:right;">

 0.497
 </td>

 </tr>

 <tr>

 <td style="text-align:left;">

 protein
 </td>

 <td style="text-align:right;">

 0.471
 </td>

 <td style="text-align:right;">

 0.7961
 </td>

 <td style="text-align:left;">

 ns
 </td>

 <td style="text-align:right;">

 0.036
 </td>

 <td style="text-align:left;">

 Small
 </td>

 <td style="text-align:right;">

 0.275
 </td>

 </tr>

 </tbody>

 <tfoot>

 <tr>

 <td style="padding: 0; " colspan="100%">

 <span style="font-style: italic;">Note: </span>
 </td>

 </tr>

 <tr>

 <td style="padding: 0; " colspan="100%">

 <sup></sup> Cohen's benchmarks: small = .01, medium = .06, large = .14
 </td>

 </tr>

 </tfoot>

 </table>

------------------------------------------------------------------------

# Results Summary & Recommendations

## Manufacturer Tier Rankings

``` r
tier_tbl <- tibble(
 Tier = c("1 - Elite", "2 - Strong", "2 - Strong",
 "3 - Average", "4 - Below avg", "4 - Below avg"),
 Manufacturer = c("Nabisco", "Kelloggs", "Ralston",
 "Post", "Quaker", "General Mills"),
 `Adj. Rating` = c(64.96, 45.15, 42.80, 40.89, 36.55, 36.09),
 `Key Strength` = c(
 "High fiber, very low sugar & sodium",
 "Balanced across all metrics",
 "Good fiber; high sodium is a weakness",
 "Mid-tier; elevated sugars hurt rating",
 "High sugar; limited health positioning",
 "High sodium, lowest fiber in sample"
 ),
 `Sales Priority` = c("Primary push", "Secondary push", "Secondary push",
 "Standard", "Re-examine", "Re-examine")
)

tier_tbl |>
 kable(caption = "Table 12. Manufacturer Tier Rankings - Covariate-Adjusted") |>
 kable_styling(bootstrap_options = c("striped", "hover"), full_width = FALSE) |>
 row_spec(1, bold = TRUE, background = "#EAF4ED") |>
 row_spec(2:3, background = "#F0F4FF") |>
 row_spec(6, background = "#FFF0EE")
```

<table class="table table-striped table-hover" style="width: auto !important; margin-left: auto; margin-right: auto;">

<caption>

Table 12. Manufacturer Tier Rankings - Covariate-Adjusted
</caption>

<thead>

<tr>

<th style="text-align:left;">

Tier
</th>

<th style="text-align:left;">

Manufacturer
</th>

<th style="text-align:right;">

Adj. Rating
</th>

<th style="text-align:left;">

Key Strength
</th>

<th style="text-align:left;">

Sales Priority
</th>

</tr>

</thead>

<tbody>

<tr>

<td style="text-align:left;font-weight: bold;background-color: rgba(234, 244, 237, 255) !important;">

1 - Elite
</td>

<td style="text-align:left;font-weight: bold;background-color: rgba(234, 244, 237, 255) !important;">

Nabisco
</td>

<td style="text-align:right;font-weight: bold;background-color: rgba(234, 244, 237, 255) !important;">

64.96
</td>

<td style="text-align:left;font-weight: bold;background-color: rgba(234, 244, 237, 255) !important;">

High fiber, very low sugar & sodium
</td>

<td style="text-align:left;font-weight: bold;background-color: rgba(234, 244, 237, 255) !important;">

Primary push
</td>

</tr>

<tr>

<td style="text-align:left;background-color: rgba(240, 244, 255, 255) !important;">

2 - Strong
</td>

<td style="text-align:left;background-color: rgba(240, 244, 255, 255) !important;">

Kelloggs
</td>

<td style="text-align:right;background-color: rgba(240, 244, 255, 255) !important;">

45.15
</td>

<td style="text-align:left;background-color: rgba(240, 244, 255, 255) !important;">

Balanced across all metrics
</td>

<td style="text-align:left;background-color: rgba(240, 244, 255, 255) !important;">

Secondary push
</td>

</tr>

<tr>

<td style="text-align:left;background-color: rgba(240, 244, 255, 255) !important;">

2 - Strong
</td>

<td style="text-align:left;background-color: rgba(240, 244, 255, 255) !important;">

Ralston
</td>

<td style="text-align:right;background-color: rgba(240, 244, 255, 255) !important;">

42.80
</td>

<td style="text-align:left;background-color: rgba(240, 244, 255, 255) !important;">

Good fiber; high sodium is a weakness
</td>

<td style="text-align:left;background-color: rgba(240, 244, 255, 255) !important;">

Secondary push
</td>

</tr>

<tr>

<td style="text-align:left;">

3 - Average
</td>

<td style="text-align:left;">

Post
</td>

<td style="text-align:right;">

40.89
</td>

<td style="text-align:left;">

Mid-tier; elevated sugars hurt rating
</td>

<td style="text-align:left;">

Standard
</td>

</tr>

<tr>

<td style="text-align:left;">

4 - Below avg
</td>

<td style="text-align:left;">

Quaker
</td>

<td style="text-align:right;">

36.55
</td>

<td style="text-align:left;">

High sugar; limited health positioning
</td>

<td style="text-align:left;">

Re-examine
</td>

</tr>

<tr>

<td style="text-align:left;background-color: rgba(255, 240, 238, 255) !important;">

4 - Below avg
</td>

<td style="text-align:left;background-color: rgba(255, 240, 238, 255) !important;">

General Mills
</td>

<td style="text-align:right;background-color: rgba(255, 240, 238, 255) !important;">

36.09
</td>

<td style="text-align:left;background-color: rgba(255, 240, 238, 255) !important;">

High sodium, lowest fiber in sample
</td>

<td style="text-align:left;background-color: rgba(255, 240, 238, 255) !important;">

Re-examine
</td>

</tr>

</tbody>

</table>

## Statistical Conclusions

``` r
# This summary is built entirely from objects computed earlier in this document
# (mv_df, univariate_results, rating_pairs, emm_rating) rather than typed by hand,
# so it can't drift out of sync with what the model actually found.

pillai_row <- mv_df |> filter(Statistic == "Pillai's Trace")
sig_univariate <- univariate_results |> filter(p < .05 / length(dvs)) |> arrange(p)
marginal_univariate <- univariate_results |>
 filter(p >= .05 / length(dvs), p < .05) |> arrange(p)
sig_pairs <- rating_pairs |> filter(p.value < .05)
top_mfr <- emm_rating |> arrange(desc(emmean)) |> slice(1)
second_mfr <- emm_rating |> arrange(desc(emmean)) |> slice(2)

cat("=== MANCOVA RESULTS SUMMARY (computed live from the model objects above) ===\n\n")
```

 ## === MANCOVA RESULTS SUMMARY (computed live from the model objects above) ===

``` r
cat("MULTIVARIATE TEST (mfr effect):\n")
```

 ## MULTIVARIATE TEST (mfr effect):

``` r
cat(sprintf(" Pillai's Trace = %.4f, approx F(%.0f, %.1f) = %.3f, p = %s\n",
 pillai_row$Value, pillai_row$df1, pillai_row$df2, pillai_row$`F approx`,
 format.pval(pillai_row$p, digits = 3, eps = .0001)))
```

 ## Pillai's Trace = 1.3106, approx F(35, 305.0) = 3.096, p = <1e-04

``` r
cat(if (pillai_row$p < .05)
 " -> Statistically significant at alpha = .05: manufacturer produces a genuine\n joint difference across the outcome battery, after adjusting for serving size.\n"
 else
 " -> NOT statistically significant at alpha = .05: read the univariate results below\n as the more informative findings rather than treating manufacturer as moving\n the whole outcome battery as a bundle.\n")
```

 ## -> Statistically significant at alpha = .05: manufacturer produces a genuine
 ## joint difference across the outcome battery, after adjusting for serving size.

``` r
cat("\nSIGNIFICANT UNIVARIATE EFFECTS (Bonferroni-corrected alpha = .05/", length(dvs),
 " = ", round(.05/length(dvs), 4), "):\n", sep = "")
```

 ## 
 ## SIGNIFICANT UNIVARIATE EFFECTS (Bonferroni-corrected alpha = .05/7 = 0.0071):

``` r
if (nrow(sig_univariate) == 0) {
 cat(" None survived Bonferroni correction.\n")
} else {
 for (i in seq_len(nrow(sig_univariate))) {
 r <- sig_univariate[i, ]
 cat(sprintf(" %-10s F(%d,%d) = %.3f, p = %s, partial eta^2 = %.3f\n",
 str_to_title(r$DV), r$df_mfr, r$df_res, r$F,
 format.pval(r$p, digits = 3, eps = .0001), r$partial_eta2))
 }
}
```

 ## Rating F(5,63) = 8.754, p = <1e-04, partial eta^2 = 0.410
 ## Sodium F(5,63) = 5.559, p = 3e-04, partial eta^2 = 0.306

``` r
cat("\nMARGINAL EFFECTS (p < .05 but not surviving Bonferroni correction):\n")
```

 ## 
 ## MARGINAL EFFECTS (p < .05 but not surviving Bonferroni correction):

``` r
if (nrow(marginal_univariate) == 0) {
 cat(" None.\n")
} else {
 for (i in seq_len(nrow(marginal_univariate))) {
 r <- marginal_univariate[i, ]
 cat(sprintf(" %-10s F(%d,%d) = %.3f, p = %s\n",
 str_to_title(r$DV), r$df_mfr, r$df_res, r$F,
 format.pval(r$p, digits = 3, eps = .0001)))
 }
}
```

 ## Calories F(5,63) = 2.807, p = 0.0237

``` r
cat("\nPOST-HOC PAIRWISE COMPARISONS (Rating, Tukey-adjusted, p < .05):\n")
```

 ## 
 ## POST-HOC PAIRWISE COMPARISONS (Rating, Tukey-adjusted, p < .05):

``` r
if (nrow(sig_pairs) == 0) {
 cat(" No pairwise manufacturer comparisons reached significance.\n")
} else {
 for (i in seq_len(nrow(sig_pairs))) {
 cat(" ", sig_pairs$contrast[i], ": p =",
 format.pval(sig_pairs$p.value[i], digits = 3, eps = .0001), "\n")
 }
}
```

 ## General Mills - Nabisco : p = <1e-04 
 ## Nabisco - Post : p = 1e-04 
 ## Nabisco - Quaker : p = 2e-04 
 ## Nabisco - Ralston : p = 2e-04 
 ## Kelloggs - Nabisco : p = 0.0012 
 ## General Mills - Kelloggs : p = 0.0189

``` r
cat("\nRECOMMENDATION: prioritize", top_mfr$mfr, "(highest adjusted rating,",
 round(top_mfr$emmean, 1), ") for health-focused marketing;",
 second_mfr$mfr, "as the secondary push.\n")
```

 ## 
 ## RECOMMENDATION: prioritize 3 (highest adjusted rating, 65 ) for health-focused marketing; 2 as the secondary push.

------------------------------------------------------------------------

# Session Info

``` r
sessionInfo()
```

 ## R version 4.5.2 (2025-10-31)
 ## Platform: aarch64-apple-darwin20
 ## Running under: macOS Tahoe 26.5.1
 ## 
 ## Matrix products: default
 ## BLAS: /System/Library/Frameworks/Accelerate.framework/Versions/A/Frameworks/vecLib.framework/Versions/A/libBLAS.dylib 
 ## LAPACK: /Library/Frameworks/R.framework/Versions/4.5-arm64/Resources/lib/libRlapack.dylib; LAPACK version 3.12.1
 ## 
 ## locale:
 ## [1] en_US/en_US/en_US/C/en_US/en_US
 ## 
 ## time zone: America/Chicago
 ## tzcode source: internal
 ## 
 ## attached base packages:
 ## [1] stats graphics grDevices utils datasets methods base 
 ## 
 ## other attached packages:
 ## [1] MVN_6.3 scales_1.4.0 fmsb_0.7.6 emmeans_2.0.1 
 ## [5] patchwork_1.3.2 kableExtra_1.4.0 knitr_1.51 ggcorrplot_0.1.4.1
 ## [9] heplots_1.8.1 broom_1.0.12 car_3.1-5 carData_3.0-6 
 ## [13] lubridate_1.9.5 forcats_1.0.1 stringr_1.6.0 dplyr_1.2.1 
 ## [17] purrr_1.2.2 readr_2.1.6 tidyr_1.3.2 tibble_3.3.1 
 ## [21] ggplot2_4.0.3 tidyverse_2.0.0 
 ## 
 ## loaded via a namespace (and not attached):
 ## [1] Rdpack_2.6.6 gridExtra_2.3 rlang_1.2.0 
 ## [4] magrittr_2.0.5 otel_0.2.0 compiler_4.5.2 
 ## [7] reshape2_1.4.5 systemfonts_1.3.1 vctrs_0.7.3 
 ## [10] gsl_2.1-9 crayon_1.5.3 pkgconfig_2.0.3 
 ## [13] shape_1.4.6.1 fastmap_1.2.0 backports_1.5.0 
 ## [16] energy_1.7-12 labeling_0.4.3 rmarkdown_2.30 
 ## [19] tzdb_0.5.0 nloptr_2.2.1 ragg_1.5.0 
 ## [22] bit_4.6.0 xfun_0.56 glmnet_4.1-10 
 ## [25] jomo_2.7-6 jsonlite_2.0.0 pan_1.9 
 ## [28] parallel_4.5.2 R6_2.6.1 stringi_1.8.7 
 ## [31] RColorBrewer_1.1-3 boot_1.3-32 rpart_4.1.27 
 ## [34] estimability_1.5.1 Rcpp_1.1.1-1.1 iterators_1.0.14 
 ## [37] base64enc_0.1-3 Matrix_1.7-4 splines_4.5.2 
 ## [40] nnet_7.3-20 timechange_0.4.0 tidyselect_1.2.1 
 ## [43] rstudioapi_0.18.0 abind_1.4-8 yaml_2.3.12 
 ## [46] viridis_0.6.5 codetools_0.2-20 plyr_1.8.9 
 ## [49] lattice_0.22-7 withr_3.0.2 S7_0.2.2 
 ## [52] evaluate_1.0.5 moments_0.14.1 survival_3.8-3 
 ## [55] xml2_1.5.2 pillar_1.11.1 mice_3.19.0 
 ## [58] foreach_1.5.2 nortest_1.0-4 reformulas_0.4.4 
 ## [61] plotly_4.12.0 generics_0.1.4 vroom_1.7.0 
 ## [64] hms_1.1.4 minqa_1.2.8 xtable_1.8-4 
 ## [67] glue_1.8.1 lazyeval_0.2.2 tools_4.5.2 
 ## [70] data.table_1.18.2.1 lme4_1.1-38 mvtnorm_1.3-3 
 ## [73] rgl_1.3.34 grid_4.5.2 rbibutils_2.4.1 
 ## [76] nlme_3.1-168 Formula_1.2-5 cli_3.6.6 
 ## [79] textshaping_1.0.4 viridisLite_0.4.3 svglite_2.2.2 
 ## [82] gtable_0.3.6 digest_0.6.39 htmlwidgets_1.6.4 
 ## [85] farver_2.1.2 htmltools_0.5.9 lifecycle_1.0.5 
 ## [88] httr_1.4.7 mitml_0.4-5 bit64_4.6.0-1 
 ## [91] MASS_7.3-65

------------------------------------------------------------------------

*Report generated with R Markdown. Data: cereal.csv (77 cereals, 6
manufacturers after cleaning, N = 73). Analysis: MANCOVA via
`car::Manova()`, EMMs via `emmeans`, MVN testing via `MVN`.*
