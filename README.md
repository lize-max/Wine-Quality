README
================
Zetong Li

# What predicts higher Vinho Verde ratings?

**DS 201 \| Exploratory Data Analysis Capstone**

## 1. Business understanding

A Vinho Verde producer wants to know which routine laboratory measurements can help prioritize wines for a second tasting. Here, quality means the panel’s sensory rating. The original study used analytical measurements to help explain expert preferences. Penn State Extension explains that acetic acid is the principal contributor to volatile acidity and can impart a vinegar smell and taste. That gives us a reason to examine volatile acidity alongside other measurements. Red and white wines should be examined separately because their chemistry and production styles differ. [Cortez et al. (2009)](https://doi.org/10.1016/j.dss.2009.05.016) · [Penn State Extension](https://extension.psu.edu/volatile-acidity-in-wine)

**Question.** Which measurements track sensory quality within each wine type, and which relationships become harder to see when we combine the two types?

## 2. Data understanding

The [UCI Wine Quality dataset](https://doi.org/10.24432/C56S3T) contains 1,599 red and 4,898 white Vinho Verde observations from northern Portugal. Each record has 11 physicochemical predictors and one sensory outcome. The wine type comes from the source file and becomes an additional predictor for comparisons. The source defines quality on a 0–10 scale. The scores are ordered, and the distances between successive scores need not represent equal changes in perceived quality.

| Variable | Meaning | Measurement scale |
|----|----|----|
| Fixed acidity | Fixed acids, expressed as tartaric acid (g/L) | Ratio |
| Volatile acidity | Volatile acids, expressed as acetic acid (g/L) | Ratio |
| Citric acid | Citric acid concentration (g/L) | Ratio |
| Residual sugar | Sugar remaining after fermentation (g/L) | Ratio |
| Chlorides | Chloride content expressed as sodium chloride (g/L) | Ratio |
| Free sulfur dioxide | Unbound sulfur dioxide (mg/L) | Ratio |
| Total sulfur dioxide | Free and bound sulfur dioxide (mg/L) | Ratio |
| Density | Mass per volume (g/mL) | Ratio |
| pH | Logarithmic acidity measure | Interval (log scale) |
| Sulphates | Sulphates expressed as potassium sulphate (g/L) | Ratio |
| Alcohol | Alcohol by volume (%) | Ratio |
| Quality | Ordered sensory panel score | Ordinal |
| Wine type | Red or white, assigned from source file | Nominal |

## 3. Data preparation

The original files are semicolon-delimited with decimal points. The code checks the size, column names, numeric values and score range before combining the files. Repeated rows agree on all fields within a wine type. Without bottle or batch IDs we cannot tell whether they are duplicate entries or separate wines with identical recorded values, so the main analysis retains them and the sensitivity check keeps one of each distinct row.

``` r
red <- read.csv("data/winequality-red.csv", sep = ";")
white <- read.csv("data/winequality-white.csv", sep = ";")
stopifnot(nrow(red) == 1599, nrow(white) == 4898, ncol(red) == 12,
          identical(names(red), names(white)))
wine <- rbind(transform(red, type = "Red"), transform(white, type = "White"))
features <- setdiff(names(red), "quality")
stopifnot(all(vapply(wine[c(features, "quality")], is.numeric, logical(1))),
          all(vapply(wine[c(features, "quality")], function(x) all(is.finite(x)),
                     logical(1))),
          all(wine$quality %in% 0:10))

groups <- split(wine, wine$type)
audit <- t(vapply(groups, function(d) {
  c(Rows = nrow(d), Missing = sum(is.na(d)),
    Repeated = sum(duplicated(d)), Distinct = nrow(unique(d)))
}, numeric(4)))
knitr::kable(audit, caption = "Import checks by wine type")
```

|       | Rows | Missing | Repeated | Distinct |
|:------|-----:|--------:|---------:|---------:|
| Red   | 1599 |       0 |      240 |     1359 |
| White | 4898 |       0 |      937 |     3961 |

Import checks by wine type

## 4. Modeling and evaluation

### Explore the ratings and chemistry

The groups are different sizes, so the first chart uses percentages within each type. The second chart compares all 11 laboratory measurements using Spearman rank correlation. Rankings work with an ordinal outcome, accommodate skewed chemistry measurements and let us compare associations across measurements with different units.

``` r
colors <- c(Red = "#9F3657", White = "#27847E", Pooled = "#7E8997")
shares <- 100 * prop.table(table(wine$type, wine$quality), margin = 1)
barplot(shares, beside = TRUE, col = colors[rownames(shares)], border = NA,
        xlab = "Sensory quality score", ylab = "Percent within wine type",
        main = "Most ratings are 5 or 6", ylim = c(0, 53))
legend("topright", rownames(shares), fill = colors[rownames(shares)], bty = "n")
```

<img src="figures/rating-distribution-1.png" alt="Within-type percentages for quality scores 3 through 9"  />

``` r
rank_profile <- function(d) {
  vapply(features, function(x) cor(d[[x]], d$quality, method = "spearman"),
         numeric(1))
}
rho <- sapply(c(groups, list(Pooled = wine)), rank_profile)
index <- order(rho[, "Pooled"])
labels <- gsub(".", " ", rownames(rho)[index], fixed = TRUE)

old <- par(mar = c(4.5, 12, 3, 1))
plot(NA, xlim = c(-0.50, 0.55), ylim = c(0.5, 12.4), yaxt = "n",
     xlab = "Spearman rank correlation with quality", ylab = "",
     main = "Some relationships are obscured by pooling")
axis(2, at = seq_along(labels), labels = labels, las = 1, cex.axis = 0.82)
abline(v = 0, col = "#BBC3C8")
for (j in seq_len(ncol(rho))) {
  points(rho[index, j], seq_along(labels) + (j - 2) * 0.21,
         pch = 15 + j, col = colors[colnames(rho)[j]])
}
legend("top", colnames(rho), col = colors[colnames(rho)], pch = 16:18,
       horiz = TRUE, bty = "n")
```

<img src="figures/rank-screen-1.png" alt="Spearman correlations by feature for red, white and pooled wines"  />

``` r
par(old)
```

Alcohol tracks higher ratings in both types (red 0.48, white 0.44). It is a useful comparison point when deciding how to interpret the other laboratory measurements. Two results would be easy to miss in the pooled data:

- **Sulphates.** The pooled correlation is about 0.03. Within red wines it rises to 0.38, compared with 0.03 in white wines.
- **Total sulfur dioxide.** Both within-type correlations are about −0.20, while the pooled correlation is only -0.05. White wines have both a higher median total sulfur dioxide concentration (134 vs. 38 mg/L) and a larger share of scores of 7 or above (21.6% vs. 13.6%). The two groups occupy different parts of the pooled distribution, which can weaken its negative association.

### Check how relationships vary across ratings

The boxplots use the three common scores to show the shapes and overlap directly. Scores 3, 4, 8 and 9 remain in the correlations and tests. Points beyond the whiskers are shown because unusually high values are informative for a quality-control team.

``` r
old <- par(mfrow = c(2, 2), mar = c(4, 4.5, 2.6, 1))
for (x in c("sulphates", "total.sulfur.dioxide")) {
  units <- c(sulphates = "Sulphates (g/L)",
             total.sulfur.dioxide = "Total sulfur dioxide (mg/L)")
  limits <- range(wine[wine$quality %in% 5:7, x])
  for (type in names(groups)) {
    d <- subset(groups[[type]], quality %in% 5:7)
    boxplot(split(d[[x]], d$quality), col = colors[type], ylim = limits,
            outline = TRUE, cex = 0.45, xlab = "Sensory quality score",
            ylab = units[x], main = type)
  }
}
```

<img src="figures/chemistry-by-rating-1.png" alt="Sulphates and total sulfur dioxide for red and white wines rated 5, 6 or 7"  />

``` r
par(old)
```

Sulphates show a clearer upward shift in the red panels. The sulfur dioxide panels show why wine type matters to interpretation. Substantial overlap at each rating limits the ability to classify individual wines using either measurement alone.

### Test exploratory hypotheses

For each wine type, test the null hypothesis that the rank association with quality is zero. The alternatives are two-sided. Based on the sensory literature and the rank screen, we expect a negative association for volatile acidity in each type, a positive association for sulphates that is more pronounced in reds, and a negative association for total sulfur dioxide within each type. These six tests are exploratory because the plots and tests use the same observations. Holm adjustment accounts for the six reported tests, while selection from the broader screen still calls for independent confirmation.

**Assumption checks.** The outcome has a meaningful order and the measurements are numeric. Spearman correlation summarizes monotone patterns and needs no normality or equal-variance assumption. The boxplots show overlapping and sometimes uneven shifts, so a single correlation summarizes the overall direction and can miss nonmonotone patterns. The tests use approximate p-values because the ratings and some measurements have ties. Independent observations cannot be verified without batch IDs. Re-running after collapsing complete repeats checks sensitivity to exact matches, while dependence among nonidentical rows remains possible.

``` r
targets <- c("volatile.acidity", "sulphates", "total.sulfur.dioxide")
test_group <- function(d) {
  do.call(rbind, lapply(targets, function(x) {
    test <- cor.test(d[[x]], d$quality, method = "spearman", exact = FALSE)
    data.frame(Type = d$type[1], Feature = gsub(".", " ", x, fixed = TRUE),
               n = nrow(d), rho = unname(test$estimate), p = test$p.value)
  }))
}
tests <- do.call(rbind, lapply(groups, test_group))
distinct_tests <- do.call(rbind, lapply(lapply(groups, unique), test_group))
results <- data.frame(
  Type = tests$Type, Feature = tests$Feature, N = tests$n,
  Rho = sprintf("%.3f", tests$rho),
  "Holm p" = format.pval(p.adjust(tests$p, "holm"), digits = 3, eps = 1e-10),
  "Distinct N" = distinct_tests$n,
  "Distinct rho" = sprintf("%.3f", distinct_tests$rho), check.names = FALSE
)
knitr::kable(results, caption = "Within-type Spearman tests and repeated-row sensitivity")
```

| Type  | Feature              |    N | Rho    | Holm p  | Distinct N | Distinct rho |
|:------|:---------------------|-----:|:-------|:--------|-----------:|:-------------|
| Red   | volatile acidity     | 1599 | -0.381 | \<1e-10 |       1359 | -0.387       |
| Red   | sulphates            | 1599 | 0.377  | \<1e-10 |       1359 | 0.381        |
| Red   | total sulfur dioxide | 1599 | -0.197 | \<1e-10 |       1359 | -0.197       |
| White | volatile acidity     | 4898 | -0.197 | \<1e-10 |       3961 | -0.185       |
| White | sulphates            | 4898 | 0.033  | 0.0197  |       3961 | 0.036        |
| White | total sulfur dioxide | 4898 | -0.197 | \<1e-10 |       3961 | -0.203       |

Within-type Spearman tests and repeated-row sensitivity

Volatile acidity is negatively associated with quality in both types, with a larger observed magnitude for reds. For sulphates, the observed correlation is much larger in reds than whites. All six Holm-adjusted p-values are below 0.05 under the independence assumption. The white-wine sulphates association is particularly small (rho = 0.033, adjusted p = 0.020), making it a low priority for quality screening despite the small p-value. A direct test of the difference between wine types would require a separate comparison. Total sulfur dioxide remains negatively associated in both types. Across these six comparisons, the largest absolute change in correlation after collapsing exact repeats is 0.011. The direction of each relationship survives that check. These are marginal associations, so another chemical measure or production choice could account for part of each pattern.

## 5. Deployment

1.  **Use separate quality-control summaries for red and white wines.** An overall dashboard would largely hide the red sulphates pattern and understate the within-type total sulfur dioxide relationships.
2.  **Flag relatively high volatile acidity for a second blind tasting.** Build the flag separately for each wine type using recent production lots. Compare flagged and unflagged lots from the same wine style before adopting a cutoff.
3.  **Investigate the red sulphates pattern before changing production.** Track sulphates alongside alcohol, acidity and batch information at the winery. For total sulfur dioxide, use the finding to prioritize a review of comparable lots and their storage history. The associations alone cannot establish that changing either measure will improve ratings.

The data cover one Portuguese wine family and lack grape variety, producer, vintage and batch information. The observed patterns should be checked on newly collected lots using a consistent blind-tasting protocol. Rare extreme ratings make this analysis better suited to identifying broad quality signals than to screening for exceptional bottles.

## Reproduce the analysis

Open `README.Rmd` in RStudio from this project folder and click **Knit**. With R Markdown and Pandoc installed, `rmarkdown::render("README.Rmd")` regenerates `README.md` and its figures. The included data files allow offline reproduction. Keep the `figures/` directory with `README.md` so GitHub can display the plots.

## References

- Cortez, P., Cerdeira, A., Almeida, F., Matos, T., & Reis, J. (2009). *Wine Quality* \[Dataset\]. UCI Machine Learning Repository. [Dataset DOI](https://doi.org/10.24432/C56S3T). Distributed under [CC BY 4.0](https://creativecommons.org/licenses/by/4.0/). The included CSV records are unchanged and were retrieved from a [GitHub mirror](https://github.com/WangLaoShi/Datasets/tree/main/UCI-Wine-Quality-Data-Set).
- Cortez, P., Cerdeira, A., Almeida, F., Matos, T., & Reis, J. (2009). Modeling wine preferences by data mining from physicochemical properties. *Decision Support Systems, 47*(4), 547–553. [Article DOI](https://doi.org/10.1016/j.dss.2009.05.016).
- Penn State Extension. *Volatile Acidity in Wine*. [Extension article](https://extension.psu.edu/volatile-acidity-in-wine).
