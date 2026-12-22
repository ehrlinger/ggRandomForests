# Random Forest Regression with ggRandomForests

## Introduction

Random forests ([Breiman 2001](#ref-Breiman:2001)) average a large
collection of decorrelated regression trees, each grown on a random
sample of the data and each choosing its split variable from a random
subset of the predictors at every node. They need no specification of
the functional form, the interactions or the distribution of the
response, and they predict well. The price is interpretability: a single
tree can be drawn and read, a hundred cannot.

**ggRandomForests** recovers the reading graphically, in two steps. A
`gg_*()` extractor pulls one quantity out of a fitted forest and returns
it as a tidy data object, and a
[`plot()`](https://rdrr.io/r/graphics/plot.default.html) method draws
that object with **ggplot2** ([Wickham 2016](#ref-Wickham:2009)). The
default figure is usually enough. When it is not, the object is an
ordinary data frame and the figure can be rebuilt by hand.

This vignette follows one regression forest, grown with
**randomForestSRC** ([Ishwaran and Kogalur
2026](#ref-Ishwaran:RFSRC:software:2026)) on the Ames housing data, from
fit to interpretation. It asks four questions: whether the forest has
converged, which variables it relies on, how the response depends on
them, alone and in pairs, and whether the data are large enough for
those answers to be stable. It is the analysis of the companion paper
([Ehrlinger 2026](#ref-Ehrlinger:2026reg)), run on 100 trees and smaller
grids so that it fits inside CRAN’s check budget; the figures differ
from the paper’s in detail but not in conclusion. Survival forests have
their own vignette,
[`vignette("ggRandomForests-survival")`](https://ehrlinger.github.io/ggRandomForests/articles/ggRandomForests-survival.md).

``` r

library(ggplot2)
library(tidyr)
library(randomForestSRC)

if (requireNamespace("ggRandomForests", quietly = TRUE)) {
  library(ggRandomForests)
} else if (requireNamespace("pkgload", quietly = TRUE)) {
  pkgload::load_all(export_all = FALSE, helpers = FALSE, attach_testthat = FALSE)
} else {
  stop("Install ggRandomForests (or pkgload for dev builds) to render this vignette.")
}

# A plain white manuscript theme: no panel grid or border, black axis lines
# and axis text.
theme_set(theme_bw() + theme(
  panel.grid.major = element_blank(), panel.grid.minor = element_blank(),
  panel.border = element_blank(), panel.background = element_blank(),
  axis.line = element_line(colour = "black", linewidth = 0.8),
  axis.text = element_text(colour = "black"),
  strip.background = element_blank(), strip.text = element_text(size = 10),
  legend.key = element_blank()))

# Colours. Red and blue are role colours: blue for a positive VIMP, red for a
# zero or negative one. Series take Okabe-Ito colours without its blue and
# vermilion, ordered groups take viridis, and unordered groups take Paul
# Tol's vibrant set from its third colour on.
hv_red    <- "#CC3311"
hv_blue   <- "#0077BB"
hv_series <- c("#009E73", "#CC79A7", "#9D952B", "#000000")
hv_groups <- c("#CC3311", "#0077BB", "#009988", "#EE3377", "#33BBEE")
vimp_fill <- scale_fill_manual(values = c("TRUE" = hv_blue, "FALSE" = hv_red),
                               aesthetics = c("fill", "colour"),
                               guide = "none")
f2 <- function(x) sprintf("%.2f", x)
```

## Data: Ames housing sales

The first version of this tutorial used the Boston Housing data
([Harrison and Rubinfeld 1978](#ref-Harrison:1978)), and this one does
not. One of its 13 predictors, `black`, is not the proportion of Black
residents in a town but $`1000(B_k - 0.63)^2`$, a parabolic transform
chosen on the assumption that house values respond to racial composition
in that particular shape. A predictor built on that assumption is a poor
thing to teach with, and **scikit-learn** removed its copy of the data
in version 1.2 for that reason.

We use the Ames housing data ([De Cock 2011](#ref-DeCock:2011)) instead:
residential sales in Ames, Iowa, between 2006 and 2010, assembled by De
Cock as a replacement for Boston in teaching regression. The copy in the
**modeldata** package ([Kuhn 2026](#ref-R-modeldata)) cleans the
variable names and adds each property’s longitude and latitude. The
response is the sale price, in thousands of dollars. Of the 73 candidate
predictors we keep 18, chosen to cover size, age, condition, garage and
location, so that every figure stays legible; the forest would accept
all of them.

``` r

data("ames", package = "modeldata")
ames_vars <- c("Gr_Liv_Area", "Lot_Area", "Year_Built", "Year_Remod_Add",
               "Overall_Cond", "Total_Bsmt_SF", "First_Flr_SF", "Full_Bath",
               "Bedroom_AbvGr", "TotRms_AbvGrd", "Fireplaces", "Garage_Cars",
               "Garage_Area", "Neighborhood", "Bldg_Type", "Central_Air",
               "Longitude", "Latitude")
ames_df <- as.data.frame(ames[, c("Sale_Price", ames_vars)])
ames_df$Sale_Price <- ames_df$Sale_Price / 1000
dim(ames_df)
```

    #> [1] 2930   19

None of these variables has a missing value. De Cock points out five
houses with more than 4,000 square feet of living area, three of them
partial sales that probably do not reflect market value, and suggests
removing them before a class sees the data. We keep them: a forest has
to cope with points like these in practice, and they show later how a
partial dependence plot treats the edge of the data.

``` r

st_labs <- c(
  Gr_Liv_Area = "Above-ground living area (sq ft)", Lot_Area = "Lot area (sq ft)",
  Year_Built = "Year built", Year_Remod_Add = "Year remodelled",
  Overall_Cond = "Overall condition", Total_Bsmt_SF = "Basement area (sq ft)",
  First_Flr_SF = "First floor area (sq ft)", Full_Bath = "Full bathrooms",
  Bedroom_AbvGr = "Bedrooms above ground", TotRms_AbvGrd = "Rooms above ground",
  Fireplaces = "Fireplaces", Garage_Cars = "Garage capacity (cars)",
  Garage_Area = "Garage area (sq ft)", Neighborhood = "Neighbourhood",
  Bldg_Type = "Building type", Central_Air = "Central air",
  Longitude = "Longitude", Latitude = "Latitude",
  Sale_Price = "Sale price ($1000s)")
# Short lower-case names for the prose
nm <- function(v) tolower(sub(" \\(.*\\)$", "", st_labs[v]))
```

### Exploratory data analysis

We plot the sale price against each numeric predictor, coloured by
whether the house has central air. Predictors with more than ten
distinct values get a smooth for the trend; the counts, such as
bathrooms and garage capacity, show as columns of points.

``` r

num_vars <- ames_vars[vapply(ames_df[ames_vars], is.numeric, logical(1))]
dta <- ames_df[, c("Sale_Price", "Central_Air", num_vars)] |>
  pivot_longer(all_of(num_vars), names_to = "variable", values_to = "value")
# Draw the few houses without central air last, so they sit on top.
dta <- dta[order(dta$Central_Air == "N"), ]
# A smooth needs more distinct values than a count has.
many <- num_vars[vapply(ames_df[num_vars], function(x) length(unique(x)) > 10,
                        logical(1))]
ggplot(dta, aes(x = value, y = Sale_Price, color = Central_Air)) +
  geom_point(alpha = 0.5, size = 0.6) +
  geom_smooth(data = dta[dta$variable %in% many, ],
              aes(x = value, y = Sale_Price), color = "gray30",
              inherit.aes = FALSE, se = FALSE) +
  labs(x = "", y = st_labs["Sale_Price"]) +
  scale_color_manual(values = hv_groups[3:4], name = "Central air") +
  guides(colour = guide_legend(override.aes = list(size = 3, alpha = 1))) +
  facet_wrap(~ variable, scales = "free_x", ncol = 3,
             labeller = as_labeller(st_labs)) +
  scale_x_continuous(n.breaks = 3) +
  theme(axis.text.x = element_text(size = 7),
        legend.position = "inside", legend.position.inside = c(0.95, 0.05),
        legend.justification = c(1, 0))
```

![](ggRandomForests-regression_files/figure-html/eda-1.png)

Sale price against each numeric predictor, coloured by central air.

Before any model is fitted, price rises with the living, basement, first
floor and garage areas and with the year the house was built or
remodelled. Price changes little across houses built between about 1920
and 1970 and climbs for newer ones. Houses without central air sit at
the low end of the price range. The smooths for living area and the
floor areas bend down at the far right, but that bend is drawn by a
handful of points, chiefly the five very large houses, so it says more
about the smoother than about large houses.

## Growing the forest

The regression family is detected from the continuous response. We grow
100 trees with anti-split importance, recording the out-of-bag (OOB)
error every five trees.

``` r

set.seed(42)
rfsrc_ames <- rfsrc(Sale_Price ~ ., data = ames_df, ntree = 100,
                    importance = "anti", err.block = 5)
rfsrc_ames
```

    #>                          Sample size: 2930
    #>                      Number of trees: 100
    #>            Forest terminal node size: 5
    #>        Average no. of terminal nodes: 400.17
    #> No. of variables tried at each split: 6
    #>               Total no. of variables: 18
    #>        Resampling used to grow trees: swor
    #>     Resample size used to grow trees: 1852
    #>                             Analysis: RF-R
    #>                               Family: regr
    #>                       Splitting rule: mse *random*
    #>        Number of random split points: 10
    #>                      (OOB) R squared: 0.88353021
    #>    (OOB) Requested performance error: 743.29665934

> **Why 100 trees**
>
> CRAN rebuilds every vignette within a fixed compute budget, so the
> forests here are sized to it: 100 trees, where the companion paper
> grows 1,000. We treat 500 trees as the bare minimum, enough only to
> check that the code runs; about 5,000 is typical in production, so do
> not copy the tree count here into an analysis.

The forest splits on 6 randomly selected candidate variables at each
node and stops at a terminal node size of 5. By default
**randomForestSRC** grows each tree on 63.2 percent of the sales, drawn
without replacement, and the sales left out of that sample (the
out-of-bag sales) give an honest estimate of the tree’s prediction
error.

### Has the forest converged?

``` r

plot(gg_error(rfsrc_ames), min_trees = 25)
```

![](ggRandomForests-regression_files/figure-html/error-1.png)

OOB mean squared error against the number of trees, from 25 trees on.

The error at $`k`$ trees scores each sale on the trees, among the first
$`k`$, that left it out of their sample, about 37 percent of them. Below
25 trees each sale is scored by only a handful of trees, and those
points stretch the vertical scale until the part that matters, where the
curve flattens, cannot be read, so `min_trees` starts the plot past
them. From 50 trees on the error moves up and down within a band 1.2
percent of its mean, the Monte Carlo noise of a small forest rather than
a trend. The companion paper grows 1,000.

``` r

plot(gg_rfsrc(rfsrc_ames), alpha = 0.5)
```

![](ggRandomForests-regression_files/figure-html/predicted-1.png)

OOB predicted sale prices, one point per sale, jittered over a boxplot.

The OOB predictions are a check on the range of the forest’s answers
rather than an explanation of them. The rest of the vignette is about
the explanation.

## Variable importance

A forest uses every predictor it is given, so the first interpretive
question is which ones it relies on. We look at three measures, built on
different mechanisms, and read agreement between them as evidence and
disagreement as something to investigate.

### Variable importance (VIMP)

VIMP ([Breiman 2001](#ref-Breiman:2001)) is the increase in OOB
prediction error when the forest is denied one variable. We use
anti-split VIMP, the kind **randomForestSRC** computes for
`importance = TRUE` (`importance = "anti"`). Each OOB house runs down
the tree as usual, except that at every split on the variable it goes to
the opposite daughter node from the one its value calls for. If accuracy
suffers, the forest was using that variable. Breiman’s permutation VIMP
(`importance = "permute"`) shuffles the variable’s values among the OOB
houses instead. Anti-split VIMP is cheaper on a large forest, and the
two usually rank variables alike; the **randomForestSRC** documentation
warns that anti-split VIMP may be less accurate for highly imbalanced
classification, where permutation is the better choice. Large positive
values mark important variables, and values near or below zero mark
variables that are no more informative than noise.

[`gg_vimp()`](https://ehrlinger.github.io/ggRandomForests/reference/gg_vimp.md)
also accepts the result of
[`randomForestSRC::subsample()`](https://www.randomforestsrc.org//reference/subsample.rfsrc.html),
which refits the forest on subsamples of the data, and then adds a 95
percent interval to each bar from the delete-$`d`$ jackknife standard
error of Ishwaran and Lu ([2019](#ref-Ishwaran:Lu:2019)).

``` r

set.seed(42)
gg_vimp_ci <- gg_vimp(subsample(rfsrc_ames, B = 100, verbose = FALSE))
```

``` r

plot(gg_vimp_ci, labels = st_labs) + vimp_fill
```

![](ggRandomForests-regression_files/figure-html/vimp-1.png)

VIMP ranking with 95% delete-d jackknife intervals from 100 subsample
forests. The most important variable is at the top.

Above-ground living area leads, with 1.6 times the VIMP of the year
built, which is followed by the basement area. The intervals are
pointwise, with no adjustment for the number of variables, and 18 of the
18 lie wholly above zero.

### Size and direction

A standardized coefficient from a linear model carries two readings at
once: how far the response moves for one standard deviation of the
predictor, and which way. It can pack both into one number because the
model assumes the effect is a straight line. A forest assumes no shape,
so it hands the two readings to two displays. VIMP gives the size of a
variable’s contribution; its sign says only whether the variable helped
the forest predict, not which way the response moves. The dependence
plots below give the direction and the shape.

The table sets the standardized coefficients of a linear model on all 18
predictors beside each numeric predictor’s VIMP rank.

``` r

lm_df <- ames_df
lm_df[c("Sale_Price", num_vars)] <- lapply(lm_df[c("Sale_Price", num_vars)],
                                           function(x) as.numeric(scale(x)))
beta <- coef(lm(Sale_Price ~ ., data = lm_df))[num_vars]
beta_tab <- data.frame(Variable = unname(st_labs[num_vars]),
                       beta = unname(beta),
                       beta_rank = rank(-abs(beta)),
                       vimp_rank = rank(-rfsrc_ames$importance[num_vars]))
beta_tab <- beta_tab[order(beta_tab$vimp_rank), ]
knitr::kable(beta_tab, digits = 2, row.names = FALSE,
             col.names = c("Variable", "Standardized beta", "Rank by |beta|",
                           "Rank by VIMP"))
```

| Variable | Standardized beta | Rank by \|beta\| | Rank by VIMP |
|:---|---:|---:|---:|
| Above-ground living area (sq ft) | 0.38 | 1 | 1 |
| Year built | 0.23 | 2 | 2 |
| Basement area (sq ft) | 0.15 | 3 | 3 |
| First floor area (sq ft) | 0.01 | 13 | 4 |
| Garage capacity (cars) | 0.09 | 7 | 5 |
| Year remodelled | 0.05 | 9 | 6 |
| Garage area (sq ft) | 0.02 | 11 | 7 |
| Fireplaces | 0.07 | 8 | 8 |
| Rooms above ground | 0.01 | 14 | 9 |
| Full bathrooms | 0.01 | 12 | 10 |
| Lot area (sq ft) | 0.03 | 10 | 11 |
| Latitude | 0.11 | 4 | 12 |
| Bedrooms above ground | -0.09 | 6 | 13 |
| Longitude | 0.10 | 5 | 14 |

The two orderings have a Spearman correlation of 0.27. One coefficient
is negative, for bedrooms above ground: with living area held fixed,
more bedrooms means smaller rooms, and the linear model prices that,
while the forest, which sees living area and bedrooms together, gives
bedrooms little importance of its own. Where the two orderings part,
correlated predictors are the usual reason. The linear model splits an
effect that several predictors share among them, sometimes with opposite
signs, while VIMP credits each variable with what the forest loses when
that variable alone is withdrawn.

### Minimal depth

Minimal depth ([Ishwaran et al. 2010](#ref-Ishwaran:2010)) is a property
of the forest’s structure rather than of its predictions. For each tree
it records how close to the root a variable first splits, and averages
that depth over the forest. A variable that splits near the root divides
a large part of the sample, so a small minimal depth marks an important
variable, and the distribution of minimal depth for a variable unrelated
to the response gives a selection threshold. Both come from
[`max.subtree()`](https://www.randomforestsrc.org//reference/max.subtree.rfsrc.html).

``` r

md_ames <- max.subtree(rfsrc_ames)
```

``` r

round(md_ames$threshold, 2)
```

    #> [1] 3.13

``` r

md_top <- names(sort(md_ames$order[md_ames$topvars, 1]))
md_top
```

    #> [1] "Gr_Liv_Area"    "Garage_Cars"    "Year_Built"     "Total_Bsmt_SF"
    #> [5] "First_Flr_SF"   "Garage_Area"    "Fireplaces"     "Year_Remod_Add"

Minimal depth selects 8 variables, led by the above-ground living area,
the garage capacity and the year built. It needs no perturbation and no
refitting, which makes it cheap on large forests. It rewards a variable
that splits the whole sample early, such as garage capacity, a count
that tracks the size and age of the house, even when that variable adds
less to accuracy once the others are known. Five panels are about as
many as a dependence figure can show legibly, so we carry forward the
five selected variables with the smallest minimal depth.

``` r

xvar <- md_top[1:5]
```

### SHAP values

VIMP and minimal depth rank variables across the whole forest. Neither
says how much a variable contributed to the prediction for a single
sale. SHAP values ([Lundberg and Lee 2017](#ref-Lundberg:2017)) do. They
borrow the Shapley value from cooperative game theory: the 18 predictors
are treated as players sharing a payout, the house’s predicted price,
and each is credited with its average marginal contribution over every
order in which the players could join. The contributions are additive,
so the mean prediction over the background sample plus the sum of one
sale’s contributions equals that sale’s prediction.

[`gg_shap()`](https://ehrlinger.github.io/ggRandomForests/reference/gg_shap.md)
estimates them with the
[kernelshap](https://cran.r-project.org/package=kernelshap) package.
Every coalition of predictors costs one forest prediction per background
row, so we explain a random sample of 25 sales against 30 background
draws.

``` r

set.seed(42)
shap_sample <- ames_df[sample(nrow(ames_df), 25), ames_vars]
gg_shp <- gg_shap(rfsrc_ames, newdata = shap_sample, bg_n = 30)
```

``` r

plot(gg_shp, type = "importance", labels = st_labs)
```

![](ggRandomForests-regression_files/figure-html/shap-importance-1.png)

Mean absolute SHAP value per predictor over the sampled sales.

``` r

plot(gg_shp, type = "beeswarm", labels = st_labs)
```

![](ggRandomForests-regression_files/figure-html/shap-beeswarm-1.png)

SHAP beeswarm. Each point is one sale’s contribution for one predictor,
coloured by the predictor’s value scaled within each row.

The mean absolute SHAP value also puts living area first, so all three
measures agree on the leader. SHAP and VIMP agree on the next two as
well, the year built and the basement area, while minimal depth puts the
garage capacity second, for the reason given above. The beeswarm adds
the direction. Large houses and new houses are pushed up, small and old
ones down, and the largest contributions come from a few very large
houses.

## Response dependence

Importance says which variables matter. Dependence plots say how.

### Variable dependence

A variable dependence plot draws each sale’s OOB prediction against a
predictor, with a smooth for the trend. It shows the forest’s
predictions as they are, including the scatter left by every other
covariate.

``` r

gg_v <- gg_variable(rfsrc_ames)
plot(gg_v, xvar = xvar, panel = TRUE, alpha = 0.5, labels = st_labs) +
  labs(y = st_labs["Sale_Price"], x = "")
```

![](ggRandomForests-regression_files/figure-html/vardep-1.png)

Variable dependence for the five variables carried forward: OOB
predicted sale price against each predictor.

Predicted price rises steeply with living, basement and first floor
area, and each smooth turns down at the far right, where it rests on a
few houses, the very large ones among them. Against the year built it
follows the raw prices: little change between about 1920 and 1970, and a
climb after. A count with only a few values, such as garage capacity,
shows as columns of points, and the smoother draws no line through them.

### Partial dependence

Partial dependence ([Friedman 2001](#ref-Friedman:2000)) adjusts for the
other covariates by averaging over them. For a predictor $`x`$, the
forest’s prediction $`\hat{f}(x, x_{i,o})`$ is calculated for every
observation $`i`$ with its own values $`x_{i,o}`$ of the other
covariates and $`x`$ fixed, and averaged:

``` math
\tilde{f}(x) = \frac{1}{n} \sum_{i=1}^{n} \hat{f}(x, x_{i,o}).
```

[`gg_partial_rfsrc()`](https://ehrlinger.github.io/ggRandomForests/reference/gg_partial_rfsrc.md)
calls
[`randomForestSRC::partial.rfsrc()`](https://www.randomforestsrc.org//reference/partial.rfsrc.html)
and returns the curves as a tidy object. By default it evaluates each
curve at 25 points (`n_eval`) placed at evenly spaced quantiles of the
variable, from the 5th to the 95th percentile (`trim = 0.05`). Without
the trim each end point would sit on a single extreme observation, where
the curve has no real support;
[`plot()`](https://rdrr.io/r/graphics/plot.default.html) still draws a
rug of all the data under each panel. A variable with fewer than 10
distinct values (`cat_limit`) is treated as categorical and drawn as
boxes of the per-observation predictions at each level.

With `band = TRUE`,
[`gg_partial_rfsrc()`](https://ehrlinger.github.io/ggRandomForests/reference/gg_partial_rfsrc.md)
adds a pointwise 95 percent band. It grows the forest again on `B`
subsamples drawn without replacement and takes the subsampling standard
error that
[`subsample()`](https://www.randomforestsrc.org//reference/subsample.rfsrc.html)
uses for VIMP ([Ishwaran and Lu 2019](#ref-Ishwaran:Lu:2019)). In a
small simulation in the companion paper the band ran somewhat narrow,
covering the forest’s expected curve at about 90 percent of grid points,
and it does not see the forest’s own bias, so we read it as a guide to
sampling variability rather than a confidence band for the true effect.

``` r

set.seed(42)
pd <- gg_partial_rfsrc(rfsrc_ames, xvar.names = xvar, band = TRUE, B = 100)
```

``` r

plot(pd, labels = st_labs)
```

![](ggRandomForests-regression_files/figure-html/partial-plot-1.png)

Partial dependence of sale price on the five variables carried forward,
with pointwise 95% bands from 100 subsample forests and a rug of the
observed values.

We trust a partial dependence curve where the rug is dense and read it
with care where the rug thins out, because there the forest is averaging
over few observations, or none. The ranges are narrower than in the
variable dependence plot, because partial dependence averages the other
variables out instead of letting them move with the one plotted. And
trees cannot extrapolate: the terminal node covering the far end of a
predictor averages every sale beyond the last split, so a curve flattens
at both ends whether or not the response does. A plateau at the edge of
a panel is as often an artefact of the method as a feature of the data.

### Accumulated local effects

Partial dependence sets every house in turn to each grid value, so near
the ends of the grid it asks the forest about houses no sale resembles:
a small, old house given the living area of the largest new ones.
Accumulated local effects (ALE) ([Apley and Zhu
2020](#ref-Apley2020ale)) avoid building those houses. ALE cuts the
variable into quantile bins, moves each house only across its own bin,
and accumulates those local differences into a centred curve.
[`gg_ale_rfsrc()`](https://ehrlinger.github.io/ggRandomForests/reference/gg_ale_rfsrc.md)
computes it for regression and classification forests.

``` r

xvar_num <- xvar[vapply(ames_df[xvar], is.numeric, logical(1))]
ale <- gg_ale_rfsrc(rfsrc_ames, xvar.names = xvar_num, n_eval = 25)
```

``` r

plot(ale, labels = st_labs)
```

![](ggRandomForests-regression_files/figure-html/ale-plot-1.png)

Accumulated local effects of the variables carried forward, in thousands
of dollars, centred at zero.

ALE is drawn over the full range of each variable rather than the
trimmed one. The long straight stretch at the right of each area panel
is the last of its 25 quantile bins, which runs from about the 96th
percentile to the largest house and holds 4 percent of the sales; it
shows where the data end, not a linear effect. Over the range the two
methods share, the shapes match the partial dependence curves. The two
answer different questions: partial dependence averages over every
house, including combinations that do not exist, while ALE accumulates
local changes among houses that are actually near each value. Where the
two part, we read ALE as the local effect and partial dependence as the
average one.

## Interactions

### Conditioning plots

A conditioning plot ([Cleveland 1993](#ref-cleveland:1993)) repeats a
dependence plot within groups of a third variable. Because
[`gg_variable()`](https://ehrlinger.github.io/ggRandomForests/reference/gg_variable.md)
returns a data frame, grouping is a matter of adding a column and a
facet. We bin the year built into six quantile groups with
[`quantile_pts()`](https://ehrlinger.github.io/ggRandomForests/reference/quantile_pts.md)
and plot the dependence on living area within each.

``` r

yb_pts <- quantile_pts(rfsrc_ames$xvar$Year_Built, groups = 6,
                       intervals = TRUE)
gg_v$yb_grp <- cut(rfsrc_ames$xvar$Year_Built, breaks = yb_pts,
                   include.lowest = TRUE, dig.lab = 4)
levels(gg_v$yb_grp) <- paste("Built in", levels(gg_v$yb_grp))
plot(gg_v, xvar = "Gr_Liv_Area", alpha = 0.5) +
  labs(y = st_labs["Sale_Price"], x = st_labs["Gr_Liv_Area"]) +
  theme(legend.position = "none") +
  facet_wrap(~ yb_grp)
```

![](ggRandomForests-regression_files/figure-html/coplot-1.png)

Predicted sale price against above-ground living area, conditional on
six groups of the year built.

Price rises with living area in every group, more steeply for the newer
houses, which suggests an interaction between size and age.

### Partial dependence conditional on a second variable

A conditioning plot conditions on houses that exist. Partial dependence
conditional on a second variable instead holds that variable at a fixed
value for every house, and repeats the curve for each of several values.
We evaluate the partial dependence on living area at each of six values
of the year built. The `newx` argument sets only the evaluation grid;
the average still runs over the training data, so the year must also be
named in `xvar2.name`.

``` r

yb_grid <- quantile_pts(rfsrc_ames$xvar$Year_Built, groups = 6)
newx <- rfsrc_ames$xvar
newx$Year_Built <- rep_len(yb_grid, nrow(newx))
# A grid given through newx is used as given, so trim living area here
gla_lim <- quantile(newx$Gr_Liv_Area, c(0.05, 0.95))
newx$Gr_Liv_Area <- pmin(pmax(newx$Gr_Liv_Area, gla_lim[1]), gla_lim[2])
pd_surface <- gg_partial_rfsrc(rfsrc_ames, xvar.names = "Gr_Liv_Area",
                               xvar2.name = "Year_Built", newx = newx)
```

``` r

surface_df <- pd_surface$continuous
ggplot(surface_df, aes(x = x, y = yhat, color = factor(round(grp)))) +
  geom_line(linewidth = 1) +
  geom_rug(data = rfsrc_ames$xvar, aes(x = Gr_Liv_Area), inherit.aes = FALSE,
           sides = "b", alpha = 0.3) +
  scale_color_viridis_d(name = "Year built", end = 0.75) +
  labs(x = st_labs["Gr_Liv_Area"], y = st_labs["Sale_Price"]) +
  coord_cartesian(xlim = range(surface_df$x))
```

![](ggRandomForests-regression_files/figure-html/surface-plot-1.png)

Partial dependence of sale price on above-ground living area, one line
for each year built held fixed across all houses.

The lines rise together, with the newest houses above the oldest at
every size. Across the living area grid the line for 2010 rises by 63
thousand dollars against 48 thousand for 1872. The forest carries an age
effect that mostly adds to the size effect, with a smaller interaction
in the same direction as the conditioning plot. The rest of the steeper
slopes in the conditioning plot comes from what else differs between new
and old houses of the same size, not from the forest’s response to the
two variables together. For a direct measure of the departure from
additivity,
[`gg_ale_rfsrc()`](https://ehrlinger.github.io/ggRandomForests/reference/gg_ale_rfsrc.md)
with `xvar2.name` computes the second-order accumulated local effect,
which is zero everywhere when the forest carries no interaction between
the two variables.

## Is the sample large enough?

Everything above was read from one forest grown on one sample of 2930
sales. The OOB error estimates how well the forest predicts new sales.
It does not say whether the importance ranking, and the dependence plots
drawn from the top of it, would reproduce in a second sample of the same
size. A forest can predict well while its ranking shifts from sample to
sample, because several correlated predictors can carry the same signal.

[`learning_subsample()`](https://ehrlinger.github.io/ggRandomForests/reference/learning_subsample.md)
refits the forest with
[`randomForestSRC::subsample()`](https://www.randomforestsrc.org//reference/subsample.rfsrc.html)
on subsamples at several fractions of the data, several times at each,
plus a double bootstrap at the full sample size.
[`gg_learning()`](https://ehrlinger.github.io/ggRandomForests/reference/gg_learning.md)
tidies two curves from those refits: the OOB error, and the agreement
between refits on their top $`k`$ variables by VIMP. Agreement is
measured two ways. The Jaccard index of two top-$`k`$ sets is the number
of variables they share divided by the number in either, 1 when two
refits pick the same top $`k`$; with $`k = 5`$ a single swapped variable
drops it to 4/6, about 0.67. Kendall’s $`\tau`$ over their union asks
about order rather than membership, from 1 for identical orderings
through 0 for unrelated ones. We set $`k = 5`$, the number of variables
carried forward.

``` r

set.seed(42)
subs <- learning_subsample(rfsrc_ames, fractions = c(0.125, 0.25, 0.5),
                           replicates = 20)
lc <- gg_learning(subs, top_k = 5)
```

``` r

plot(lc) + theme_get() + scale_colour_manual(values = hv_series[1:2])
```

![](ggRandomForests-regression_files/figure-html/learning-plot-1.png)

Agreement of the top five VIMP variables between refits, against the
number of observations in each refit. The square is the double bootstrap
of the whole sample.

We read the curve by three rules. *Agreement*: at the full-sample point
both the Jaccard index and Kendall’s $`\tau`$ reach 0.8, a chosen
benchmark rather than a derived one. *Levelling off*: neither measure
changes by more than 0.05 between the last two points; a curve still
moving says that more data would still change the ranking. *Enough at
each point*: no refit rests on fewer than 50 observations. When all
three hold, the ranking is not an artefact of which observations
happened to be drawn.

Here the full-sample point has a Jaccard index of 0.89 and a Kendall
$`\tau`$ of 0.66, against 1.00 and 0.74 at half the sample, a change of
0.11: by the rules, “not yet”.

Three cautions apply. Subsamples at large fractions share most of their
observations, so their agreement overstates what a fresh sample would
show;
[`gg_learning()`](https://ehrlinger.github.io/ggRandomForests/reference/gg_learning.md)
flags fractions above one half as optimistic, and the double bootstrap
supplies the full-sample point instead. That point, drawn as a square,
is not comparable with the others: bootstrap pairs overlap more than
half-samples do, which pushes agreement up, and each holds only about 63
percent of the distinct observations, which pushes it down. Second,
every refit is also a new seed, so the curve carries Monte Carlo
variation as well as sampling variation, and with only 100 trees here
that ceiling is lower than in the paper. And the curve stops at the
sample in hand; it cannot say what a larger study would show. In
regression the count on the horizontal axis is observations. In survival
the count that matters is events, and the survival vignette takes the
question up in detail.

## Conclusion

We have followed one regression forest from fit to interpretation. The
OOB error stopped falling by about 50 trees. VIMP, minimal depth and
SHAP values agreed that above-ground living area leads, and VIMP and
SHAP agreed on the next two. Variable and partial dependence showed
price rising with size across the range the data support. Conditioning
plots suggested that size matters more for newer houses, while partial
dependence conditional on the year built showed the forest’s own version
of that interaction to be smaller. The learning curve says how far the
ranking itself can be trusted: the refits agree on which five variables
lead, with a Jaccard index of 0.89, but not yet on their order, with a
Kendall $`\tau`$ of 0.66.

Most of that reading came from one-line calls, and the rest came from
not having to stop at them. Each `gg_*()` function returns a tidy data
frame, and drawing it is a separate step. The conditioning plots were a
column and a facet added to the
[`gg_variable()`](https://ehrlinger.github.io/ggRandomForests/reference/gg_variable.md)
data, and the conditional partial dependence was a few lines of
**ggplot2** over the
[`gg_partial_rfsrc()`](https://ehrlinger.github.io/ggRandomForests/reference/gg_partial_rfsrc.md)
output. The [`plot()`](https://rdrr.io/r/graphics/plot.default.html)
methods give a usable figure in one call, and because they return a
**ggplot2** object rather than printing one, the default is a starting
point a reader can add to.

## References

Apley, Daniel W., and Jingyu Zhu. 2020. “Visualizing the Effects of
Predictor Variables in Black Box Supervised Learning Models.” *Journal
of the Royal Statistical Society Series B: Statistical Methodology* 82
(4): 1059–86. <https://doi.org/10.1111/rssb.12377>.

Breiman, Leo. 2001. “Random Forests.” *Machine Learning* 45 (1): 5–32.
<https://doi.org/10.1023/A:1010933404324>.

Cleveland, William S. 1993. *Visualizing Data*. Hobart Press.

De Cock, Dean. 2011. “Ames, Iowa: Alternative to the Boston Housing Data
as an End of Semester Regression Project.” *Journal of Statistics
Education* 19 (3). <https://jse.amstat.org/v19n3/decock.pdf>.

Ehrlinger, John. 2026. “ggRandomForests: Random Forests for Regression.”
*arXiv Preprint*. <https://arxiv.org/abs/1501.07196>.

Friedman, Jerome H. 2001. “Greedy Function Approximation: A Gradient
Boosting Machine.” *The Annals of Statistics* 29 (5): 1189–232.
<https://doi.org/10.1214/aos/1013203451>.

Harrison, David, and Daniel L. Rubinfeld. 1978. “Hedonic Housing Prices
and the Demand for a Clean Environment.” *Journal of Environmental
Economics and Management* 5 (1): 81–102.
<https://doi.org/10.1016/0095-0696(78)90006-2>.

Ishwaran, Hemant, and Udaya B. Kogalur. 2026. *Fast Unified Random
Forests for Survival, Regression, and Classification (RF-SRC)*.
<https://cran.r-project.org/package=randomForestSRC>.

Ishwaran, Hemant, Udaya B. Kogalur, Eiran Z. Gorodeski, Andy J. Minn,
and Michael S. Lauer. 2010. “High-Dimensional Variable Selection for
Survival Data.” *Journal of the American Statistical Association* 105
(489): 205–17. <https://doi.org/10.1198/jasa.2009.tm08622>.

Ishwaran, Hemant, and Min Lu. 2019. “Standard Errors and Confidence
Intervals for Variable Importance in Random Forest Regression,
Classification, and Survival.” *Statistics in Medicine* 38 (4): 558–82.
<https://doi.org/10.1002/sim.7803>.

Kuhn, Max. 2026. *Modeldata: Data Sets Useful for Modeling Examples*.
<https://CRAN.R-project.org/package=modeldata>.

Lundberg, Scott M., and Su-In Lee. 2017. “A Unified Approach to
Interpreting Model Predictions.” *Advances in Neural Information
Processing Systems 30 (NeurIPS)*, 4765–74.

Wickham, Hadley. 2016. *ggplot2: Elegant Graphics for Data Analysis*.
2nd ed. Springer. <https://doi.org/10.1007/978-3-319-24277-4>.
