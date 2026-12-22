# Random Forest Survival Analysis with ggRandomForests

## Introduction

Random survival forests ([Ishwaran et al. 2008](#ref-Ishwaran:2007a);
[Ishwaran and Kogalur 2007](#ref-Ishwaran:2008)) extend Breiman’s random
forests ([Breiman 2001](#ref-Breiman:2001)) to right-censored
time-to-event data, with no assumption of proportional hazards and no
specification of how the covariates act. **randomForestSRC** ([Ishwaran
and Kogalur 2026](#ref-Ishwaran:RFSRC:software:2026)) implements them,
and **ggRandomForests** provides the graphics for reading them: each
`gg_*()` extractor returns a tidy data object, and each
[`plot()`](https://rdrr.io/r/graphics/plot.default.html) method draws it
with **ggplot2** ([Wickham 2016](#ref-Wickham:2009)).

This vignette follows one survival forest from fit to interpretation on
2,231 patients with systolic heart failure ([Hsich et al.
2011](#ref-Hsich:2011)). It covers Kaplan–Meier estimates, the forest’s
out-of-bag (OOB) survival predictions, variable importance (VIMP) and
minimal depth ([Ishwaran et al. 2010](#ref-Ishwaran:2010)), variable and
partial dependence ([Friedman 2001](#ref-Friedman:2000)) with subsample
bands, conditioning plots, partial dependence conditional on a second
variable, and the Brier score ([Graf et al. 1999](#ref-graf:1999))
against the Kaplan–Meier benchmark. Before any of the reading, it asks
how many events a survival forest needs. It is the analysis of the
companion paper ([Ehrlinger 2026](#ref-Ehrlinger:2026surv)), run on 100
trees and a coarser grid so that it fits inside CRAN’s check budget; the
figures differ from the paper’s in detail but not in conclusion.

``` r

library(ggplot2)
library(dplyr)
library(tidyr)
library(survival)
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

# Colours. Red and blue are role colours: red for a death or a negative VIMP,
# blue for a censored patient or a positive VIMP. Series such as time
# horizons take Okabe-Ito colours without its blue and vermilion, and ordered
# groups take viridis.
hv_red    <- "#CC3311"
hv_blue   <- "#0077BB"
hv_series <- c("#009E73", "#CC79A7", "#9D952B", "#000000")
vimp_fill <- scale_fill_manual(values = c("TRUE" = hv_blue, "FALSE" = hv_red),
                               aesthetics = c("fill", "colour"),
                               labels = c("TRUE" = "Yes", "FALSE" = "No"))
event_marks  <- c(1, 4)
event_labels <- c("Censored", "Death")
event_colors <- c(hv_blue, hv_red)
f2 <- function(x) sprintf("%.2f", x)
```

## Data: systolic heart failure

Hsich et al. ([2011](#ref-Hsich:2011)) studied 2,231 adults with
systolic heart failure who underwent cardiopulmonary exercise testing at
the Cleveland Clinic, with all-cause death as the end point. They grew a
random survival forest on 39 candidate predictors: demographics,
medications, comorbidities, resting measurements, laboratory values and
the results of the exercise test, chief among them peak oxygen
consumption (peak VO₂). Their forest ranked peak VO₂, serum blood urea
nitrogen (BUN) and treadmill exercise time as the three most important
predictors, which gives us a published result to compare against. The
copy of the data in **randomForestSRC** has no missing values, follow-up
in years, and binary predictors stored as 0 and 1, which we leave as
numbers.

``` r

data("peakVO2", package = "randomForestSRC")
c(patients = nrow(peakVO2), deaths = sum(peakVO2$died),
  predictors = ncol(peakVO2) - 2, missing = sum(is.na(peakVO2)))
```

    #>   patients     deaths predictors    missing
    #>       2231        726         39          0

``` r

st_labs <- c(
  age = "Age (years)", male = "Male", black = "Black", bmi = "Body mass index",
  smknow = "Current smoker", insulin = "Diabetes, insulin treated",
  niddm = "Diabetes, not insulin treated", cad = "Coronary artery disease",
  q.wave.mi = "Previous MI", surgery.cabg = "Previous CABG",
  surgery.pci = "Previous PCI", surgery.aicd.implant = "Implanted defibrillator",
  surgery.pacemaker = "Pacemaker", betablok = "Beta blocker",
  acei = "ACE inhibitor", angioten.II = "Angiotensin receptor blocker",
  diuretic.potassium.spar = "Potassium-sparing diuretic",
  anti.arrhy = "Antiarrhythmic", anti.coag = "Anticoagulant",
  aspirin = "Aspirin", digoxin = "Digoxin", nitrates = "Nitrates",
  vasodilator = "Vasodilator", diuretic.loop = "Loop diuretic",
  diuretic.thiazide = "Thiazide diuretic", lipidrx.statin = "Statin",
  dilver = "Calcium channel blocker, non-DHP",
  nifed = "Calcium channel blocker, DHP",
  resting.hr = "Resting heart rate (bpm)",
  resting.systolic.bp = "Resting systolic BP (mm Hg)",
  lvef.metabl = "LV ejection fraction (%)",
  peak.vo2 = "Peak VO2 (ml/kg/min)", peak.rer = "Peak respiratory exchange ratio",
  interval = "Exercise time (s)", sodium = "Serum sodium (mmol/L)",
  crcl = "Creatinine clearance (ml/min)", bun = "Serum BUN (mg/dl)",
  hgb = "Hemoglobin (g/dl)", glucose = "Serum glucose (mg/dl)",
  ttodead = "Follow-up time (years)", died = "Death")
# Short lower-case names for the prose
nm <- function(v) {
  short <- c(peak.vo2 = "peak VO~2~", bun = "BUN", interval = "exercise time",
             lvef.metabl = "LV ejection fraction")
  ifelse(v %in% names(short), short[v],
         tolower(sub(" \\(.*\\)$", "", st_labs[v])))
}
```

### Kaplan–Meier estimates

The Kaplan–Meier estimate is the survival curve with no covariates, the
baseline against which the forest’s predictions are judged.
[`gg_survival()`](https://ehrlinger.github.io/ggRandomForests/reference/gg_survival.md)
calculates it, stratified if asked, with pointwise confidence bands. We
stratify on quarters of peak VO₂ and add the number at risk below the
curves.

``` r

# Number at risk below a KM plot: counts from survfit, drawn as text rows
# under the curves, with no extra package.
risk_times <- seq(0, 10, by = 2)
add_risk_table <- function(p, time, status, group, title) {
  s <- summary(survfit(Surv(time, status) ~ group), times = risk_times,
               extend = TRUE)
  grp <- sub("^group=", "", as.character(s$strata))
  lev <- unique(grp)
  rt <- data.frame(time = s$time, n = s$n.risk,
                   group = factor(grp, levels = lev),
                   y = -0.12 - 0.08 * (match(grp, lev) - 1))
  ymin <- min(rt$y) - 0.05
  p +
    geom_text(data = rt, aes(x = time, y = y, label = n, color = group),
              inherit.aes = FALSE, size = 3, show.legend = FALSE) +
    annotate("text", x = 0, y = -0.04, label = "Number at risk",
             hjust = 0, size = 3, fontface = "italic") +
    scale_y_continuous(breaks = seq(0, 1, 0.25)) +
    scale_x_continuous(breaks = risk_times) +
    coord_cartesian(ylim = c(ymin, 1.01), xlim = c(0, 10), clip = "off") +
    labs(color = title, fill = title)
}
```

``` r

pvo2 <- peakVO2 |>
  mutate(vo2_grp = cut(peak.vo2, quantile(peak.vo2, 0:4 / 4),
                       include.lowest = TRUE, dig.lab = 3))
# Prefix the quarter number so the groups sort in order in the legend
levels(pvo2$vo2_grp) <- paste0("Q", 1:4, " ", levels(pvo2$vo2_grp))
plot_km <- plot(gg_survival(interval = "ttodead", censor = "died",
                            by = "vo2_grp", data = pvo2, conf.int = 0.95)) +
  scale_colour_viridis_d(end = 0.55, aesthetics = c("colour", "fill")) +
  labs(y = "Survival probability", x = "Time (years)")
add_risk_table(plot_km, pvo2$ttodead, pvo2$died, pvo2$vo2_grp, "Peak VO2")
```

![](ggRandomForests-survival_files/figure-html/km-1.png)

Kaplan–Meier survival by quarter of peak VO2, with 95% confidence bands
and the number at risk every two years below the curves.

Survival falls with each lower quarter of peak VO₂, and the curves
separate from the first year. The forest will find this without being
told.

## Growing the forest

``` r

set.seed(42)
rfsrc_hf <- rfsrc(Surv(ttodead, died) ~ ., data = peakVO2,
                  ntree = 100, nsplit = 10, tree.err = TRUE,
                  importance = "anti")
rfsrc_hf
```

    #>                          Sample size: 2231
    #>                     Number of deaths: 726
    #>                      Number of trees: 100
    #>            Forest terminal node size: 15
    #>        Average no. of terminal nodes: 108.49
    #> No. of variables tried at each split: 7
    #>               Total no. of variables: 39
    #>        Resampling used to grow trees: swor
    #>     Resample size used to grow trees: 1410
    #>                             Analysis: RSF
    #>                               Family: surv
    #>                       Splitting rule: logrank *random*
    #>        Number of random split points: 10
    #>                           (OOB) CRPS: 1.52409451
    #>              (OOB) standardized CRPS: 0.15454623
    #>    (OOB) Requested performance error: 0.31158231

> **Why 100 trees**
>
> CRAN rebuilds every vignette within a fixed compute budget, so the
> forests here are sized to it: 100 trees, where the companion paper
> grows 1,000. We treat 500 trees as the bare minimum, enough only to
> check that the code runs; about 5,000 is typical in production, so do
> not copy the tree count here into an analysis.

The forest has 100 trees (the companion paper grows 1,000), tries 7
candidate variables at each split and stops at a terminal node size of
15. Each tree is grown on 63.2 percent of the patients, drawn without
replacement, and the out-of-bag patients left over give an honest test
set for that tree. For a survival forest the OOB error is one minus the
concordance index: the proportion of usable patient pairs in which the
patient predicted to be at higher risk is the one who died first. Since
**randomForestSRC** 3.5.0 it is computed with the inverse probability of
censoring weights of Uno et al. ([2011](#ref-Uno:2011)). An error of 0.5
is no better than a coin toss, and 0 is a perfect ordering.

``` r

plot(gg_error(rfsrc_hf), min_trees = 25)
```

![](ggRandomForests-survival_files/figure-html/error-1.png)

OOB error (1 - C-index) against the number of trees, from 25 trees on.

The error at $`k`$ trees scores each patient on the trees, among the
first $`k`$, that left them out of their sample, so the first few points
rest on one or two trees per patient; `min_trees` starts the plot past
them. The curve has not flattened by 100 trees: the error is still
drifting down, from 0.319 at 50 trees to 0.312 at 100, a concordance of
0.69. That drift is one reason the companion paper grows 1,000 trees,
and it is small beside the differences the rest of the vignette reads.
Hsich et al. ([2011](#ref-Hsich:2011)) report an OOB concordance of
0.705 for their forest and 0.698 for a Cox model.

``` r

gg_rsf <- gg_rfsrc(rfsrc_hf)
pred_mean <- gg_rsf |>
  group_by(event, variable) |>
  summarise(mean = mean(value), se = sd(value) / sqrt(n()),
            .groups = "drop")
set.seed(42)
show_ids <- sample(unique(gg_rsf$obs_id), 300)
plot(gg_rsf[gg_rsf$obs_id %in% show_ids, ], alpha = 0.15) +
  geom_ribbon(data = pred_mean, inherit.aes = FALSE, alpha = 0.3,
              aes(x = variable, ymin = mean - 1.96 * se,
                  ymax = mean + 1.96 * se, fill = event)) +
  geom_line(data = pred_mean, inherit.aes = FALSE, linewidth = 1.2,
            aes(x = variable, y = mean, color = event)) +
  scale_color_manual(values = event_colors) +
  scale_fill_manual(values = event_colors) +
  theme(legend.position = "none") +
  labs(y = "Survival probability", x = "Time (years)") +
  coord_cartesian(ylim = c(-0.01, 1.01))
```

![](ggRandomForests-survival_files/figure-html/predicted-1.png)

OOB predicted survival for a random 300 patients, blue for censored
patients and red for patients who died. The thick lines are the
pointwise mean for each group over all patients, with a 95% band for the
mean.

Each thin curve is one patient’s OOB survival function, predicted by
trees that never saw the patient. Patients who died have curves that
fall faster and further, and the two group means separate early and keep
separating. The groups are defined by the observed outcome, and censored
patients include some with short follow-up who may die later, so the gap
shows how well the forest separates the two groups, not a comparison
that could be made at baseline.

## How many events does a survival forest need?

In a survival forest, the events carry the information. Censored
patients tell the forest who was still at risk at each time, but the
log-rank statistic that chooses each split is driven by the deaths on
either side of it, and the survival estimate in each terminal node
changes only at a death. It is a long-standing working rule in survival
analysis to treat the number of events as the effective sample size
([Peduzzi et al. 1995](#ref-Peduzzi:1995)). Flexible methods need more
of them than a Cox model: in a simulation study of dichotomous outcomes,
Ploeg et al. ([2014](#ref-vanderPloeg:2014)) found that random forests
needed more than ten times as many events per variable as logistic
regression before their apparent performance stopped overstating their
performance on new data.

We use three checks before reading the forest: a count, the spread
across seeds, and a learning curve.

### Events per candidate feature

``` r

n_events   <- sum(peakVO2$died)
n_features <- length(rfsrc_hf$xvar.names)
c(events = n_events, features = n_features,
  per_feature = round(n_events / n_features, 1))
```

    #>      events    features per_feature
    #>       726.0        39.0        18.6

In our practice we are very careful when growing a forest with fewer
than 20 events per candidate feature, and below that we prefer
parametric methods. We hold that number as a stated guess, not a result:
we know of no study that establishes a floor for survival forests, and
its purpose is to make the analyst look, not to decide for them. This
cohort has 18.6 events per candidate feature, just under it. In our own
studies that would send us back to the feature list, to drop features on
clinical grounds before the forest sees the outcome. Here we keep all 39
and ask the refit checks whether the results reproduce.

A single tree sees fewer events still. Each is grown on 63.2 percent of
the patients, about 459 deaths, and those are divided again at every
split: the trees here average 108 terminal nodes, about 4.2 deaths each,
shared among 39 candidate features before the forest has decided which
of them matter.

### Reproducible is not the same as stable

A forest is random twice over: each tree sees a different sample of the
patients, and each split tries a different subset of the variables. Two
questions follow. Reproducibility asks whether someone else can get
exactly these numbers:
[`set.seed()`](https://rdrr.io/r/base/Random.html) immediately before
[`rfsrc()`](https://www.randomforestsrc.org//reference/rfsrc.html) makes
the forest reproducible, provided the **randomForestSRC** version
(3.10.0 adopted a new seed protocol) and the thread count
(`options(rf.cores = 1)` here) are held fixed too. Stability asks
whether a different seed would lead to the same conclusion. A fixed seed
answers the first question and hides the second. The check is cheap:
refit with a handful of seeds and look at the spread of the VIMP
ranking.

``` r

seed_vimp <- lapply(1:5, function(s) {
  set.seed(s)
  rfsrc(Surv(ttodead, died) ~ ., data = peakVO2, ntree = 100,
        nsplit = 10, importance = "anti")$importance
})
```

``` r

# Agreement between seeds, measured as gg_learning() measures agreement
# between refits: the mean pairwise Jaccard index of the top-k sets and
# Kendall's tau over their union.
seed_agree <- function(vimps, k) {
  top <- function(v) names(sort(v, decreasing = TRUE))[seq_len(k)]
  pr <- combn(length(vimps), 2)
  j <- apply(pr, 2, function(i) {
    a <- top(vimps[[i[1]]])
    b <- top(vimps[[i[2]]])
    length(intersect(a, b)) / length(union(a, b))
  })
  t <- apply(pr, 2, function(i) {
    u <- union(top(vimps[[i[1]]]), top(vimps[[i[2]]]))
    cor(rank(-vimps[[i[1]]])[u], rank(-vimps[[i[2]]])[u], method = "kendall")
  })
  c(jaccard = mean(j), kendall = mean(t))
}
seed5 <- seed_agree(seed_vimp, 5)
seed3 <- seed_agree(seed_vimp, 3)
round(rbind(top5 = seed5, top3 = seed3), 2)
```

    #>      jaccard kendall
    #> top5       1    0.84
    #> top3       1    0.73

The Jaccard index of two sets is the number of variables they share
divided by the number in either: 1 when two fits pick the same top
$`k`$, and with $`k = 5`$ a single swapped variable drops it to 4/6,
about 0.67. Kendall’s $`\tau`$ asks about order rather than membership,
from 1 for identical orderings through 0 for unrelated ones. Across five
seeds the top three reach a Jaccard index of 1.00 and a $`\tau`$ of
0.73, and the top five 1.00 and 0.84. Seed-to-seed variation is Monte
Carlo error, and more trees shrink it; with 1,000 trees, the companion
paper’s five seeds agree exactly on the order of the top three. It also
sets a ceiling on the learning curve below, because every refit there is
a new seed as well as a new sample.

### The learning curve

The OOB error says whether the forest predicts. It does not say whether
the importance ranking, and the dependence plots drawn from the top of
it, would come out the same in a second cohort of the same size.
[`learning_subsample()`](https://ehrlinger.github.io/ggRandomForests/reference/learning_subsample.md)
refits the forest with
[`randomForestSRC::subsample()`](https://www.randomforestsrc.org//reference/subsample.rfsrc.html)
([Ishwaran and Lu 2019](#ref-Ishwaran:Lu:2019)) on stratified subsamples
at several fractions of the cohort, several times at each, and adds a
double bootstrap for the full cohort.
[`gg_learning()`](https://ehrlinger.github.io/ggRandomForests/reference/gg_learning.md)
tidies two curves from the refits against the number of events in each:
the OOB error, and the agreement between refits on their top five
variables by VIMP.

``` r

set.seed(42)
subs <- learning_subsample(rfsrc_hf, fractions = c(0.125, 0.25, 0.5),
                           replicates = 20)
lc  <- gg_learning(subs, top_k = 5)
lc3 <- gg_learning(subs, top_k = 3)
```

``` r

plot(lc) + theme_get() +
  geom_hline(yintercept = seed5, linetype = "dashed",
             colour = hv_series[1:2]) +
  scale_colour_manual(values = hv_series[1:2])
```

![](ggRandomForests-survival_files/figure-html/learning-plot-1.png)

Agreement of the top five VIMP variables between refits, against the
number of deaths in each refit. The square is the double bootstrap of
the whole cohort. The dashed lines are the agreement between five seeds
on the full cohort.

``` r

plot(lc, panel = "error") + theme_get()
```

![](ggRandomForests-survival_files/figure-html/learning-error-1.png)

OOB error (1 - C-index) of the refits against the number of deaths in
each refit.

We read the curves against three rules.

1.  *Agreement.* At the right-hand point, both the Jaccard index and
    Kendall’s $`\tau`$ should reach a chosen level, 0.8 by default.
2.  *Levelling off.* Agreement that still changes between the last two
    points, by more than 0.05 on either measure and in either direction,
    says more events would still change the ranking.
3.  *Enough events at each point.* Refits on fewer than 50 events are
    flagged, because their OOB error is noisy and their agreement rests
    on too little.

When all three hold, the ranking is reproducible at this cohort size and
the dependence plots built on it can be read. When agreement is reached
but one of the other conditions fails, the ranking is borderline. When
agreement is not reached, the forest may still predict, as the error
curve shows, but its ranking is not yet reproducible. In a simulation
study of survival cohorts with known signal, reported in the companion
paper, the rules rarely called an unstable ranking reproducible and
often called a reproducible one borderline: as a screen they are
conservative.

For this cohort the full-cohort point has a Jaccard index of 0.80 and a
Kendall $`\tau`$ of 0.65 on the top five, against 0.65 and 0.57 at 363
events: a verdict of “not yet”. On the top three, the same refits give
1.00 and 0.23, a verdict of “not yet”. The top three are usually the
same set from refit to refit while their order moves with the patients
drawn, so the reading we can defend is that they lead as a set, not that
one of them leads the other two. The error curve falls from 0.36 at 90
events and flattens: the forest’s accuracy settles well before its
ranking does.

Three cautions apply. Subsamples at large fractions share most of their
patients, so their agreement overstates what a fresh cohort would show,
and
[`gg_learning()`](https://ehrlinger.github.io/ggRandomForests/reference/gg_learning.md)
flags fractions above one half as optimistic. The double bootstrap
square is not comparable with the other points: bootstrap pairs overlap
more than half-cohorts do, which pushes agreement up, and each holds
only about 459 distinct events, which pushes it down. Every refit is
also a new seed, so Kendall’s $`\tau`$ cannot rise above the seed
ceiling drawn on the plot. And the curve covers cohort sizes up to the
one observed; it says nothing about a larger study.

## Variable importance

### Variable importance (VIMP)

VIMP ([Breiman 2001](#ref-Breiman:2001); [Ishwaran et al.
2008](#ref-Ishwaran:2007a)) is the increase in OOB error when the forest
is denied one variable. We use anti-split VIMP, the kind
**randomForestSRC** computes for `importance = TRUE`
(`importance = "anti"`): each OOB patient runs down the tree as usual,
except that at every split on the variable they go to the opposite
daughter node from the one their value calls for. Breiman’s permutation
VIMP (`importance = "permute"`) shuffles the variable’s values among the
OOB patients instead. Anti-split VIMP is cheaper on a large forest; the
**randomForestSRC** documentation warns that it may be less accurate for
highly imbalanced classification. For survival the error is $`1 - C`$,
so denying the forest a variable it relies on gives a large positive
VIMP, and a VIMP near zero or below means the forest makes no detectable
use of the variable.

[`gg_vimp()`](https://ehrlinger.github.io/ggRandomForests/reference/gg_vimp.md)
accepts the result of
[`randomForestSRC::subsample()`](https://www.randomforestsrc.org//reference/subsample.rfsrc.html)
and adds a 95 percent interval to each bar from the delete-$`d`$
jackknife standard error of Ishwaran and Lu
([2019](#ref-Ishwaran:Lu:2019)).

``` r

set.seed(42)
gg_vimp_ci <- gg_vimp(subsample(rfsrc_hf, B = 100, verbose = FALSE))
```

``` r

plot(gg_vimp_ci, labels = st_labs) + vimp_fill +
  theme(legend.position = "inside", legend.position.inside = c(0.8, 0.2))
```

![](ggRandomForests-survival_files/figure-html/vimp-1.png)

VIMP ranking with 95% delete-d jackknife intervals from 100 subsample
forests. The most important variable is at the top; bars are coloured by
the sign of VIMP.

Three variables lead: exercise time, peak VO₂ and BUN, the three Hsich
et al. ([2011](#ref-Hsich:2011)) found with their own forest. Below them
come LV ejection fraction and age, and then the values fall to a long,
flat tail. The order within that tail is the part of the ranking a
second cohort, or a second seed, is least likely to repeat. The
intervals are pointwise, with no adjustment for the number of variables,
and 17 of the 39 lie wholly above zero.

A coefficient from a Cox model carries two readings at once: its size
says how strongly the hazard changes with the predictor, and its sign
says which way. A forest assumes no shape, so it hands the two readings
to two displays. VIMP gives the size of a variable’s contribution, and
its sign says only whether the variable helped the forest predict. The
dependence plots below give the direction and the shape.

### Minimal depth

Minimal depth ([Ishwaran et al. 2010](#ref-Ishwaran:2010)) is the
average depth at which a variable first splits in a tree. A variable
that splits near the root separates a large part of the cohort, so
smaller is more important, and the distribution of minimal depth under
no association gives a threshold for selection.

``` r

md_hf <- max.subtree(rfsrc_hf)
round(md_hf$threshold, 2)
```

    #> [1] 5.67

``` r

md_top <- names(sort(md_hf$order[md_hf$topvars, 1]))
md_top
```

    #>  [1] "bun"                 "peak.vo2"            "interval"
    #>  [4] "lvef.metabl"         "sodium"              "age"
    #>  [7] "crcl"                "resting.systolic.bp" "hgb"
    #> [10] "resting.hr"          "peak.rer"            "bmi"
    #> [13] "glucose"

Minimal depth selects 13 variables, led by BUN, peak VO₂ and exercise
time. It favours continuous variables, which offer many split points,
over binary ones, which offer one, so binary predictors that VIMP ranks
highly can be missing from its list. That is worth remembering whenever
the two measures part. Here they agree on the leading three, and every
variable minimal depth selects is continuous.

We carry forward the five continuous predictors with the largest VIMP.

``` r

cont <- vimp_top[vapply(peakVO2[vimp_top], function(v) length(unique(v)) > 10,
                        logical(1))]
xvar <- cont[1:5]
xvar
```

    #> [1] "interval"    "peak.vo2"    "bun"         "lvef.metabl" "age"

## Response dependence

### Variable dependence

A variable dependence plot draws each patient’s predicted survival at a
fixed time horizon, $`\hat{S}(t_0)`$, against a predictor. We use one
and five years. Median follow-up, by the reverse Kaplan–Meier estimate,
is 7.2 years, so five years is well inside it.

``` r

gg_v <- gg_variable(rfsrc_hf, time = c(1, 5),
                    time_labels = c("1 year", "5 years"))
# Shorter labels so five panels fit across the page
short_labs <- c(st_labs, peak.vo2 = "Peak VO2", bun = "BUN (mg/dl)",
                sodium = "Sodium (mmol/L)", lvef.metabl = "LVEF (%)")
short_labs <- short_labs[!duplicated(names(short_labs), fromLast = TRUE)]
plot(gg_v, xvar = xvar, panel = TRUE, alpha = 0.5, labels = short_labs) +
  labs(y = "Survival") +
  theme(legend.position = "none") +
  scale_color_manual(values = event_colors, labels = event_labels) +
  scale_shape_manual(values = event_marks, labels = event_labels) +
  coord_cartesian(ylim = c(-0.05, 1.05))
```

![](ggRandomForests-survival_files/figure-html/vardep-1.png)

Variable dependence of survival at one and five years on the five
continuous predictors with the largest VIMP. Blue points are censored
patients, red points patients who died.

Five-year survival rises steeply with peak VO₂ and levels off at the
high end, rises with exercise time and falls with BUN, steeply at first.
LV ejection fraction and age move it less. The one-year panels show the
same directions, compressed near the top of the scale.

### Partial dependence

Partial dependence ([Friedman 2001](#ref-Friedman:2000)) averages the
forest’s prediction over the other covariates with one predictor held
fixed,

``` math
\tilde{f}(x) = \frac{1}{n} \sum_{i=1}^{n} \hat{f}(x, x_{i,o}),
```

here with $`\hat{f}`$ the predicted survival at a fixed time.
[`partial.rfsrc()`](https://www.randomforestsrc.org//reference/partial.rfsrc.html)
requires the time to lie on the forest’s grid of event times, so we take
the grid points nearest one and five years.
[`gg_partial_rfsrc()`](https://ehrlinger.github.io/ggRandomForests/reference/gg_partial_rfsrc.md)
evaluates each curve at 25 quantiles of the variable from the 5th to the
95th percentile (`n_eval` and `trim`), and
[`plot()`](https://rdrr.io/r/graphics/plot.default.html) draws a rug of
all the data under each panel. With `band = TRUE` it adds a pointwise 95
percent band from `B` subsample forests, using the subsampling standard
error that
[`subsample()`](https://www.randomforestsrc.org//reference/subsample.rfsrc.html)
uses for VIMP. In a small simulation in the companion paper the band ran
somewhat narrow, and it does not see the forest’s own bias, so we read
it as a guide to sampling variability rather than a confidence band for
the true effect.

``` r

ti   <- rfsrc_hf$time.interest
t1yr <- ti[which.min(abs(ti - 1))]
t5yr <- ti[which.min(abs(ti - 5))]
set.seed(42)
pd <- gg_partial_rfsrc(rfsrc_hf, xvar.names = xvar,
                       partial.time = c(t1yr, t5yr), band = TRUE, B = 100)
```

``` r

plot(pd, labels = short_labs) +
  theme(legend.position = "inside", legend.position.inside = c(0.95, 0.05),
        legend.justification = c(1, 0)) +
  scale_colour_manual(values = hv_series[1:2], labels = c("1 year", "5 years"),
                      aesthetics = c("colour", "fill")) +
  labs(colour = NULL)
```

![](ggRandomForests-survival_files/figure-html/partial-plot-1.png)

Partial dependence of survival at about one and five years on the five
continuous predictors with the largest VIMP, with pointwise 95% bands
from 100 subsample forests and a rug of the observed values.

Once the other variables are averaged out the directions hold, over a
narrower range. Peak VO₂ and exercise time rise and then level off in
the upper part of their range. BUN changes little below its median of 23
mg/dl and falls above it, so the steep early fall in the variable
dependence plot probably reflects what else differs between patients
with low and moderate BUN. LV ejection fraction and age move five-year
survival by a few points at most. The one-year curves show the same
shapes, smaller.

### Reading the edges

Partial dependence curves are smooth enough to read like a fitted model,
and the event count again sets how far they can be trusted. The lowest
tenth of peak VO₂ holds 127 deaths and the highest tenth 29, so the high
end of the peak VO₂ curve rests on far fewer events than the low end.
Trees also cannot extrapolate. The terminal node covering the far end of
a predictor averages everyone beyond the last split, so extreme values
are pulled toward the middle and the curves flatten at both ends. A flat
stretch at the edge of a partial dependence plot is as often an artefact
of the method as a plateau in the risk. We read the shape where the rug
is dense, check the edges against the variable dependence plots, where
each point is a patient, and read the curves for direction and shape
rather than taking the height of a rise or fall as the size of an
effect.

## Interactions

Conditioning on a third variable is a matter of adding a column to the
[`gg_variable()`](https://ehrlinger.github.io/ggRandomForests/reference/gg_variable.md)
data and a facet to the plot. We condition the dependence on peak VO₂ on
serum BUN, the two leading physiological measures.

``` r

gg_v5 <- gg_variable(rfsrc_hf, time = 5)
bun_pts <- quantile_pts(gg_v5$bun, groups = 6, intervals = TRUE)
gg_v5$bun_grp <- cut(gg_v5$bun, breaks = bun_pts, include.lowest = TRUE)
levels(gg_v5$bun_grp) <- paste("BUN", levels(gg_v5$bun_grp))
plot(gg_v5, xvar = "peak.vo2", alpha = 0.5) +
  labs(y = "Survival at 5 years", x = st_labs["peak.vo2"]) +
  theme(legend.position = "none") +
  scale_color_manual(values = event_colors, labels = event_labels) +
  scale_shape_manual(values = event_marks, labels = event_labels) +
  facet_wrap(~ bun_grp) +
  coord_cartesian(ylim = c(-0.01, 1.01))
```

![](ggRandomForests-survival_files/figure-html/coplot-1.png)

Variable dependence of five-year survival on peak VO2, conditional on
six BUN groups.

Survival rises with peak VO₂ in every BUN group, with a similar shape,
and the curves sit lower as BUN rises. A conditioning plot conditions on
patients who exist, so each panel mixes the two effects. Partial
dependence conditional on BUN checks whether the forest itself carries
an interaction: partial dependence on peak VO₂ at five years, at each of
five BUN values held fixed for every patient. The `newx` argument only
sets the evaluation grid, and the average always runs over the training
data, so the chunk below both sets the BUN grid in `newx` and names BUN
in `xvar2.name`.

``` r

ti   <- rfsrc_hf$time.interest
t5yr <- ti[which.min(abs(ti - 5))]
bun_grid <- quantile_pts(peakVO2$bun, groups = 5)
newx <- peakVO2[, rfsrc_hf$xvar.names]
newx$bun <- rep_len(bun_grid, nrow(newx))
# A grid given through newx is used as given, so trim peak VO2 here
vo2_lim <- quantile(newx$peak.vo2, c(0.05, 0.95))
newx$peak.vo2 <- pmin(pmax(newx$peak.vo2, vo2_lim[1]), vo2_lim[2])
pd_surface <- gg_partial_rfsrc(rfsrc_hf, xvar.names = "peak.vo2",
                               xvar2.name = "bun", newx = newx,
                               partial.time = t5yr)
```

``` r

surface_df <- pd_surface$continuous
surface_df$bun <- as.numeric(as.character(surface_df$grp))
ggplot(surface_df, aes(x = x, y = yhat, color = factor(round(bun)))) +
  geom_line(linewidth = 1) +
  geom_rug(data = peakVO2, aes(x = peak.vo2), inherit.aes = FALSE,
           sides = "b", alpha = 0.3) +
  scale_color_viridis_d(name = "BUN", end = 0.75) +
  labs(x = st_labs["peak.vo2"], y = "Survival at 5 years") +
  coord_cartesian(xlim = range(surface_df$x))
```

![](ggRandomForests-survival_files/figure-html/surface-plot-1.png)

Partial dependence of five-year survival on peak VO2, one line for each
BUN value held fixed across all patients.

The lines are close to parallel, and the high-BUN lines sit lower. The
forest carries the BUN effect as a shift, with little interaction with
peak VO₂, which agrees with the conditioning plot. The grid runs from
the lowest BUN in the cohort, 4.3 mg/dl, to the highest, 129 mg/dl, and
each end is held by very few patients. A forest cannot extrapolate, so
the line for the highest BUN is the forest’s answer for every BUN beyond
its last split, and the line for the lowest, which sits just below the
next two, is the same edge effect at the low end. The lines in the
middle of the grid are the ones to read.

## Prediction accuracy: the Brier score

Importance and dependence describe the forest. The Brier score asks how
accurate its predictions are. At each event time it is the mean squared
difference between the predicted survival probability and the observed
status, with inverse probability of censoring weights so that censored
patients do not bias the estimate ([Graf et al. 1999](#ref-graf:1999)).
Zero is perfect. A score means little alone, so we compare it with the
Kaplan–Meier estimate, which predicts the same survival curve for
everyone.
[`gg_brier()`](https://ehrlinger.github.io/ggRandomForests/reference/gg_brier.md)
wraps
[`randomForestSRC::get.brier.survival()`](https://www.randomforestsrc.org//reference/plot.survival.rfsrc.html),
which scores the forest’s OOB predictions. The Kaplan–Meier benchmark is
fitted to the whole cohort and scored with the same censoring weights,
which if anything favours the benchmark.

``` r

gg_bs <- gg_brier(rfsrc_hf)
```

``` r

# Brier score of the Kaplan-Meier prediction, with the same KM censoring
# weights get.brier.survival() uses (cens.model = "km"): a death by t scores
# S(t)^2 / G(T-), a patient still at risk scores (1 - S(t))^2 / G(t), and a
# patient censored before t scores 0 but stays in the denominator.
km_brier <- function(time, status, grid) {
  s_km <- summary(survfit(Surv(time, status) ~ 1), times = grid,
                  extend = TRUE)$surv
  cens <- survfit(Surv(time, 1 - status) ~ 1)
  g_cens <- stepfun(cens$time, c(1, cens$surv))
  g_minus <- g_cens(time - 1e-8)
  vapply(seq_along(grid), function(j) {
    t <- grid[j]
    case <- time <= t & status == 1
    ctrl <- time > t
    mean(ifelse(case, s_km[j]^2 / g_minus,
                ifelse(ctrl, (1 - s_km[j])^2 / g_cens(t), 0)))
  }, numeric(1))
}
crps_std <- function(t, b) {
  ok <- is.finite(b)
  t <- t[ok]
  b <- b[ok]
  sum(diff(t) * (head(b, -1) + tail(b, -1)) / 2) / max(t)
}
km_bs <- data.frame(time = gg_bs$time,
                    brier = km_brier(peakVO2$ttodead, peakVO2$died, gg_bs$time))
crps <- c(forest = attr(gg_bs, "crps_std"),
          kaplan_meier = crps_std(km_bs$time, km_bs$brier))
round(c(crps, ipa = unname(1 - crps["forest"] / crps["kaplan_meier"])), 3)
```

    #>       forest kaplan_meier          ipa
    #>        0.155        0.178        0.130

``` r

plot(gg_bs, envelope = TRUE) +
  geom_line(data = km_bs, aes(x = time, y = brier), inherit.aes = FALSE,
            linetype = "dashed")
```

![](ggRandomForests-survival_files/figure-html/brier-plot-1.png)

Time-resolved Brier score of the forest’s OOB predictions with the
15–85% envelope of the per-patient contributions, and the Kaplan–Meier
benchmark (dashed).

The forest’s Brier score tracks the benchmark early and falls below it
with follow-up, as deaths accumulate. The envelope is wide because a
patient who dies early with a high predicted survival contributes a
large squared error. The continuous ranked probability score (CRPS)
([Gneiting and Raftery 2007](#ref-Gneiting:Raftery:2007)) averages the
Brier curve over time; for censored survival data this is the integrated
Brier score of Graf et al. ([1999](#ref-graf:1999)), estimated with the
censoring weights of Gerds and Schumacher
([2006](#ref-Gerds:Schumacher:2006)), and
[`gg_brier()`](https://ehrlinger.github.io/ggRandomForests/reference/gg_brier.md)
reports it standardised by the largest event time so that it stays on
the Brier scale. The forest’s standardised CRPS is 0.155 against 0.178
for Kaplan–Meier. One minus their ratio, 0.130, is the share of the
benchmark’s error the covariates remove.

## Conclusion

We have followed one random survival forest from fit to interpretation.
Kaplan–Meier curves showed survival falling with each lower quarter of
peak VO₂. VIMP agreed with Hsich et al. ([2011](#ref-Hsich:2011)) on the
three leaders, peak VO₂, BUN and exercise time. Variable and partial
dependence showed survival rising with peak VO₂ and exercise time and
falling with BUN. Partial dependence conditional on BUN showed its
effect to be a shift, with little interaction, and the forest’s OOB
predictions beat the Kaplan–Meier benchmark.

The events section changes the order in which we read those results.
With 726 events for 39 candidate features, the cohort sits just below
the floor we use in practice, and the seed refits and the learning curve
are the evidence for or against reading its importance ranking as
something a new cohort from the same population would reproduce. Here
they support reading exercise time, peak VO₂ and BUN as the leading set,
and not their order within it. That reading is narrower than the
importance plot invites, and it is the one we would report. In our
clinical work we now run that check first.

## References

Breiman, Leo. 2001. “Random Forests.” *Machine Learning* 45 (1): 5–32.
<https://doi.org/10.1023/A:1010933404324>.

Ehrlinger, John. 2026. “ggRandomForests: Exploring Random Forest
Survival.” *arXiv Preprint*. <https://arxiv.org/abs/1612.08974>.

Friedman, Jerome H. 2001. “Greedy Function Approximation: A Gradient
Boosting Machine.” *The Annals of Statistics* 29 (5): 1189–232.
<https://doi.org/10.1214/aos/1013203451>.

Gerds, Thomas A., and Martin Schumacher. 2006. “Consistent Estimation of
the Expected Brier Score in General Survival Models with Right-Censored
Event Times.” *Biometrical Journal* 48 (6): 1029–40.
<https://doi.org/10.1002/bimj.200610301>.

Gneiting, Tilmann, and Adrian E. Raftery. 2007. “Strictly Proper Scoring
Rules, Prediction, and Estimation.” *Journal of the American Statistical
Association* 102 (477): 359–78.
<https://doi.org/10.1198/016214506000001437>.

Graf, Erika, Claudia Schmoor, Willi Sauerbrei, and Martin Schumacher.
1999. “Assessment and Comparison of Prognostic Classification Schemes
for Survival Data.” *Statistics in Medicine* 18 (17–18): 2529–45.
<https://doi.org/10.1002/(SICI)1097-0258(19990915/30)18:17/18%3C2529::AID-SIM274%3E3.0.CO;2-5>.

Hsich, Eileen, Eiran Z. Gorodeski, Eugene H. Blackstone, Hemant
Ishwaran, and Michael S. Lauer. 2011. “Identifying Important Risk
Factors for Survival in Systolic Heart Failure Patients Using Random
Survival Forests.” *Circulation: Cardiovascular Quality and Outcomes* 4
(1): 39–45. <https://doi.org/10.1161/CIRCOUTCOMES.110.939371>.

Ishwaran, Hemant, and Udaya B. Kogalur. 2007. “Random Survival Forests
for R.” *R News* 7 (2): 25–31.

Ishwaran, Hemant, and Udaya B. Kogalur. 2026. *Fast Unified Random
Forests for Survival, Regression, and Classification (RF-SRC)*.
<https://cran.r-project.org/package=randomForestSRC>.

Ishwaran, Hemant, Udaya B. Kogalur, Eugene H. Blackstone, and Michael S.
Lauer. 2008. “Random Survival Forests.” *The Annals of Applied
Statistics* 2 (3): 841–60. <https://doi.org/10.1214/08-AOAS169>.

Ishwaran, Hemant, Udaya B. Kogalur, Eiran Z. Gorodeski, Andy J. Minn,
and Michael S. Lauer. 2010. “High-Dimensional Variable Selection for
Survival Data.” *Journal of the American Statistical Association* 105
(489): 205–17. <https://doi.org/10.1198/jasa.2009.tm08622>.

Ishwaran, Hemant, and Min Lu. 2019. “Standard Errors and Confidence
Intervals for Variable Importance in Random Forest Regression,
Classification, and Survival.” *Statistics in Medicine* 38 (4): 558–82.
<https://doi.org/10.1002/sim.7803>.

Peduzzi, Peter, John Concato, Alvan R. Feinstein, and Theodore R.
Holford. 1995. “Importance of Events Per Independent Variable in
Proportional Hazards Regression Analysis. II. Accuracy and Precision of
Regression Estimates.” *Journal of Clinical Epidemiology* 48 (12):
1503–10. <https://doi.org/10.1016/0895-4356(95)00048-8>.

Ploeg, Tjeerd van der, Peter C. Austin, and Ewout W. Steyerberg. 2014.
“Modern Modelling Techniques Are Data Hungry: A Simulation Study for
Predicting Dichotomous Endpoints.” *BMC Medical Research Methodology*
14: 137. <https://doi.org/10.1186/1471-2288-14-137>.

Uno, Hajime, Tianxi Cai, Michael J. Pencina, Ralph B. D’Agostino, and L.
J. Wei. 2011. “On the C-Statistics for Evaluating Overall Adequacy of
Risk Prediction Procedures with Censored Survival Data.” *Statistics in
Medicine* 30 (10): 1105–17. <https://doi.org/10.1002/sim.4154>.

Wickham, Hadley. 2016. *ggplot2: Elegant Graphics for Data Analysis*.
2nd ed. Springer. <https://doi.org/10.1007/978-3-319-24277-4>.
