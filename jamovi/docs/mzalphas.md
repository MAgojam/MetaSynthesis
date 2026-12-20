# Relationships (Reliability)

## Overview

Combine reported Cronbach alpha estimates from studies of an instrument or a comparable scale. Each study supplies alpha, the number of items and the sample size used to estimate reliability. Those three quantities jointly determine the study information used by this model.

Check scale version, scoring, item content and study population before pooling. Internal consistency is population- and instrument-dependent: a pooled alpha does not establish unidimensionality, validity or interchangeability of different instruments.

## Required variables

Choose Effect measure above **Required variables**, then assign:

| Receiver | Example column | What to supply |
| --- | --- | --- |
| Study Label | `study` | Nominal study label or ID |
| Cronbach's Alpha | `alpha` | Reported alpha coefficient on its original scale |
| Number of Items | `N_items` | Number of items contributing to that alpha |
| Total Sample Sizes | `Tot_sample` | Participants used for the reliability estimate |

> **Important.** Supply alpha itself, not a percentage, transformed alpha or its SE. Alpha must be below one; negative estimates are permitted by the input contract and warrant checking scoring and item covariance. Item counts must be integers of at least two and sample sizes integers of at least three. Neither the number of items nor the participant count can substitute for the other.

Required variables can be collapsed independently of Optional variables without losing assignments. Missing selected inputs or moderators can remove rows; invalid non-missing values can stop the analysis. At least two estimable studies with positive sampling variances must remain. Inspect notices and **Excluded studies** before interpreting the pooled result.

## Effect measure and output scale

| Choice | Fitted scale | Back-transform |
| --- | --- | --- |
| Raw Alpha | Alpha scale | No additional transformation |
| Transformed Alpha (Hakstian & Whalen) | The supported Hakstian–Whalen transformation | Displays alpha estimates and interval limits |
| Transformed Alpha (Bonett) | The supported Bonett transformation | Displays alpha estimates and interval limits |

The module applies the selected transformation internally to reported alphas. Changing measure changes the effect-size and variance calculation; it is not merely changing the axis label. Back-transform changes only the presentation of supported estimates and interval limits. SEs, tests and heterogeneity stay on the fitted scale.

A transformed estimate returned to alpha is not generally the arithmetic average of the reported alphas. Raw-scale Wald limits need not remain within familiar reliability bounds. Read the actual measure, scale and interval notes, and do not treat the intercept p-value as a test that reliability exceeds a practical quality threshold.

## Model and study differences

The model uses inverse-variance pooling, initially REML with z inference. Fixed-Effect and supported alternative estimator/inference choices remain separate. Estimator comparison explores sensitivity to estimating between-study variance; it does not select the scientifically appropriate instrument or population.

Differences in item count, scale version or population can matter substantively even when the pooled alpha is high. Optional `setting` and `mean_age` illustrate categorical and continuous moderators. Assign them in Moderators to fit an explicit meta-regression. A Subgroup or Year assignment alone does not adjust the main model.

[Model and inference](topics/model.md) · [Moderator terms, tests and predictions](topics/moderators.md) · [Data and scales](topics/data-and-scales.md)

## Reading Results and diagnostics

Use Forest to inspect study estimates and uncertainty alongside the pooled result. Heterogeneity is reported on the analysis scale; I-squared is not a measure of instrument quality. Heterogeneity confidence intervals and an ML/REML heterogeneity profile describe uncertainty that a point estimate alone cannot show.

Influence, leave-one-out and cumulative analyses can identify sensitivity to particular studies or their ordering. Check unusual estimates against the reported scale and data before considering exclusions. Bias assessments require their own assumptions; they do not establish that the collection of instruments is valid or free of selective reporting. Disabled controls reflect applicability restrictions.

[Forest](topics/forest.md) · [Funnel](topics/funnel.md) · [Diagnostics](topics/diagnostics.md) · [Sensitivity](topics/sensitivity.md) · [Bias](topics/bias.md) · [Results and exclusions](topics/results.md)

## Try the included example

Open **Example_Alpha** from the Data Library. Assign Study Label = `study`, Cronbach's Alpha = `alpha`, Number of Items = `N_items` and Total Sample Sizes = `Tot_sample`. Select **Transformed Alpha (Bonett)** and enable Back-transform to read alpha-scale estimates while retaining transformed-scale inference.

The saved analysis illustrates Forest, heterogeneity confidence intervals, estimator comparison and a heterogeneity profile. Use `year`, `subgroup`, `setting` and `mean_age` only in the roles you intend. Compare transformations on the same eligible data and inspect the scale notes after each change.

The data are synthetic teaching examples, not evidence about an actual instrument.

## References

[metafor reliability-measure definitions](https://wviechtb.github.io/metafor/reference/escalc.html) · [Model reference](https://wviechtb.github.io/metafor/reference/rma.uni.html) · [Report a problem](https://github.com/MAgojam/MetaSynthesis/issues)

[All models and shared help](index.md)
