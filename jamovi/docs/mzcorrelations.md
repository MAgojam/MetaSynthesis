# Relationships (Correlations)

## Overview

Combine a reported correlation and its sample size from each study. Check that the correlations concern comparable variables, populations and measurement occasions. Reverse-scored instruments must have a consistent direction before pooling.

Each row supplies one effect. Multiple correlations from the same participants are dependent; entering them as separate rows does not make them independent. This model does not reconstruct the sampling covariance between dependent correlations.

## Required variables

Choose Effect measure above **Required variables**, then assign:

| Receiver | Example column | What to supply |
| --- | --- | --- |
| Study Label | `study` | Nominal study label or ID |
| Correlation Coefficient | `Corr_coef` | Reported correlation, before any Fisher transformation |
| Total Sample Sizes | `Tot_sample` | Number of participants contributing to that correlation |

> **Important.** Supply the correlation itself, not Fisher z, a regression coefficient, an SE or a p-value. Correlations must be strictly between −1 and 1, and N must be an integer of at least four. The Unbiased Correlation calculation can additionally issue native warnings at very small N; inspect the reported warnings rather than assuming that a bias correction solves small-sample limitations.

Required variables opens initially and can be collapsed after assignment without clearing the columns. Optional variables is independent. Missing required inputs or assigned moderators can remove rows. Invalid non-missing inputs can stop the analysis; use the message to correct them. At least two studies with estimable effects and positive sampling variances must remain.

## Effect measure and direction

| Choice | Fitted scale | Back-transform |
| --- | --- | --- |
| Raw Correlation | Reported correlation scale | No additional transformation |
| Unbiased Correlation | Bias-corrected correlation formulation | No additional transformation |
| Fisher's z Transformed Correlation | Fisher z scale | Displays fitted effects and interval limits as correlations |

For Fisher z, the reported correlations are transformed internally. Do not transform the input column beforehand. Positive and negative fitted effects retain the direction of the original association; zero represents no correlation. A back-transformed fitted Fisher z is not generally the arithmetic mean of the input correlations.

Back-transform changes presentation, not the fitted model. SEs, coefficient tests and heterogeneity remain on the analysis scale. Normal-approximation intervals for raw correlations are not automatically constrained to the possible correlation range; inspect the chosen scale and interval method.

## Model, moderators and optional variables

Pooling is inverse variance. **Model** initially uses REML and z inference; Fixed-Effect and the supported alternative estimators/inference choices are separate controls. Interpret heterogeneity on the selected correlation or Fisher z scale. The model CI concerns the fitted mean effect; a prediction interval concerns another study's true effect under the model.

Year adds study information and can be used explicitly for ordering. Subgroup defines separate subgroup summaries; it does not adjust the main model. Assign continuous predictors and categorical factors in Moderators before using Moderator terms, Moderator tests or Moderator predictions. Measurement type determines whether an assigned predictor is treated as a covariate or a factor.

[Model and inference](topics/model.md) · [Moderator terms, tests and predictions](topics/moderators.md) · [Data and scales](topics/data-and-scales.md)

## Reading the plots and checks

Use the Forest plot to compare study effects, interval widths and the pooled result on the stated display scale. A cumulative analysis ordered by year shows how the estimate changes as studies are accumulated; ordering is part of that sensitivity analysis, not a significance-based selection rule.

Funnel and Sunset displays, influence diagnostics and leave-one-out analyses answer different questions. Funnel asymmetry can reflect heterogeneity or other small-study differences, not only selective reporting. A non-significant asymmetry test does not establish an absence of bias. Some sensitivity and bias controls require a model without moderators; heterogeneity profiling requires a supported likelihood estimator.

[Forest](topics/forest.md) · [Funnel and Sunset](topics/funnel.md) · [Diagnostics](topics/diagnostics.md) · [Sensitivity](topics/sensitivity.md) · [Bias](topics/bias.md) · [Results and exclusions](topics/results.md)

## Try the included example

Open **Example_Correlation** in the Data Library. Assign Study Label = `study`, Correlation Coefficient = `Corr_coef` and Total Sample Sizes = `Tot_sample`. Select **Fisher's z Transformed Correlation** and enable Back-transform to compare the fitted analysis scale with correlation-scale output.

The saved example illustrates Forest, Sunset and cumulative analysis ordered by `year`. Optional columns `subgroup`, `setting` and `mean_age` allow separate exploration of subgroup summaries and assigned moderators. Keep the same included studies when comparing analysis scales or estimators.

The file contains synthetic teaching data; its associations are not substantive research evidence.

## References

[metafor effect-measure definitions](https://wviechtb.github.io/metafor/reference/escalc.html) · [Model reference](https://wviechtb.github.io/metafor/reference/rma.uni.html) · [Report a problem](https://github.com/MAgojam/MetaSynthesis/issues)

[All models and shared help](index.md)
