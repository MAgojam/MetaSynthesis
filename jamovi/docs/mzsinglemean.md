# Summary (Single Means)

## Overview

Combine a continuous outcome from one group in each study. A study supplies its mean, SD and sample size, or supported summaries from which a mean and SD can be estimated. The pooled result describes a group outcome, not a treatment difference against a control group.

Use comparable units, outcome definitions and measurement occasions. For two independent comparison groups choose Comparative (MeanDifferences). A within-person change or paired comparison needs an uncertainty that accounts for dependence; entering a baseline or follow-up mean alone does not supply that information.

## Required variables

With Source = **Reported mean and SD**, assign:

| Receiver | Example column | What to supply |
| --- | --- | --- |
| Study Label | `study` | Nominal study label or ID |
| One Group: N | `n` | Number of participants contributing to the mean |
| One Group: Mean | `mean` | Arithmetic study mean |
| One Group: SD | `sd` | Within-study standard deviation |

> **Important.** Use **SD, not SE**. N must be an integer of at least two and SD must be non-negative. Raw means may be negative; Log mean requires strictly positive study means. A zero SD may lead to a zero sampling variance and an omitted study. At least two estimable studies with positive variances must remain.

Required variables opens initially and can be collapsed independently of Optional variables without clearing assignments. Missing selected inputs or moderators can remove rows. Invalid non-missing values can stop the analysis; read the message and the excluded-study list before interpreting the result.

## Mean and Log mean

| Choice | Fitted outcome | Back-transform |
| --- | --- | --- |
| Mean | Study arithmetic mean in its original units | Already in the original units |
| Log mean | Logarithm of a positive study mean | Exponentiates fitted estimates and interval limits |

The Mean analysis uses the study mean and a sampling variance derived from SD and N. Larger participant samples can provide more precision, but random-effects weights also reflect between-study heterogeneity. The model does not pool individual participant records.

For Log mean, supply the original mean and SD: do not log the input mean beforehand. Back-transform returns the fitted log-mean result to positive outcome units. It is not generally the pooled arithmetic mean and is not the geometric mean of all individual participants. SEs, tests and heterogeneity retain the fitted log scale.

Check the scale when reading the intercept test or setting equivalence bounds. A test against zero on the log scale is not a test of a zero arithmetic mean. A prediction interval concerns another study's true mean under the fitted model, not an interval containing a stated percentage of individual observations.

## Papers reporting medians or ranges

Open **Mean and SD from reported summaries** and choose Source for the one group. N remains required for every source.

| Source | Additional receivers |
| --- | --- |
| Reported mean and SD | Mean and SD in Required variables |
| Median and quartiles | Median, Q1 and Q3 |
| Median and range | Median, Minimum and Maximum |
| Five-number summary | Minimum, Q1, Median, Q3 and Maximum |

When a conversion source is selected, direct Mean/SD receivers become inactive; the selected summary inputs supply the calculation. Check the ordering of the supplied summaries. **Check skewness before conversion** is initially enabled and can leave an estimate unavailable when an applicable test rejects the conversion assumption.

Inspect the conversion table for estimated mean, SD and status before the fitted result. Conversion uncertainty is not propagated as an extra component in the later model. Disabling the skewness check does not establish that the data are suitable for conversion.

[Conversion assumptions and output](topics/mean-summary-conversion.md)

## Model, moderators and plots

The model uses inverse-variance pooling, initially REML and z inference. Fixed-Effect and supported alternative estimators/inference remain separate. Interpret heterogeneity in the original outcome units for Mean and on the log scale for Log mean.

Optional `mean_age` and `setting` illustrate continuous and categorical moderators. Assign them in Moderators for explicit terms, tests and predictions; Year and a Subgroup assignment alone do not adjust the main model. Model-based moderator predictions are distinct from separate subgroup summaries.

Forest shows the pooled outcome with study effects and intervals. Influence, leave-one-out and cumulative analyses assess sensitivity; they do not by themselves justify discarding an unusual population. Risk-of-bias displays require assessed domain ratings. Disabled or absent controls reflect their model/estimator/moderator restrictions.

[Model and inference](topics/model.md) · [Moderators](topics/moderators.md) · [Forest and RoB](topics/forest.md) · [Funnel](topics/funnel.md) · [Diagnostics](topics/diagnostics.md) · [Sensitivity](topics/sensitivity.md) · [Bias](topics/bias.md) · [Results and exclusions](topics/results.md)

## Try the included example

Open **Example_SingleMean** in the Data Library. Select **Mean** and Source = **Reported mean and SD**. Assign Study Label = `study`, N = `n`, Mean = `mean` and SD = `sd`.

The saved example illustrates Forest, heterogeneity intervals, estimator comparison and leave-one-out sensitivity. It contains `year`, `mean_age`, `setting` and the example ratings `D1`–`D5` and `Overall`. Its supplied outcome columns are reported mean/SD inputs; testing conversion requires additional columns containing the relevant reported summaries.

The file contains synthetic teaching data and illustrative ratings, not evidence about a real population.

## References

[metafor single-mean definitions](https://wviechtb.github.io/metafor/reference/escalc.html) · [Mean/SD conversion](https://wviechtb.github.io/metafor/reference/conv.fivenum.html) · [Report a problem](https://github.com/MAgojam/MetaSynthesis/issues)

[All models and shared help](index.md)
