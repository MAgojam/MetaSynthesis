# Comparative (MeanDifferences)

## Overview

Combine a continuous outcome from two independent groups in each study. Choose a raw mean difference for comparable measurement scales, or an appropriate standardized measure when the same construct is measured on different scales. Check the direction of every scale before pooling.

For a single group without a comparator, use **Summary (Single Means)**. Paired, repeated-measures and dependent contrasts require effect estimates and sampling variances that account for the dependence.

## Required variables

With Source = **Reported mean and SD**, assign:

| Receiver | Example column | What it contains |
| --- | --- | --- |
| Study Label | `study` | Nominal study label or ID |
| Group One: N | `N_1` | Sample size of the first group |
| Group One: Mean | `Mean_1` | Arithmetic group mean |
| Group One: SD | `SD_1` | Within-group standard deviation |
| Group Two: N | `N_2` | Sample size of the second group |
| Group Two: Mean | `Mean_2` | Arithmetic group mean |
| Group Two: SD | `SD_2` | Within-group standard deviation |

> **Important.** Use **SD, not SE**. Sample sizes must be integers of at least two and SDs must be non-negative. Studies whose resulting effect or sampling variance cannot be estimated are excluded; inspect the reasons in Results. At least two studies with positive sampling variances are required.

Required variables can be collapsed after assignment without clearing the selected columns. Optional variables remains independent.

## Effect measure

| Choice | Interpretation |
| --- | --- |
| Mean Difference | Group One mean minus Group Two mean, in the original units |
| Standardized Mean Difference | Bias-corrected standardized difference using the pooled SD |
| SMD (Heteroscedastic) | Standardized difference with the unequal-variance formulation |
| SMD (Group 2 SD) | Standardized difference using the second group’s SD |
| SMD (Group 2 SD, heteroscedastic) | Second-group-SD standardization with the unequal-variance formulation |
| Log Ratio of Means | Log of Group One mean divided by Group Two mean; both means must be positive |

The null is zero on the analysis scale. For Log Ratio of Means, Back-transform displays the estimate and interval limits as a ratio with null one. SEs, coefficient tests and heterogeneity retain the log scale. Reversing groups changes the direction; a standardized effect using Group 2 SD can also change magnitude when the standardizing group changes.

## Papers reporting medians or ranges

Open **Mean and SD from reported summaries**. Choose each group’s Source separately: reported statistics, median and quartiles, median and range, or the five-number summary. Keep that group’s N assigned and supply the summaries required by the chosen source. The direct mean/SD receivers are disabled for a group being converted.

[Conversion assumptions, skewness checks and Results](topics/mean-summary-conversion.md)

## Model, moderators and checks

The model uses inverse-variance pooling. REML is the initial heterogeneity estimator. Fixed-Effect and the supported alternative estimators are available; coefficient inference is a separate choice. Compare estimates, uncertainty and heterogeneity rather than selecting a model solely because its p-value is smaller.

Optional `year`, `subgroup`, `mean_age` and `setting` illustrate descriptive labels, subgroup summaries and moderators. They enter only the roles to which you assign them.

[Model and inference](topics/model.md) · [Moderators](topics/moderators.md) · [Forest and RoB](topics/forest.md) · [Funnel](topics/funnel.md) · [Diagnostics](topics/diagnostics.md) · [Sensitivity](topics/sensitivity.md) · [Bias](topics/bias.md)

## Try the included example

Open **Example_MeanDifference** from the Data Library. Use the assignments above, select Mean Difference, and use Reported mean and SD for both groups. The file contains synthetic data and a saved analysis for exploration.

## References

[metafor measure definitions](https://wviechtb.github.io/metafor/reference/escalc.html) · [Native mean/SD conversion](https://wviechtb.github.io/metafor/reference/conv.fivenum.html)

[All models and shared help](index.md)
