# Summary (Proportions)

## Overview

Combine the frequency of one defined event in a single group from each study. This is a summary of proportions, such as a study prevalence or event proportion, rather than a comparison between experimental and control groups.

Use a consistent event definition, denominator and observation period. A proportion of participants with an event is not an event rate per person-time; repeated events from the same participant do not automatically supply a binomial numerator.

## Required variables

Choose Pooling and Effect measure above **Required variables**, then assign:

| Receiver | Example column | What to supply |
| --- | --- | --- |
| Study Label | `study` | Nominal study label or ID |
| Frequencies of the Event | `Events` | Participants with the defined event |
| Total Sample Sizes | `Tot_sample` | Total participants contributing to that proportion |

> **Important.** N is the total, including participants with and without the event. It is not the non-event count. Both columns must contain integers, N must be positive, and Events must lie between zero and N. Use counts rather than percentages. Invalid non-missing counts stop the analysis; missing selected inputs or moderators can remove rows.

Required variables opens initially and can be collapsed independently of Optional variables without losing assignments. At least two eligible studies with estimable effects and positive sampling variances must remain under the module's preparation rules. Inspect notices and **Excluded studies**, especially when proportions are zero or one.

## Effect measure and display

| Choice | Fitted scale | Back-transform |
| --- | --- | --- |
| Raw proportion | Proportion | Already on the proportion scale |
| Log transformed | Log proportion | Exponential transformation |
| Logit transformed | Log odds of the event | Inverse logit |
| Arcsine square root transformed | Arcsine square-root scale | Inverse arcsine-square-root transformation |
| Freeman-Tukey double arcsine transformed | Double-arcsine scale | Remains transformed in this module |
| Probit transformed | Normal-quantile scale | Normal cumulative distribution |

Select the measure before interpreting an estimate or axis. Back-transform changes supported output estimates and interval limits; SEs, coefficient tests and heterogeneity retain the fitted scale. A coefficient test against zero is a test on that scale, not a general test that prevalence is clinically important.

Freeman–Tukey results remain transformed because an inverse pooled transformation requires a reference sample size. Do not read those values as proportions or percentages. Raw-scale Wald limits can fall outside zero to one; do not silently relabel or truncate them.

## Pooling and boundary studies

**Inverse variance** fits calculated study effects and their sampling variances. It supports the model estimator/inference choices and eligible moderator analyses. In **Model → Continuity corrections**, Add and Apply to control the supported effect-size correction. These choices can affect boundary-study estimates and inclusion.

**Binomial logit GLMM** is available with **Logit transformed**. It uses its native count-based likelihood and supported ML/z settings. It is a different fit from an inverse-variance logit analysis; changing the plotting scale does not convert one model into the other. The inverse-variance correction controls are inactive for this route, and several weights, prediction and diagnostic outputs are unavailable.

Zero-event or all-event studies are not automatically data-entry errors. Their estimability depends on the selected measure, correction and pooling. Read warnings and inclusion reasons rather than deleting them solely to make a plot or fit look smoother.

## Moderators, plots and sensitivity

Assign continuous covariates and categorical factors in Moderators for an explicit meta-regression. Year and Subgroup have their own descriptive, ordering and subgroup roles. Differences between populations and sampling frames can explain variation but do not by themselves establish a causal moderator effect.

Forest displays the chosen estimate scale. For a transformed analysis displayed as proportions, heterogeneity still belongs to the transformation scale. Leave-one-out and cumulative analyses assess sensitivity to study inclusion or order. Their availability, and that of extended moderator terms and other diagnostics, depends on pooling and whether moderators are present. The UI disables unsupported combinations.

[Model and inference](topics/model.md) · [Moderators](topics/moderators.md) · [Forest](topics/forest.md) · [Funnel](topics/funnel.md) · [Diagnostics](topics/diagnostics.md) · [Sensitivity](topics/sensitivity.md) · [Bias](topics/bias.md) · [Results and exclusions](topics/results.md)

## Try the included example

Open **Example_Proportion** from the Data Library. Assign Study Label = `study`, Frequencies of the Event = `Events` and Total Sample Sizes = `Tot_sample`. Select **Inverse variance**, **Logit transformed** and Back-transform.

The saved example illustrates Forest, heterogeneity confidence intervals and leave-one-out sensitivity. Optional `year`, `subgroup`, `setting` and `mean_age` are available for deliberate ordering, subgroup or moderator assignments. If you compare the GLMM route, inspect the new fit notes and disabled controls; identical output is not expected.

The example is synthetic teaching data, not a prevalence estimate for a real population.

## References

[metafor proportion-measure definitions](https://wviechtb.github.io/metafor/reference/escalc.html) · [Binomial GLMM reference](https://wviechtb.github.io/metafor/reference/rma.glmm.html) · [Report a problem](https://github.com/MAgojam/MetaSynthesis/issues)

[All models and shared help](index.md)
