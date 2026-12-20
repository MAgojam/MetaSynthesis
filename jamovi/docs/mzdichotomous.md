# Comparative (Dichotomous)

## Overview

Combine a binary outcome from two independent groups in each study. A study supplies events and non-events in the experimental group and in the control group. Agree on the meaning of the event before assigning columns: an adverse event and a beneficial event give opposite substantive interpretations.

## Required variables

Choose Pooling and Effect measure above **Required variables**, then assign:

| Receiver | What to supply |
| --- | --- |
| Study Label | A nominal text label or an ID for each study |
| Experimental Group: Events | Number of participants with the event |
| Experimental Group: Non-Events | Number without the event |
| Control Group: Events | Number with the event |
| Control Group: Non-Events | Number without the event |

> **Important.** **Non-events are not the total group size.** If the paper reports events and a total, calculate non-events as total minus events. Counts must be non-negative integers and both group totals must be positive. At least two included studies with estimable effects and positive sampling variances are required.

This input does not encode the association within matched pairs, repeated observations or clusters. Those designs require effect estimates and uncertainties that account for their dependence.

## Effect measure and direction

| Choice | Analysis scale | Null value |
| --- | --- | --- |
| Log Risk Ratio | Log experimental risk relative to control risk | 0; back-transformed RR = 1 |
| Log Odds Ratio | Log experimental odds relative to control odds | 0; back-transformed OR = 1 |
| Log Odds Ratio (Peto) | Peto log odds ratio | 0; back-transformed OR = 1 |
| Risk Difference | Experimental risk minus control risk | 0 |
| Arcsine Difference | Difference of transformed risks | 0 |

Back-transform displays ratio estimates and interval limits as ratios. SEs, coefficient tests and heterogeneity remain on the fitted analysis scale. An odds ratio below one means lower odds of the defined event in the experimental group; whether that is favourable depends on the event.

## Pooling

- **Inverse variance** uses estimated study effects and their sampling variances. It supports the model estimator and inference choices, and meta-regression.
- **Mantel–Haenszel** supports OR, RR and RD with its own count-based pooling.
- **Peto pooling** uses the Peto measure. Suitability depends on the study design and event pattern; rare events alone do not guarantee that its assumptions hold.
- **GLMM** is available for odds ratios. Its likelihood, supported settings and diagnostic capabilities differ from the inverse-variance model.

The UI restricts incompatible choices. The count-based routes use their supported FE/ML and z-inference settings. A disabled diagnostic indicates an applicability restriction, not a result of zero.

## Zero cells and continuity corrections

In **Model → Continuity corrections**, choose the added constant, where it applies, and whether to exclude studies with no events in either group or events in every participant in both groups. These choices can change both inclusion and fitted estimates. Peto and GLMM use their native conventions; controls that do not apply are disabled.

Read the exclusion notice and enable **Excluded studies** for each study and its reason. Double-zero/all-event exclusions are distinguished from missing or non-estimable inputs.

## Optional variables and additional analyses

Year is descriptive until used explicitly in ordering or as a moderator. Subgroup defines separate subgroup summaries; it is not automatically a moderator. Assign continuous covariates and categorical factors in Moderators before using terms, tests or predictions. Supply risk-of-bias domains only when you have assessed those ratings.

[Model and inference](topics/model.md) · [Moderators](topics/moderators.md) · [Forest and RoB](topics/forest.md) · [Funnel](topics/funnel.md) · [Diagnostics, including L’Abbé](topics/diagnostics.md) · [Sensitivity](topics/sensitivity.md) · [Bias](topics/bias.md)

## Try the included example

Open **Example_Dichotomous** from the Data Library. For a basic inverse-variance analysis use Study Label = `study`, experimental Events = `Exp_events`, Non-Events = `Exp_nonevents`, control Events = `Ctrl_events`, Non-Events = `Ctrl_nonevents`. Optional columns include `year`, `subgroup`, `mean_age`, `setting`, and example domains `D1`–`D5` and `Overall`.

The example is synthetic teaching data. Its ratings and conclusions do not represent clinical evidence.

## References

[metafor effect-size definitions](https://wviechtb.github.io/metafor/reference/escalc.html) · [metafor count-based methods](https://wviechtb.github.io/metafor/reference/rma.mh.html) · [Report a problem](https://github.com/MAgojam/MetaSynthesis/issues)

[All models and shared help](index.md)
