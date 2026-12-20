# Summary (Effect sizes)

## Overview

Combine effects that have already been calculated, together with their sampling uncertainty. This route is useful when a paper reports an adjusted estimate or when an external calculation accounts for the original design. The supplied effect and uncertainty must describe the same estimand, sample and analysis scale.

The main model uses inverse-variance pooling of the supplied rows. Repeated estimates from one study or overlapping participants are not made independent by having different row labels. The optional clustering controls in Bias affect those additional precision analyses, not the main fitted model.

## Required variables and input uncertainty

Choose **Supplied measure** and the **Variance**, **SE** or **CI** input tab above Required variables.

| Receiver or choice | What to supply |
| --- | --- |
| Study Label | Nominal study label or ID |
| Effect Size | Estimate on the declared analysis scale |
| Variance | Positive sampling variance of that estimate |
| SE | Positive sampling standard error, not an SD |
| CI | Lower Limit and Upper Limit on the effect's analysis scale, plus Input CI (%) |

The SE is squared internally. CI input derives an approximate SE from the interval width and a normal critical value. Limits must be ordered and contain the supplied effect. Missing selected inputs or moderators can remove rows; invalid non-missing variances, SEs or CI bounds can stop the analysis. At least two estimable rows with positive variances must remain.

> **Important.** CI input assumes a normal Wald interval on the supplied scale. A profile-likelihood, exact or bootstrap interval is not automatically equivalent. **Input CI (%) describes the original reported interval**; **Model → Confidence level describes output uncertainty**. Changing the latter does not change the original input level.

Required variables can be collapsed independently of Optional variables without clearing the columns. Each uncertainty tab retains its own assignments; ensure the active tab matches what the uncertainty column contains.

## Supplied measure and Back-transform

| Choice | Required effect scale | Supported display |
| --- | --- | --- |
| Generic effect | The common analysis scale you supply | Same scale |
| Log odds ratio | Log OR | Odds ratio with Back-transform |
| Log risk ratio | Log RR | Risk ratio with Back-transform |
| Mean difference | Signed difference in common units | Same scale |
| Standardized mean difference | Signed standardized difference | Same scale |
| Fisher z correlation | Fisher z, not raw correlation | Correlation with Back-transform |
| Logit proportion | Logit, not raw proportion | Proportion with Back-transform |

Selecting a measure declares the supplied scale and controls presentation and measure-specific options. It does **not** convert an unlogged ratio, raw correlation or raw proportion into the required input. Supply effects, SEs and interval limits consistently. Back-transform changes supported output estimates and limits; tests, SEs and precision diagnostics retain the analysis scale.

## Model and optional inputs

REML and z inference are initially selected. Fixed-Effect and supported alternative estimators/inference are separate choices. Assign predictors in Moderators before requesting interactions, quadratic terms, tests or predictions. Year and Subgroup alone do not add covariates to the fitted model.

**Optional sample size** supports the additional analyses that request sample size. If assigned, it must contain non-missing integers of at least two for every included estimate. **MAIVE total N** is a separate explicit input: assigning one does not automatically fill the other. **Bias study ID** identifies studies for the precision-effect dependence setting. Use the same ID for estimates from the same study.

[Model and inference](topics/model.md) · [Moderators](topics/moderators.md) · [Data and scales](topics/data-and-scales.md)

## Bias: precision-effect methods

Open **Bias → Precision-effect methods** for the PET, PEESE and PET–PEESE comparison. Robust SE chooses CR0, CR1 or CR2. Dependence chooses Independent estimates or Cluster by study; clustering requires Bias study ID. Repeated assigned IDs require the clustered setting, with at least three independent studies. These analyses also require at least four included estimates, varying SEs and a main model without moderators.

The comparison reports intercept estimates corresponding to the zero-SE or zero-variance limit of the respective regressions. PET–PEESE selects between them using the implemented PET intercept rule. These are additional sensitivity analyses, not replacements for the main model or evidence that bias has been removed. See the [shared Bias guide](topics/bias.md) for the other Bias groups.

## Bias: MAIVE settings and Results

Assign **MAIVE total N** in Optional variables: the total observations behind each estimate, not the number of clusters or degrees of freedom. N must be a finite integer of at least two for every included estimate and must vary. It is never inferred from SEs. MAIVE also uses Robust SE, Dependence and Bias study ID from the precision-effect settings. Clustered MAIVE additionally requires at least three more estimates than study IDs.

| MAIVE control | Purpose |
| --- | --- |
| Method: PET, PEESE or PET–PEESE | Chooses the precision-effect specification |
| Weights: Equal, Reported IV or Adjusted IV | Chooses the MAIVE weighting scheme |
| First stage: Log or Levels | Chooses the first-stage specification |
| Show plot | Displays the MAIVE instrumented-precision funnel |
| Show table | Adds the comparison and MAIVE diagnostics |
| Study details | Lists N, reported and instrumented SEs and their ratio for included estimates |
| 95% Anderson–Rubin interval | Requests the separate native interval; unavailable with Reported IV weights |

All Wald intervals in the comparison follow **Model → Confidence level**. The main-model row retains its selected inference; additional rows use normal Wald intervals with their robust SEs. The heading identifies the common confidence level.

> **Separate interval.** To read Anderson–Rubin limits, enable **95% Anderson–Rubin interval** and **MAIVE → Show table**, then inspect **MAIVE diagnostics**. Those limits stay at **95% on the analysis scale**, independently of the selected Wald level or Back-transform. The native joint interval is not cluster-robust; treat it as indicative under clustering. Missing limits do not mean zero uncertainty or no bias.

MAIVE diagnostics also report first-stage F, the Hausman statistic and the instrumented bias-test p-value. A weak first stage can make point estimates and Wald intervals unreliable; F above a screening threshold does not establish instrument validity. Additional Bias failures are reported separately and do not convert the main model into a different estimator.

## Other plots and interpretation

Forest, Funnel, influence and sensitivity analyses concern the supplied effects and their assumptions. A supplied-measure label does not validate how the original study handled confounding, clustering or repeated measurements. Risk-of-bias plots require assessed domain ratings; their colours do not change the statistical weights.

[Forest and RoB](topics/forest.md) · [Funnel](topics/funnel.md) · [Diagnostics](topics/diagnostics.md) · [Sensitivity](topics/sensitivity.md) · [Results and exclusions](topics/results.md)

## Try the included example

Open **Example_EffectSizes** from the Data Library. For the saved precision-bias example, use Study Label = `study`, Effect Size = `Bias_effect`, SE = `Bias_SE`, Supplied measure = **Generic effect**, and no moderators. Assign MAIVE total N = `Bias_N`; `Bias_study` provides the example study IDs. The saved data represent independent studies.

Enable the comparison Plot/Table and MAIVE Show table/Show plot. Changing Model → Confidence level should update all comparison Wald intervals; requested Anderson–Rubin limits remain at 95%. The file also provides `Effect`, `Variance`, `SE`, `CI_low` and `CI_high` for separate input-mode exploration. Do not mix uncertainties from different effect columns.

The data are synthetic teaching examples, not evidence of publication bias or a causal effect.

## References

[metafor model reference](https://wviechtb.github.io/metafor/reference/rma.uni.html) · [MAIVE package](https://cran.r-project.org/package=MAIVE) · [Report a problem](https://github.com/MAgojam/MetaSynthesis/issues)

[All models and shared help](index.md)
