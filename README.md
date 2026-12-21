# <img src="jamovi/analysis-metasynthesis.svg" alt="" width="48" /> MetaSynthesis

**Version 2.1.0 — seven independent native meta-analysis models for jamovi.**

**Review status:** awaiting assessment by the jamovi Core Team and an audit by
their AI agent Claudia for acceptance into the official jamovi module library.
Acceptance and inclusion are pending. New feature development is paused until their feedback
is received; maintenance corrections follow reviewed audit findings. The author has additionally
authorized an Effect sizes Bias extension with precision-effect methods and MAIVE;
this does not add another backend. The pre-audit
baseline is commit `f374e8d`.

MetaSynthesis brings effect estimation, meta-regression, diagnostic plots,
sensitivity analysis and publication-bias methods to jamovi. Its statistical
engine is **metafor**. Native jamovi controls, tables, figures, references and
persistent notices provide a consistent workflow across the seven models.

Developed by **Maurizio Agosti**, the module combines these native components
with the author's Italian design signature: carefully aligned columns, compact
variable selectors and clearly grouped options, refined through CSS and JavaScript.

[![Dichotomous meta-analysis in MetaSynthesis](assets/metasynthesis-dichotomous.png)](assets/metasynthesis-dichotomous.png)

*Dichotomous meta-analysis in MetaSynthesis. Click the screenshot to view it at full resolution.*

## Ribbon menu

Open **Analyses → MetaSynthesis**. The ribbon popup arranges the seven model
entries in three groups:

| Group | Model entries |
| --- | --- |
| **Relationships** | Correlation Models; Reliability Generalization |
| **Comparative** | Dichotomous Models; Mean Difference Models |
| **Summary** | Proportion Models; Generic Effect Sizes; Single Means |

Each entry opens an independent analysis with its own inputs, settings and
results. Several models, and several instances of the same model, can coexist
in one `.omv` file. **Remove** in the Results menu deletes the selected analysis.

## Supported data and effect measures

| Family | Required study data | Available effect measures |
| --- | --- | --- |
| **Dichotomous** | Events and non-events in experimental and control groups | Odds ratio, risk ratio, Peto odds ratio, risk difference and arcsine difference |
| **Mean differences** | Sample size, mean and standard deviation in each group | Raw and standardized mean differences, including unequal-variance variants, and ratio of means |
| **Single means** | Mean, standard deviation and sample size in one group | Raw mean and log-transformed mean |
| **Correlations** | Correlation coefficient and sample size | Raw, bias-corrected and Fisher's z-transformed correlations |
| **Reliability** | Cronbach's alpha, number of items and sample size | Raw alpha, Hakstian–Whalen and Bonett transformations |
| **Proportions** | Event count and total sample size | Raw, log, logit, arcsine, Freeman–Tukey and probit proportions |
| **Effect sizes** | An effect estimate with its variance, standard error or confidence limits | Generic inverse-variance meta-analysis; identify supplied log OR, log RR, MD, SMD, Fisher z or logit proportion, or retain an unspecified scale |

A **Study label** is required for every model; nominal, ordinal and ID columns are supported. Generic effects can be entered
with sampling variances, standard errors or confidence limits. The input CI
level is specified independently of the confidence level requested for results.

**Single Means** opens a separate native analysis, with its own inputs,
settings and Results. It does not import assignments or settings from Mean
Differences. Both analyses can coexist and can be removed independently.
For log means, positive study means are required. Back-transform exponentiates
the fitted log mean and its interval limits; SEs, tests and heterogeneity remain
on the log scale. A zero null on that scale corresponds to a mean of one.

## Analysis options

Each analysis places its required variable assignments in a **Required variables**
collapsible group, expanded initially and independent of **Optional variables**.
Measure, pooling where applicable, and Back-transform remain visible above it.
Effect sizes also keeps its Variance/SE/CI input selector visible.

Each analysis has six option tabs:

| Tab | Main features |
| --- | --- |
| **Model** | Estimator and inference, confidence level, model fit, excluded-study list, heterogeneity confidence intervals, estimator comparison, VIF/GVIF, joint moderator-term tests, pairwise contrasts, interactions/quadratic terms, moderator predictions, scatter/bubble plots and TOST equivalence analysis |
| **Forest** | Study estimates and confidence intervals, weights, prediction intervals, subgroup summaries, study ordering and optional risk-of-bias annotations and standalone summary/traffic-light plots |
| **Funnel** | Conventional funnel plots, significance contours, Sunset power plots and trim-and-fill plots |
| **Diagnostics** | Influence diagnostics, normal Q–Q, likelihood, Baujat, radial, heterogeneity-profile, residual-versus-fitted and observed-effect/BLUP plots; L'Abbé for supported dichotomous measures |
| **Sensitivity** | Leave-one-out, cumulative analysis, GOSH subset exploration and reproducible native permutation tests/distributions and Henmi–Copas sensitivity |
| **Bias** | Egger regression, rank correlation, fail-safe N, excess significance, selection models with parameter likelihood profiles, measure-specific asymmetry regressions, p-curve and p-uniform where applicable; Effect sizes additionally offers PET/PEESE estimates and MAIVE |

Open jamovi's **Help** panel for the bundled user guides and shared
**parameter and option guides**. All seven models have detailed guides covering
their purpose, required inputs, effect scales, applicable options, interpretation,
limitations and Data Library examples. Ten shared pages explain the common controls
without duplicating those explanations in every model guide.
The panel follows the selected analysis when its Follow control is enabled.
Getting Started in Results retains the required-input and optional-variable guidance, with the native Help icon pointing to further explanation.

Dropdowns retain native keyboard and menu behavior, with widths measured from
their longest translated option and space reserved for the arrow. The Funnel
tab places Power below Show plot and Inverse vertical axis below Vertical axis.
Cumulative direction uses **None** for the original study order; permutation
tests display the full seed.

**Text report** is available at the right of the six option tabs, subject to
its model/inference requirements. In **Model**, enable **Excluded studies**
below Model fit to list the input row, study label and reason for each study
omitted from that fitted model. The list distinguishes missing inputs or
moderators, failed summary conversions, non-estimable effects/variances and
applicable double-zero/all-event policies. It appears before the model results;
no exclusions produces an informational message. Dataset filters are separate
from model exclusions. Invalid inputs that prevent estimation remain errors.

Choose fixed/common-effect or random-effects estimation with **FE, DL, HE, HS,
SJ, SJ with Hedges initialization, ML, REML, EB or PM**. Inference options
include **z, t, Knapp–Hartung and its ad hoc modification**. With inverse-variance
pooling, inference remains selectable for fixed-effect models. Dedicated
Mantel–Haenszel, Peto and GLMM pooling use their engine-specific z inference.

Optional **Year**, **Subgroup Analysis** and **Moderators** variables supply
study information, subgroup estimates and meta-regression. A moderator is a
continuous covariate only when its jamovi **Measure type is Continuous**; its
Data type may be Integer or Decimal. Nominal and ordinal moderators are factors.
Change the measurement level through **Data → Setup → Measure type**.

The estimator-comparison plot displays estimates and their native confidence
intervals alongside τ² and I², highlighting the selected estimator. Its table
uses the same effect scale. With moderators, the comparison shows the intercept
on the analysis scale. The FE row in this comparison fixes τ² at zero and uses
z inference; this does not change the inference chosen for the main model.

**Heterogeneity CI** reports native confidence intervals for τ², τ, I² and H².
The **Heterogeneity profile** is a separate ML/REML likelihood plot, whose grid
does not itself define a confidence interval. Leave-one-out and cumulative plots
provide separate CI and PI lines when prediction intervals are requested.

Sunset, trim-and-fill, selection-function, heterogeneity-profile and
estimator-comparison plots, together with the additional roadmap plots, use local
**D3** in native jamovi SVG results.
They are static. Numerical calculations remain in R; applicable choices follow
the selected model, effect measure and data.

Mean Differences and Single Means can explicitly estimate means and SDs from
reported medians with quartiles, ranges or all five summary values. Select the
source for each group under **Mean and SD from reported summaries**, above the
option tabs. The conversion table identifies estimated values; the native
Luo/Wan/Shi conversion assumes a normal distribution and can check skewness.
Conversion uncertainty is not propagated into the sampling variance.

**Moderator terms** retains the assigned main effects and adds the selected
interactions and squared continuous covariates. Lower-order interactions are
retained for hierarchy. **Moderator tests** reports conditional Wald tests by
term and pairwise contrasts for a selected categorical moderator. Contrasts
remain on the analysis scale; other moderators are held at stated reference
values. P-value adjustment applies to the displayed contrasts; their CIs are
pointwise.

**Moderator predictions** uses **Eval. points** (default 5) for the numerical
table. Continuous prediction curves use a separate internal grid of 101 points
per group. The assigned-moderator lists for predictions and tests show six rows
with scrolling; the two groups expand independently.

**Henmi–Copas** is a separate sensitivity table for inverse-variance models
without moderators. Its weighting and uncertainty method do not replace the
selected model. **Dichotomous → Pooling → GLMM** fits log odds ratios with ML/z
inference, with unconditional or conditional likelihood choices. UM.RS uses
one quadrature point (Laplace) with the included lme4 engine. Continuity additions
are for descriptive study effects and do not alter the count likelihood.

## Interpretation and assumptions

- **Back-transform** changes supported display estimates and interval limits.
  Fitting, SEs and statistical tests remain on the analysis scale; meta-regression
  coefficients are also reported on that scale.
- Study ordering in forest and leave-one-out plots changes display order.
  **Cumulative ordering changes the sequence of fitted subsets**, so intermediate
  estimates can change.
- Subgroup summaries use separate heterogeneity estimates. The between-groups
  test assumes common heterogeneity; subgroup estimates are unadjusted for moderators.
- **TOST bounds use the analysis scale.** TOST uses normal-distribution inference
  with the fitted model SE, independently of the inference selected for the model.
- The **Peto** measure supplies study-level log odds ratios pooled by the selected
  inverse-variance model when **Inverse variance** pooling is selected. Choose
  **Peto** pooling for the dedicated native count estimator.
- Prediction intervals and optional diagnostics follow their model requirements.
  Bias methods address different assumptions; no single result establishes the
  presence or absence of publication bias. Zero on a logit-proportion scale
  represents a proportion of 50%.

VIF/GVIF diagnostics group coefficients by moderator term and report SIF/GSIF.
Moderator prediction grids use native `predict` intervals, with the values of
other moderators stated explicitly. Prediction and grouping variables are selected
from the moderators already assigned to the model and must differ. Continuous
grouping uses the mean and mean +/- SD, restricted to the observed range.
The quadratic and contrast selectors likewise offer only assigned moderators:
continuous covariates for squared terms, categorical factors for contrasts. BLUP prediction intervals describe the
study-specific true effects, separately from observed-effect Wald CIs.
Permutation results report their seed and actual number of evaluated permutations;
exchangeability must be justified by the study design. Selection profiles report
failed evaluations and do not infer confidence intervals from the plotting grid.
Regression asymmetry choices state the native model and predictor; inverse-N and
inverse-square-root-N regressions are labelled by that specification.

Risk-of-bias annotations and standalone plots display ratings supplied by the user for Dichotomous,
Mean differences, Single means and Effect sizes; they do not assess study quality automatically.
The standalone summary uses a compact layout and displays percentages to at
most one decimal place; bar proportions retain the full calculated values.
The accepted vocabulary is `low/l/yes/+/1`, `unclear/some concerns/moderate/u/?/2`,
and `high/h/no/-/3`. Other values appear as missing/unrecognized. Recode
instrument-specific judgments to explicit risk labels before plotting.

Columns with no available values in any row are omitted from native tables and
return when values become available, including inference-specific degrees of freedom.
Moderator prediction grids require a full-rank design. Converted means and SDs are
identified as estimated inputs; a failure in an optional SVG report leaves the
fitted model and its other results available.

Method and software citations accompany the results. Set **References → Visible**
in jamovi to display them. Use jamovi's native copy, export and figure-resizing
facilities.

## Precision-effect methods and MAIVE in Effect sizes

The **Bias** tab in **Effect sizes** adds two independent collapsible groups:
**Precision-effect methods** reports PET, PEESE and conditional PET–PEESE;
**MAIVE** instruments reported precision using total sample size. These are
additional marginal analyses without moderators. The selected main model,
its settings and its existing Results remain separate.

Assign the effect and variance/SE/CI as usual. **Optional variables → MAIVE total N**
is required for MAIVE; it is the total observation count behind each estimate,
not effective N, cluster count or degrees of freedom. It is never inferred from
SE. **Bias study ID** identifies studies with multiple estimates; select
**Cluster by study** for those data. Bias clustering applies only to the
additional methods, not to the main model. Ordinary PET/PEESE does not require N.

Additional methods use CR0, CR1 or CR2 covariance, with CR2 selected initially.
All displayed Wald intervals follow the **confidence level selected in Model**.
The comparison identifies it in **Estimate [XX% CI]** in the plot and
**XX% CI** above the table limits.
Additional methods use normal critical values; the main model keeps its selected
inference. The PET–PEESE method-selection threshold remains at 5%. MAIVE offers PET, PEESE or PET–PEESE,
equal/reported-IV/adjusted-IV weights and log/levels first stages. Log and equal
weights are selected initially. Optional 95% Anderson–Rubin limits are reported
separately on the analysis scale and are unavailable with reported-IV weights.
They remain at 95% independently of the UI level because MAIVE 0.3.0 exposes
no confidence-level argument for Anderson–Rubin limits.
The package's joint AR interval is **not cluster-robust**; under clustering it
is explicitly described as indicative. Weak instruments produce a warning.

Native comparison/diagnostic tables, optional study details and two shared-renderer
SVG plots show estimates, intervals, first-stage F, the Hausman statistic and
reported versus instrumented SEs. Invalid optional inputs leave the main Results
available. MAIVE addresses spurious precision under instrument assumptions; it
does not establish causality or remove all bias in observational studies.

This integration uses the released **MAIVE 0.3.0** public API and **clubSandwich**.
Wild bootstrap, EK, WAIVE and study fixed-effects specifications are not exposed
in this extension. Methods: [Irsova et al. (2025)](https://doi.org/10.1038/s41467-025-63261-0);
[MAIVE manual](https://cran.r-project.org/web/packages/MAIVE/refman/MAIVE.html).

## Requirements and installation

**MetaSynthesis 2.1.0 requires jamovi 29.0.0 or later.** The current statistical
engine is **metafor 5.2-1** from the jamovi package snapshot. This revision has
been tested against the official Windows jamovi 29.0.0.0 runtime with R 4.6.2. Build and
validate separately for each target platform.

Install a compatible `.jmo` using the module library's **Sideload** tab. This
repository distributes source code; compiled `.jmo` packages remain local.
The Data Library includes seven synthetic teaching datasets, each with a saved
native analysis and selected tables and plots:

| Example | Saved analysis |
| --- | --- |
| `Example_Dichotomous` | Odds ratios, subgroup forest, risk-of-bias summary and L'Abbé plot |
| `Example_MeanDifference` | Standardized mean differences, age/setting meta-regression, moderator predictions, VIF and residual diagnostics |
| `Example_Correlation` | Back-transformed correlations, sunset funnel and cumulative analysis by year |
| `Example_Alpha` | Bonett-transformed reliability, heterogeneity intervals, estimator comparison and profile |
| `Example_Proportion` | Back-transformed logit proportions, heterogeneity intervals and leave-one-out analysis |
| `Example_EffectSizes` | Effect sizes with forest/funnel, PET–PEESE comparison and MAIVE diagnostics; explicit synthetic effect, SE and total N |
| `Example_SingleMean` | Single-group means, forest, heterogeneity intervals, estimator comparison and leave-one-out analysis |

Each example contains 24 synthetic studies. Risk-of-bias ratings are illustrative;
these datasets are for learning the analyses and do not provide clinical evidence.

Version 2.0.0 introduces six independent analyses. Files containing the former
unified `mzSynthesis` analysis require their analyses to be recreated with the
new model entries; their datasets can be reused.

## Build and test from source

Clone the repository and follow the [jamovi development setup](https://dev.jamovi.org/tutorial/tuts0101-getting-started):

Use **R 4.6.2**, **jmvtools 29.0 or later** and **Node.js 24 LTS** for this
revision. The compiler shipped with jmvtools 29 produces the ESM UI required by
jamovi 29. Its frozen package snapshot is **15 December 2026** and includes
metafor 5.2-1 and MAIVE 0.3.0 through ordinary package dependencies. No GitHub
fork, `Remotes` override or separate MAIVE preparation script is required.
Use a fresh R 4.6.2 build cache; do not copy packages from the R 4.6.0 cache.
MAIVE's MIT notice and dependency license information accompany the sources;
the combined distribution remains subject to its GPL-3 obligations.

The local Windows `compile.r` starts the installed official jamovi Rscript,
selects jmvtools 29's compiler and puts the selected modern Node first on PATH
for its child processes. Its `metasynthesis.action` options `check` and `prepare`
verify configuration or regenerate headers without building a JMO. Keep the
compiler and Node paths appropriate to your workstation. The older portable
runtime is not a substitute for jamovi 29.


```r
# Eseguire nel runtime R 4.6.2 distribuito con jamovi 29.
stopifnot(getRversion() >= "4.6.2", packageVersion("jmvtools") >= "29.0")
setwd("/path/to/MetaSynthesis")
compiler <- system.file("node_modules", "jamovi-compiler", "index.js",
                        package = "jmvtools", mustWork = TRUE)
node <- Sys.which("node")  # Node.js 24 LTS deve precedere gli altri Node nel PATH dei sottoprocessi.
stopifnot(nzchar(node))
system2(node, "--version")
status <- system2(node, c(shQuote(compiler), "--install", shQuote(getwd()),
                         "--home", shQuote("/path/to/jamovi"),
                         "--rhome", shQuote(R.home("bin"))))
stopifnot(status == 0L)
```

The `node` R package used by the convenience wrappers can still contain an older
Node executable. The explicit compiler invocation above selects the modern Node
on PATH. Use a compiler supporting native `Svg` results and the R version declared
in `DESCRIPTION`. Set `--home` to the intended installed jamovi when several
versions coexist.

With the module dependencies available in the test R library, run:

```r
testthat::test_local("/path/to/MetaSynthesis")
```

Portable JavaScript regression tests require Node.js and no npm packages:

```sh
node --test tests/client/*.cjs
```

The tests cover numerical agreement with metafor, all supported measures and
inference choices, native backend callbacks, independent instances, cache
invalidation and state restoration. Maintainer desktop visual tests are separate.

## Client compatibility and maintenance

The supported client baseline is jamovi **29.0.0**. Option controls, data
bindings and results remain native. The scoped layout uses client DOM structures
such as `layout-cell`, `jmv-bordergrid`, native transfer menus and variable-type
metadata. These are compatibility dependencies, not public stable APIs. Relevant
adapters are `main.js` (layout and menu hints), `sizing.js` (measured widths and
alignment), `supplier.js` (assigned-moderator sources), `extended.js` (client
applicability) and `lifecycle.js` (resource disposal). Changes to the jamovi client
require repeat testing across all seven analyses and the approved panel widths.

R engine validation is authoritative; YAML bindings and JavaScript constrain the
available UI choices and must agree with it. Shared-contract and pooling tests
check that boundary. Hidden cross-family options are retained for existing saved
analyses and shared services. Cache migrations preserve saved results instead of
unconditionally discarding every fit. Development comments are Italian; displayed
messages remain English and translatable. Consistent `Show plot`/`Show table`
labels and compact statistical abbreviations are intentional UI choices.

The SJ2 diagnostic refit adapter is validated against metafor **5.2-1**; its guard
must be revalidated when the engine changes. Package citations identify the
software without assuming a fixed installed version. Shared D3 renderers are
JavaScript assets; saved SVG content contains data and a small renderer call.
Likelihood caches the native curves without reducing their resolution. Output
remains vector up to 150,000 finite curve points and uses raster above that
budget. Influence diagnostics
use raster output from 1,000 studies after measured large-vector tests; smaller
analyses retain vector output. Q–Q, scatter/bubble, Baujat and radial plots retain
vector output; GOSH always uses raster. The format does not change the fitted
model or statistical calculations.

Q–Q simulation, likelihood curves and Baujat coordinates are cached separately
from drawing: resizing an existing plot reuses its native calculations. Q–Q
envelopes use 1,000 native simulations with a reproducible seed isolated from
the caller's random stream. Saved analyses retain these drawing caches. Large
residual and BLUP plots also reuse their SVG payloads on unrelated changes.
Performance checks distinguish initial calculation, cached updates, rendering,
resource size and reopening; faster rendering can produce a larger vector file.

## From Metafora to MetaSynthesis

MetaSynthesis derives from [Metafora](https://github.com/MAgojam/Metafora), sharing
its statistical foundations and the experience gained in developing six
meta-analysis families. MetaSynthesis provides a consistent workflow using
native jamovi components. Metafora remains the author's experimental project
for custom interfaces, interactive graphics and new approaches, maintained
exclusively on GitHub.

## Author and license

MetaSynthesis is developed and maintained by **Maurizio Agosti**. Contributor
credits are recorded in [DESCRIPTION](DESCRIPTION). The module builds on the
work of the jamovi team, Wolfgang Viechtbauer's **metafor**, and the authors of
the statistical packages cited in the results.

MetaSynthesis is released under **GPL version 2 or later**. D3 uses the **ISC
license**; R dependencies retain their own licenses and authorship. See the
[copyright and third-party notices](inst/NOTICE.txt), the
[GPL license text](inst/licenses/GPL-2.txt), and the [D3 license](inst/extdata/D3-LICENSE.txt).

Questions and reproducible bug reports are welcome through
[GitHub Issues](https://github.com/MAgojam/MetaSynthesis/issues). Include the
jamovi and module versions, model and reproduction steps; share only data
that you are permitted to disclose.
