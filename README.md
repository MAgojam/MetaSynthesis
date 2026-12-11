# <img src="jamovi/analysis-metasynthesis.svg" alt="" width="48" /> MetaSynthesis

**MetaSynthesis 2.0.0 — six independent native meta-analysis models for jamovi.**

MetaSynthesis brings effect estimation, moderator analysis, diagnostic plots,
sensitivity analysis and publication-bias methods into six independent jamovi analyses.
Its statistical engine is the R package **metafor**. Results use jamovi's native
tables, figures, references and persistent notices.

Developed by **Maurizio Agosti**, MetaSynthesis combines native jamovi controls
with the author's Italian design signature: carefully aligned columns, compact
variable selectors, clear grouping and collapsible option sections. CSS and
JavaScript refine the presentation while retaining native controls and bindings.

[![Dichotomous meta-analysis in MetaSynthesis](assets/metasynthesis-dichotomous.png)](assets/metasynthesis-dichotomous.png)

*Dichotomous meta-analysis in MetaSynthesis. Click the screenshot to view it at full resolution.*

## From Metafora to MetaSynthesis

MetaSynthesis derives from [Metafora](https://github.com/MAgojam/Metafora), sharing
its statistical foundations and the experience gained in developing its six
meta-analysis families.

The two projects have distinct roles:

- **MetaSynthesis** develops a unified workflow around native jamovi components,
  with shared statistical services and a consistent interface across the six
  families.
- **Metafora** remains the author's project for experimentation with custom
  interfaces, interactive graphics and new approaches. It will remain available
  and maintained **exclusively on GitHub**.

Both projects retain the author's visual identity. They are separate modules:
MetaSynthesis does not automatically migrate saved Metafora analyses. Existing
datasets can be reused by setting up a new MetaSynthesis analysis.

## Six families of meta-analysis

| Family | Required study data | Available effect measures |
| --- | --- | --- |
| **Dichotomous** | Events and non-events in experimental and control groups | Odds ratio, risk ratio, Peto odds ratio, risk difference and arcsine difference |
| **Mean differences** | Sample size, mean and standard deviation in each group | Raw and standardized mean differences, including unequal-variance variants, and ratio of means |
| **Correlations** | Correlation coefficient and sample size | Raw, bias-corrected and Fisher's z-transformed correlations |
| **Reliability** | Cronbach's alpha, number of items and sample size | Raw alpha, Hakstian–Whalen and Bonett transformations |
| **Proportions** | Event count and total sample size | Raw, log, logit, arcsine, Freeman–Tukey and probit proportions |
| **Effect sizes** | An effect estimate with its variance, standard error or confidence limits | Generic inverse-variance meta-analysis on the supplied effect scale |

A **Study label** is required for every family. For generic effects entered with
confidence limits, the input confidence level is specified separately from the
confidence level requested for the results.

## Models, subgroups and moderators

Choose a fixed/common-effect or random-effects model, with ten estimator choices:
FE, DL, HE, HS, SJ, SJ with an alternative initialization, ML, REML, EB and PM.
Inference options include z, t, Knapp–Hartung and its ad hoc modification.

Optional variables are grouped in a collapsible section:

- **Year** supplies descriptive study information.
- **Subgroup Analysis** provides estimates and heterogeneity summaries by level,
  together with the test of differences between subgroups where estimable.
- **Moderators** accepts continuous covariates and categorical factors in the
  same list for meta-regression.
- **Risk of Bias Domains** accepts user-provided ratings for Dichotomous,
  Mean differences and Effect sizes.

> **A moderator is treated as a covariate only when its Measure type is
> Continuous.** Its Data type may be Integer or Decimal. Nominal and ordinal
> moderators are treated as factors. To change the measurement level, select
> the variable and use **Data → Setup → Measure type** in jamovi.

Each family is a separate native jamovi analysis with its own inputs, settings
and results. Multiple models and repeated instances can coexist in one document.
The native Results-menu Remove deletes only the selected analysis. Applicability checks follow the active model, measure and data; persistent
notices explain requests that cannot be computed.

## Explore the results in six tabs

### Model

Inspect pooled estimates or meta-regression coefficients, confidence intervals,
heterogeneity, model-fit statistics and estimator comparisons. Scatter/bubble
plots support continuous moderators. TOST equivalence analysis provides a plot
and native result tables for models without moderators.

An optional **Estimator comparison** SVG displays native effect estimates and
confidence intervals alongside between-study variance and I² for each estimator.
The selected model is highlighted. With moderators, the comparison shows the
intercept on the analysis scale; FE fixes tau² at zero and uses z inference.
Plot and table can be selected independently, with the plot above the table.
They use the same effect scale selected by Back-transform. The table identifies
the effect measure; SEs and tau² remain on the analysis scale.

**Heterogeneity CI** adds a native Q-profile confidence-interval table for
τ², τ, I² and H², using the selected confidence level. It is available for
estimated random-effects components, including residual heterogeneity with
moderators. Search-range qualifiers and empty confidence sets are retained;
Q-profile intervals need not contain every estimator's point estimate.
This calculation is separate from the likelihood-profile plot in Diagnostics.

### Forest

Produce forest plots and study tables with effect estimates, confidence limits,
weights, subgroup summaries and an overall estimate where appropriate. Options
include study ordering, row shading, prediction intervals, titles and point
styles. Optional risk-of-bias annotations display supplied domain ratings;
they do not automatically assess study quality or change the fitted model.

### Funnel

Examine conventional funnel plots, significance contours and alternative
vertical axes. The **Power** option adds a Sunset funnel plot: a local D3
renderer in a native jamovi SVG result combines conditional study power,
study estimates, the pooled-effect reference and optional significance contours.
Conventional and Sunset plots can be displayed together.

A separate static **Trim-and-fill** plot distinguishes observed and hypothetical
imputed studies, with original and adjusted pooled-effect references. Choose
the L0 or R0 estimator and automatic, left or right imputation. This sensitivity
analysis requires a model without moderators.

### Diagnostics

Inspect influence diagnostics, normal Q–Q, likelihood, Baujat and radial plots.
L'Abbé plots are available for supported dichotomous measures. Axis
transformations and applicable choices follow the selected measure.
An optional **Heterogeneity profile** plots native profile log-likelihood values
for tau² under ML or REML, including models with moderators. Evaluation points
control the computational grid; the plot does not infer a confidence interval.

### Sensitivity

Use leave-one-out, cumulative and GOSH analyses to examine robustness:

- **Leave-one-out** omits one study at a time and reports the resulting estimate,
  uncertainty and heterogeneity. With prediction intervals selected, each study
  has separate CI and PI lines.
- **Cumulative analysis** successively adds studies in their original order,
  by study label, by standard error or by a selected ordering variable.
- **GOSH** explores estimates and heterogeneity across subsets of studies, with
  marginal distributions and an option to highlight a study's inclusion.
  GOSH uses a raster image to keep large subset plots compact; other native
  plots retain vector output.

Study display ordering in a forest or leave-one-out result repositions complete
study rows. With subgroups, studies are ordered within their own subgroup.
**Changing cumulative order changes the sequence of fitted subsets**, so its
intermediate estimates can change.

### Bias

Explore Egger regression, rank correlation, trim-and-fill, fail-safe N,
excess-significance tests, selection models, p-curve and p-uniform where
applicable. These methods have different assumptions and purposes; none alone
establishes the presence or absence of publication bias.

For **Excess significance**, choose the **Model estimate** or **Custom θ** as
the assumed effect for power, on the analysis scale. Custom θ changes the power
and expected number of significant studies, while study significance is tested
against H₀ = 0. The study alternative is separate from the excess-significance
test, which tests whether the observed count is greater than expected. Model
heterogeneity is retained in both modes; with moderators, Model estimate uses
the fitted study effects.

Selection models optionally display their fitted **selection function** against
study p-values, with an explicit one-sided or two-sided alternative. The engine
uses ML; fixed-effect models retain zero heterogeneity. The function is obtained
from metafor and is drawn without a bootstrap confidence band.

These four additional plots use local D3 in native jamovi SVG results. They are
static and off by default, with separate settings for each of the six families.
Applicable calculations run only when requested and are cached across tab changes.
All D3 SVGs, including Sunset, share the SVG container, cached presentation and
local text/line layout helpers; each renderer supplies its own data and geometry.

## Open an analysis

Choose **Analyses → MetaSynthesis** and a model from **Relationships**,
**Comparative**, or **Summary**. Each ribbon subgroup contains two independent analysis entries. Their titles are
Relationships (Correlations), Relationships (Reliability), Comparative (Dichotomous),
Comparative (MeanDifferences), Summary (Proportions), and Summary (Effect sizes).
The Getting Started guide explains the selected model's required variables.
The current manifest does not register Data Library examples. Local example files
are maintained separately by the author while the six-analysis structure is tested.

## Interpreting scales and assumptions

- **Back-transform** changes supported display estimates and interval limits;
  fitting, standard errors and statistical tests remain on the analysis scale.
- Peto odds ratios are computed at study level and pooled by the selected
  inverse-variance model; this is distinct from a dedicated Peto pooling model.
- **TOST bounds use the analysis scale**, including when Back-transform is on.
  Bounds should reflect a justified equivalence question, rather than being
  chosen to obtain a particular result.
- Prediction intervals require an applicable model and sufficient information.
  They are not offered for fixed-effect models or models with moderators in
  this workflow.
- A numeric column is not automatically a continuous moderator: its jamovi
  Measure type determines whether it is a covariate or a factor.
- Bias methods require a meaningful null hypothesis and appropriate study
  selection. For example, zero on a logit-proportion scale represents a
  proportion of 50%, not the absence of an event.

Results carry method and software references. Set **References → Visible** in
jamovi's results settings to display them. Use jamovi's native copy, export and
figure-resizing facilities.

## Requirements and reproducibility

Version **1.0.0** requires **jamovi 28.19.0 or later** according to the module
metadata. Development and testing cover Windows and Ubuntu Linux x64 (WSL2).
A `.jmo` must match its intended platform and jamovi runtime; validation
on one platform does not establish validation on another.

The current engine uses **metafor 5.0-1** from the jamovi package snapshot.
Automated `testthat` tests cover the six families, numerical results,
applicability checks, ordering, caching and result restoration. Desktop visual
checks are performed separately by the maintainer.

Reopening an `.omv` can require analyses to be reconstructed by jamovi. Some
optional procedures, notably **General fail-safe N with Exact selected**, may
take substantially longer than the main model. The Proportions example uses
General without Exact for a faster opening; Exact remains available as a
different computational choice.

Compatible `.jmo` files can be installed through jamovi's module-library
**Sideload** tab. Inclusion in the official jamovi library is a separate review
process; this README does not claim library acceptance.

Heterogeneity and subgroup statistics use native numeric columns: tau² and its
SE are separate, I²/R² are percentages, and Q/F, their p-values and degrees of
freedom remain numeric. Global result formatting controls the displayed precision.
Compatible cached table states can be restored without refitting; this does not
provide automatic migration of the former unified analysis objects.

The complete selected inputs are retained once in the main model state. Derived
result keys use a SHA-256 content fingerprint, including input attributes;
changing only presentation or language leaves the numerical model cache intact.

## Build and test from source

Clone this repository and use the target platform's jamovi development setup.
Install a current **jmvtools** from the jamovi repository, as described in the
[official development guide](https://dev.jamovi.org/tutorial/tuts0101-getting-started),
and check that it locates the intended jamovi installation:

```r
options(timeout = 600)
install.packages("jmvtools", repos = c("https://repo.jamovi.org", "https://cran.r-project.org"))
jmvtools::check()
setwd("/path/to/MetaSynthesis")
jmvtools::install()
```

Version 2.0.0 declares **jamovi 28.21.0 or later** (`minApp: 28.21.0`).
The build requires a compiler supporting native `Svg` results and the R version
declared in `DESCRIPTION`. If multiple jamovi versions are installed, supply
the intended installation path through the `home` argument to `check()` and
`install()`. Build separately for each platform. Keep `.jmo` packages and local
build directories outside version control; no local maintainer script or drive
letter is required by these sources.

With the module and its dependencies installed in the test R library, run:

```r
testthat::test_local("/path/to/MetaSynthesis")
```

The portable JavaScript regression tests require Node.js and no npm packages:

```sh
node --test tests/client/*.cjs
```

Each model has its own native analysis, input contract, results, options and
cache. Several models, or several instances of one model, can coexist in one
file. Native Results-menu removal affects the selected analysis instance.
The three ribbon subgroups arrange the six menu entries in pairs; they are
not analyses. Files saved with the former unified `mzSynthesis` analysis need
their analyses recreated with the new model entries; data can be reused.
Standard diagnostics use exported statistical interfaces.
The SJ2 diagnostic refit adapter uses registered S3 methods and is restricted
to the tested metafor 5.0-1 engine. SJ2 GOSH refits use the public `rma()`
interface; the module does not access the private `.profile.rma.uni` helper. The Image invalidation adapter checks both runtime operations before clearing an image.
Additional local tests exercise the official jamovi client,
saved result restoration and rendering; these complement the portable tests.

Risk-of-bias annotations retain the Metafora vocabulary: `low/l/yes/+/1` means
low risk, `unclear/some concerns/moderate/u/?/2` means unclear, and
`high/h/no/-/3` means high risk. Other values appear as missing/unrecognized.
Recode instrument-specific answers to explicit risk labels before plotting;
the module does not interpret signaling questions or infer risk judgments.

### Translation and themes

JavaScript controls consistently use native `control.translate()` calls, including
all dynamic list entries. The source catalog is `jamovi/i18n/catalog.pot`.
After updating it with the jamovi compiler, run the supplemental extractor:

```sh
node tests/client/catalog-helper.js --update
node --test tests/client/*.cjs
```

This collects native translation calls that the standard JavaScript extractor
would otherwise miss. English is the source language; the catalog prepares the
module for translations and does not claim that additional language catalogs
are bundled. R report messages use complete phrases and reorderable placeholders.
The options panel follows jamovi’s native appearance and supports forced colors;
scientific figures retain their exportable white backgrounds.

## Author, acknowledgements and license

MetaSynthesis is developed and maintained by **Maurizio Agosti**. Contributor
credits are recorded in [DESCRIPTION](DESCRIPTION). The project builds on the
work of the jamovi team, Wolfgang Viechtbauer's **metafor**, and the authors of
the additional statistical packages cited in the results.

MetaSynthesis is released under **GPL version 2 or later**. D3 is distributed
under its own **ISC license**, and R dependencies retain their respective
licenses and authorship. The p-curve Poisson-binomial CDF is an independent
Bernoulli convolution; the module no longer depends on the GPL-2-only poibin
package. Upstream dependencies still include GPL-2 declarations for numDeriv
and cowplot alongside GPL-3 dependencies; their licenses remain unchanged.
The repository distributes module sources and D3; generated `.jmo` packages
remain local. Removing poibin is not a blanket license certification of every
possible binary bundle. See [copyright and third-party notices](inst/NOTICE.txt),
the [GPL license text](inst/licenses/GPL-2.txt), and the
[D3 license](inst/extdata/D3-LICENSE.txt).

Questions, reproducible bug reports and feature requests are welcome through
[GitHub Issues](https://github.com/MAgojam/MetaSynthesis/issues). Include the
jamovi and module versions, the active input family and the steps needed to
reproduce the issue; share only data that you are permitted to disclose.
