# Moderators

## Assign predictors first

Start in Optional variables → Moderators. Only predictors selected there are candidates for the later controls. Continuous covariates need Measure type Continuous; categorical predictors use Nominal or Ordinal. Missing moderator values can reduce the included studies.

## Terms

The standard Moderators assignment supplies main effects. Interactions adds combinations of those predictors through the interaction menu; hierarchical lower-order terms are retained.

Quadratic covariates adds squared terms for selected continuous covariates while retaining their main effects. Interpret curvature together with the linear term and the predictor range.

## Tests

Joint tests by term tests the coefficients belonging to a term together, conditional on the other fitted terms. With interactions, main-effect interpretation depends on reference coding.

Pairwise contrasts compares levels of the categorical Contrast moderator. Adjust p applies across the displayed comparisons; it does not turn the pointwise CIs into simultaneous intervals. Output notes state how other moderators are held.

## Predictions

Prediction moderator and Grouping moderator use assigned predictors and must be distinct. The grid represents the stated moderator combinations and how other predictors are held. These are fitted predictions, not separate subgroup meta-analyses.

Eval. points controls the displayed grid, initially five points for a continuous predictor. The graphic uses a denser internal grid. Plot and Table are independent outputs; grid points are not extra observations.

The table identifies the focal moderator through the superscript on Moderator value and its matching note. Predicted effect names the estimate; a separate note identifies its display scale. Combination appears only when a grouping moderator is selected. With several moderators, both graph and table state which variable varies, which variable defines groups, and which remaining moderators are held fixed. This is a conditional prediction grid, not every possible combination of all moderators. The graph shows confidence intervals; prediction intervals are reported separately in the table. Categorical focal moderators are shown as separate points with confidence bars, without interpolating between nominal levels.

The separate Moderator plot (scatter/bubble) uses the complete fitted design when the plotted covariate participates in quadratic or interaction terms. Other continuous moderators are held at their means and categorical moderators at their most frequent levels, as stated in the output notes. Use Moderator predictions to choose an explicit grouping moderator. A rank-deficient extended design is reported instead of drawing an arbitrary conditional curve.

## Diagnostics

VIF/GVIF describes predictor collinearity. Large values can make conditional coefficients unstable; they do not establish scientific importance. Sparse factor cells, many terms or extrapolation can undermine otherwise computable tests and predictions.

[Model](model.md) · [Results and exclusions](results.md) · [Help index](../index.md)
