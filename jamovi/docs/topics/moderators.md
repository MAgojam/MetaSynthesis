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

## Diagnostics

VIF/GVIF describes predictor collinearity. Large values can make conditional coefficients unstable; they do not establish scientific importance. Sparse factor cells, many terms or extrapolation can undermine otherwise computable tests and predictions.

[Model](model.md) · [Results and exclusions](results.md) · [Help index](../index.md)
