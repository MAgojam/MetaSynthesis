# Diagnostics

## Influence and distribution

Influence diagnostics identify studies whose omission changes fitted quantities or that have unusual residual/leverage patterns. A flagged study warrants checking its data and design; it is not automatically erroneous.

Normal Q–Q compares residual patterns with a reference distribution. Likelihood plots describe likelihood shape. Baujat relates contribution to heterogeneity to influence; Radial gives another view of standardized study information. These views answer different questions.

The native Q–Q reference envelope uses 1,000 simulations with a reproducible seed.
Resizing the figure reuses the same envelope; changing the fitted model or its
confidence level rebuilds it. Baujat coordinates and Likelihood curves are also
reused when only the presentation changes. These displays retain the native
metafor calculations.

## Heterogeneity profile

The profile traces the objective over candidate heterogeneity values. Its evaluation grid is separate from Moderator predictions. A profile is not itself a CI unless native limits are supplied and labelled.

## Additional diagnostics

Residuals versus fitted uses native standardized marginal residuals. An intercept-only model has one fitted mean, so a vertical column of points is expected. This is a model diagnostic, not a publication-bias test.

Observed effects and BLUPs compares observed effects with predictions of study-specific true effects. Observed-effect CIs reflect sampling uncertainty; BLUP prediction intervals describe a different uncertainty. Read their legend and output notes.

## L’Abbé

Available for supported Dichotomous measures. It relates experimental-group risk to control-group risk. Axis scale, legend, grid and interval controls alter the display. Effects and corrections correspond to the fitted analysis; a plotting scale does not refit another statistical model.

[Model](model.md) · [Sensitivity](sensitivity.md) · [Help index](../index.md)
