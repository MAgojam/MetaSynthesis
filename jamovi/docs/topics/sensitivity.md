# Sensitivity

## Leave-one-out and cumulative analysis

Leave-one-out refits the analysis with one included study omitted. Investigate instability rather than discarding studies to obtain a preferred result.

Cumulative analysis adds studies in the chosen order and refits successive prefixes. Specify the ordering variable and direction. Early steps contain little information and some quantities are not estimable. The p-value sequence is descriptive, not a prespecified sequential stopping rule.

## GOSH Plot

GOSH explores model results across subsets. Heterogeneity selects the displayed statistic, Max subsets limits exploration, and Highlight marks the stated study’s role in the subsets. Apparent clusters are exploratory, not a validated study classification.

## Permutation tests

The supported native test uses the selected number of permutations and Seed. It is distinct from individual coefficient p-values and joint tests by moderator term. Monte Carlo results depend on the permutations; a fixed seed makes the same supported computation reproducible. Unsupported combinations are disabled or explained in Results.

## Henmi–Copas

An additional sensitivity analysis for supported inverse-variance models without moderators. Its estimate and uncertainty are separate from the main model. Agreement among sensitivity results does not establish absence of bias.

The option groups in the two columns open and close independently. Selecting an output requests its own result.

[Bias](bias.md) · [Results](results.md) · [Help index](../index.md)
