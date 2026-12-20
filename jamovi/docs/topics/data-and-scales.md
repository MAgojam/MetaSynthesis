# Data and scales

## Required and optional inputs

Each row represents a study effect for the chosen model. Study Label identifies it in tables and plots. Closing Required variables or Optional variables changes the layout, not the assignments.

- **Year** supplies descriptive study information and can be used explicitly for ordering. Assigning Year does not add a regression term.
- **Subgroup Analysis** defines subgroup summaries. It does not automatically control for that subgroup in the main regression.
- **Moderators** adds continuous covariates or categorical factors to the fitted model.
- **Risk of Bias Domains** supplies recorded ratings. The module does not infer a rating from an effect or p-value.

> **Important.** For a numeric covariate set jamovi Measure type to **Continuous**. Integer and Decimal are data types; an integer-valued variable can still be a continuous covariate. Nominal and Ordinal moderators are factors. Use an ID or nominal label for Study Label.

## Analysis scale and display scale

Log odds ratios, log risk ratios and log ratios of means are fitted on the log scale, with null zero. Back-transform exponentiates estimates and interval limits, with displayed null one. It does not exponentiate SEs or move the tests and heterogeneity to the ratio scale.

Align event definitions, group direction and outcome direction before pooling. Precision is not a correction for inconsistent coding or biased primary studies.

## Inclusion

Required inputs and assigned moderators determine which studies can be analysed. Count-specific exclusion rules can remove additional studies. Check included k and the [excluded-study list](results.md) whenever an assignment or measure changes.

[Dichotomous](../mzdichotomous.md) · [MeanDifferences](../mzmeandifferences.md) · [Correlations](../mzcorrelations.md) · [Reliability](../mzalphas.md) · [Proportions](../mzproportions.md) · [Effect sizes](../mzeffectsizes.md) · [Single Means](../mzsinglemean.md) · [Help index](../index.md)
