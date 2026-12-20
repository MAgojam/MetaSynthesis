# Mean and SD from reported summaries

## Source inputs

In MeanDifferences, choose the source separately for Group 1 and Group 2. In Single Means there is one group. N is required for every source.

| Source | Required statistics |
| --- | --- |
| Reported mean and SD | Mean and SD in Required variables |
| Median and quartiles | Median, Q1 and Q3 |
| Median and range | Median, Minimum and Maximum |
| Five-number summary | Minimum, Q1, Median, Q3 and Maximum |

Assign summaries in the conversion section. Their order must be coherent: Minimum ≤ Q1 ≤ Median ≤ Q3 ≤ Maximum for the values supplied. Direct mean/SD receivers are inactive for a group being converted; N remains required.

## Assumptions and output

> **Important.** MetaSynthesis uses native `metafor::conv.fivenum`, its default method and the normal-distribution setting. Check skewness before conversion is initially enabled; an applicable significant skewness check can leave a mean/SD unestimated. Turning it off is not evidence that conversion is suitable.

The conversion table lists study, group, source, N, estimated mean/SD and estimation status. Inspect it and the excluded-study list. Extra uncertainty from conversion is not propagated as an additional component in the later fitted model. Where appropriate, compare with analyses restricted to directly reported statistics.

[Native conversion documentation](https://wviechtb.github.io/metafor/reference/conv.fivenum.html) · [MeanDifferences](../mzmeandifferences.md) · [Single Means](../mzsinglemean.md) · [Help index](../index.md)
