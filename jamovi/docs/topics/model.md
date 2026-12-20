# Model

## Estimation and inference

Under inverse-variance pooling, Estimator chooses Fixed-Effect or an estimator of between-study variance for a random-effects model. REML is initially selected. Fixed-Effect sets that variance to zero; its substantive assumptions differ from those of a random-effects model.

For an intercept-only inverse-variance model, the usual study weights are:

$$w_i = \frac{1}{v_i + \tau^2}$$

Here $v_i$ is the study sampling variance and $\tau^2$ is the between-study variance. These weights are not methodological-quality scores.

Inference controls coefficient tests and CIs. The z test uses normal critical values. The t test uses residual degrees of freedom. Knapp and Hartung adjusts coefficient uncertainty; the ad hoc modification supplies its additional safeguard. Read the actual test and df reported with the model. Fixed-Effect retains the selected supported inference.

In Dichotomous, Mantel–Haenszel, Peto and GLMM use their own supported settings and result capabilities. Proportions also offers its supported binomial logit GLMM route. These count-based models do not become inverse-variance meta-regression by changing an estimator label. Read the pooling-specific section of the selected model guide.

## Confidence and prediction intervals

Confidence level applies to model uncertainty and the outputs tied to that setting. A coefficient CI describes uncertainty about the fitted effect. A prediction interval concerns another study’s true effect under the fitted model, rather than the range in which another observed estimate must fall. Outputs with a separate native interval definition identify it explicitly.

## Heterogeneity and fit

Tau and tau-squared describe between-study variability on the analysis scale. I-squared is a relative heterogeneity statistic, not an absolute effect-size measure. A non-significant Q is not proof of homogeneity. Heterogeneity CI requests uncertainty limits for the supported heterogeneity quantities.

Model fit adds native fit statistics. Estimator comparison shows how supported estimators affect the result on the same eligible data. It is a sensitivity comparison, not an automatic model-selection rule.

## Other Model groups

See [Moderators](moderators.md) for terms, tests, VIF/GVIF and predictions. Scatter / bubble plot relates effects to a selected covariate and does not establish a causal moderator effect.

Equivalence test (TOST) uses bounds on the analysis scale and its own alpha and normal-approximation inference. Read it separately from the main coefficient test. Equivalence is stronger than failure to reject a zero effect.

[metafor model reference](https://wviechtb.github.io/metafor/reference/rma.uni.html) · [Help index](../index.md)
