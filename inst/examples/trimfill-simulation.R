# Synthetic teaching data, not empirical evidence about publication bias.
# Generate 140 studies with true effect 0.20 and between-study SD 0.04.
# Retain studies with SE < 0.14, positive z > 1.64, or a 15% random retention.
# This deliberately selected sample illustrates sensitivity to trim-and-fill assumptions.
# The seed was fixed for teaching; these data are not an evaluation of estimator accuracy.
mzTrimfillTeachingData <- function() {
    hadSeed <- exists('.Random.seed',envir=.GlobalEnv,inherits=FALSE)
    if(hadSeed)seed <- get('.Random.seed',envir=.GlobalEnv)
    kind <- RNGkind()
    on.exit({do.call(RNGkind,as.list(kind));if(hadSeed)assign('.Random.seed',seed,envir=.GlobalEnv) else
        if(exists('.Random.seed',envir=.GlobalEnv,inherits=FALSE))rm('.Random.seed',envir=.GlobalEnv)},add=TRUE)
    RNGkind('Mersenne-Twister','Inversion','Rejection');set.seed(20261205)
    se <- stats::runif(140L,.08,.5)
    yi <- stats::rnorm(140L,.2,sqrt(se^2+.04^2))
    keep <- se<.14 | yi/se>1.64 | stats::runif(140L)<.15
    data.frame(study=sprintf('Simulated study %02d',seq_len(sum(keep))),
        Effect=yi[keep],Variance=se[keep]^2,SE=se[keep])
}
