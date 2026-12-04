# Adattato da Metafora/tests/testthat/test-effectsize-ci.R.
test_that('generic variance, SE and CI inputs produce the same fit', {
    data <- mz_model_data()
    z <- stats::qnorm(.975)
    data$se <- sqrt(data$vi)
    data$lower <- data$yi-z*data$se
    data$upper <- data$yi+z*data$se
    variance <- mz_fit_model('generic',data)
    se <- mz_fit_model('generic',data,list(meaType='seimt',vi='se'))
    ciOptions <- list(meaType='cimt',ciLower='lower',ciUpper='upper')
    ci <- mz_fit_model('generic',data,ciOptions)
    for (model in list(se,ci)) {
        expect_equal(model$prepared$vi,data$vi,tolerance=1e-12)
        for (field in c('b','se','ci.lb','ci.ub','tau2'))
            expect_equal(model$context$fit[[field]],variance$context$fit[[field]],tolerance=1e-10)
    }
    wider <- mz_fit_model('generic',data,c(ciOptions,list(level=99)))
    expect_equal(wider$prepared$vi,ci$prepared$vi)
    expect_lt(wider$context$fit$ci.lb,ci$context$fit$ci.lb)
    expect_gt(wider$context$fit$ci.ub,ci$context$fit$ci.ub)
    data$lower[2] <- NA_real_
    filtered <- mz_fit_model('generic',data,c(ciOptions,list(moderator='mod')))
    expect_identical(filtered$prepared$rows,setdiff(seq_len(nrow(data)),2L))
    reference <- metafor::rma(yi=data$yi[-2],vi=data$vi[-2],mods=~mod,data=data[-2,],method='REML')
    expect_equal(as.numeric(filtered$context$fit$b),as.numeric(reference$b),tolerance=1e-10)
})

test_that('invalid counts and confidence intervals are rejected before fitting', {
    counts <- mz_model_data();counts$ai[1] <- -.5
    expect_error(mz_fit_model('dichotomous',counts),'Counts must be non-negative integers')
    data <- mz_model_data();data$lower <- data$yi+.1;data$upper <- data$yi+.2
    expect_error(mz_fit_model('generic',data,list(meaType='cimt',ciLower='lower',ciUpper='upper')),
        'Each effect must lie within its input confidence interval')
})
