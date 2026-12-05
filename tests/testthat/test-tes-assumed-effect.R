test_that('TES model and custom effects match the two native metafor interfaces', {
    for(family in names(mz_specs))for(moderator in list(character(),'mod')) {
        m <- mz_fit_model(family,extra=list(moderator=moderator,
            tesThetaSource='model',tesH0=99,tesAlternative='greater',tesAlpha=.05,tesTest='chi2'))
        actual <- suppressWarnings(mz_service('mzSynthesisTes')(m$context,m$options))
        expected <- suppressWarnings(metafor::tes(m$context$fit,H0=0,alternative='greater',alpha=.05,
            test='chi2',tes.alternative='greater',progbar=FALSE))
        for(name in c('O','E','OEratio','X2','pval','theta','power'))
            expect_equal(actual[[name]],expected[[name]],info=paste(family,name))
        for(theta in c(0,.35)) {
            o <- utils::modifyList(m$options,list(tesThetaSource='custom',tesH0=theta))
            actual <- suppressWarnings(mz_service('mzSynthesisTes')(m$context,o))
            expected <- suppressWarnings(metafor::tes(x=m$context$yi,vi=m$context$vi,H0=0,theta=theta,
                tau2=m$context$fit$tau2,alternative='greater',alpha=.05,test='chi2',
                tes.alternative='greater',progbar=FALSE))
            for(name in c('O','E','OEratio','X2','pval','theta','power'))
                expect_equal(actual[[name]],expected[[name]],info=paste(family,theta,name))
            expect_equal(actual$theta,theta)
        }
    }
})

test_that('Changing custom theta changes power and cached TES but never the fitted model', {
    ns <- asNamespace('MetaSynthesis')
    native <- get('mzSynthesisOptions',ns)$new(modelType='generic')
    results <- get('mzSynthesisResults',ns)$new(options=native)
    m <- mz_fit_model('generic',extra=list(showTes=TRUE,tesThetaSource='custom',tesH0=.15,
        tesAlternative='greater',tesAlpha=.05,tesTest='chi2',scatterPlotShow=FALSE,
        leave1outTableShow=FALSE,leave1outPlotShow=FALSE,cumulativeTableShow=FALSE,cumulativePlotShow=FALSE))
    fitBefore <- serialize(m$context$fit,NULL)
    run <- function()mz_service('mzSynthesisClassic')(results,m$options,list(key=m$key,context=m$context),mz_model_data())
    run();before <- results$classicState$state$entries$tes$value
    m$options$tesH0 <- .45;run();after <- results$classicState$state$entries$tes$value
    expect_equal(after$theta,.45)
    expect_equal(before$O,after$O)
    expect_false(isTRUE(all.equal(before$E,after$E)))
    expect_false(isTRUE(all.equal(before$power,after$power)))
    expect_identical(serialize(m$context$fit,NULL),fitBefore)
    m$options$tesThetaSource <- 'model';run()
    model <- results$classicState$state$entries$tes
    expect_equal(model$value$theta,as.numeric(m$context$fit$b))
    expect_false('tesH0' %in% names(model$options))
    m$options$tesH0 <- 100;run()
    expect_identical(results$classicState$state$entries$tes,model)
    # A legacy entry must not preserve the old, ignored theta configuration.
    cache <- results$classicState$state;cache$tesVersion <- NULL
    cache$entries$tes$value$theta <- -999;results$classicState$setState(cache)
    run()
    expect_equal(results$classicState$state$entries$tes$value$theta,as.numeric(m$context$fit$b))
})

test_that('Trim-and-fill legend shows numerical effects on the displayed scale', {
    m <- mz_fit_model('dichotomous',extra=list(backTransform=TRUE,trimfillSide='left',trimfillMethod='L0'))
    v <- mz_service('mzSynthesisTrimfill')(m$context$fit,m$key,m$options)
    p <- mz_service('mzSynthesisStaticPayload')('trimfill',v,m$context$fit,m$key,m$options)
    expect_match(p$refs[[1]]$label,formatC(exp(as.numeric(m$context$fit$b)),format='f',digits=3),fixed=TRUE)
    expect_match(p$refs[[2]]$label,formatC(exp(as.numeric(v$b)),format='f',digits=3),fixed=TRUE)
    expect_equal(p$refs[[1]]$x,as.numeric(m$context$fit$b))
    expect_equal(p$refs[[2]]$x,as.numeric(v$b))
})
