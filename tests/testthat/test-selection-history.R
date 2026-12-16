test_that('Switching selection function restores its numerical result without refitting', {
    ns <- asNamespace('MetaSynthesis')
    native <- mz_test_options(modelType='generic')
    results <- mz_test_results(options=native)
    m <- mz_fit_model('generic',extra=list(selModelType='halfnorm',selectionAlternative='greater',
        showSelmodel=TRUE,selectionPlotShow=TRUE,scatterPlotShow=FALSE,
        leave1outTableShow=FALSE,leave1outPlotShow=FALSE,cumulativeTableShow=FALSE,cumulativePlotShow=FALSE))
    run <- function()mz_service('mzSynthesisClassic')(results,m$options,list(key=m$key,context=m$context),mz_model_data())
    expect_length(run(),0L)
    half <- results$classicState$state$entries$selection$value
    expect_null(half$model)
    cache <- results$classicState$state
    # Questo marcatore non può essere prodotto da una nuova stima nativa.
    cache$entries$selection$value$cacheProof <- 'already-computed-half-normal'
    results$classicState$setState(cache)
    m$options$selModelType <- 'logistic';expect_length(run(),0L)
    logistic <- results$classicState$state$entries$selection$value
    expect_false(isTRUE(all.equal(logistic$curve$ys,half$curve$ys)))
    m$options$selModelType <- 'halfnorm';expect_length(run(),0L)
    restored <- results$classicState$state$entries$selection$value
    expect_identical(restored$cacheProof,'already-computed-half-normal')
    restored$cacheProof <- NULL;expect_identical(restored,half)
    expect_true(results$selectionTable$visible)
    expect_true(results$selectionFit$visible)
    expect_true(results$selectionPlot$visible)
    m$options$selModelType <- 'logistic';run()
    expect_identical(results$classicState$state$entries$selection$value,logistic)
    before <- serialize(results$classicState$state,NULL)
    run();expect_identical(serialize(results$classicState$state,NULL),before)
    expect_lte(length(results$classicState$state$selectionHistory),4L)
    # Effetti degli studi modificati richiedono un nuovo modello e scartano la cronologia precedente.
    data <- mz_model_data();data$yi <- data$yi+.15
    m <- mz_fit_model('generic',data,utils::modifyList(m$options,list(selModelType='halfnorm')))
    mz_service('mzSynthesisClassic')(results,m$options,list(key=m$key,context=m$context),data)
    expect_null(results$classicState$state$entries$selection$value$cacheProof)
    expect_length(results$classicState$state$selectionHistory,1L)
})


test_that('Selection report and native fit table expose the same selection-model statistics', {
    m <- mz_fit_model('generic',extra=list(selModelType='halfnorm',selectionAlternative='greater',showSelmodel=TRUE,selectionPlotShow=TRUE,
        scatterPlotShow=FALSE,leave1outTableShow=FALSE,leave1outPlotShow=FALSE,cumulativeTableShow=FALSE,cumulativePlotShow=FALSE))
    results <- mz_test_results(options=m$options)
    mz_service('mzSynthesisClassic')(results,m$options,list(key=m$key,context=m$context),mz_model_data())
    v <- results$classicState$state$entries$selection$value
    native <- metafor::selmodel(m$context$fit,type='halfnorm',alternative='greater')
    expect_equal(v$fit$k,native$k);expect_equal(v$fit$tau2,native$tau2);expect_equal(v$fit$seTau2,native$se.tau2)
    expect_equal(results$selectionFit$state$rows[[1]]$tau2,native$tau2)
    # La cache numerica conserva i termini del motore; la presentazione fornisce etichette leggibili.
    curve <- v$curve;attr(curve,'summary') <- list(type='halfnorm',parameters=results$selectionTable$state$rows,fit=v$fit,level=95)
    p <- mz_service('mzSynthesisStaticPayload')('selection',curve,m$context$fit,m$key,m$options)
    expect_true(p$noTitle);expect_identical(p$xRange,c(0,1));expect_equal(p$yRange[1],0)
    for(i in seq_len(nrow(p$weightValues))) {
        index <- which.min(abs(curve$xs-p$weightValues$p[i]))
        expect_equal(p$weightValues$weight[i],curve$ys[index])
    }
    text <- vapply(p$annotations,`[[`,'','label')
    expect_true('Intercept' %in% text)
    expect_true(paste0('Log likelihood: ',formatC(native$ll,format='f',digits=3)) %in% text)
    expect_true(any(grepl('SE(τ²)',text,fixed=TRUE)))
})


test_that('All six native selection fit contracts include sample size and selection heterogeneity', {
    for(family in names(mz_specs)) {
        results <- mz_test_results(options=mz_test_options(family))
        for(name in c('k','tau2','seTau2','likelihood','AIC','BIC','LRT','df','p'))expect_false(is.null(results$selectionFit$columns[[name]]),info=paste(family,name))
    }
})
