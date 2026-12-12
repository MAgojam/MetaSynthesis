test_that('Heterogeneity intervals match native metafor across families, estimators and confidence levels', {
    for(family in names(mz_specs))for(method in c('DL','HE','HS','SJ','SJ2','ML','REML','EB','PM'))
    for(moderated in c(FALSE,TRUE))for(level in c(90,95)) {
        extra <- list(method=method,level=level,backTransform=TRUE)
        if(moderated)extra$moderator <- 'mod'
        m <- mz_fit_model(family,extra=extra)
        before <- serialize(m$context$fit,NULL)
        actual <- mz_service('mzSynthesisHeterogeneityCI')(m$context$fit,m$options)
        expected <- stats::confint(m$context$fit,level=level,fixed=FALSE,random=TRUE)
        expect_equal(actual$random,expected$random)
        expect_identical(actual$empty,isTRUE(expected$ci.null))
        expect_identical(actual$lowerSign,expected$lb.sign)
        expect_identical(actual$upperSign,expected$ub.sign)
        expect_identical(actual$method,'QP')
        expect_identical(serialize(m$context$fit,NULL),before)
    }
    m <- mz_fit_model('generic',extra=list(method='FE'))
    expect_error(mz_service('mzSynthesisHeterogeneityCI')(m$context$fit,m$options),'estimated random-effects')
})

test_that('Heterogeneity CI table uses native values, tracks level and reuses the numerical cache', {
    ns <- asNamespace('MetaSynthesis')
    for(family in names(mz_specs)) {
        m <- mz_fit_model(family,extra=list(heterogeneityCiShow=TRUE,level=90,
            scatterPlotShow=FALSE,leave1outPlotShow=FALSE,leave1outTableShow=FALSE,
            cumulativePlotShow=FALSE,cumulativeTableShow=FALSE))
        options <- mz_test_options(modelType=family)
        results <- mz_test_results(options=options)
        modelBefore <- list(visible=results$model$visible,state=results$model$state,rowCount=results$model$rowCount)
        state <- list(key=m$key,context=m$context)
        run <- function()mz_service('mzSynthesisClassic')(results,m$options,state,mz_model_data())
        expect_length(run(),0L)
        expect_true(results$heterogeneityCI$visible)
        expected <- confint(m$context$fit,level=90)$random
        rows <- results$heterogeneityCI$state$rows
        expect_equal(vapply(rows,`[[`,0,'estimate'),unname(expected[,'estimate']))
        expect_identical(results$heterogeneityCI$columns$lower$superTitle,'90% CI')
        expect_equal(rows[[3]]$estimate,m$context$fit$I2)
        cache <- results$classicState$state;cache$entries$heterogeneityCI$value$cacheProof <- 'reuse'
        results$classicState$setState(cache)
        m$options$heterogeneityCiShow <- FALSE;run();expect_false(results$heterogeneityCI$visible)
        m$options$heterogeneityCiShow <- TRUE;m$options$backTransform <- TRUE;run()
        expect_identical(results$classicState$state$entries$heterogeneityCI$value$cacheProof,'reuse')
        expect_equal(results$heterogeneityCI$state$rows,rows)
        expect_identical(list(visible=results$model$visible,state=results$model$state,rowCount=results$model$rowCount),modelBefore)
    }
})

test_that('Search-bound qualifiers, missing bounds and empty confidence sets survive native table restoration', {
    ns <- asNamespace('MetaSynthesis')
    m <- mz_fit_model('generic')
    native <- mz_test_options(modelType='generic')
    results <- mz_test_results(options=native)
    value <- mz_service('mzSynthesisHeterogeneityCI')(m$context$fit,m$options)
    value$upperSign <- '>'
    present <- function()mz_service('mzSynthesisHeterogeneityCIPresent')(results,value,m$options)
    present()
    expect_length(results$heterogeneityCI$state$footnotes,4L)
    expect_true(all(vapply(results$heterogeneityCI$state$footnotes,function(x)grepl('>',x$note,fixed=TRUE),logical(1))))
    cellNotes <- function()lapply(seq_len(4L),function(i)results$heterogeneityCI$getCell('upper',rowNo=i)$footnotes)
    before <- cellNotes()
    present();expect_identical(cellNotes(),before)
    results$setState(list(key=m$key,context=m$context,presentation=mz_service('mzSynthesisPresentationSnapshot')(results)))
    mz_service('mzSynthesisRestorePresentation')(results,m$options)
    expect_length(results$heterogeneityCI$state$footnotes,4L)
    expect_identical(cellNotes(),before)
    value$empty <- TRUE;present()
    expect_true(all(vapply(results$heterogeneityCI$state$rows,function(x)is.na(x$lower)&&is.na(x$upper),logical(1))))
    expect_match(paste(results$heterogeneityCI$state$note,collapse=' '),'empty confidence set',fixed=TRUE)
    expect_null(results$heterogeneityCI$state$footnotes)
    results$setState(list(key=m$key,context=m$context,presentation=mz_service('mzSynthesisPresentationSnapshot')(results)))
    m$options$method <- 'FE';m$options$heterogeneityCiShow <- TRUE
    mz_service('mzSynthesisRestorePresentation')(results,m$options)
    expect_false(results$heterogeneityCI$visible)
})
