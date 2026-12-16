test_that('Statistical inputs reject textual factors and retain jamovi numeric factor values', {
    for(family in names(mz_specs)) {
        column <- unname(mz_specs[[family]]$vars[1])
        data <- mz_model_data()
        original <- data[[column]]
        data[[column]] <- factor(rep(c('low','high'),length.out=nrow(data)))
        expect_error(mz_fit_model(family,data),'Use a numeric variable for:')
        attr(data[[column]],'values') <- c('high','low')
        expect_error(mz_fit_model(family,data),'Use a numeric variable for:')
        numericFactor <- factor(original)
        attr(numericFactor,'values') <- as.numeric(levels(numericFactor))
        data[[column]] <- numericFactor
        actual <- mz_fit_model(family,data)
        reference <- mz_fit_model(family)
        expect_equal(actual$context$yi,reference$context$yi)
        expect_equal(actual$context$vi,reference$context$vi)
        expect_equal(actual$context$fit$b,reference$context$fit$b)
        # I codici mancanti restano studi mancanti e non diventano indici dei livelli.
        data[[column]][2] <- NA
        expectedData <- mz_model_data();expectedData[[column]][2] <- NA
        expect_equal(mz_fit_model(family,data)$context$yi,mz_fit_model(family,expectedData)$context$yi)
    }
})

test_that('Stored options disabled by moderators cannot run intercept-only diagnostics', {
    ns <- asNamespace('MetaSynthesis')
    for(family in names(mz_specs)) {
        m <- mz_fit_model(family,extra=list(moderator='mod',backTransform=FALSE,
            radialPlotShow=TRUE,goshPlotShow=TRUE,pcurvePlotShow=TRUE,showPuniform=TRUE,
            leave1outPlotShow=TRUE,leave1outTableShow=TRUE,cumulativePlotShow=TRUE,
            cumulativeTableShow=TRUE,labbePlotShow=TRUE,scatterPlotShow=FALSE,
            radialPlotTransf='none'))
        native <- mz_test_options(modelType=family)
        results <- mz_test_results(options=native)
        notes <- mz_service('mzSynthesisClassic')(results,m$options,
            list(key=m$key,context=m$context),mz_model_data())
        expect_length(notes,0L)
        for(name in c('radial','gosh','pcurve','loo','cumulative','labbe',
                      'puniformEstimate','puniformBias','looTable','cumulativeTable'))
            expect_false(results$get(name)$visible,info=paste(family,name))
        expect_false(any(c('gosh','loo','cumulative','labbe','pcurve','puniform') %in%
            names(results$classicState$state$entries)))
    }
})

test_that('PETO hides a stored Labbe request without issuing an impossible-option warning', {
    ns <- asNamespace('MetaSynthesis')
    m <- mz_fit_model('dichotomous',extra=list(measureDich='PETO',backTransform=FALSE,
        labbePlotShow=TRUE,scatterPlotShow=FALSE,leave1outPlotShow=FALSE,
        leave1outTableShow=FALSE,cumulativePlotShow=FALSE,cumulativeTableShow=FALSE))
    results <- mz_test_results(options=mz_test_options())
    expect_length(mz_service('mzSynthesisClassic')(results,m$options,
        list(key=m$key,context=m$context),mz_model_data()),0L)
    expect_false(results$labbe$visible)
})

test_that('Report decisions follow the selected confidence level and remain readable across themes', {
    m <- mz_fit_model('generic')
    for(alpha in c(.01,.05,.10)) {
        fit <- m$context$fit;fit$level <- alpha;fit$pval <- .075;fit$QEp <- .075
        state <- list(key=m$key,context=m$context);state$context$fit <- fit
        html <- mz_service('mzSynthesisReportHtml')(state,m$options)
        expect_match(html,if(alpha==.10)'average outcome differed significantly' else
            'average outcome did not differ significantly',fixed=TRUE)
        expect_match(html,if(alpha==.10)'true outcomes appear to be heterogeneous' else
            'Q-test for heterogeneity was not significant',fixed=TRUE)
        expect_match(html,'color:inherit',fixed=TRUE)
        expect_false(grepl('background:#eef3fa|color:#1f3a5f',html))
        expect_match(html,'Statistical significance is evaluated at alpha',fixed=TRUE)
    }
})

test_that('A dropped constant moderator produces an explanation rather than a blank scatter plot', {
    data <- mz_model_data();data$constant <- 1
    expect_warning(m <- mz_fit_model('generic',data,extra=list(moderator='constant',
        scatterPlotShow=TRUE,backTransform=FALSE,leave1outPlotShow=FALSE,
        leave1outTableShow=FALSE,cumulativePlotShow=FALSE,cumulativeTableShow=FALSE)),
        'Redundant predictors')
    ns <- asNamespace('MetaSynthesis')
    results <- mz_test_results(options=mz_test_options())
    notes <- mz_service('mzSynthesisClassic')(results,m$options,
        list(key=m$key,context=m$context),data)
    expect_false(results$scatter$visible)
    expect_match(paste(notes,collapse=' '),'estimable Continuous covariate',fixed=TRUE)
})

test_that('Correlation p-uniform uses Fisher z even when the main effect measure is COR', {
    data <- mz_model_data();data$ri <- .3+seq_len(nrow(data))*.008
    for(measure in c('COR','UCOR','ZCOR')) {
        m <- mz_fit_model('correlations',data,list(measureCor=measure,
            methodPunif='P',alphaPunif=.05,puniformSide='right'))
        actual <- mz_service('mzSynthesisPuniform')(m$context,m$key,m$options)
        expected <- puniform::puniform(yi=atanh(data$ri),vi=1/(data$ni-3),
            method='P',alpha=.05,side='right')
        expect_equal(actual$est,expected$est,tolerance=1e-8)
        expect_equal(actual$ci.lb,expected$ci.lb,tolerance=1e-8)
        expect_equal(actual$ci.ub,expected$ci.ub,tolerance=1e-8)
    }
})

test_that('Native forest titles retain literal punctuation without HTML encoding', {
    data <- mz_model_data();names(data)[names(data)=='study'] <- 'Study & <label>'
    names(data)[names(data)=='vi'] <- 'Variance & uncertainty'
    m <- mz_fit_model('generic',data,list(study='Study & <label>',vi='Variance & uncertainty',
        backTransform=FALSE,forestOrder='none'))
    ns <- asNamespace('MetaSynthesis')
    results <- mz_test_results(options=mz_test_options())
    mz_service('mzSynthesisForestTable')(results,m$options,list(key=m$key,context=m$context))
    expect_identical(results$forestTable$columns$study$title,'Study & <label>')
    expect_identical(results$forestTable$columns$inputVariance$title,'Variance & uncertainty')
})

test_that('Model results identify native z or t inference and its degrees of freedom', {
    ns <- asNamespace('MetaSynthesis')
    for(family in names(mz_specs))for(inference in c('z','t','knha','adhoc')) {
        m <- mz_fit_model(family,extra=list(test=inference,subgroup='group',backTransform=FALSE,
            scatterPlotShow=FALSE,leave1outPlotShow=FALSE,leave1outTableShow=FALSE,
            cumulativePlotShow=FALSE,cumulativeTableShow=FALSE))
        results <- mz_test_results(options=mz_test_options(family))
        mz_service('mzSynthesisPresent')(results,m$options,list(key=m$key,context=m$context),mz_model_data())
        expect_identical(results$model$columns$statistic$title,if(inference=='z')'z' else 't')
        expect_equal(results$model$state$rows[[1]]$statistic,m$context$fit$zval[1])
        note <- paste(results$model$state$note,collapse=' ')
        if(inference!='z')expect_match(note,paste0('degrees of freedom: ',m$context$fit$ddf),fixed=TRUE)
        expect_match(paste(results$subgroups$state$note,collapse=' '),'common heterogeneity',fixed=TRUE)
        if(inference!='z')expect_match(paste(results$subgroups$state$note,collapse=' '),'between-groups F test',fixed=TRUE)
    }
})

test_that('Generic fixed effects match a direct inverse variance calculation', {
    m <- mz_fit_model('generic',extra=list(method='FE'))
    w <- 1/m$context$vi
    estimate <- sum(w*m$context$yi)/sum(w)
    se <- sqrt(1/sum(w))
    expect_equal(as.numeric(m$context$fit$b),estimate,tolerance=1e-12)
    expect_equal(m$context$fit$se,se,tolerance=1e-12)
    expect_equal(m$context$fit$pval,2*pnorm(-abs(estimate/se)),tolerance=1e-12)
    expect_equal(c(m$context$fit$ci.lb,m$context$fit$ci.ub),
        estimate+c(-1,1)*qnorm(.975)*se,tolerance=1e-12)
})
