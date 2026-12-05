test_that('Trim-and-fill matches the native engine in all six families', {
    for(family in names(mz_specs))for(method in c('L0','R0')) {
        m <- mz_fit_model(family,extra=list(trimfillMethod=method,trimfillSide='auto'))
        actual <- mz_service('mzSynthesisTrimfill')(m$context$fit,m$key,m$options)
        bounds <- switch(m$key$measure,PR=c(0,1),ARAW=c(-Inf,1),NULL)
        args <- list(x=m$context$fit,estimator=method)
        if(length(bounds))args$ilim <- bounds
        expected <- do.call(metafor::trimfill,args)
        expect_equal(actual$yi,expected$yi,info=family)
        expect_equal(actual$fill,expected$fill,info=family)
        expect_equal(actual$b,expected$b,info=family)
        payload <- mz_service('mzSynthesisStaticPayload')('trimfill',actual,m$context$fit,m$key,m$options)
        expect_equal(payload$series[[1]]$x,as.numeric(actual$yi[!actual$fill]))
        expect_equal(payload$series[[2]]$x,as.numeric(actual$yi[actual$fill]))
        expect_equal(payload$refs[[1]]$x,as.numeric(m$context$fit$b))
        expect_equal(payload$refs[[2]]$x,as.numeric(actual$b))
        expect_true(payload$yRange[1]>payload$yRange[2])
    }
})

test_that('Trim-and-fill side, bounded imputations and moderator restrictions are respected', {
    m <- mz_fit_model('dichotomous',extra=list(trimfillSide='right',trimfillMethod='R0'))
    a <- mz_service('mzSynthesisTrimfill')(m$context$fit,m$key,m$options)
    b <- metafor::trimfill(m$context$fit,side='right',estimator='R0')
    expect_equal(a$yi,b$yi)
    m <- mz_fit_model('proportions',extra=list(moderator='mod'))
    expect_error(mz_service('mzSynthesisTrimfill')(m$context$fit,m$key,m$options),'without moderators')
})

test_that('Selection curves use the native public method and preserve the graphics device', {
    m <- mz_fit_model('generic')
    for(alternative in c('greater','less','two.sided')) {
        model <- metafor::selmodel(m$context$fit,type='halfnorm',alternative=alternative)
        before <- grDevices::dev.cur()
        actual <- mz_service('mzSynthesisSelectionCurve')(model)
        expect_identical(grDevices::dev.cur(),before)
        grDevices::pdf(file=NULL)
        expected <- graphics::plot(model,n=201,ci=FALSE,rug=FALSE)
        grDevices::dev.off()
        expect_equal(actual$xs,expected$xs)
        expect_equal(actual$ys,expected$ys)
        expect_identical(attr(actual,'alternative'),alternative)
        p <- mz_service('mzSynthesisStaticPayload')('selection',actual,m$context$fit,m$key,m$options)
        expect_equal(p$series[[1]]$y,actual$ys)
        expect_match(p$text$note,'Alternative:')
    }
})

test_that('Profile curves match metafor for ML and REML, including moderators', {
    for(family in names(mz_specs))for(method in c('ML','REML')) {
        m <- mz_fit_model(family,extra=list(method=method,profileSteps=7L,moderator='mod'))
        a <- mz_service('mzSynthesisProfile')(m$context$fit,m$options)
        b <- stats::profile(m$context$fit,steps=7L,plot=FALSE,progbar=FALSE)
        expect_equal(a$tau2,b$tau2,info=family)
        expect_equal(a$ll,b$ll,info=family)
        p <- mz_service('mzSynthesisStaticPayload')('profile',a,m$context$fit,m$key,m$options)
        expect_equal(p$series[[1]]$x,a$tau2)
        expect_equal(p$series[[1]]$y,a$ll)
        expect_equal(p$refs[[1]]$x,m$context$fit$tau2)
        peak <- p$series[[length(p$series)]]
        expect_equal(peak$x,m$context$fit$tau2)
        expect_equal(peak$y,as.numeric(m$context$fit$fit.stats['ll',method]))
        expect_true(peak$points)
        expect_equal(p$xRange[1],0)
        expect_equal(p$height,520L)
        expect_lte(min(p$yRange),peak$y)
        expect_gte(max(p$yRange),peak$y)
    }
    for(method in c('FE','DL','SJ2')) {
        m <- mz_fit_model('generic',extra=list(method=method))
        expect_error(mz_service('mzSynthesisProfile')(m$context$fit,m$options),'requires ML or REML')
    }
})

test_that('Static SVG rendering escapes metadata and keeps data outside executable scripts', {
    m <- mz_fit_model('generic',extra=list(profileSteps=7L))
    value <- mz_service('mzSynthesisProfile')(m$context$fit,m$options)
    p <- mz_service('mzSynthesisStaticPayload')('profile',value,m$context$fit,m$key,m$options)
    p$text$title <- '<script>injected & "quoted"</script>'
    svg <- mz_service('mzSynthesisD3Svg')(p,mz_service('mzSynthesisStaticScript')(),'mz-ms-static')
    expect_match(svg,'&lt;script&gt;injected')
    expect_false(grepl('<script>injected',svg,fixed=TRUE))
    script <- mz_service('mzSynthesisStaticScript')()
    for(forbidden in c('parent.','setOption','addEventListener','new Function','iframe'))
        expect_false(grepl(forbidden,script,fixed=TRUE))
})

test_that('Native SVGs remain hidden while off, share computations and retain valid caches', {
    ns <- asNamespace('MetaSynthesis')
    native <- get('mzSynthesisOptions',ns)$new(modelType='generic')
    results <- get('mzSynthesisResults',ns)$new(options=native)
    m <- mz_fit_model('generic',extra=list(backTransform=FALSE,
        scatterPlotShow=FALSE,leave1outTableShow=FALSE,leave1outPlotShow=FALSE,
        cumulativeTableShow=FALSE,cumulativePlotShow=FALSE,
        trimfillMethod='L0',trimfillSide='auto',selModelType='halfnorm',selectionAlternative='greater',profileSteps=7L))
    state <- list(key=m$key,context=m$context)
    run <- function()mz_service('mzSynthesisClassic')(results,m$options,state,mz_model_data())
    run()
    expect_null(results$classicState$state$entries$trimfill)
    expect_null(results$classicState$state$entries$selection)
    expect_null(results$classicState$state$entries$profile)
    m$options$trimfillPlotShow <- TRUE;m$options$selectionPlotShow <- TRUE;m$options$profilePlotShow <- TRUE
    expect_length(run(),0L)
    for(name in c('trimfillPlot','selectionPlot','heterogeneityProfile')) {
        expect_true(results$get(name)$visible)
        expect_match(results$get(name)$content,'mz-ms-static')
    }
    before <- serialize(results$classicState$state,NULL)
    expect_lt(length(before),100000L)
    expect_false(any(vapply(results$classicState$state$entries$selection$value,is.function,logical(1))))
    images <- lapply(c('trimfillPlot','selectionPlot','heterogeneityProfile'),function(n)results$get(n)$content)
    m$options$addfit <- 'diagnostics'
    run()
    expect_identical(serialize(results$classicState$state,NULL),before)
    expect_identical(lapply(c('trimfillPlot','selectionPlot','heterogeneityProfile'),function(n)results$get(n)$content),images)
    m$options$showSelmodel <- TRUE
    run()
    expect_identical(serialize(results$classicState$state,NULL),before)
    expect_true(results$selectionTable$visible)
    m$options$trimfillPlotShow <- FALSE;m$options$selectionPlotShow <- FALSE;m$options$profilePlotShow <- FALSE
    run()
    for(name in c('trimfillPlot','selectionPlot','heterogeneityProfile'))expect_false(results$get(name)$visible)
    expect_identical(serialize(results$classicState$state,NULL),before)
})


test_that('Step selection functions keep native vertical-then-horizontal jumps', {
    values <- data.frame(xs=c(0,.01,.05,1),ys=c(1,.8,.4,.4))
    attr(values,'step') <- TRUE;attr(values,'alternative') <- 'greater'
    m <- mz_fit_model('generic')
    p <- mz_service('mzSynthesisStaticPayload')('selection',values,m$context$fit,m$key,m$options)
    expect_equal(p$series[[1]]$x,c(0,0,.01,.01,.05,.05,1))
    expect_equal(p$series[[1]]$y,c(1,.8,.8,.4,.4,.4,.4))
})


test_that('Restored plots cannot remain visible when the new model is inapplicable', {
    ns <- asNamespace('MetaSynthesis')
    native <- get('mzSynthesisOptions',ns)$new(modelType='generic')
    results <- get('mzSynthesisResults',ns)$new(options=native)
    extra <- list(backTransform=FALSE,scatterPlotShow=FALSE,leave1outTableShow=FALSE,
        leave1outPlotShow=FALSE,cumulativeTableShow=FALSE,cumulativePlotShow=FALSE,
        trimfillPlotShow=TRUE,profilePlotShow=TRUE,profileSteps=7L)
    m <- mz_fit_model('generic',extra=extra)
    run <- function()mz_service('mzSynthesisClassic')(results,m$options,list(key=m$key,context=m$context),mz_model_data())
    run();expect_true(results$trimfillPlot$visible);expect_true(results$heterogeneityProfile$visible)
    m <- mz_fit_model('generic',extra=utils::modifyList(extra,list(method='FE',moderator='mod')))
    notes <- run()
    expect_false(results$trimfillPlot$visible)
    expect_false(results$heterogeneityProfile$visible)
    expect_true(any(grepl('without moderators',notes,fixed=TRUE)))
    expect_true(any(grepl('requires ML or REML',notes,fixed=TRUE)))
})

test_that('Trim-and-fill options invalidate the right cache and identify unchanged estimates', {
    ns <- asNamespace('MetaSynthesis')
    native <- get('mzSynthesisOptions',ns)$new(modelType='generic')
    for(family in c('generic','dichotomous')) {
        results <- get('mzSynthesisResults',ns)$new(options=native)
        m <- mz_fit_model(family,extra=list(backTransform=FALSE,trimfillPlotShow=TRUE,
            scatterPlotShow=FALSE,leave1outTableShow=FALSE,leave1outPlotShow=FALSE,
            cumulativeTableShow=FALSE,cumulativePlotShow=FALSE))
        fitBefore <- serialize(m$context$fit,NULL)
        contents <- character();counts <- integer()
        for(method in c('L0','R0'))for(side in c('auto','left','right')) {
            m$options$trimfillMethod <- method;m$options$trimfillSide <- side
            notes <- mz_service('mzSynthesisClassic')(results,m$options,
                list(key=m$key,context=m$context),mz_model_data())
            expect_length(notes,0L)
            args <- list(x=m$context$fit,estimator=method)
            if(side!='auto')args$side <- side
            expected <- do.call(metafor::trimfill,args)
            cached <- results$classicState$state$entries$trimfill
            expect_identical(cached$options,list(trimfillMethod=method,trimfillSide=side))
            expect_equal(cached$value$yi,expected$yi)
            expect_equal(cached$value$b,expected$b)
            expect_identical(results$trimfillPlot$state$trimfillOptions,list(method=method,side=side))
            payload <- mz_service('mzSynthesisStaticPayload')('trimfill',expected,m$context$fit,m$key,m$options)
            expect_match(payload$text$note,paste0('Estimator: ',method),fixed=TRUE)
            expect_match(payload$text$note,if(side=='auto')'Automatic' else if(side=='left')'Left' else 'Right',fixed=TRUE)
            if(expected$k0==0L)expect_match(payload$text$note,'No studies were imputed',fixed=TRUE)
            counts <- c(counts,expected$k0);contents <- c(contents,results$trimfillPlot$content)
        }
        expect_length(unique(contents),6L)
        expect_identical(serialize(m$context$fit,NULL),fitBefore)
        if(family=='generic')expect_true(all(counts==0L)) else expect_gt(length(unique(counts)),1L)
    }
})

test_that('Trim-and-fill persists only the native numerical values needed for presentation', {
    m <- mz_fit_model('dichotomous',extra=list(trimfillMethod='L0',trimfillSide='left'))
    native <- metafor::trimfill(m$context$fit,estimator='L0',side='left')
    compact <- mz_service('mzSynthesisTrimfillCompact')(native)
    for(name in names(compact))expect_identical(compact[[name]],native[[name]])
    expect_false(any(c('data','call','M') %in% names(compact)))
    expect_false(any(vapply(compact,is.environment,logical(1))))
    expect_lt(length(serialize(compact,NULL)),20000L)
})

test_that('Legacy trim-and-fill cache is compacted without changing the saved statistics', {
    ns <- asNamespace('MetaSynthesis')
    native <- get('mzSynthesisOptions',ns)$new(modelType='generic')
    results <- get('mzSynthesisResults',ns)$new(options=native)
    m <- mz_fit_model('generic',extra=list(trimfillPlotShow=TRUE,trimfillMethod='L0',trimfillSide='left',
        scatterPlotShow=FALSE,leave1outTableShow=FALSE,leave1outPlotShow=FALSE,
        cumulativeTableShow=FALSE,cumulativePlotShow=FALSE))
    state <- list(key=m$key,context=m$context)
    run <- function()mz_service('mzSynthesisClassic')(results,m$options,state,mz_model_data())
    run()
    expected <- results$classicState$state$entries$trimfill$value
    legacy <- expected;legacy$data <- new.env(parent=emptyenv())
    legacy$data$payload <- raw(1000000L);legacy$call <- quote(rma(yi,vi))
    cache <- results$classicState$state;cache$trimfillCacheVersion <- NULL
    cache$entries$trimfill$value <- legacy
    cache$entries$trimfill$warnings <- 'Preserved cached warning'
    results$classicState$setState(cache)
    expect_identical(run(),'Preserved cached warning')
    expect_identical(results$classicState$state$entries$trimfill$value,expected)
    expect_identical(results$classicState$state$trimfillCacheVersion,1L)
    m$options$trimfillPlotShow <- FALSE;run()
    m$options$trimfillPlotShow <- TRUE;run()
    expect_identical(results$classicState$state$entries$trimfill$value,expected)
    expect_lt(length(serialize(results$trimfillPlot$state,NULL)),30000L)
})

test_that('The intermediate Results already hide a static plot that was switched off', {
    native <- jmvcore::Options$new(package='MetaSynthesis',name='mzSynthesis')
    group <- jmvcore::Group$new(options=native,name='',title='Meta-analysis')
    for(name in c('trimfillPlot','selectionPlot','heterogeneityProfile')) {
        item <- jmvcore::Svg$new(options=native,name=name,clearWith=character())
        item$setVisible(TRUE);group$add(item)
    }
    legacy <- list(yi=1,vi=.1,fill=FALSE,b=matrix(1),ci.lb=.8,ci.ub=1.2,
        pval=.01,k0=0,side='left',k0.est='L0',data=new.env(parent=emptyenv()))
    group$get('trimfillPlot')$setState(list(kind='trimfill',value=legacy,version=3L))
    saved <- mz_service('mzSynthesisPresentationSnapshot')(group)
    group$setState(list(key=list(family='generic'),presentation=saved))
    settings <- mz_model_options('generic',extra=list(trimfillPlotShow=FALSE,
        selectionPlotShow=FALSE,profilePlotShow=FALSE))
    expect_true(mz_service('mzSynthesisRestorePresentation')(group,settings))
    for(item in group$items)expect_false(item$visible)
    expect_false('data' %in% names(group$get('trimfillPlot')$state$value))
    expect_equal(group$get('trimfillPlot')$state$value$b,legacy$b)
})
