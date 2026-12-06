test_that('Estimator plot intervals match native fits across six families and inference methods', {
    ns <- asNamespace('MetaSynthesis')
    for(family in names(mz_specs))for(test in c('z','t','knha','adhoc'))for(moderated in c(FALSE,TRUE)) {
        extra <- list(test=test,level=90,estimatorPlotShow=TRUE,showHEC=TRUE,
            backTransform=TRUE,scatterPlotShow=FALSE,leave1outPlotShow=FALSE,
            leave1outTableShow=FALSE,cumulativePlotShow=FALSE,cumulativeTableShow=FALSE)
        if(moderated)extra$moderator <- 'mod'
        m <- mz_fit_model(family,extra=extra)
        native <- get('mzSynthesisOptions',ns)$new(modelType=family)
        results <- get('mzSynthesisResults',ns)$new(options=native)
        notes <- mz_service('mzSynthesisClassic')(results,m$options,list(key=m$key,context=m$context),mz_model_data())
        expect_length(notes,0L)
        expect_true(results$estimatorPlot$visible)
        expect_true(results$estimatorComparison$visible)
        comparison <- results$classicState$state$entries$estimators$value
        payload <- mz_service('mzSynthesisEstimatorPayload')(comparison,m$context,m$key,m$options)
        expect_match(payload$text$ci,'90% CI',fixed=TRUE)
        expect_equal(payload$reference,as.numeric(m$context$fit$b[1]))
        for(i in seq_along(comparison)) {
            actual <- comparison[[i]];method <- actual$method
            args <- list(yi=m$context$yi,vi=m$context$vi,method=if(method=='SJ2')'SJ' else method,
                test=if(method=='FE')'z' else test,level=90)
            if(moderated) {args$mods <- m$context$fit$X;args$intercept <- FALSE}
            if(method=='SJ2') {
                initial <- args;initial$method <- 'HE'
                args$control <- list(tau2.init=do.call(metafor::rma,initial)$tau2)
            }
            expected <- do.call(metafor::rma,args)
            expect_null(actual$error)
            expect_equal(actual$estimate,as.numeric(expected$b[1]))
            expect_equal(actual$lower,expected$ci.lb[1])
            expect_equal(actual$upper,expected$ci.ub[1])
            expect_equal(actual$tau2,expected$tau2)
            row <- payload$rows[[i]]
            expect_equal(row$I2,expected$I2/100)
            expect_identical(row$I2Label,paste0(formatC(expected$I2,format='f',digits=1),'%'))
            expect_identical(row$fixed,method=='FE')
            expect_identical(row$active,method==m$key$method)
            expect_equal(c(row$estimate,row$lower,row$upper),c(actual$estimate,actual$lower,actual$upper))
            transform <- if(moderated)identity else mz_service('mzSynthesisDisplay')(m$key$measure,TRUE,identity)$transform
            tableRow <- results$estimatorComparison$state$rows[[i]]
            expect_equal(tableRow$estimate,transform(actual$estimate))
            expect_equal(tableRow$se,expected$se[1])
            expect_equal(tableRow$I2,expected$I2/100)
            expect_identical(row$interval,paste0(formatC(transform(actual$estimate),format='f',digits=3),' [',
                formatC(transform(actual$lower),format='f',digits=3),', ',formatC(transform(actual$upper),format='f',digits=3),']'))
        }
        if(moderated)expect_match(payload$text$note,'intercept on the analysis scale',fixed=TRUE)
    }
})

test_that('Estimator controls reuse fits, upgrade legacy cache and keep the base model unchanged', {
    ns <- asNamespace('MetaSynthesis')
    native <- get('mzSynthesisOptions',ns)$new(modelType='generic')
    results <- get('mzSynthesisResults',ns)$new(options=native)
    m <- mz_fit_model('generic',extra=list(method='FE',test='z',estimatorPlotShow=TRUE,showHEC=FALSE,scatterPlotShow=FALSE,leave1outPlotShow=FALSE,leave1outTableShow=FALSE,cumulativePlotShow=FALSE,cumulativeTableShow=FALSE))
    state <- list(key=m$key,context=m$context);base <- serialize(m$context$fit,NULL)
    run <- function()mz_service('mzSynthesisClassic')(results,m$options,state,mz_model_data())
    expect_length(run(),0L)
    old <- results$classicState$state;old$entries$estimators$value[[1]]$cacheProof <- 'reuse'
    results$classicState$setState(old)
    m$options$showHEC <- TRUE;run()
    expect_true(results$estimatorComparison$visible)
    expect_identical(results$classicState$state$entries$estimators$value[[1]]$cacheProof,'reuse')
    m$options$estimatorPlotShow <- FALSE;run()
    expect_false(results$estimatorPlot$visible)
    expect_true(results$estimatorComparison$visible)
    expect_identical(serialize(m$context$fit,NULL),base)
    old <- results$classicState$state;old$estimatorVersion <- NULL
    for(i in seq_along(old$entries$estimators$value))old$entries$estimators$value[[i]][c('lower','upper')] <- NULL
    results$classicState$setState(old);m$options$estimatorPlotShow <- TRUE;run()
    expect_true(all(vapply(results$classicState$state$entries$estimators$value,function(r)length(r$lower)==1L,logical(1))))
    expect_true(results$estimatorPlot$visible)
    m$options$showHEC <- FALSE;m$options$estimatorPlotShow <- FALSE;run()
    expect_false(results$estimatorComparison$visible);expect_false(results$estimatorPlot$visible)
})

test_that('Estimator payload reports failed fits without drawing invented estimates', {
    m <- mz_fit_model('generic')
    values <- list(list(method='REML',estimate=.2,lower=.1,upper=.3,tau2=.04),
        list(method='ML',error='<failed & unavailable>'))
    p <- mz_service('mzSynthesisEstimatorPayload')(values,m$context,m$key,m$options)
    expect_true(p$rows[[1]]$valid);expect_false(p$rows[[2]]$valid)
    expect_null(p$rows[[2]]$estimate);expect_identical(p$rows[[2]]$interval,'Not estimable')
    svg <- mz_service('mzSynthesisD3Svg')(p,mz_service('mzSynthesisEstimatorScript')(),'mz-ms-estimators')
    expect_match(svg,'width="820"',fixed=TRUE)
    expect_match(svg,'style="max-width:100%;height:auto"',fixed=TRUE)
    expect_false(grepl('<failed & unavailable>',svg,fixed=TRUE))
    expect_match(svg,'&lt;failed &amp; unavailable&gt;',fixed=TRUE)
})

test_that('All D3 SVGs share assets and skip constructing unchanged content', {
    result <- new.env(parent=emptyenv());result$state <- NULL;result$content <- '';result$visible <- FALSE
    result$setContent <- function(x)result$content <- x
    result$setState <- function(x)result$state <- x
    result$setScripts <- function(x)result$scripts <- x
    result$setVisible <- function(x)result$visible <- x
    payload <- list(text=list(title='<SVG & title>'))
    present <- mz_service('mzSynthesisSvgPresent')
    present(result,list(test=1L),payload,'','mz-ms-static')
    expect_identical(result$scripts,c('extdata/d3.min.js','extdata/mz-svg.js'))
    expect_true(result$visible)
    expect_match(result$content,'&lt;SVG &amp; title&gt;',fixed=TRUE)
    before <- result$content
    present(result,list(test=1L),stop('Unchanged payload must not be evaluated'),stop('Unchanged script must not be evaluated'))
    expect_identical(result$content,before)
    expect_identical(result$state$svgVersion,1L)
    present(result,list(test=2L),list(text=list(title='Updated')),'')
    expect_false(identical(result$content,before))
})


test_that('Back-transform switches plot and table together without transforming SE or cached native estimates', {
    ns <- asNamespace('MetaSynthesis')
    for(family in names(mz_specs))for(moderated in c(FALSE,TRUE)) {
        extra <- list(showHEC=TRUE,estimatorPlotShow=TRUE,backTransform=FALSE,
            scatterPlotShow=FALSE,leave1outPlotShow=FALSE,leave1outTableShow=FALSE,
            cumulativePlotShow=FALSE,cumulativeTableShow=FALSE)
        if(moderated)extra$moderator <- 'mod'
        m <- mz_fit_model(family,extra=extra)
        native <- get('mzSynthesisOptions',ns)$new(modelType=family)
        results <- get('mzSynthesisResults',ns)$new(options=native)
        state <- list(key=m$key,context=m$context)
        run <- function()mz_service('mzSynthesisClassic')(results,m$options,state,mz_model_data())
        run();cached <- results$classicState$state$entries$estimators$value
        for(back in c(TRUE,FALSE)) {
            m$options$backTransform <- back;run()
            expect_identical(results$classicState$state$entries$estimators$value,cached)
            display <- mz_service('mzSynthesisEstimatorDisplay')(m$context,m$key,m$options)
            p <- mz_service('mzSynthesisEstimatorPayload')(cached,m$context,m$key,m$options)
            for(i in seq_along(cached)) {
                expect_equal(results$estimatorComparison$state$rows[[i]]$estimate,display$transform(cached[[i]]$estimate))
                expect_equal(results$estimatorComparison$state$rows[[i]]$se,cached[[i]]$se)
                expect_equal(p$rows[[i]]$I2,cached[[i]]$I2)
            }
            expect_identical(results$estimatorComparison$columns$se$title,
                if(display$active)'SE (analysis scale)' else 'SE')
            expect_identical(results$estimatorComparison$columns$estimate$title,
                if(moderated)paste0('Intercept (',display$scale,')') else display$scale)
        }
        saved <- mz_service('mzSynthesisPresentationSnapshot')(results)
        results$setState(c(state,list(presentation=saved)))
        results$estimatorComparison$columns$estimate$setTitle('stale')
        mz_service('mzSynthesisRestorePresentation')(results,m$options)
        expect_identical(results$estimatorComparison$columns$estimate$title,saved$estimatorComparison$columns$estimate$title)
    }
})
