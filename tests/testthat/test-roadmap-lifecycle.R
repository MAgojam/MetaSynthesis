test_that('Optional roadmap results persist independently and invalidate after a data edit', {
    for(family in names(mz_specs)) {
        path <- tempfile();on.exit(unlink(path),add=TRUE)
        args <- c(list(modelType=family,study='study',forest=FALSE,moderator=c('mod','group'),
            vifTableShow=TRUE,permutationPlotShow=TRUE,permutationTableShow=TRUE,
            permutationIterations=100L,residualPlotShow=TRUE,blupPlotShow=TRUE,
            predictionPlotShow=TRUE,predictionTableShow=TRUE,predictionModerator='mod',predictionBy='group',
            predictionPoints=5L,asymmetryTableShow=TRUE),as.list(mz_specs[[family]]$vars))
        make <- function(data=mz_model_data()) {
            a <- mz_test_analysis(do.call(mz_test_options,args),data,analysisId=1L)
            a$.setStatePathSource(function()path);a
        }
        a <- make();a$run()
        outputs <- c('vifTable','permutationPlot','permutationTable','residualPlot','blupPlot',
            'predictionPlot','predictionTable','asymmetryTable')
        for(n in outputs)expect_true(a$results$get(n)$visible,info=paste(family,n))
        cache <- a$results$roadmapState$state
        expect_null(cache$entries$predictions$value$native)
        expect_null(cache$entries$predictions$value$grid)
        expect_null(cache$entries$predictionCurve$value$native)
        expect_null(cache$entries$predictionCurve$value$grid)
        expect_null(cache$entries$permutations$value$beta.perm)
        flag <- a$options$option('permutationPlotShow');flag$value <- FALSE;a$run()
        expect_false(a$results$permutationPlot$visible)
        expect_true(a$results$permutationTable$visible)
        expect_identical(a$results$roadmapState$state,cache)
        flag$value <- TRUE;a$run();a$.save()
        b <- make();b$init();b$.load();b$postInit()
        expect_identical(b$results$predictionTable$columns$estimate$title,
            a$results$predictionTable$columns$estimate$title)
        expect_identical(b$results$predictionTable$columns$lower$title,
            a$results$predictionTable$columns$lower$title)
        b$run()
        expect_equal(b$results$roadmapState$state,cache)
        for(n in outputs)expect_true(b$results$get(n)$visible,info=paste(family,n))
        d <- mz_model_data();d$mod[1] <- 1.5
        edited <- make(d);edited$init();edited$.load();edited$postInit();edited$run()
        expect_false(identical(edited$results$roadmapState$state$key,cache$key))
        expect_false(identical(edited$results$roadmapState$state$entries$predictions$value,
            cache$entries$predictions$value))
    }
})

test_that('Invalid optional predictions cannot erase a successfully fitted analysis', {
    for(family in names(mz_specs)) {
        args <- c(list(modelType=family,study='study',forest=FALSE,moderator='mod',
            predictionPlotShow=TRUE,predictionModerator='group'),as.list(mz_specs[[family]]$vars))
        a <- mz_test_analysis(do.call(mz_test_options,args),mz_model_data(),analysisId=1L);a$run()
        expect_true(a$results$model$visible);expect_false(a$results$predictionPlot$visible)
        expect_s3_class(a$results$state$context$fit,'rma.uni')
        expect_match(paste(vapply(Filter(function(x)inherits(x,'Notice'),a$results$items),function(x)x$content,''),collapse=' '),'prediction moderator')
    }
})

test_that('Standalone risk-of-bias plots retain missing ratings in their denominator', {
    d <- mz_model_data();d$rob1 <- rep(c('low','unclear','high',NA),length.out=nrow(d))
    d$rob2 <- rep(c('high','unknown'),length.out=nrow(d))
    for(family in c('dichotomous','means','generic')) {
        m <- mz_fit_model(family,d,list(robDomains=c('rob1','rob2'),forestRobShow=FALSE))
        ratings <- mz_service('mzSynthesisRobCollect')(m$context,m$options,d,requested=TRUE)
        summary <- mz_service('mzSynthesisRobPayload')(ratings,m$context,m$options,FALSE)
        bars <- split(summary$rects,vapply(summary$rects,function(r)r$y0,0))
        expect_length(bars,2L)
        for(bar in bars)expect_equal(sum(vapply(bar,function(r)r$x1-r$x0,0)),100)
        traffic <- mz_service('mzSynthesisRobPayload')(ratings,m$context,m$options,TRUE)
        expect_equal(sum(vapply(traffic$series,function(s)length(s$x),0L)),2*nrow(d))
        expect_true(any(vapply(traffic$series,function(s)s$label=='Missing / Unrecognized'&&length(s$x)>0,FALSE)))
    }
})

test_that('Selection parameter profiles use the public native likelihood profile', {
    # Una fixture stabile e poco eterogenea evita di assumere errori dell’ottimizzatore
    # come comportamento atteso. Verifica direttamente griglia e ordinate native del profilo.
    d <- mz_model_data();d$yi <- .25+seq(-.12,.12,length.out=nrow(d));d$vi <- seq(.01,.08,length.out=nrow(d))
    m <- mz_fit_model('generic',d,list(method='FE',selModelType='logistic',selectionAlternative='greater',
        selectionProfileParameter='1',selectionProfileSteps=5L))
    fit <- mz_service('mzSynthesisSelectionFit')(m$context,m$options)
    actual <- mz_service('mzSynthesisSelectionProfile')(m$context,m$options)
    native <- stats::profile(fit,delta=1,steps=5,plot=FALSE,progbar=FALSE)
    expect_equal(actual$x,native$delta);expect_equal(actual$ll,native$ll)
    expect_equal(actual$estimate,fit$delta[1]);expect_equal(actual$maxll,native$maxll)
    m$options$selectionProfileParameter <- '2'
    expect_error(mz_service('mzSynthesisSelectionProfile')(m$context,m$options),'free selection parameter')
})


test_that('Prediction table points default to five and cannot invalidate the dense curve or fitted model', {
    for(family in names(mz_specs)) {
        o <- do.call(mz_test_options,c(list(modelType=family,study='study',forest=FALSE,moderator=c('mod','group'),predictionModerator='mod',predictionBy='group',predictionPlotShow=TRUE,predictionTableShow=TRUE),as.list(mz_specs[[family]]$vars)))
        expect_equal(o$predictionPoints,5L);expect_equal(o$profileSteps,20L);expect_equal(o$selectionProfileSteps,20L)
        a <- mz_test_analysis(o,mz_model_data(),analysisId=1L);a$run()
        expect_length(a$results$predictionTable$state$rows,10L)
        cache <- a$results$roadmapState$state
        expect_length(cache$entries$predictionCurve$value$rows,202L)
        plot <- a$results$predictionPlot$content;fit <- serialize(a$results$state$context$fit,NULL)
        pointOption <- o$option('predictionPoints');pointOption$value <- 9L;a$run()
        expect_length(a$results$predictionTable$state$rows,18L)
        expect_identical(a$results$roadmapState$state$entries$predictionCurve,cache$entries$predictionCurve)
        expect_identical(a$results$predictionPlot$content,plot)
        expect_identical(serialize(a$results$state$context$fit,NULL),fit)
    }
})
