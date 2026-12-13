audit_families <- c(mz_analysis_names,singleMean='mzSingleMean')
audit_analysis <- function(family,extra=list(),data=mz_model_data()) {
    ns <- asNamespace('MetaSynthesis')
    if(family=='singleMean') {
        data$mean <- data$m1i;data$sd <- data$sd1i;data$n <- data$n1i
        args <- list(study='study',mean='mean',sd='sd',n='n')
    } else args <- c(list(study='study'),as.list(mz_specs[[family]]$vars))
    args <- utils::modifyList(c(args,list(forest=FALSE)),extra)
    options <- do.call(get(paste0(audit_families[[family]],'Options'),ns)$new,args)
    get(paste0(audit_families[[family]],'Class'),ns)$new(options=options,data=data,analysisId=7L,datasetId='audit-current')
}

test_that('Fixed-effect inference notes agree with native z or t statistics in all seven analyses', {
    for(family in names(audit_families))for(inference in c('z','t','knha','adhoc')) {
        a <- audit_analysis(family,list(method='FE',test=inference));a$run()
        fit <- a$results$state$context$fit
        expect_false(is.null(fit),info=family)
        reference <- suppressWarnings(metafor::rma(yi=fit$yi,vi=fit$vi,method='FE',test=inference,level=a$options$level))
        for(field in c('b','se','zval','pval','ci.lb','ci.ub'))expect_equal(fit[[field]],reference[[field]],tolerance=1e-10)
        note <- paste(a$results$model$state$note,collapse=' ')
        if(fit$test=='z')expect_match(note,'z-test',fixed=TRUE) else {
            expect_false(grepl('z-test',note,fixed=TRUE),info=paste(family,inference))
            expect_match(note,paste0('Test statistics: ',inference,'-test'),fixed=TRUE)
            expect_match(note,'t-test degrees of freedom:',fixed=TRUE)
        }
        expect_identical(a$results$model$columns$statistic$title,if(fit$test=='z')'z' else 't')
    }
})

test_that('An optional power plot cannot remove a valid MH count model', {
    d <- mz_model_data();d$ai[1] <- 0
    a <- audit_analysis('dichotomous',list(pooling='mh',measureDich='OR',
        continuityTo='none',sunsetFunnel=TRUE,yaxis='sei'),d)
    a$run()
    expect_false(is.null(a$results$state))
    expect_true(a$results$model$visible)
    expect_false(a$results$sunset$visible)
    notices <- vapply(Filter(function(x)inherits(x,'Notice'),a$results$items),function(x)x$content,'')
    expect_true(any(grepl('Power',notices,fixed=TRUE)))
})

test_that('Selection parameter tables retain the fitted moderator labels', {
    a <- audit_analysis('generic',list(moderator=c('mod','group'),showSelmodel=TRUE));a$run()
    expect_true(a$results$selectionTable$visible)
    n <- nrow(a$results$state$context$fit$b)
    labels <- mz_service('mzSynthesisCoefficientLabels')(a$results$state$context)
    rows <- a$results$selectionTable$state$rows
    expect_identical(vapply(rows[seq_len(n)],`[[`,'','term'),unname(labels))
})


test_that('Optional SVG failures hide stale graphics and preserve existing model results', {
    a <- audit_analysis('generic');a$run()
    model <- serialize(a$results$state,NULL)
    chart <- a$results$estimatorPlot;chart$setVisible(TRUE)
    note <- mz_service('mzSynthesisOptionalPresentation')(chart,'Estimator comparison',function()stop('Test failure',call.=FALSE))
    expect_match(note,'Estimator comparison could not be computed: Test failure',fixed=TRUE)
    expect_false(chart$visible)
    expect_identical(serialize(a$results$state,NULL),model)
    expect_true(a$results$model$visible)
    restart <- structure(list(message='Restart',call=NULL,code='restart'),class=c('error','condition'))
    expect_error(mz_service('mzSynthesisOptionalPresentation')(chart,'Chart',function()stop(restart)),'Restart')
    expect_length(mz_service('mzSynthesisOptionalPresentation')(chart,'Chart',function()chart$setVisible(TRUE)),0L)
    expect_true(chart$visible)
})

test_that('Selection labels refresh from cached fits and survive the intermediate restored Results', {
    a <- audit_analysis('generic',list(moderator=c('mod','group'),showSelmodel=TRUE));a$run()
    cached <- a$results$classicState$state
    cached$entries$selection$value$cacheProof <- 'reuse';a$results$classicState$setState(cached)
    old <- a$results$selectionTable$state
    old$rows[[2]]$term <- 'mod1';a$results$selectionTable$setState(old)
    mz_service('mzSynthesisRestorePresentation')(a$results,a$options)
    expect_identical(a$results$selectionTable$state$rows[[2]]$term,'mod')
    a$run()
    expect_identical(a$results$classicState$state$entries$selection$value$cacheProof,'reuse')
    rows <- a$results$selectionTable$state$rows
    translated <- mz_service('mzSynthesisSelectionRows')(a$results$state$context,rows,function(x)paste0('T:',x))
    expect_identical(translated[[1]]$term,'T:Intercept')
    expect_match(tail(translated,1)[[1]]$term,'T:Selection parameter',fixed=TRUE)
})

test_that('A contrast without other moderators has no empty reference-value note', {
    for(family in names(audit_families)) {
        a <- audit_analysis(family,list(moderator='group',contrastTableShow=TRUE,contrastModerator='group'));a$run()
        expect_true(a$results$contrastTable$visible)
        expect_false(any(grepl('Other moderators held at:',a$results$contrastTable$state$note,fixed=TRUE)))
    }
})


test_that('Forest tables identify estimated summary inputs and restore reported-variable headers', {
    for(family in c('means','singleMean')) {
        d <- mz_model_data();d$median <- d$m1i;d$q1 <- d$m1i-.67449*d$sd1i;d$q3 <- d$m1i+.67449*d$sd1i
        a <- audit_analysis(family,list(meanSource1='quartiles',summaryMedian1='median',
            summaryQ11='q1',summaryQ31='q3',summarySkewTest=FALSE,forestTableShow=TRUE),d)
        a$run();table <- a$results$forestTable
        expect_true(table$visible)
        expect_match(table$columns$inputMean1$title,'Estimated mean',fixed=TRUE)
        expect_match(table$columns$inputSD1$title,'Estimated SD',fixed=TRUE)
        expected <- a$results$state$context$inputs[[if(family=='means')'m1i' else 'mi']][1]
        expect_equal(table$state$rows[[1]]$inputMean1,expected)
        saved <- a$results$state;before <- serialize(saved$context,NULL)
        saved$presentation$forestTable$columns$inputMean1$title <- 'old reported mean'
        a$results$setState(saved);mz_service('mzSynthesisRestorePresentation')(a$results,a$options)
        expect_match(table$columns$inputMean1$title,'Estimated mean',fixed=TRUE)
        expect_identical(serialize(a$results$state$context,NULL),before)
        source <- a$options$option('meanSource1');source$value <- 'reported';a$run()
        expect_identical(table$columns$inputMean1$title,if(family=='means')'m1i' else 'mean')
        expect_identical(table$columns$inputSD1$title,if(family=='means')'sd1i' else 'sd')
    }
})

test_that('Rank-deficient prediction grids do not report arbitrary conditional predictions', {
    d <- mz_model_data();d$redundant <- 2*d$mod
    for(family in names(audit_families)) {
        a <- audit_analysis(family,list(moderator=c('mod','redundant'),
            predictionModerator='mod',predictionTableShow=TRUE,predictionPlotShow=TRUE),d)
        a$run()
        expect_false(is.null(a$results$state))
        expect_true(a$results$model$visible)
        expect_false(a$results$predictionTable$visible)
        expect_false(a$results$predictionPlot$visible)
        notices <- vapply(Filter(function(x)inherits(x,'Notice'),a$results$items),function(x)x$content,'')
        expect_true(any(grepl('full-rank moderator design',notices,fixed=TRUE)))
    }
})


test_that('Legacy singular predictions cannot return from cache or intermediate restored Results', {
    d <- mz_model_data();d$redundant <- 2*d$mod
    a <- audit_analysis('generic',list(moderator=c('mod','redundant'),predictionModerator='mod',
        predictionTableShow=TRUE,predictionPlotShow=TRUE),d);a$run()
    cache <- a$results$roadmapState$state;cache$predictionVersion <- NULL
    for(name in c('predictions','predictionCurve'))cache$entries[[name]]$value <- list(rows=list(list(at='1',group='Prediction',estimate=999)))
    a$results$roadmapState$setState(cache)
    state <- a$results$state
    for(name in c('predictionTable','predictionPlot'))state$presentation[[name]]$visible <- TRUE
    a$results$setState(state);mz_service('mzSynthesisRestorePresentation')(a$results,a$options)
    expect_false(a$results$predictionTable$visible);expect_false(a$results$predictionPlot$visible)
    before <- serialize(a$results$state$context,NULL);a$run()
    expect_false(a$results$predictionTable$visible);expect_false(a$results$predictionPlot$visible)
    expect_match(a$results$roadmapState$state$entries$predictions$value$mzError,'full-rank',fixed=TRUE)
    expect_identical(serialize(a$results$state$context,NULL),before)
})

test_that('Legacy FE inference notes are corrected before intermediate Results without refitting', {
    a <- audit_analysis('singleMean',list(method='FE',test='t'));a$run()
    cached <- a$results$model$state;cached$note <- 'Test statistics: z-test (Fixed-Effects)'
    a$results$model$setState(cached);before <- serialize(a$results$state$context,NULL)
    mz_service('mzSynthesisRestorePresentation')(a$results,a$options)
    expect_identical(a$results$model$state$note,'Test statistics: t-test')
    expect_identical(serialize(a$results$state$context,NULL),before)
})
