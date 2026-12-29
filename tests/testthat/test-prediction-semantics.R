prediction_names <- c(mz_analysis_names,singleMean='mzSingleMean')
prediction_services <- if(nzchar(mz_test_source_root)) {
    e <- new.env(parent=asNamespace('MetaSynthesis'))
    for(file in list.files(file.path(mz_test_source_root,'R'),pattern='^mzSynthesis.*[.]R$',full.names=TRUE))sys.source(file,e)
    for(name in prediction_names)sys.source(file.path(mz_test_source_root,'R',paste0(name,'.b.R')),e)
    e
} else asNamespace('MetaSynthesis')
prediction_service <- function(name)get(name,prediction_services,inherits=FALSE)
prediction_data <- function() {
    d <- mz_model_data();d$other <- sin(seq_len(nrow(d)));d$third <- cos(seq_len(nrow(d)))
    d$mean <- d$m1i;d$sd <- d$sd1i;d$n <- d$n1i;d
}
prediction_make <- function(family,extra=list(),data=prediction_data()) {
    fields <- if(family=='singleMean')list(mean='mean',sd='sd',n='n') else as.list(mz_specs[[family]]$vars)
    args <- utils::modifyList(c(list(study='study',forest=FALSE,moderator='mod',
        predictionModerator='mod',predictionTableShow=TRUE,predictionPlotShow=TRUE,
        predictionPoints=5L,backTransform=FALSE),fields),extra)
    name <- prediction_names[[family]]
    options <- do.call(get(paste0(name,'Options'),asNamespace('MetaSynthesis'))$new,args)
    get(paste0(name,'Class'),prediction_services)$new(options=options,data=data,analysisId=7L)
}
prediction_value <- function(a)a$results$roadmapState$state$entries$predictions$value
prediction_notes <- function(table)paste(vapply(table$notes,function(n)n$note,''),collapse=' ')

test_that('All seven tables identify the focal moderator and predicted effect without a redundant group', {
    for(family in names(prediction_names)) {
        a <- prediction_make(family);a$run();t <- a$results$predictionTable
        expect_true(t$visible,info=family);expect_equal(t$rowCount,5L)
        expect_identical(t$columns$at$title,paste0('value','\u1d43'))
        expect_identical(t$columns$estimate$title,'effect')
        expect_false(t$columns$group$visible)
        expect_false(any(vapply(t$state$rows,function(r)'group' %in% names(r),FALSE)))
        expect_match(prediction_notes(t),paste0('\u1d43 Prediction moderator: mod.'),fixed=TRUE)
        expect_match(prediction_notes(t),'Effect scale:',fixed=TRUE)
        expect_true(t$columns$piLower$visible);expect_true(t$columns$piUpper$visible)
        native <- stats::predict(a$results$state$context$fit,newmods=matrix(seq(1,13,length.out=5),ncol=1))
        for(pair in list(c('estimate','pred'),c('lower','ci.lb'),c('upper','ci.ub'),c('piLower','pi.lb'),c('piUpper','pi.ub')))
            expect_equal(vapply(t$state$rows,`[[`,0,pair[1]),as.numeric(native[[pair[2]]]),tolerance=1e-10)
    }
})

test_that('Multiple moderators have the same focal, grouping and fixed conditions in graph and table', {
    for(family in names(prediction_names)) {
        a <- prediction_make(family,list(moderator=c('mod','group','other'),quadraticModerators='mod',
            moderatorInteractions=list(c('mod','group'))));a$run()
        t <- a$results$predictionTable;v <- prediction_value(a)
        p <- prediction_service('mzSynthesisPredictionPayload')(v,a$options)
        expect_identical(p$text$xlabel,'mod');expect_match(p$text$ylabel,'Predicted effect',fixed=TRUE)
        for(text in c('Prediction moderator: mod.','group =','other =')) {
            expect_match(prediction_notes(t),text,fixed=TRUE)
            expect_match(p$text$note,text,fixed=TRUE)
        }
        expect_false(t$columns$group$visible)
        expect_match(p$text$note,'Prediction intervals are not shown in this plot.',fixed=TRUE)
        expect_equal(p$series[[1]]$y,vapply(t$state$rows,`[[`,0,'estimate'))
        expect_equal(p$series[[2]]$y,vapply(t$state$rows,`[[`,0,'lower'))
        expect_equal(p$series[[3]]$y,vapply(t$state$rows,`[[`,0,'upper'))
        fit <- serialize(a$results$state$context$fit,NULL)
        for(by in c('group','other','')) {
            flag <- a$options$option('predictionBy');flag$value <- if(nzchar(by))by else NULL
            a$run();v <- prediction_value(a);p <- prediction_service('mzSynthesisPredictionPayload')(v,a$options)
            expect_identical(a$results$predictionTable$columns$group$visible,nzchar(by))
            if(nzchar(by)) {
                expect_match(prediction_notes(a$results$predictionTable),paste0('Grouping moderator: ',by,'.'),fixed=TRUE)
                expect_match(p$text$note,paste0('Grouping moderator: ',by,'.'),fixed=TRUE)
                expect_false(any(startsWith(vapply(a$results$predictionTable$state$rows,`[[`,'','group'),paste0(by,' = '))))
                expect_identical(names(a$results$predictionTable$columns)[1],'group')
                expect_true(a$results$predictionTable$columns$group$combineBelow)
                expect_true(all(startsWith(vapply(p$series[seq(1,length(p$series),3)],`[[`,'','label'),paste0(by,' = '))))
            }
            expect_identical(serialize(a$results$state$context$fit,NULL),fit)
        }
        # Cambia il focale: grafico e nota devono seguire la scelta, senza testo precedente.
        flag <- a$options$option('predictionModerator');flag$value <- 'other';a$run()
        p <- prediction_service('mzSynthesisPredictionPayload')(prediction_value(a),a$options)
        expect_identical(p$text$xlabel,'other')
        expect_match(prediction_notes(a$results$predictionTable),'Prediction moderator: other.',fixed=TRUE)
        expect_false(grepl('Prediction moderator: mod.',prediction_notes(a$results$predictionTable),fixed=TRUE))
    }
})

test_that('Current presentation replaces legacy headers and survives native save and reload in seven models', {
    for(family in names(prediction_names)) {
        path <- tempfile();on.exit(unlink(path),add=TRUE)
        args <- list(moderator=c('mod','group'),predictionBy='group')
        a <- prediction_make(family,args);a$.setStatePathSource(function()path);a$run()
        state <- a$results$state
        state$presentation$predictionTable$columns$at$title <- 'Moderator value'
        state$presentation$predictionTable$columns$estimate$title <- 'Legacy scale title'
        a$results$setState(state);a$.save()
        b <- prediction_make(family,args);b$.setStatePathSource(function()path)
        b$init();b$.load();b$postInit()
        expect_identical(b$results$predictionTable$columns$estimate$title,'effect')
        expect_identical(b$results$predictionTable$columns$at$title,paste0('value','\u1d43'))
        expect_true(b$results$predictionTable$columns$group$visible)
        b$run();expect_equal(b$results$predictionTable$state$rows,a$results$predictionTable$state$rows)
        flag <- b$options$option('predictionBy');flag$value <- NULL;b$run()
        expect_false(b$results$predictionTable$columns$group$visible)
    }
})

test_that('Fixed-effect tables hide unavailable prediction limits in all seven models', {
    for(family in names(prediction_names)) {
        a <- prediction_make(family,list(method='FE',level=90));a$run();t <- a$results$predictionTable
        expect_true(t$columns$lower$visible);expect_true(t$columns$upper$visible)
        expect_false(t$columns$piLower$visible);expect_false(t$columns$piUpper$visible)
        expect_identical(t$columns$lower$superTitle,'90% CI')
    }
})

test_that('Categorical focal moderators have named rows and separate confidence bars in seven plots', {
    for(family in names(prediction_names)) {
        a <- prediction_make(family,list(moderator=c('mod','group','other'),predictionModerator='group'))
        a$run();v <- prediction_value(a);p <- prediction_service('mzSynthesisPredictionPayload')(v,a$options)
        expect_equal(a$results$predictionTable$rowCount,2L)
        expect_match(prediction_notes(a$results$predictionTable),'Prediction moderator: group.',fixed=TRUE)
        expect_match(p$text$note,'Points: predicted effects; vertical bars:',fixed=TRUE)
        expect_identical(p$text$xlabel,'group')
        expect_true(p$series[[1]]$points)
        expect_equal(p$xLabels,levels(a$results$state$context$fit$data$mod2))
        expect_equal(length(p$series),3L)
        for(i in 2:3)expect_equal(diff(p$series[[i]]$x),0)
        expect_equal(p$series[[1]]$y,vapply(a$results$predictionTable$state$rows,`[[`,0,'estimate'))
    }
})

test_that('Legacy ungrouped rows migrate before run without recalculating predictions', {
    for(family in names(prediction_names)) {
        a <- prediction_make(family,list(moderator=c('mod','group','other')));a$run()
        value <- prediction_value(a);cached <- a$results$roadmapState$state
        cached$predictionVersion <- 1L;cached$entries$predictions$value$by <- NULL
        a$results$roadmapState$setState(cached)
        a$results$predictionTable$setState(list(rows=value$rows,note=value$note,columnPolicy=1L,missingPolicy=1L))
        state <- a$results$state
        state$presentation$predictionTable$columns$estimate$title <- 'Legacy effect scale'
        state$presentation$predictionTable$columns$at$title <- 'Moderator value'
        a$results$setState(state)
        trace('predict.rma',where=asNamespace('metafor'),print=FALSE,tracer=quote(stop('unexpected prediction')))
        error <- NULL
        tryCatch(prediction_service('mzSynthesisRestorePresentation')(a$results,a$options),
            error=function(e)error <<- e,finally=untrace('predict.rma',where=asNamespace('metafor')))
        expect_null(error)
        expect_false(a$results$predictionTable$columns$group$visible)
        expect_identical(a$results$predictionTable$columns$estimate$title,'effect')
        expect_match(prediction_notes(a$results$predictionTable),'Prediction moderator: mod.',fixed=TRUE)
        expect_false(a$results$predictionPlot$visible)
        expect_equal(vapply(a$results$predictionTable$state$rows,`[[`,0,'estimate'),vapply(value$rows,`[[`,0,'estimate'))
        a$run();expect_equal(a$results$roadmapState$state$predictionVersion,2L)
        expect_true(a$results$predictionPlot$visible)
    }
})

test_that('Translated descriptions preserve user variable names and moderator roles in seven models', {
    dictionary <- c('Moderator\nvalue'='Moderatore\nvalore','Predicted\neffect'='Effetto\npredetto',
        'Combination'='Combinazione','Prediction moderator: {moderator}.'='Moderatore focale: {moderator}.',
        'Grouping moderator: {moderator}.'='Moderatore di raggruppamento: {moderator}.',
        'Effect scale: {scale}.'='Scala dell\'effetto: {scale}.',
        'Predicted effect ({scale})'='Effetto predetto ({scale})',
        'Other moderators held at:'='Altri moderatori mantenuti a:')
    translate <- function(text)if(text %in% names(dictionary))unname(dictionary[text]) else text
    d <- prediction_data();names(d)[names(d)=='mod'] <- 'Età media'
    for(family in names(prediction_names)) {
        a <- prediction_make(family,list(moderator=c('Età media','group','other'),predictionModerator='Età media',
            predictionBy='group'),d);a$run()
        options <- list(translate=translate,predictionModerator='Età media',predictionBy='group',predictionPoints=5L,
            level=95,backTransform=FALSE)
        value <- prediction_service('mzSynthesisPredictions')(a$results$state$context,a$results$state$key,options)
        prediction_service('mzSynthesisPredictionTable')(a$results,value,options)
        p <- prediction_service('mzSynthesisPredictionPayload')(value,options)
        expect_identical(a$results$predictionTable$columns$estimate$title,'predetto')
        expect_identical(a$results$predictionTable$columns$at$title,paste0('valore','\u1d43'))
        expect_match(prediction_notes(a$results$predictionTable),'Moderatore focale: Età media.',fixed=TRUE)
        expect_match(p$text$note,'Moderatore focale: Età media.',fixed=TRUE)
        expect_match(p$text$note,'Moderatore di raggruppamento: group.',fixed=TRUE)
        expect_match(p$text$note,'Altri moderatori mantenuti a: other =',fixed=TRUE)
        expect_identical(p$text$xlabel,'Età media')
        expect_match(p$text$ylabel,'Effetto predetto',fixed=TRUE)
    }
})

test_that('Changing language cannot restore stale prediction descriptions before run', {
    original <- Sys.getenv('LANGUAGE',unset=NA_character_)
    restore <- function()if(is.na(original))Sys.unsetenv('LANGUAGE') else Sys.setenv(LANGUAGE=original)
    on.exit(restore(),add=TRUE)
    for(family in names(prediction_names)) {
        restore();a <- prediction_make(family,list(moderator=c('mod','group','other')));a$run()
        fit <- serialize(a$results$state$context$fit,NULL)
        Sys.setenv(LANGUAGE='zz_PREDICTION_TEST')
        prediction_service('mzSynthesisRestorePresentation')(a$results,a$options)
        expect_false(a$results$predictionTable$visible)
        expect_false(a$results$predictionPlot$visible)
        a$run()
        expect_true(a$results$predictionTable$visible);expect_true(a$results$predictionPlot$visible)
        expect_identical(a$results$roadmapState$state$entries$predictions$signature$locale,
            prediction_service('mzSynthesisLocaleKey')())
        expect_identical(serialize(a$results$state$context$fit,NULL),fit)
    }
})
