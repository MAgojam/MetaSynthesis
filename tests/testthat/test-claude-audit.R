test_that('Labbe follows the actual continuity policy and migrates only its own cache', {
    d <- mz_model_data()
    d$ai[1] <- 0; d$ci[2] <- 0
    d$ai[3] <- d$ci[3] <- 0
    d$bi[4] <- d$di[4] <- 0
    for(measure in c('OR','RR','RD','AS'))for(to in c('all','only0','none')) {
        o <- mz_test_options('dichotomous',study='study',ai='ai',bi='bi',ci='ci',di='di',
            measureDich=measure,continuityAdd=.25,continuityTo=to,dropDoubleZero=FALSE,
            labbePlotShow=TRUE,forest=FALSE,method='FE')
        a <- mz_test_analysis(o,d,analysisId=91L);a$run()
        expect_true(a$results$model$visible,info=paste(measure,to))
        actual <- a$results$classicState$state$entries$labbe$value
        expect_null(actual$mzError,info=paste(measure,to))
        expect_equal(as.numeric(actual$yi),a$results$state$context$yi,tolerance=1e-10)
        expect_equal(as.numeric(actual$vi),a$results$state$context$vi,tolerance=1e-10)
        cache <- a$results$classicState$state;cache$labbeVersion <- NULL
        cache$entries$labbe$value$yi[] <- 999
        a$results$classicState$setState(cache)
        a$.__enclos_env__$private$.cache$context$auditProof <- 'same-fit'
        a$run()
        expect_identical(a$results$state$context$auditProof,'same-fit')
        expect_equal(as.numeric(a$results$classicState$state$entries$labbe$value$yi),
            a$results$state$context$yi,tolerance=1e-10)
    }
})

test_that('Model df is numeric for native t inference and hidden for z in all seven analyses', {
    ns <- asNamespace('MetaSynthesis');d <- mz_model_data()
    d$mean <- d$m1i;d$sd <- d$sd1i;d$n <- d$n1i
    for(name in c(mz_analysis_names,singleMean='mzSingleMean'))for(inference in c('z','t','knha','adhoc')) {
        family <- names(c(mz_analysis_names,singleMean='mzSingleMean'))[
            match(name,c(mz_analysis_names,singleMean='mzSingleMean'))]
        args <- if(family=='singleMean')list(mean='mean',sd='sd',n='n') else as.list(mz_specs[[family]]$vars)
        o <- do.call(get(paste0(name,'Options'),ns)$new,
            c(list(study='study',forest=FALSE,test=inference,moderator='mod'),args))
        a <- get(paste0(name,'Class'),ns)$new(options=o,data=d,analysisId=92L);a$run()
        expect_true(a$results$model$visible,info=paste(name,inference))
        rows <- a$results$model$state$rows
        if(inference=='z') {
            expect_false(a$results$model$columns$df$visible)
            expect_true(all(vapply(rows,function(x)is.na(x$df),logical(1))))
        } else {
            expect_true(a$results$model$columns$df$visible)
            expect_equal(vapply(rows,`[[`,0.0,'df'),rep(a$results$state$context$fit$ddf,length(rows)))
        }
    }
})

test_that('Unrecognised RoB ratings are identified safely and differ from genuinely missing ratings', {
    options <- list(modelType='generic',robDomains='D1',translate=identity)
    d <- data.frame(D1=c('low','tbd','<script>bad</script>',NA,''))
    rob <- mz_service('mzSynthesisRobCollect')(list(rows=1:5),options,d,requested=TRUE)
    expect_identical(rob$values[[1]],c('low','na','na','na','na'))
    expect_length(rob$notes,1L)
    expect_match(rob$notes,'2 unrecognised values in D1',fixed=TRUE)
    expect_match(rob$notes,'tbd',fixed=TRUE)
    expect_match(rob$notes,'&lt;script&gt;',fixed=TRUE)
    expect_false(grepl('<script>',rob$notes,fixed=TRUE))
})

test_that('The validated engine list records the exact SJ2 compatibility boundary', {
    expect_identical(mz_service('mzSynthesisVerifiedMetafor'),'5.2.1')
    expect_true(as.character(utils::packageVersion('metafor')) %in% mz_service('mzSynthesisVerifiedMetafor'))
})


test_that('Likelihood uses actual curve density and restores the selected native mode', {
    policy <- mz_service('mzSynthesisImageMode')
    expect_identical(policy('likelihood',99L),'vector')
    expect_identical(policy('likelihood',100L),'raster')
    expect_identical(policy('gosh',13L),'raster')
    for(name in 'influence') {
        expect_identical(policy(name,999L),'vector')
        expect_identical(policy(name,1000L),'raster')
    }
    for(name in c('qq','radial','scatter','baujat'))expect_identical(policy(name,1000L),'vector')
    ns <- asNamespace('MetaSynthesis');base <- mz_model_data()
    base$mean <- base$m1i;base$sd <- base$sd1i;base$n <- base$n1i
    for(family in names(c(mz_analysis_names,singleMean='mzSingleMean'))) {
        name <- c(mz_analysis_names,singleMean='mzSingleMean')[[family]]
        d <- base[rep(seq_len(nrow(base)),length.out=100L),];d$study <- paste0('Study ',1:100)
        args <- if(family=='singleMean')list(mean='mean',sd='sd',n='n') else as.list(mz_specs[[family]]$vars)
        o <- do.call(get(paste0(name,'Options'),ns)$new,c(list(study='study',forest=FALSE,lhPlotShow=TRUE),args))
        make <- function(data)get(paste0(name,'Class'),ns)$new(options=o,data=data,analysisId=93L)
        a <- make(d);a$run();expect_true(a$results$model$visible,info=family)
        # Cento curve da mille punti non superano il budget vettoriale,
        # indipendentemente dal numero di valori esclusi dai limiti nativi.
        expect_identical(a$results$likelihood$mode,'vector')
        path <- tempfile(fileext='.bin');on.exit(unlink(path),add=TRUE)
        a$.setStatePathSource(function()path);a$.save()
        b <- make(d);b$.setStatePathSource(function()path);b$init();b$.load();b$postInit()
        expect_identical(b$results$likelihood$mode,'vector')
        c <- make(base);c$run();expect_identical(c$results$likelihood$mode,'vector')
    }
})


test_that('Standalone diagnostic errors use the explicit translator without a backend self', {
    translate <- function(text,...)paste0('IT: ',text)
    expect_error(mz_service('mzSynthesisXY')('test','Test','x','y',list(),'Note',mzTranslate=translate),
        'IT: No finite coordinates are available for this plot.',fixed=TRUE)
    derived <- mz_service('mzSynthesisDerived')
    local <- new.env(parent=environment(derived))
    local$mzSynthesisVerifiedMetafor <- character()
    environment(derived) <- local
    expect_error(derived('influence',NULL,list(method='SJ2'),mzTranslate=translate),
        'IT: SJ2 diagnostic adapters require revalidation for this metafor version; choose a native estimator.',fixed=TRUE)
})

# La migrazione del motore ricalcola il fit, senza cambiare opzioni o altre istanze.
test_that('All seven backends invalidate pre-29 engine caches and reuse current fits', {
    ns <- asNamespace('MetaSynthesis');d <- mz_model_data()
    d$mean <- d$m1i;d$sd <- d$sd1i;d$n <- d$n1i
    for(name in c(mz_analysis_names,singleMean='mzSingleMean')) {
        family <- names(c(mz_analysis_names,singleMean='mzSingleMean'))[
            match(name,c(mz_analysis_names,singleMean='mzSingleMean'))]
        vars <- if(family=='singleMean')list(mean='mean',sd='sd',n='n') else as.list(mz_specs[[family]]$vars)
        o <- do.call(get(paste0(name,'Options'),ns)$new,c(list(study='study',forest=FALSE),vars))
        a <- get(paste0(name,'Class'),ns)$new(options=o,data=d,analysisId=93L);a$run()
        expect_true(a$results$model$visible,info=name)
        cache <- a$.__enclos_env__$private$.cache
        expect_identical(cache$key$engineVersion,2L,info=name)
        expect_identical(cache$key$metaforVersion,as.character(packageVersion('metafor')),info=name)
        estimate <- as.numeric(cache$context$fit$b)
        cache$key$engineVersion <- NULL;cache$key$metaforVersion <- NULL
        cache$context$obsoleteProof <- TRUE
        a$.__enclos_env__$private$.cache <- cache;a$run()
        expect_null(a$results$state$context$obsoleteProof,info=name)
        expect_equal(as.numeric(a$results$state$context$fit$b),estimate,info=name)
        a$.__enclos_env__$private$.cache$context$currentProof <- TRUE;a$run()
        expect_true(a$results$state$context$currentProof,info=name)
        expect_identical(o$study,'study',info=name)
    }
})

# Isola la politica del formato dai mille rifit nativi di influence.
test_that('All seven backends persist large diagnostic raster mode and restore small vectors', {
    ns <- asNamespace('MetaSynthesis');base <- mz_model_data()
    base$mean <- base$m1i;base$sd <- base$sd1i;base$n <- base$n1i
    native <- get('mzSynthesisDerived',ns)
    calls <- 0L
    testthat::local_mocked_bindings(mzSynthesisDerived=function(kind,...) {
        if(kind=='influence') {calls <<- calls+1L;return(list(formatFixture=TRUE))}
        native(kind,...)
    },.package='MetaSynthesis')
    for(family in names(c(mz_analysis_names,singleMean='mzSingleMean'))) {
        name <- c(mz_analysis_names,singleMean='mzSingleMean')[[family]]
        d <- base[rep(seq_len(nrow(base)),length.out=1000L),];d$study <- paste0('Study ',1:1000)
        vars <- if(family=='singleMean')list(mean='mean',sd='sd',n='n') else as.list(mz_specs[[family]]$vars)
        o <- do.call(get(paste0(name,'Options'),ns)$new,
            c(list(study='study',forest=FALSE,method='FE',infDiagPlotShow=TRUE),vars))
        make <- function(data)get(paste0(name,'Class'),ns)$new(options=o,data=data,analysisId=94L)
        a <- make(d);a$run()
        expect_true(a$results$model$visible,info=family)
        expect_identical(a$results$influence$mode,'raster',info=family)
        expect_identical(a$results$influence$state$renderMode,'raster',info=family)
        fitted <- serialize(a$results$state$context$fit,NULL)
        legacy <- a$results$influence$state;legacy$renderMode <- 'vector'
        a$results$influence$setState(legacy);a$results$influence$setMode('vector')
        a$results$influence$.setPath('older.svg');a$results$influence$.setPlot('older-plot')
        a$run()
        expect_identical(a$results$influence$mode,'raster',info=family)
        expect_null(a$results$influence$filePath,info=family)
        expect_null(a$results$influence$.__enclos_env__$private$.plot,info=family)
        expect_identical(serialize(a$results$state$context$fit,NULL),fitted,info=family)
        path <- tempfile(fileext='.bin');on.exit(unlink(path),add=TRUE)
        a$.setStatePathSource(function()path);a$.save()
        b <- make(d);b$.setStatePathSource(function()path);b$init();b$.load();b$postInit()
        expect_identical(b$results$influence$mode,'raster',info=family)
        a$run();expect_identical(a$results$influence$mode,'raster',info=family)
        c <- make(base);c$run();expect_identical(c$results$influence$mode,'vector',info=family)
        scatterOptions <- do.call(get(paste0(name,'Options'),ns)$new,
            c(list(study='study',forest=FALSE,method='FE',scatterPlotShow=TRUE,moderator='mod'),vars))
        makeScatter <- function(data)get(paste0(name,'Class'),ns)$new(options=scatterOptions,data=data,analysisId=95L)
        largeScatter <- makeScatter(d);largeScatter$run()
        expect_true(largeScatter$results$scatter$visible,info=family)
        expect_identical(largeScatter$results$scatter$mode,'vector',info=family)
        smallScatter <- makeScatter(base);smallScatter$run()
        expect_identical(smallScatter$results$scatter$mode,'vector',info=family)
    }
    expect_identical(calls,14L)
})
