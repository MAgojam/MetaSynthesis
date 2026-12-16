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
    expect_identical(mz_service('mzSynthesisVerifiedMetafor'),'5.0.1')
    expect_true(as.character(utils::packageVersion('metafor')) %in% mz_service('mzSynthesisVerifiedMetafor'))
})


test_that('Likelihood switches format at the size boundary and restores the native mode', {
    policy <- mz_service('mzSynthesisImageMode')
    expect_identical(policy('likelihood',99L),'vector')
    expect_identical(policy('likelihood',100L),'raster')
    expect_identical(policy('gosh',13L),'raster')
    for(name in c('qq','radial','scatter','influence','baujat'))expect_identical(policy(name,1000L),'vector')
    ns <- asNamespace('MetaSynthesis');base <- mz_model_data()
    base$mean <- base$m1i;base$sd <- base$sd1i;base$n <- base$n1i
    for(family in names(c(mz_analysis_names,singleMean='mzSingleMean'))) {
        name <- c(mz_analysis_names,singleMean='mzSingleMean')[[family]]
        d <- base[rep(seq_len(nrow(base)),length.out=100L),];d$study <- paste0('Study ',1:100)
        args <- if(family=='singleMean')list(mean='mean',sd='sd',n='n') else as.list(mz_specs[[family]]$vars)
        o <- do.call(get(paste0(name,'Options'),ns)$new,c(list(study='study',forest=FALSE,lhPlotShow=TRUE),args))
        make <- function(data)get(paste0(name,'Class'),ns)$new(options=o,data=data,analysisId=93L)
        a <- make(d);a$run();expect_true(a$results$model$visible,info=family)
        expect_identical(a$results$likelihood$mode,'raster')
        path <- tempfile(fileext='.bin');on.exit(unlink(path),add=TRUE)
        a$.setStatePathSource(function()path);a$.save()
        b <- make(d);b$.setStatePathSource(function()path);b$init();b$.load();b$postInit()
        expect_identical(b$results$likelihood$mode,'raster')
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
