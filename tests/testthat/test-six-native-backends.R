test_that('All six native backends own their options, Results and numerical caches', {
    analyses <- list();expected <- list()
    for(i in seq_along(mz_analysis_names)) {
        family <- names(mz_analysis_names)[i]
        args <- c(list(modelType=family,study='study',forest=FALSE),as.list(mz_specs[[family]]$vars),
            list(measureDich='RR',measureMeans='SMD',measureCor='ZCOR',measureAlpha='ARAW',measureProp='PR'))
        options <- do.call(mz_test_options,args)
        analysis <- mz_test_analysis(options,mz_model_data(),analysisId=i,datasetId='six-native-backends')
        analysis$run()
        analyses[[family]] <- analysis
        native <- mz_fit_model(family)$context$fit
        actual <- analysis$results$state$context$fit
        expect_identical(analysis$results$state$key$family,family)
        for(name in c('beta','se','ci.lb','ci.ub','tau2','I2','QE','QEp'))
            expect_equal(actual[[name]],native[[name]],tolerance=1e-10)
        expect_false('modelPresence' %in% analysis$results$itemNames)
        expect_false(options$has('modelSettings'))
        expect_false(options$has('completedModels'))
        expected[[family]] <- serialize(analysis$results$state,NULL)
        response <- analysis$asProtoBuf(includeState=TRUE)
        expect_identical(response$name,unname(mz_analysis_names[[family]]))
        expect_equal(response$analysisId,i)
    }
    # Cambiare un modello non deve alterare le opzioni o il fit salvato di un altro.
    level <- analyses$dichotomous$options$option('level');level$value <- 90
    analyses$dichotomous$run()
    for(family in setdiff(names(analyses),'dichotomous')) {
        expect_equal(analyses[[family]]$options$level,95)
        expect_identical(serialize(analyses[[family]]$results$state,NULL),expected[[family]])
    }
    # Rimuovere una singola analisi nativa preserva tutte le altre istanze.
    analyses$correlations <- NULL
    expect_length(analyses,5L)
    for(family in c('means','reliability','proportions','generic'))
        expect_identical(serialize(analyses[[family]]$results$state,NULL),expected[[family]])
})

test_that('Native plot callbacks resolve shared services and render for all six backends', {
    ns <- asNamespace('MetaSynthesis')
    grDevices::pdf(NULL,width=14,height=12)
    on.exit(grDevices::dev.off(),add=TRUE)
    for(family in names(mz_analysis_names)) {
        args <- c(list(modelType=family,study='study',forest=TRUE,funnel=TRUE,
            infDiagPlotShow=TRUE,infQQPlotShow=TRUE,lhPlotShow=TRUE,
            radialPlotShow=TRUE,baujatPlotShow=TRUE,
            leave1outPlotShow=TRUE,cumulativePlotShow=TRUE),
            as.list(mz_specs[[family]]$vars))
        if(family=='dichotomous')args$labbePlotShow <- TRUE
        analysis <- mz_test_analysis(do.call(mz_test_options,args),mz_model_data())
        callbacks <- analysis$.__enclos_env__$private
        for(name in c('.mzForest','.mzFunnel','.mzClassic')) {
            # Verifica le funzioni richiamate sul backend nativo effettivo, non soltanto
            # i renderer condivisi, per prevenire la regressione delle conversioni.
            calls <- all.names(body(callbacks[[name]]),functions=TRUE,unique=TRUE)
            for(callee in calls[startsWith(calls,'mz')])
                expect_true(exists(callee,envir=ns,mode='function',inherits=TRUE),
                    info=paste(family,name,callee))
        }
        analysis$run()
        expect_false(is.null(analysis$results$state$context),info=family)
        for(name in c('forest','funnel','influence','qq','likelihood','radial','baujat','loo','cumulative',
            if(family=='dichotomous')'labbe')) {
            image <- analysis$results$get(name)
            expect_true(image$visible,info=paste(family,name))
            callback <- callbacks[[switch(name,forest='.mzForest',funnel='.mzFunnel','.mzClassic')]]
            expect_no_error(callback(image,NULL,NULL))
        }
    }
})

test_that('Two native instances of the same model also have independent state', {
    args <- list(modelType='generic',study='study',yi='yi',vi='vi',forest=FALSE)
    first <- mz_test_analysis(do.call(mz_test_options,args),mz_model_data(),analysisId=1L)
    second <- mz_test_analysis(do.call(mz_test_options,args),mz_model_data(),analysisId=2L)
    first$run();second$run()
    saved <- serialize(second$results$state,NULL)
    option <- first$options$option('method');option$value <- 'FE';first$run()
    expect_equal(first$results$state$context$fit$tau2,0)
    expect_identical(second$options$method,'REML')
    expect_identical(serialize(second$results$state,NULL),saved)
})
