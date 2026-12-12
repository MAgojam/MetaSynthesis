test_that('Scatter, TOST and p-curve refresh legacy images without repeating computations', {
    ns <- asNamespace('MetaSynthesis')
    native <- mz_test_options(modelType='generic')
    classic <- mz_service('mzSynthesisClassic')
    for (name in c('scatter','tost','pcurve')) {
        data <- mz_model_data();data$vi <- .01
        p <- rep(c(.002,.008,.015,.023,.031,.044,.2),length.out=nrow(data))
        data$yi <- stats::qnorm(p/2,lower.tail=FALSE)*sqrt(data$vi)
        extra <- list(backTransform=FALSE,tostLower=-2,tostUpper=2,tostAlpha=.05,
            scatterPlotShow=FALSE,leave1outTableShow=FALSE,leave1outPlotShow=FALSE,
            cumulativeTableShow=FALSE,cumulativePlotShow=FALSE)
        extra[[switch(name,scatter='scatterPlotShow',tost='tostPlotShow',pcurve='pcurvePlotShow')]] <- TRUE
        if(name=='scatter')extra$moderator <- 'mod'
        model <- mz_fit_model('generic',data,extra)
        results <- mz_test_results(options=native)
        state <- list(key=model$key,context=model$context)
        classic(results,model$options,state,data)
        image <- results$get(name)
        expect_true(image$visible,info=name)
        version <- if(name=='pcurve')2L else 1L
        expect_identical(image$state$renderVersion,version,info=name)
        before <- results$classicState$state
        fit <- serialize(model$context$fit,NULL)
        legacy <- image$state;legacy$renderVersion <- NULL
        image$setState(legacy);image$.setPath('older.svg');image$.setPlot('older-plot')
        classic(results,model$options,state,data)
        expect_null(image$filePath)
        expect_null(image$.__enclos_env__$private$.plot)
        expect_identical(image$state$renderVersion,version)
        expect_identical(results$classicState$state,before)
        expect_identical(serialize(model$context$fit,NULL),fit)
        image$.setPath('corrected.svg')
        classic(results,model$options,state,data)
        expect_identical(image$filePath,'corrected.svg')
        expect_identical(results$classicState$state,before)
    }
})
