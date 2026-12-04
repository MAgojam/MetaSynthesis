test_that('Classic significance contours pass the zero null to real metafor', {
    actualFunnel <- metafor::funnel
    captured <- NULL
    # La spy registra gli argomenti e chiama comunque la funzione metafor reale.
    testthat::local_mocked_bindings(funnel=function(x,...) {
        captured <<- list(...)
        actualFunnel(x,...)
    },.package='metafor')
    grDevices::pdf(NULL,width=8,height=6)
    on.exit(grDevices::dev.off(),add=TRUE)
    for(family in names(mz_specs))for(moderator in list(character(),'mod')) {
        model <- mz_fit_model(family,extra=list(moderator=moderator))
        before <- serialize(model$context,NULL)
        for(axis in c('sei','vi'))for(inverse in c(FALSE,TRUE))for(contours in c(FALSE,TRUE)) {
            options <- utils::modifyList(model$options,list(yaxis=axis,yaxisInv=inverse,
                enhanceFunnel=contours,backTransform=FALSE))
            expect_true(mz_service('mzSynthesisFunnel')(model$context,95,
                measure=model$key$measure,options=options))
            if(contours) {
                expect_identical(captured$refline,0)
                expect_identical(captured$level,c(90,95,99))
                expect_true(captured$legend)
            } else {
                expect_null(captured$refline)
                expect_null(captured$level)
            }
        }
        expect_identical(serialize(model$context,NULL),before)
    }
})
