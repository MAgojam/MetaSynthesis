test_that('GOSH calculation and Classic presentation retain metafor subset results', {
    actualPlot <- graphics::plot
    captured <- NULL
    testthat::local_mocked_bindings(plot=function(x,...) {
        if(inherits(x,'gosh.rma'))captured <<- c(list(x=x),list(...))
        actualPlot(x,...)
    },.package='base')
    grDevices::pdf(NULL,width=6,height=5)
    on.exit(grDevices::dev.off(),add=TRUE)
    for(family in names(mz_specs)) {
        model <- mz_fit_model(family)
        value <- mz_service('mzSynthesisDerived')('gosh',model$context$fit,model$key,
            subsets=128,progbar=FALSE,seed=20261129L)
        native <- metafor::gosh(model$context$fit,subsets=128,progbar=FALSE,seed=20261129L)
        expect_identical(value$incl,native$incl)
        expect_equal(value$res,native$res,tolerance=1e-10)
        before <- serialize(value,NULL)
        for(het in c('I2','H2','QE','tau2','tau'))for(out in c(0L,1L,14L)) {
            options <- utils::modifyList(model$options,list(goshPlotHet=het,goshPlotOut=out))
            expect_true(mz_service('mzSynthesisGoshPlot')(value,model$context,model$key,options))
            expect_equal(captured$breaks,50)
            expect_identical(captured$het,het)
            expect_identical(captured$x$measure,model$key$measure)
            expect_identical(captured$x$res,value$res)
            expect_identical(captured$x$incl,value$incl)
            if(out==1L) {
                expect_identical(captured$out,1L)
                expect_identical(captured$col,c('#3E6DA9','#E87352'))
            } else {
                expect_null(captured$out)
                expect_identical(captured$col,'#3E6DA9')
            }
            if(family!='dichotomous') {
                expect_equal(captured$las,1);expect_identical(captured$bty,'l')
            }
            expect_identical(serialize(value,NULL),before)
        }
    }
})
