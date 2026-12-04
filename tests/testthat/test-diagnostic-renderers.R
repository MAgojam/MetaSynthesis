test_that('Baujat labels and Points use supported native symbols and preserve coordinates', {
    actual <- mz_service('mzSynthesisDerived');captured <- points <- NULL
    render <- mz_service('mzSynthesisBaujatPlot')
    env <- new.env(parent=environment(render))
    env$mzSynthesisDerived <- function(...) {
        captured <<- list(...);points <<- actual(...);invisible(points)
    }
    environment(render) <- env
    grDevices::pdf(NULL,width=6,height=5);on.exit(grDevices::dev.off(),add=TRUE)
    for(family in names(mz_specs))for(method in c('FE','REML'))for(moderator in list(character(),'mod')) {
        model <- mz_fit_model(family,extra=list(method=method,moderator=moderator))
        fields <- c('yi','vi','beta','se','ci.lb','ci.ub','tau2','I2','QE','QEp','X')
        before <- model$context$fit[fields]
        native <- metafor::baujat(model$context$fit)
        for(symbol in c('ids','slab','pch'))for(grid in c(FALSE,TRUE)) {
            o <- utils::modifyList(model$options,list(baujatPlotSymbol=symbol,baujatPlotGrid=grid))
            expect_true(render(model$context,model$key,o))
            expect_identical(captured$symbol,if(symbol=='pch')19 else symbol)
            expect_identical(captured$grid,grid)
            expect_equal(points,native,tolerance=1e-10)
            expect_identical(model$context$fit[fields],before)
        }
    }
})

test_that('Likelihood uses native OR or normal likelihood and the untransformed pooled reference', {
    actual <- metafor::llplot;actualLine <- graphics::abline
    captured <- line <- NULL
    testthat::local_mocked_bindings(llplot=function(...) {
        captured <<- list(...);actual(...)
    },.package='metafor')
    testthat::local_mocked_bindings(abline=function(...) {
        args <- list(...);if(identical(args$col,'firebrick'))line <<- args
        actualLine(...)
    },.package='graphics')
    grDevices::pdf(NULL,width=6,height=4.5);on.exit(grDevices::dev.off(),add=TRUE)
    for(family in names(mz_specs))for(moderator in list(character(),'mod')) {
        extra <- utils::modifyList(if(family=='dichotomous')list(measureDich='OR')else list(),list(moderator=moderator))
        model <- mz_fit_model(family,extra=extra)
        before <- serialize(model$context,NULL)
        line <- NULL
        expect_true(mz_service('mzSynthesisLikelihoodPlot')(model$context,model$key,model$options))
        if(length(moderator))expect_null(line) else expect_equal(line$v,as.numeric(model$context$fit$b))
        expect_identical(captured$refline,NA);expect_equal(captured$lwd,1)
        if(family=='dichotomous') {
            expect_identical(captured$measure,'OR')
            expect_equal(captured$ai,model$context$inputs$ai)
            expect_equal(captured$ci,model$context$inputs$ci)
        } else {
            expect_identical(captured$measure,'GEN')
            expect_equal(captured$yi,model$context$yi);expect_equal(captured$vi,model$context$vi)
        }
        expect_identical(serialize(model$context,NULL),before)
    }
})
