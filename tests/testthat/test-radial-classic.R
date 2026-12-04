test_that('Radial points and pooled line retain native analysis-scale geometry', {
    actualRadial <- utils::getS3method('radial','rma',envir=asNamespace('metafor'))
    actualAbline <- graphics::abline
    captured <- points <- line <- geometry <- lineGeometry <- NULL
    observer <- new.env(parent=environment(actualRadial))
    observer$points <- function(...) {
        geometry <<- graphics::par(c('usr','plt'))
        graphics::points(...)
    }
    environment(actualRadial) <- observer
    testthat::local_mocked_bindings(radial=function(x,...) {
        captured <<- list(...);points <<- actualRadial(x,...);invisible(points)
    },.package='metafor')
    testthat::local_mocked_bindings(abline=function(...) {
        args <- list(...)
        if(identical(args$col,'firebrick')) {
            line <<- args;lineGeometry <<- graphics::par(c('usr','plt'))
        }
        actualAbline(...)
    },.package='graphics')
    grDevices::pdf(NULL,width=6,height=5);on.exit(grDevices::dev.off(),add=TRUE)
    settings <- list(
        dichotomous=list(list(measureDich='OR'),list(measureDich='RD')),
        correlations=list(list(measureCor='ZCOR')),
        reliability=list(list(measureAlpha='AHW'),list(measureAlpha='ABT')),
        means=list(list(measureMeans='ROM'),list(measureMeans='SMD')),
        proportions=list(list(measureProp='PLN'),list(measureProp='PLO'),
            list(measureProp='PAS'),list(measureProp='PRZ')),
        generic=list(list()))
    for(family in names(settings))for(extra in settings[[family]])for(method in c('FE','REML')) {
        model <- mz_fit_model(family,extra=utils::modifyList(extra,list(method=method)))
        fit <- model$context$fit;before <- serialize(fit,NULL)
        choices <- c('none',switch(family,dichotomous='exp',correlations='ztor',
            reliability=if(model$key$measure=='AHW')'iahw' else 'iabt',means='exp',
            proportions=switch(model$key$measure,PLN='exp',PLO='ilogit',PAS='iarcsin',PRZ='iprobit'),
            generic=c('exp','ilogit','ztor')))
        for(choice in choices)for(center in c(FALSE,TRUE)) {
            o <- utils::modifyList(model$options,list(radialPlotCenter=center,radialPlotSteps=7L,radialPlotTransf=choice))
            expect_true(mz_service('mzSynthesisRadialPlot')(fit,model$key,o))
            precision <- 1/sqrt(fit$vi+fit$tau2)
            slope <- if(center)0 else as.numeric(fit$b)
            expect_equal(as.numeric(points$x),as.numeric(precision),tolerance=1e-10)
            expect_equal(as.numeric(points$y),as.numeric((fit$yi-if(center)as.numeric(fit$b) else 0)*precision),tolerance=1e-10)
            expect_equal(line$b,slope);expect_equal(line$a,0)
            expect_equal(lineGeometry,geometry,tolerance=1e-10)
            expect_equal(captured$steps,7L);expect_identical(captured$center,center)
            expect_identical(captured$col,'#3E6DA9');expect_identical(captured$font.lab,3)
            expect_identical(serialize(fit,NULL),before)
        }
    }
})

test_that('Radial cannot render a meta-regression as an intercept-only model', {
    for(family in names(mz_specs)) {
        model <- mz_fit_model(family,extra=list(moderator='mod'))
        expect_false(mz_service('mzSynthesisClassicPlot')(list(name='radial'),
            list(context=model$context,key=model$key),NULL,model$options))
    }
})
