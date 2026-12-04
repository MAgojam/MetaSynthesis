test_that('Labbe axes identify the actual experimental and control coordinates', {
    actualLabbe <- metafor::labbe
    captured <- points <- NULL
    testthat::local_mocked_bindings(labbe=function(x,...) {
        captured <<- list(...)
        points <<- actualLabbe(x,...)
        invisible(points)
    },.package='metafor')
    grDevices::pdf(NULL,width=6,height=6)
    on.exit(grDevices::dev.off(),add=TRUE)
    for(measure in c('OR','RR','RD','AS'))for(transformation in c('log','exp','plogis')) {
        if(measure=='RR' && transformation=='plogis')next
        model <- mz_fit_model('dichotomous',extra=list(measureDich=measure))
        value <- mz_service('mzSynthesisRma')(c(list(measure=measure,method='REML',test='z',level=95),model$context$inputs))
        before <- serialize(value,NULL)
        for(accessories in c(FALSE,TRUE)) {
            o <- utils::modifyList(model$options,list(labbeTransf=transformation,
                labbePlotCI=accessories,labbePlotPI=accessories,
                labbePlotGrid=accessories,labbePlotLegend=accessories))
            expect_true(mz_service('mzSynthesisLabbePlot')(value,model$key,o))
            expect_match(captured$xlab,'\\(Control Group\\)$')
            expect_match(captured$ylab,'\\(Experimental Group\\)$')
            expect_false(grepl('Group [12]',paste(captured$xlab,captured$ylab)))
            scale <- switch(measure,OR='PLO',RR='PLN',RD='PR',AS='PAS')
            input <- model$context$inputs
            x <- metafor::escalc(measure=scale,xi=input$ci,mi=input$di)$yi
            y <- metafor::escalc(measure=scale,xi=input$ai,mi=input$bi)$yi
            transform <- if(is.function(captured$transf))captured$transf else identity
            expect_equal(as.numeric(points$x),as.numeric(transform(x)),tolerance=1e-10)
            expect_equal(as.numeric(points$y),as.numeric(transform(y)),tolerance=1e-10)
            expect_identical(captured$ci,accessories);expect_identical(captured$pi,accessories)
            expect_identical(captured$grid,accessories);expect_identical(captured$legend,accessories)
            expect_identical(serialize(value,NULL),before)
        }
    }
})
