test_that('both Sunset funnels match curves drawn by the real metafor method', {
    native <- utils::getS3method('funnel','rma',envir=asNamespace('metafor'))
    observer <- new.env(parent=environment(native));drawn <- list()
    observer$lines <- function(x,y,...) {
        drawn[[length(drawn)+1L]] <<- list(x=x,y=y)
        graphics::lines(x,y,...)
    }
    # Copia locale: nessuna modifica al namespace o al metodo registrato.
    environment(native) <- observer
    grDevices::pdf(NULL,width=8,height=6)
    on.exit(grDevices::dev.off(),add=TRUE)
    for(family in names(mz_specs))for(inverse in c(FALSE,TRUE)) {
        model <- mz_fit_model(family)
        options <- utils::modifyList(model$options,list(sunsetFunnel=TRUE,yaxis='sei',
            yaxisInv=inverse,backTransform=FALSE,enhanceFunnel=TRUE))
        data <- mz_service('mzSynthesisSunsetData')(list(context=model$context,key=model$key),options)
        minSE <- min(sqrt(model$context$vi))/1.15
        drawn <- list()
        native(model$context$fit,yaxis=if(inverse)'seinv' else 'sei',
            ylim=if(inverse)c(1/data$seMax,1/minSE) else c(0,data$seMax),
            refline=0,level=c(90,95,99),
            refline2=data$referenceFunnel$center,level2=data$referenceFunnel$level)
        expect_length(drawn,8L)
        references <- c(lapply(data$contours,function(c)list(center=0,z=c$z)),
            list(data$referenceFunnel))
        for(j in seq_along(references)) {
            left <- drawn[[2L*j-1L]];right <- drawn[[2L*j]]
            se <- if(inverse)1/left$y else abs(left$y)
            expect_equal(left$x,references[[j]]$center-references[[j]]$z*se,tolerance=1e-10)
            expect_equal(right$x,references[[j]]$center+references[[j]]$z*se,tolerance=1e-10)
            bounds <- references[[j]]$center+c(-1,1)*references[[j]]$z*data$seMax
            expect_lte(data$extent[1],bounds[1]);expect_gte(data$extent[2],bounds[2])
        }
    }
})
