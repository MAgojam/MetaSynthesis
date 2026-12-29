# I sette backend correnti possono essere provati dai sorgenti senza build.
mz_bubble_names <- c(mz_analysis_names,singleMean='mzSingleMean')
mz_bubble_services <- if(nzchar(mz_test_source_root)) {
    e <- new.env(parent=asNamespace('MetaSynthesis'))
    for(file in list.files(file.path(mz_test_source_root,'R'),pattern='^mzSynthesis.*[.]R$',full.names=TRUE))
        sys.source(file,e)
    for(name in mz_bubble_names)sys.source(file.path(mz_test_source_root,'R',paste0(name,'.b.R')),e)
    e
} else asNamespace('MetaSynthesis')
mz_bubble_service <- function(name)get(name,mz_bubble_services,inherits=FALSE)
mz_bubble_data <- function() {
    d <- mz_model_data()[rep(seq_len(13L),each=3L),]
    d$mod <- rep(seq(1,13),each=3L)
    d$other <- rep(c(1,2,4),13L)
    d$group <- factor(rep(c('A','B','B'),13L))
    d$mean <- d$m1i;d$sd <- d$sd1i;d$n <- d$n1i
    d
}
mz_bubble_make <- function(family,extra=list(),data=mz_bubble_data()) {
    fields <- if(family=='singleMean')list(mean='mean',sd='sd',n='n') else as.list(mz_specs[[family]]$vars)
    args <- utils::modifyList(c(list(study='study',forest=FALSE,scatterPlotShow=TRUE,
        scatterPlotCI=TRUE,scatterPlotPI=TRUE,moderator='mod'),fields),extra)
    ns <- asNamespace('MetaSynthesis');name <- mz_bubble_names[[family]]
    options <- do.call(get(paste0(name,'Options'),ns)$new,args)
    get(paste0(name,'Class'),mz_bubble_services)$new(options=options,data=data,analysisId=7L)
}
# Matrici indipendenti in termini delle variabili originali, non dal servizio.
mz_bubble_reference <- function(a,kind,x) {
    n <- length(x);z <- mean(mz_bubble_data()$other)
    design <- switch(kind,linear=cbind(x),additive=cbind(x,rep(z,n)),
        quadratic=cbind(x,x^2),interaction=cbind(x,rep(z,n),x*z),
        factor=cbind(x,rep(1,n),x),combined=cbind(x,rep(z,n),x^2,x*z))
    stats::predict(a$results$state$context$fit,newmods=design,level=a$options$level)
}
mz_bubble_capture <- function(a,width=9,height=5) {
    captured <- list()
    record <- function(value)captured[[length(captured)+1L]] <<- value
    # Registra le coordinate effettive dal metodo nativo senza sostituire il renderer.
    trace('regplot.rma',where=asNamespace('metafor'),print=FALSE,
        exit=bquote({
            .(record)(list(x=xs,pred=pred,ci.lb=ci.lb,ci.ub=ci.ub,pi.lb=pi.lb,pi.ub=pi.ub,
                          atransf=atransf,label=label,pi=pi))
        }))
    on.exit(untrace('regplot.rma',where=asNamespace('metafor')),add=TRUE)
    grDevices::pdf(NULL,width=width,height=height)
    on.exit(grDevices::dev.off(),add=TRUE)
    result <- mz_bubble_service('mzSynthesisClassicPlot')(list(name='scatter'),a$results$state,
        a$results$classicState$state,a$options)
    expect_true(result)
    captured
}

test_that('All seven source backends draw coherent curves and intervals for extended terms', {
    configurations <- list(linear=list(moderator='mod'),additive=list(moderator=c('mod','other')),
        quadratic=list(moderator='mod',quadraticModerators='mod'),
        interaction=list(moderator=c('mod','other'),moderatorInteractions=list(c('mod','other'))),
        factor=list(moderator=c('mod','group'),moderatorInteractions=list(c('mod','group'))),
        combined=list(moderator=c('mod','other'),quadraticModerators='mod',moderatorInteractions=list(c('mod','other'))))
    fields <- c('pred','ci.lb','ci.ub','pi.lb','pi.ub')
    for(family in names(mz_bubble_names))for(kind in names(configurations)) {
        a <- mz_bubble_make(family,c(configurations[[kind]],list(backTransform=TRUE)))
        a$run();expect_false(is.null(a$results$state),info=paste(family,kind))
        expect_true(a$results$scatter$visible,info=paste(family,kind))
        fit <- a$results$state$context$fit
        before <- serialize(fit,NULL)
        curves <- mz_bubble_capture(a)
        expect_length(curves,length(a$results$state$key$covariates))
        reference <- mz_bubble_reference(a,kind,curves[[1]]$x)
        for(field in fields)expect_equal(as.numeric(curves[[1]][[field]]),as.numeric(reference[[field]]),
            tolerance=1e-10,info=paste(family,kind,field))
        if(length(curves)>1L) {
            z <- curves[[2]]$x;x <- rep(mean(mz_bubble_data()$mod),length(z))
            design <- switch(kind,additive=cbind(x,z),interaction=cbind(x,z,x*z),
                combined=cbind(x,z,x^2,x*z))
            reference2 <- stats::predict(fit,newmods=unname(design),level=a$options$level)
            for(field in fields)expect_equal(as.numeric(curves[[2]][[field]]),as.numeric(reference2[[field]]),
                tolerance=1e-10,info=paste(family,kind,'second focal',field))
        }
        expect_identical(serialize(fit,NULL),before)
        display <- mz_bubble_service('mzSynthesisDisplay')(a$results$state$key$measure,TRUE,a$options$translate)
        expect_identical(is.function(curves[[1]]$atransf),display$active)
        if(display$active)expect_equal(curves[[1]]$atransf(.2),display$transform(.2))
        # Le scelte indipendenti di Moderator predictions non governano il bubble.
        if(kind=='factor')expect_match(paste(vapply(Filter(function(x)inherits(x,'Notice'),a$results$items),
            function(x)x$content,''),collapse=' '),'group = B',fixed=TRUE)
    }
})

test_that('Native save/load and fixed-effect intervals retain corrected bubbles in all seven models', {
    for(family in names(mz_bubble_names)) {
        args <- list(quadraticModerators='mod',method='FE',test='z',level=90,scatterPlotPI=FALSE)
        path <- tempfile();on.exit(unlink(path),add=TRUE)
        a <- mz_bubble_make(family,args);a$.setStatePathSource(function()path)
        a$run();before <- a$results$classicState$state
        initial <- mz_bubble_capture(a)
        reference <- mz_bubble_reference(a,'quadratic',initial[[1]]$x)
        for(field in c('pred','ci.lb','ci.ub'))
            expect_equal(as.numeric(initial[[1]][[field]]),as.numeric(reference[[field]]),tolerance=1e-10)
        expect_false(initial[[1]]$pi)
        a$.save()
        b <- mz_bubble_make(family,args);b$.setStatePathSource(function()path)
        b$init();b$.load();b$postInit();b$run()
        expect_true(b$results$scatter$visible)
        expect_equal(b$results$classicState$state$entries$scatter,before$entries$scatter)
        expect_equal(mz_bubble_capture(b),initial)
        # Togliere i termini ricrea una curva lineare alle stesse condizioni.
        flag <- b$options$option('quadraticModerators');flag$value <- character()
        b$run()
        expect_length(b$results$classicState$state$entries$scatter$value,1L)
        linear <- mz_bubble_capture(b)[[1]]
        reference <- mz_bubble_reference(b,'linear',linear$x)
        expect_equal(as.numeric(linear$pred),as.numeric(reference$pred),tolerance=1e-10)
    }
})

test_that('Cached curves survive redraw and serialization without prediction or refitting', {
    for(family in names(mz_bubble_names)) {
        a <- mz_bubble_make(family,list(moderator=c('mod','other'),quadraticModerators='mod',
            moderatorInteractions=list(c('mod','other')),test='knha',level=90))
        a$run();cache <- a$results$classicState$state;fit <- a$results$state$context$fit
        expect_length(cache$entries$scatter$value,2L)
        expect_null(cache$entries$scatter$value$mod$grid)
        expect_null(cache$entries$scatter$value$mod$rows)
        expect_equal(a$results$scatter$state$renderVersion,3L)
        # Un redraw deve usare solo le curve serializzabili, senza predict o rma.
        trace('predict.rma',where=asNamespace('metafor'),print=FALSE,tracer=quote(stop('unexpected prediction')))
        trace('rma.uni',where=asNamespace('metafor'),print=FALSE,tracer=quote(stop('unexpected refit')))
        error <- NULL
        tryCatch({
            a$results$classicState$setState(unserialize(serialize(cache,NULL)))
            first <- mz_bubble_capture(a)
            second <- mz_bubble_capture(a,width=12,height=7)
            expect_equal(first,second)
        },error=function(e)error <<- e,finally={
            untrace('predict.rma',where=asNamespace('metafor'))
            untrace('rma.uni',where=asNamespace('metafor'))
        })
        expect_null(error)
        expect_identical(a$results$state$context$fit,fit)
        # Cambi grafici e selettori separati non ricalcolano la curva.
        flag <- a$options$option('scatterPlotLabel');flag$value <- TRUE
        flag <- a$options$option('predictionModerator');flag$value <- 'other'
        flag <- a$options$option('predictionBy');flag$value <- 'mod'
        a$run()
        expect_identical(a$results$classicState$state$entries$scatter,cache$entries$scatter)
        expect_identical(a$results$state$context$fit,fit)
        labels <- mz_bubble_capture(a)[[1]]$label
        expect_true(is.logical(labels) && all(labels))
        expect_length(labels,fit$k)
        # Un nuovo dato cambia invece firma e predizioni.
        d <- mz_bubble_data();d$mod[1] <- 1.25
        b <- mz_bubble_make(family,list(moderator=c('mod','other'),quadraticModerators='mod',
            moderatorInteractions=list(c('mod','other')),test='knha',level=90),d)
        b$run()
        expect_false(identical(b$results$classicState$state$baseKey,cache$baseKey))
        expect_false(identical(b$results$classicState$state$entries$scatter$value,cache$entries$scatter$value))
    }
})

test_that('Singular extended designs fail safely without erasing any of the seven fits', {
    d <- mz_bubble_data();d$other <- d$mod
    for(family in names(mz_bubble_names)) {
        a <- mz_bubble_make(family,list(moderator=c('mod','other'),quadraticModerators='mod'),d)
        suppressWarnings(a$run())
        expect_false(is.null(a$results$state$context$fit),info=family)
        expect_true(a$results$model$visible)
        expect_false(a$results$scatter$visible)
        notes <- paste(vapply(Filter(function(x)inherits(x,'Notice'),a$results$items),function(x)x$content,''),collapse=' ')
        expect_match(notes,'full-rank',fixed=TRUE)
    }
})
