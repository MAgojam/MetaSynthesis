# Verifica l'Image reale del Core, non una chiamata diretta al disegno.
mz_image_names <- c(mz_analysis_names,singleMean='mzSingleMean')
mz_image_services <- if(nzchar(mz_test_source_root)) {
    e <- new.env(parent=asNamespace('MetaSynthesis'))
    for(file in list.files(file.path(mz_test_source_root,'R'),pattern='^mzSynthesis.*[.]R$',full.names=TRUE))
        sys.source(file,e)
    for(name in mz_image_names)sys.source(file.path(mz_test_source_root,'R',paste0(name,'.b.R')),e)
    e
} else asNamespace('MetaSynthesis')
mz_image_data <- function() {
    d <- mz_model_data()[rep(seq_len(13L),each=3L),]
    d$mod <- rep(seq(1,13),each=3L);d$other <- rep(c(1,2,4),13L)
    d$group <- factor(rep(c('A','B','B'),13L))
    d$mean <- d$m1i;d$sd <- d$sd1i;d$n <- d$n1i;d
}
# Il Core invia AnalysisOptions: il solo costruttore non popola asProtoBuf.
mz_image_protocol <- function(options) {
    getFromNamespace('initProtoBuf','jmvcore')()
    collection <- function(values) {
        pb <- RProtoBuf::new(RProtoBuf::P('jamovi.coms.AnalysisOptions'),hasNames=!is.null(names(values)))
        if(!is.null(names(values)))pb$names <- names(values)
        for(value in values)pb$add('options',encode(value))
        pb
    }
    encode <- function(value) {
        pb <- RProtoBuf::new(RProtoBuf::P('jamovi.coms.AnalysisOption'))
        if(is.null(value))pb$o <- 2L else if(is.list(value) || length(value)!=1L)
            pb$c <- collection(as.list(value)) else if(is.logical(value))pb$o <- as.integer(value) else
            if(is.character(value))pb$s <- value else if(is.integer(value))pb$i <- value else pb$d <- value
        pb
    }
    values <- lapply(options$names,function(name)options$option(name)$value)
    names(values) <- options$names
    options$fromProtoBuf(collection(values))
}
mz_image_make <- function(family,quadratic=TRUE,interactions=list(c('mod','other'),c('mod','group'))) {
    fields <- if(family=='singleMean')list(mean='mean',sd='sd',n='n') else as.list(mz_specs[[family]]$vars)
    args <- c(list(study='study',forest=FALSE,moderator=c('mod','other','group'),
        quadraticModerators=if(quadratic)'mod' else character(),moderatorInteractions=interactions,
        scatterPlotShow=TRUE,scatterPlotCI=TRUE,scatterPlotPI=TRUE,backTransform=FALSE),fields)
    name <- mz_image_names[[family]]
    options <- do.call(get(paste0(name,'Options'),asNamespace('MetaSynthesis'))$new,args)
    mz_image_protocol(options)
    get(paste0(name,'Class'),mz_image_services)$new(options=options,data=mz_image_data(),analysisId=7L)
}
mz_image_resource <- function(a,root) {
    counter <- 0L
    source <- function(name,suffix) {
        counter <<- counter+1L
        list(rootPath=normalizePath(root,winslash='/'),relPath=paste0('bubble-',counter,'.',suffix))
    }
    a$.setResourcesPathSource(source)
    source
}
mz_image_draw <- function(a) {
    captured <- list()
    record <- function(value)captured[[length(captured)+1L]] <<- value
    trace('regplot.rma',where=asNamespace('metafor'),print=FALSE,
        exit=bquote(.(record)(list(x=xs,pred=pred,ci.lb=ci.lb,ci.ub=ci.ub,pi.lb=pi.lb,pi.ub=pi.ub))))
    on.exit(untrace('regplot.rma',where=asNamespace('metafor')),add=TRUE)
    # È il percorso usato da Analysis$.createImages, incluso il controllo filePath.
    created <- a$results$scatter$.createImages()
    list(created=created,curves=captured,path=a$results$scatter$filePath)
}
mz_image_check_curves <- function(a,curves,quadratic,interactions) {
    expect_length(curves,2L)
    if(length(curves)!=2L)return(invisible(NULL))
    terms <- c('mod','other','group',if(quadratic)'I(mod^2)',
        vapply(interactions,paste,'',collapse=':'))
    formula <- stats::as.formula(paste('~',paste(terms,collapse='+')))
    fit <- a$results$state$context$fit;d <- mz_image_data()
    reference <- metafor::rma(yi=fit$yi,vi=fit$vi,mods=formula,data=d,method='REML',test='z')
    for(i in 1:2) {
        grid <- data.frame(mod=if(i==1L)curves[[i]]$x else mean(d$mod),
            other=if(i==2L)curves[[i]]$x else mean(d$other),
            group=factor('B',levels=levels(d$group)))
        X <- stats::model.matrix(formula,grid)[,-1,drop=FALSE]
        pred <- stats::predict(reference,newmods=unname(X))
        for(field in c('pred','ci.lb','ci.ub','pi.lb','pi.ub'))
            expect_equal(as.numeric(curves[[i]][[field]]),as.numeric(pred[[field]]),tolerance=1e-9)
    }
}

test_that('Native images regenerate after every added or removed moderator term in seven models', {
    both <- list(c('mod','other'),c('mod','group'))
    cases <- list(list(q=TRUE,i=both),list(q=FALSE,i=both),list(q=TRUE,i=both),
        list(q=TRUE,i=both[1]),list(q=TRUE,i=list()),list(q=FALSE,i=list()),
        list(q=FALSE,i=both[1]),list(q=FALSE,i=both),list(q=TRUE,i=both))
    for(family in names(mz_image_names)) {
        directory <- tempfile();dir.create(directory)
        on.exit(unlink(directory,recursive=TRUE),add=TRUE)
        a <- mz_image_make(family);mz_image_resource(a,directory)
        previous <- NULL
        for(case in cases) {
            flag <- a$options$option('quadraticModerators');flag$value <- if(case$q)'mod' else character()
            flag <- a$options$option('moderatorInteractions');flag$value <- case$i
            a$run()
            expect_true(a$results$scatter$visible,info=family)
            expect_null(a$results$scatter$filePath,info=family)
            expect_null(a$results$scatter$.__enclos_env__$private$.plot,info=family)
            drawing <- mz_image_draw(a)
            expect_true(drawing$created,info=family)
            expect_false(identical(drawing$path,previous),info=family)
            if(!is.null(drawing$path)) {
                expect_true(file.exists(file.path(directory,drawing$path)))
                expect_gt(file.info(file.path(directory,drawing$path))$size,0)
            }
            mz_image_check_curves(a,drawing$curves,case$q,case$i)
            # Popola anche la cache PlotObject reale, distinta dal percorso SVG.
            grDevices::pdf(NULL)
            a$results$scatter$plot$draw()
            grDevices::dev.off()
            expect_false(is.null(a$results$scatter$.__enclos_env__$private$.plot))
            previous <- drawing$path
            fit <- serialize(a$results$state$context$fit,NULL)
            a$run()
            expect_identical(a$results$scatter$filePath,previous)
            reused <- mz_image_draw(a)
            expect_false(reused$created);expect_length(reused$curves,0L)
            expect_identical(serialize(a$results$state$context$fit,NULL),fit)
        }
    }
})

test_that('Native protobuf save load and resize preserve only valid bubble images in seven models', {
    both <- list(c('mod','other'),c('mod','group'))
    for(family in names(mz_image_names)) {
        directory <- tempfile();dir.create(directory)
        on.exit(unlink(directory,recursive=TRUE),add=TRUE)
        statePath <- file.path(directory,'state.bin')
        a <- mz_image_make(family);provider <- mz_image_resource(a,directory)
        a$.setStatePathSource(function()statePath);a$run()
        old <- mz_image_draw(a);expect_true(old$created)
        a$.save();expect_true(file.exists(statePath))
        # Nuova istanza e vere opzioni protobuf: rimozione del quadratico.
        b <- mz_image_make(family,quadratic=FALSE)
        b$.setStatePathSource(function()statePath);b$.setResourcesPathSource(provider)
        b$init();b$.load();b$postInit();b$run()
        expect_null(b$results$scatter$filePath)
        updated <- mz_image_draw(b)
        expect_true(updated$created);expect_false(identical(old$path,updated$path))
        mz_image_check_curves(b,updated$curves,FALSE,both)
        b$.save()
        # Riapertura identica: l'SVG valido viene riusato, non ridisegnato.
        c <- mz_image_make(family,quadratic=FALSE)
        c$.setStatePathSource(function()statePath);c$.setResourcesPathSource(provider)
        c$init();c$.load();c$postInit();c$run()
        expect_identical(c$results$scatter$filePath,updated$path)
        expect_false(mz_image_draw(c)$created)
        # Resize e rendering ripassano dal Core, senza alcun nuovo predict/refit.
        fit <- serialize(c$results$state$context$fit,NULL)
        cache <- serialize(c$results$classicState$state,NULL)
        pb <- c$results$scatter$asProtoBuf()
        c$results$scatter$fromProtoBuf(pb,c('results/scatter/widthScale'),character())
        expect_null(c$results$scatter$filePath)
        trace('predict.rma',where=asNamespace('metafor'),print=FALSE,tracer=quote(stop('unexpected prediction')))
        trace('rma.uni',where=asNamespace('metafor'),print=FALSE,tracer=quote(stop('unexpected refit')))
        error <- NULL
        tryCatch({redrawn <- mz_image_draw(c)},error=function(e)error <<- e,finally={
            untrace('predict.rma',where=asNamespace('metafor'))
            untrace('rma.uni',where=asNamespace('metafor'))
        })
        expect_null(error)
        if(is.null(error)) {
            expect_true(redrawn$created);expect_length(redrawn$curves,2L)
            expect_equal(redrawn$curves,updated$curves)
        }
        expect_identical(serialize(c$results$state$context$fit,NULL),fit)
        expect_identical(serialize(c$results$classicState$state,NULL),cache)
        # Rimozione del prodotto continuo dopo un altro save/load.
        c$.save()
        d <- mz_image_make(family,quadratic=FALSE,interactions=both[2])
        d$.setStatePathSource(function()statePath);d$.setResourcesPathSource(provider)
        d$init();d$.load();d$postInit();d$run()
        expect_null(d$results$scatter$filePath)
        last <- mz_image_draw(d);expect_true(last$created)
        mz_image_check_curves(d,last$curves,FALSE,both[2])
    }
})

test_that('Seven current Results schemas invalidate terms through native Image fromProtoBuf', {
    skip_if_not(nzchar(mz_test_source_root),'Source schema check needs the source checkout')
    for(family in names(mz_image_names)) {
        a <- mz_image_make(family);a$run()
        definition <- yaml::read_yaml(file.path(mz_test_source_root,'jamovi',paste0(mz_image_names[[family]],'.r.yaml')))
        spec <- Filter(function(x)identical(x$name,'scatter'),definition$items)[[1]]
        for(option in c('quadraticModerators','moderatorInteractions')) {
            expect_true(option %in% spec$clearWith)
            image <- do.call(jmvcore::Image$new,c(list(options=a$options),spec))
            image$setState(a$results$scatter$state);image$.setPath('previous.svg')
            pb <- image$asProtoBuf()
            restored <- do.call(jmvcore::Image$new,c(list(options=a$options),spec))
            restored$fromProtoBuf(pb,option,character())
            expect_null(restored$filePath)
        }
    }
})

test_that('Legacy images and term edits while hidden cannot reappear as stale bubbles', {
    for(family in names(mz_image_names)) {
        directory <- tempfile();dir.create(directory)
        on.exit(unlink(directory,recursive=TRUE),add=TRUE)
        a <- mz_image_make(family);mz_image_resource(a,directory);a$run()
        first <- mz_image_draw(a);expect_true(first$created)
        fit <- serialize(a$results$state$context$fit,NULL)
        cache <- serialize(a$results$classicState$state,NULL)
        legacy <- a$results$scatter$state;legacy$renderVersion <- 2L
        a$results$scatter$setState(legacy)
        a$run();expect_null(a$results$scatter$filePath)
        expect_identical(serialize(a$results$state$context$fit,NULL),fit)
        expect_identical(serialize(a$results$classicState$state,NULL),cache)
        expect_true(mz_image_draw(a)$created)
        flag <- a$options$option('scatterPlotShow');flag$value <- FALSE
        flag <- a$options$option('quadraticModerators');flag$value <- character()
        flag <- a$options$option('moderatorInteractions');flag$value <- list()
        a$run();expect_false(a$results$scatter$visible)
        expect_false(mz_image_draw(a)$created)
        flag <- a$options$option('scatterPlotShow');flag$value <- TRUE
        a$run();expect_null(a$results$scatter$filePath)
        updated <- mz_image_draw(a);expect_true(updated$created)
        mz_image_check_curves(a,updated$curves,FALSE,list())
    }
})
