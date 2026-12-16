test_that('All native backends save, restore and invalidate their own numerical state', {
    for(family in names(mz_specs)) {
        path <- tempfile(fileext='.bin')
        on.exit(unlink(path),add=TRUE)
        args <- c(list(modelType=family,study='study',forest=FALSE),as.list(mz_specs[[family]]$vars))
        make <- function(data=mz_model_data()) {
            a <- mz_test_analysis(do.call(mz_test_options,args),data,analysisId=1L,datasetId='native-lifecycle')
            a$.setStatePathSource(function()path)
            a
        }
        first <- make();first$run()
        first$.__enclos_env__$private$.cache$context$cacheProof <- 'saved-native-fit'
        first$run();first$.save()
        expect_true(file.exists(path),info=family)
        restored <- make();restored$init();restored$.load();restored$postInit()
        expect_identical(restored$results$state$context$cacheProof,'saved-native-fit',info=family)
        restored$run()
        expect_identical(restored$results$state$context$cacheProof,'saved-native-fit',info=family)
        expect_equal(restored$results$state$context$fit$b,first$results$state$context$fit$b)
        # Un cambio di presentazione riusa il fit salvato; una modifica ai dati richiede una ristima.
        display <- restored$options$option('backTransform')
        display$value <- !restored$options$backTransform
        restored$run()
        expect_identical(restored$results$state$context$cacheProof,'saved-native-fit',info=family)
        changed <- mz_model_data();column <- unname(mz_specs[[family]]$vars[1])
        changed[[column]][1] <- changed[[column]][1]+if(family %in% c('dichotomous','proportions'))1 else .01
        edited <- make(changed);edited$init();edited$.load();edited$postInit();edited$run()
        expect_null(edited$results$state$context$cacheProof,info=family)
        expect_false(identical(edited$results$state$key$inputHash,restored$results$state$key$inputHash))
    }
})

test_that('An incompatible Image runtime fails before partially clearing its image', {
    cleared <- FALSE
    unsupported <- list(.setPath=function(...)cleared <<- TRUE)
    expect_error(mz_service('mzSynthesisInvalidateImage')(unsupported),'Image invalidation API is unavailable')
    expect_false(cleared)
    image <- mz_test_results()$forest
    image$.setPath('older.svg');image$.setPlot('older-plot')
    expect_no_error(mz_service('mzSynthesisInvalidateImage')(image))
    expect_null(image$filePath)
    expect_null(image$.__enclos_env__$private$.plot)
})

test_that('Remaining Classic callback branches execute through each native backend', {
    grDevices::pdf(NULL,width=14,height=12)
    on.exit(grDevices::dev.off(),add=TRUE)
    for(family in names(mz_specs)) {
        for(kind in c('scatter','gosh','tost','pcurve')) {
            data <- mz_model_data()
            args <- c(list(modelType=family,study='study',forest=FALSE),as.list(mz_specs[[family]]$vars))
            if(kind=='scatter')args <- c(args,list(moderator='mod',scatterPlotShow=TRUE))
            if(kind=='gosh')args <- c(args,list(goshPlotShow=TRUE,goshPlotSubsets=100))
            if(kind=='tost')args <- c(args,list(tostPlotShow=TRUE,tostLower=-2,tostUpper=2))
            if(kind=='pcurve') {
                # Effetti sintetici positivi e significativi per ciascun contratto di input.
                data$ai <- data$ai+100;data$ri <- .45+seq_len(nrow(data))*.003
                data$m1i <- data$m2i+3;data$yi <- seq(.4,.6,length.out=nrow(data));data$vi <- .01
                args$pcurvePlotShow <- TRUE
            }
            analysis <- mz_test_analysis(do.call(mz_test_options,args),data)
            analysis$run()
            image <- analysis$results$get(kind)
            expect_true(image$visible,info=paste(family,kind))
            expect_no_error(analysis$.__enclos_env__$private$.mzClassic(image,NULL,NULL))
        }
    }
})
