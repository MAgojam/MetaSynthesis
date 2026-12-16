single_options <- function(...)get('mzSingleMeanOptions',asNamespace('MetaSynthesis'))$new(...)
single_analysis <- function(options,data,...)get('mzSingleMeanClass',asNamespace('MetaSynthesis'))$new(options=options,data=data,...)
single_data <- function() {
    d <- mz_model_data();d$mean <- d$m1i;d$sd <- d$sd1i;d$n <- d$n1i;d
}
single_fit <- function(d=single_data(),measure='MN',method='REML',test='z') {
    o <- single_options(study='study',mean='mean',sd='sd',n='n',measureSingleMean=measure,
        method=method,test=test,forest=FALSE)
    request <- mz_service('mzSynthesisRequest')(o,d)
    prepared <- mz_service('mzSynthesisPrepare')(request)
    list(options=o,prepared=prepared,key=request$key,
        context=mz_service('mzSynthesisFit')(prepared,request$key))
}

test_that('Single Means is a new empty native analysis, independent of MeanDifferences', {
    d <- single_data()
    args <- c(list(modelType='means',study='study',method='DL',level=90,forest=FALSE),as.list(mz_specs$means$vars))
    differences <- mz_test_analysis(do.call(mz_test_options,args),d,analysisId=3L,datasetId='document')
    differences$run();before <- serialize(differences$results$state,NULL)
    o <- single_options();a <- single_analysis(o,data.frame(),analysisId=7L,datasetId='document');a$run()
    expect_null(o$study);expect_null(o$mean);expect_null(o$sd);expect_null(o$n)
    expect_length(o$moderator,0);expect_null(o$subgroup);expect_null(o$year)
    expect_equal(o$level,95);expect_identical(o$method,'REML')
    expect_identical(o$modelType,'singleMean');expect_identical(o$measureSingleMean,'MN')
    expect_false(o$has('meansMode'));expect_false(o$has('m1i'))
    expect_null(a$results$state);expect_false(a$results$model$visible)
    expect_true(a$results$gettingStarted$visible)
    expect_identical(a$results$title,'Summary (Single Means)')
    expect_identical(serialize(differences$results$state,NULL),before)
    expect_identical(a$asProtoBuf()$name,'mzSingleMean')
    expect_identical(differences$asProtoBuf()$name,'mzMeanDifferences')
    # Le assegnazioni esplicite appartengono solo alla nuova istanza nativa.
    o <- single_options(study='study',mean='mean',sd='sd',n='n',forest=FALSE)
    a <- single_analysis(o,d,analysisId=7L,datasetId='document');a$run()
    expect_true(a$results$model$visible)
    expect_identical(serialize(differences$results$state,NULL),before)
    option <- o$option('level');option$value <- 80;a$run()
    expect_equal(differences$options$level,90)
    expect_identical(serialize(differences$results$state,NULL),before)
})

test_that('Single means and log means agree with native estimators and inference', {
    d <- single_data()
    for(measure in c('MN','MNLN'))for(method in c('FE','DL','ML','REML','PM','SJ2'))
      for(inference in if(method=='FE')'z' else c('z','t','knha','adhoc')) {
        m <- single_fit(d,measure,method,inference)
        e <- metafor::escalc(measure=measure,mi=d$mean,sdi=d$sd,ni=d$n)
        args <- list(yi=e$yi,vi=e$vi,method=method,test=inference,level=95)
        if(method=='SJ2') {
            args$method <- 'SJ'
            args$control <- list(tau2.init=metafor::rma(e$yi,e$vi,method='HE')$tau2)
        }
        ref <- do.call(metafor::rma,args)
        expect_equal(m$prepared$yi,as.numeric(e$yi));expect_equal(m$prepared$vi,as.numeric(e$vi))
        expect_equal(m$context$ni,d$n)
        for(n in c('b','se','zval','pval','ci.lb','ci.ub','tau2','I2','QE','QEp'))
            expect_equal(as.numeric(m$context$fit[[n]]),as.numeric(ref[[n]]),tolerance=1e-10,
                info=paste(measure,method,inference,n))
    }
})

test_that('Single Means validates sample sizes, SDs, missingness and the log domain', {
    d <- single_data();d$mean[1] <- -1;expect_no_error(single_fit(d))
    expect_error(single_fit(d,'MNLN'),'positive study means')
    d$mean[1] <- 0;expect_error(single_fit(d,'MNLN'),'positive study means')
    d <- single_data();d$n[1] <- 1;expect_error(single_fit(d),'Sample sizes')
    d$n[1] <- 2.5;expect_error(single_fit(d),'Sample sizes')
    d <- single_data();d$sd[1] <- -1;expect_error(single_fit(d),'SDs')
    d <- single_data();d$mean[1] <- Inf;expect_error(single_fit(d),'Infinite')
    d <- single_data();d$sd[1] <- NA_real_;expect_equal(single_fit(d)$context$fit$k,nrow(d)-1L)
    expect_error(single_fit(measure='SMD'),'Mean or Log mean')
})

test_that('Single Means shares supported outputs without two-group columns or inputs', {
    d <- single_data();grDevices::pdf(NULL);on.exit(grDevices::dev.off(),add=TRUE)
    for(measure in c('MN','MNLN')) {
        o <- single_options(study='study',mean='mean',sd='sd',n='n',measureSingleMean=measure,
            forest=TRUE,funnel=TRUE,backTransform=TRUE,forestTableShow=TRUE,year='mod',subgroup='group',
            infDiagPlotShow=TRUE,infQQPlotShow=TRUE,lhPlotShow=TRUE,baujatPlotShow=TRUE,
            radialPlotShow=TRUE,profilePlotShow=TRUE,profileSteps=5,
            leave1outPlotShow=TRUE,leave1outTableShow=TRUE,cumulativePlotShow=TRUE,cumulativeTableShow=TRUE,
            heterogeneityCiShow=TRUE,estimatorPlotShow=TRUE,showHEC=TRUE,
            residualPlotShow=TRUE,blupPlotShow=TRUE,permutationPlotShow=TRUE,permutationTableShow=TRUE,
            permutationIterations=100,asymmetryPlotShow=TRUE,asymmetryTableShow=TRUE)
        a <- single_analysis(o,d,analysisId=7L,datasetId='single');a$run()
        expect_false(a$errored);expect_false(is.null(a$results$state$context))
        ctx <- a$results$state$context
        columns <- mz_service('mzSynthesisForestColumns')(ctx,o)
        expect_equal(ncol(columns$values),3L);expect_null(columns$groups)
        expect_identical(names(mz_service('mzSynthesisForestInputs')(a$results$state)),c('inputN1','inputMean1','inputSD1'))
        expect_false(a$results$forestTable$columns$inputN2$visible)
        expect_length(a$results$forestTable$state$rows,nrow(d)+3L)
        for(name in c('forest','funnel','influence','qq','likelihood','radial','baujat','loo','cumulative')) {
            image <- a$results$get(name);expect_true(image$visible,info=paste(measure,name))
            callback <- a$.__enclos_env__$private[[switch(name,forest='.mzForest',funnel='.mzFunnel','.mzClassic')]]
            expect_no_error(callback(image,NULL,NULL))
        }
        for(name in c('model','heterogeneity','subgroups','forestTable','heterogeneityCI',
            'estimatorPlot','estimatorComparison','residualPlot','blupPlot','permutationPlot',
            'permutationTable','asymmetryPlot','asymmetryTable','heterogeneityProfile'))
            expect_true(a$results$get(name)$visible,info=paste(measure,name))
        expect_identical(mz_service('mzSynthesisDisplay')(measure,TRUE)$scale,'Mean')
    }
})

test_that('Single Means saves its own native state, predictors and cache', {
    d <- single_data();path <- tempfile();on.exit(unlink(path),add=TRUE)
    o <- single_options(study='study',mean='mean',sd='sd',n='n',forest=FALSE,moderator=c('mod','group'),
        vifTableShow=TRUE,predictionPlotShow=TRUE,predictionTableShow=TRUE,predictionModerator='mod',predictionBy='group')
    make <- function(data=d){a <- single_analysis(o,data,analysisId=7L,datasetId='single');a$.setStatePathSource(function()path);a}
    a <- make();a$run()
    ref <- metafor::rma(d$mean,vi=d$sd^2/d$n,mods=model.matrix(~mod+group,d)[,-1],method='REML')
    expect_equal(as.numeric(a$results$state$context$fit$b),as.numeric(ref$b),tolerance=1e-10)
    expect_true(a$results$vifTable$visible);expect_true(a$results$predictionPlot$visible)
    expect_length(a$results$predictionTable$state$rows,10L)
    a$.__enclos_env__$private$.cache$context$cacheProof <- 'single-instance';a$run();a$.save()
    restored <- make();restored$init();restored$.load();restored$postInit();restored$run()
    expect_identical(restored$results$state$context$cacheProof,'single-instance')
    expect_equal(restored$results$state$context$fit$b,a$results$state$context$fit$b)
    changed <- d;changed$mean[1] <- changed$mean[1]+1
    edited <- make(changed);edited$init();edited$.load();edited$postInit();edited$run()
    expect_null(edited$results$state$context$cacheProof)
})
