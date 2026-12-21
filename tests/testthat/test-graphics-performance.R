# La cache grafica contiene solo risultati nativi e non cambia i calcoli statistici.
test_that('Updating the RoB summary layout preserves the fit and the traffic-light resource', {
    d <- mz_model_data();d$D1 <- rep(c('low','unclear','high'),length.out=nrow(d))
    o <- mz_test_options('generic',study='study',yi='yi',vi='vi',forest=FALSE,
        robDomains='D1',robSummaryShow=TRUE,robTrafficShow=TRUE)
    a <- mz_test_analysis(o,d,analysisId=71L);a$run()
    a$.__enclos_env__$private$.cache$context$cacheProof <- 'same-fit'
    traffic <- a$results$robTraffic$content
    previous <- a$results$robSummary$state;previous$settings$layoutVersion <- NULL
    a$results$robSummary$setState(previous);a$results$robSummary$setContent('previous-summary')
    testthat::local_mocked_bindings(rma.uni=function(...)stop('Repeated fit'),.package='metafor')
    a$run()
    expect_identical(a$results$state$context$cacheProof,'same-fit')
    expect_identical(a$results$robTraffic$content,traffic)
    expect_match(a$results$robSummary$content,'mz-ms-static')
    expect_identical(a$results$robSummary$state$settings$layoutVersion,2L)
    summary <- a$results$robSummary$content;a$run()
    expect_identical(a$results$robSummary$content,summary)
})

test_that('Cached Baujat coordinates equal native diagnostics in every family', {
    grDevices::pdf(NULL);on.exit(grDevices::dev.off(),add=TRUE)
    for(family in names(mz_specs))for(method in c('FE','REML','SJ2')) {
        m <- mz_fit_model(family,extra=list(method=method))
        native <- mz_service('mzSynthesisDerived')('baujat',m$context$fit,m$key,symbol='ids',grid=FALSE)
        value <- mz_service('mzSynthesisBaujatData')(m$context,m$key,m$options)
        expect_equal(value,native,tolerance=1e-12)
        for(symbol in c('ids','slab','pch')) {
            o <- utils::modifyList(m$options,list(baujatPlotSymbol=symbol,baujatPlotGrid=TRUE))
            expect_true(mz_service('mzSynthesisBaujatPlot')(m$context,m$key,o,value))
        }
    }
})

test_that('Unrelated presentation changes do not reconstruct residual or BLUP payloads', {
    d <- mz_model_data();o <- mz_test_options('generic',study='study',yi='yi',vi='vi',forest=FALSE,
        residualPlotShow=TRUE,blupPlotShow=TRUE)
    a <- mz_test_analysis(o,d,analysisId=68L);a$run()
    before <- lapply(c('residualPlot','blupPlot'),function(n)a$results$get(n)$content)
    expect_true(all(nzchar(unlist(before))))
    expect_null(a$results$residualPlot$state$payload)
    expect_null(a$results$blupPlot$state$payload)
    testthat::local_mocked_bindings(rstandard=function(...)stop('Repeated residual calculation'),.package='stats')
    testthat::local_mocked_bindings(blup=function(...)stop('Repeated BLUP calculation'),.package='metafor')
    option <- o$option('mainTitle');option$value <- 'Only a forest title';a$run()
    expect_identical(lapply(c('residualPlot','blupPlot'),function(n)a$results$get(n)$content),before)
    expect_true(a$results$residualPlot$visible)
    expect_true(a$results$blupPlot$visible)
})

test_that('Cached likelihood curves retain the native grid, masks and densities', {
    grDevices::pdf(NULL);on.exit(grDevices::dev.off(),add=TRUE)
    for(family in names(mz_specs)) {
        m <- mz_fit_model(family,extra=if(family=='dichotomous')list(measureDich='OR') else list())
        value <- mz_service('mzSynthesisLikelihoodData')(m$context,m$key,m$options)
        args <- if(family=='dichotomous')c(list(measure='OR'),m$context$inputs) else
            list(measure='GEN',yi=m$context$yi,vi=m$context$vi)
        native <- do.call(metafor::llplot,c(args,list(refline=NA,lwd=1)))
        expect_equal(do.call(rbind,lapply(value$curves,`[[`,'y')),
            native[order(1/m$context$vi),,drop=FALSE],tolerance=1e-12,ignore_attr=TRUE)
        expect_length(value$x,ncol(native))
        packed <- mz_service('mzSynthesisLikelihoodPack')(value)
        expect_identical(mz_service('mzSynthesisLikelihoodUnpack')(packed),value)
        expect_equal(range(value$x),value$axes$xlim,tolerance=1e-14)
        expect_true(all(vapply(value$curves,function(x)identical(x$style$lwd,1),FALSE)))
        expect_true(mz_service('mzSynthesisLikelihoodPlot')(m$context,m$key,m$options,value))
        expect_true(mz_service('mzSynthesisLikelihoodPlot')(m$context,m$key,m$options,packed))
    }
})

test_that('QQ simulation is reproducible and leaves the caller random stream unchanged', {
    m <- mz_fit_model('generic');set.seed(173)
    seed <- get('.Random.seed',envir=.GlobalEnv)
    value <- mz_service('mzSynthesisQQData')(m$context$fit)
    expect_identical(get('.Random.seed',envir=.GlobalEnv),seed)
    expect_identical(mz_service('mzSynthesisQQData')(m$context$fit),value)
    grDevices::pdf(NULL);on.exit(grDevices::dev.off(),add=TRUE)
    native <- mz_service('mzSynthesisWithSeed')(20261220L,function()
        stats::qqnorm(m$context$fit,grid=TRUE,seed=20261220L))
    expect_equal(value$points,native,tolerance=1e-14)
    expect_true(length(value$polygon)>0)
    expect_length(value$lines,2L)
    testthat::local_mocked_bindings(rnorm=function(...)stop('Repeated simulation'),.package='stats')
    expect_true(mz_service('mzSynthesisQQPlot')(value))
})

test_that('Legacy QQ exports remain available before the first cache migration', {
    m <- mz_fit_model('generic');image <- list(name='qq')
    grDevices::pdf(NULL);on.exit(grDevices::dev.off(),add=TRUE)
    expect_true(mz_service('mzSynthesisClassicPlot')(image,
        list(key=m$key,context=m$context),list(entries=list()),m$options))
})

test_that('Dense likelihood resources retain raster mode across save and restore', {
    # Isola la politica del formato dai costosi calcoli nativi già verificati sopra.
    fixture <- list(axes=list(NA,xlim=c(0,1),ylim=c(0,2)),x=seq(0,1,length.out=1001),
        curves=rep(list(list(y=rep(1,1001),style=list(lwd=1))),151))
    testthat::local_mocked_bindings(mzSynthesisLikelihoodData=function(...)fixture,.package='MetaSynthesis')
    d <- mz_model_data();o <- mz_test_options('generic',study='study',yi='yi',vi='vi',forest=FALSE,lhPlotShow=TRUE)
    path <- tempfile(fileext='.bin');on.exit(unlink(path),add=TRUE)
    make <- function(){a<-mz_test_analysis(o,d,analysisId=69L);a$.setStatePathSource(function()path);a}
    a <- make();a$run()
    expect_identical(a$results$likelihood$mode,'raster')
    expect_identical(a$results$likelihood$state$renderMode,'raster')
    a$.save();b<-make();b$init();b$.load();b$postInit()
    expect_identical(b$results$likelihood$mode,'raster')
})

test_that('Presentation changes reuse cached diagnostics and do not refit the main model', {
    d <- mz_model_data();o <- mz_test_options('generic',study='study',yi='yi',vi='vi',forest=FALSE,
        baujatPlotShow=TRUE,lhPlotShow=TRUE,infQQPlotShow=TRUE)
    a <- mz_test_analysis(o,d,analysisId=67L);a$run()
    a$.__enclos_env__$private$.cache$context$cacheProof <- 'unchanged'
    before <- a$results$classicState$state$entries[c('baujat','likelihood','qq')]
    expect_true(all(vapply(before,function(x)!is.null(x$value)&&is.null(x$value$mzError),FALSE)))
    hasEnvironment <- function(x)if(is.environment(x)||is.function(x))TRUE else
        if(is.list(x))any(vapply(x,hasEnvironment,FALSE)) else FALSE
    expect_false(any(vapply(before,function(x)hasEnvironment(x$value),FALSE)))
    option <- o$option('baujatPlotSymbol');option$value <- 'slab';a$run()
    expect_identical(a$results$state$context$cacheProof,'unchanged')
    expect_identical(a$results$classicState$state$entries[names(before)],before)
    testthat::local_mocked_bindings(llplot=function(...)stop('Repeated likelihood computation'),.package='metafor')
    testthat::local_mocked_bindings(rma.uni=function(...)stop('Repeated fit'),.package='metafor')
    testthat::local_mocked_bindings(rnorm=function(...)stop('Repeated simulation'),.package='stats')
    for(size in c(5,9)) {
        grDevices::pdf(NULL,width=size,height=5)
        tryCatch(for(name in c('baujat','likelihood','qq'))expect_true(
            mz_service('mzSynthesisClassicPlot')(a$results$get(name),a$results$state,a$results$classicState$state,o)),
            finally=grDevices::dev.off())
    }
})
