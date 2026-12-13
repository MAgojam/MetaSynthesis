test_that('Derived keys are compact, deterministic and sensitive to every selected input', {
    for(family in names(mz_specs)) {
        data <- mz_model_data()
        o <- mz_model_options(family,list(moderator='mod'))
        key <- mz_service('mzSynthesisRequest')(o,data)$key
        compact <- mz_service('mzSynthesisCacheKey')(key)
        expect_null(compact$data)
        expect_match(compact$inputHash,'^[0-9a-f]{64}$')
        legacy <- key;legacy$inputHash <- NULL
        expect_identical(mz_service('mzSynthesisCacheKey')(legacy),compact)
        column <- unname(mz_specs[[family]]$vars[1])
        data[[column]][1] <- data[[column]][1]+.01
        changed <- mz_service('mzSynthesisRequest')(o,data)$key
        expect_false(identical(mz_service('mzSynthesisCacheKey')(changed),compact))
        data <- mz_model_data();data$mod[2] <- data$mod[2]+1
        changed <- mz_service('mzSynthesisRequest')(o,data)$key
        expect_false(identical(mz_service('mzSynthesisCacheKey')(changed),compact))
    }
    data <- mz_model_data()[rep(seq_len(13),100),]
    key <- mz_service('mzSynthesisRequest')(mz_model_options('generic'),data)$key
    expect_lt(length(serialize(mz_service('mzSynthesisCacheKey')(key),NULL)),length(serialize(key,NULL))/10)
})

test_that('Compacting saved keys preserves the root data, cached calculations and images', {
    m <- mz_fit_model('generic')
    ns <- asNamespace('MetaSynthesis')
    results <- mz_test_results(options=mz_test_options())
    legacy <- m$key;legacy$inputHash <- NULL
    results$setState(list(key=legacy,context=m$context))
    results$classicState$setState(list(baseKey=legacy,entries=list(proof=42)))
    results$forest$setState(list(key=legacy,renderVersion=2L));results$forest$.setPath('unchanged.svg')
    before <- serialize(m$context,NULL)
    mz_service('mzSynthesisCompactResultKeys')(results)
    expect_identical(results$state$key$data,m$key$data)
    expect_identical(serialize(results$state$context,NULL),before)
    expect_null(results$forest$state$key$data)
    expect_null(results$classicState$state$baseKey$data)
    expect_equal(results$classicState$state$entries$proof,42)
    expect_identical(results$forest$filePath,'unchanged.svg')
})

test_that('Heterogeneity and subgroup tables contain native numeric values without rounding', {
    ns <- asNamespace('MetaSynthesis')
    for(family in names(mz_specs))for(inference in c('z','knha')) {
        m <- mz_fit_model(family,extra=list(subgroup='group',moderator='mod',test=inference,
            backTransform=FALSE,scatterPlotShow=FALSE,leave1outPlotShow=FALSE,
            leave1outTableShow=FALSE,cumulativePlotShow=FALSE,cumulativeTableShow=FALSE))
        results <- mz_test_results(options=mz_test_options(family))
        mz_service('mzSynthesisPresent')(results,m$options,list(key=m$key,context=m$context),mz_model_data())
        row <- results$heterogeneity$state$rows[[1]]
        for(name in c('tau2','I2','H2','R2','Q')) {
            expect_type(row[[name]],'double')
            native <- switch(name,tau2=m$context$fit$tau2,I2=m$context$fit$I2,
                H2=m$context$fit$H2,R2=m$context$fit$R2,Q=m$context$fit$QE)
            expect_equal(row[[name]],native)
        }
        expect_equal(row$tau2Se,m$context$fit$se.tau2)
        expect_type(results$subgroups$state$rows[[1]]$I2,'double')
        expect_equal(results$subgroups$state$rows[[1]]$Qp,m$context$groups[[1]]$Qp)
        last <- tail(results$subgroups$state$rows,1)[[1]]
        expect_equal(last$Q,m$context$subgroupTest$statistic)
        expect_equal(last$df1,m$context$subgroupTest$df1)
        expect_equal(last$df2,m$context$subgroupTest$df2)
        for(table in c('heterogeneity','subgroups'))for(col in results$get(table)$columns)
            if(col$name!='group')expect_true(col$type %in% c('number','integer'))
    }
})

test_that('The independent Poisson-binomial CDF matches exhaustive Bernoulli enumeration', {
    cdf <- mz_service('mzSynthesisPoissonBinomialCdf')
    for(p in list(c(.1,.4,.7),c(0,.01,.5,.99,1),c(.02,.07,.2,.6,.8,.9))) {
        outcomes <- as.matrix(expand.grid(rep(list(0:1),length(p))))
        mass <- apply(outcomes,1,function(x)prod(ifelse(x==1,p,1-p)))
        for(q in -1:length(p))expect_equal(cdf(q,p),sum(mass[rowSums(outcomes)<=q]),tolerance=1e-14)
    }
    for(q in 0:80)expect_equal(cdf(q,rep(.27,80)),pbinom(q,80,.27),tolerance=1e-13)
    expect_equal(cdf(0,numeric()),1)
    expect_error(cdf(1,c(.2,NA)), 'Invalid Poisson-binomial')
})

test_that('SJ2 GOSH uses native subset sampling and public per-subset HE initialized fits', {
    for(family in names(mz_specs)) {
        m <- mz_fit_model(family,extra=list(method='SJ2'))
        value <- mz_service('mzSynthesisDerived')('gosh',m$context$fit,m$key,
            subsets=24,seed=12,progbar=FALSE)
        scaffold <- mz_fit_model(family,extra=list(method='FE'))$context$fit
        native <- metafor::gosh(scaffold,subsets=24,seed=12,progbar=FALSE)
        expect_identical(value$incl,native$incl)
        for(i in seq_len(nrow(value$incl))) {
            idx <- value$incl[i,]
            a <- list(yi=m$context$yi,vi=m$context$vi,subset=idx,method='HE')
            initial <- suppressWarnings(do.call(metafor::rma,a))
            a$method <- 'SJ';a$control <- list(tau2.init=initial$tau2)
            fit <- suppressWarnings(do.call(metafor::rma,a))
            expect_equal(value$res$estimate[i],as.numeric(fit$b),tolerance=1e-10)
            expect_equal(value$res$tau2[i],fit$tau2,tolerance=1e-10)
            expect_equal(value$res$I2[i],fit$I2,tolerance=1e-10)
        }
    }
})

test_that('Legacy text tables migrate from saved fits without refitting or losing notes', {
    ns <- asNamespace('MetaSynthesis')
    for(family in names(mz_specs)) {
        m <- mz_fit_model(family,extra=list(subgroup='group',backTransform=FALSE,
            scatterPlotShow=FALSE,leave1outPlotShow=FALSE,leave1outTableShow=FALSE,
            cumulativePlotShow=FALSE,cumulativeTableShow=FALSE))
        results <- mz_test_results(options=mz_test_options(family))
        state <- list(key=m$key,context=m$context)
        mz_service('mzSynthesisPresent')(results,m$options,state,mz_model_data())
        state$presentation <- mz_service('mzSynthesisPresentationSnapshot')(results)
        results$setState(state)
        cached <- results$heterogeneity$state
        cached$rows[[1]]$tau2 <- 'old rounded value';cached$note <- 'Retained note'
        results$heterogeneity$setState(cached)
        cached <- results$subgroups$state
        cached$rows[[1]]$I2 <- 'old percent';cached$rows[[1]]$QTest <- 'old Q (p)'
        results$subgroups$setState(cached)
        before <- serialize(results$state$context,NULL)
        mz_service('mzSynthesisRestorePresentation')(results,m$options)
        expect_equal(results$heterogeneity$state$rows[[1]]$tau2,m$context$fit$tau2)
        expect_identical(results$heterogeneity$state$note,'Retained note')
        expect_equal(results$subgroups$state$rows[[1]]$Q,m$context$groups[[1]]$Q)
        expect_type(results$subgroups$state$rows[[1]]$I2,'double')
        expect_identical(serialize(results$state$context,NULL),before)
    }
})

test_that('SJ2 regression asymmetry matches an independently initialized public meta-regression', {
    for(family in names(mz_specs)) {
        m <- mz_fit_model(family,extra=list(method='SJ2'))
        value <- mz_service('mzSynthesisDerived')('regtest',m$context$fit,m$key)
        args <- list(yi=m$context$yi,vi=m$context$vi,mods=sqrt(m$context$vi),method='HE')
        initial <- do.call(metafor::rma,args)
        args$method <- 'SJ';args$control <- list(tau2.init=initial$tau2)
        expected <- do.call(metafor::rma,args)
        expect_equal(value$zval,expected$zval[2],tolerance=1e-10)
        expect_equal(value$pval,expected$pval[2],tolerance=1e-10)
    }
})

test_that('Independent diagnostic messages use separate native Notices and deduplicate text', {
    ns <- asNamespace('MetaSynthesis')
    options <- mz_test_options()
    results <- mz_test_results(options=options)
    mz_service('mzSynthesisNotice')(results,options,c('First message\nSecond message','First message'))
    notices <- Filter(function(item)inherits(item,'Notice'),results$items)
    expect_length(notices,2L)
    expect_identical(notices[[1]]$content,'First message')
    expect_identical(notices[[2]]$content,'Second message')
})
