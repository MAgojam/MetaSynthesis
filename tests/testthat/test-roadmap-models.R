mz_pool_analysis <- function(family,pooling,measure,data=mz_model_data(),extra=list()) {
    args <- c(list(modelType=family,study='study',forest=FALSE,pooling=pooling),as.list(mz_specs[[family]]$vars))
    args[[if(family=='dichotomous')'measureDich' else 'measureProp']] <- measure
    args <- utils::modifyList(args,extra)
    a <- mz_test_analysis(do.call(mz_test_options,args),data,analysisId=1L)
    a$run();a
}

test_that('Dedicated MH and Peto backends match the native pooled estimators', {
    d <- mz_model_data()
    for(measure in c('OR','RR','RD'))for(correction in c(FALSE,TRUE)) {
        a <- mz_pool_analysis('dichotomous','mh',measure,d,list(mhCorrection=correction,level=90))
        fit <- a$results$state$context$fit
        expect_s3_class(fit,'rma.mh')
        reference <- metafor::rma.mh(ai=d$ai,bi=d$bi,ci=d$ci,di=d$di,measure=measure,
            add=c(.5,if(correction).5 else 0),to=c('only0',if(correction)'only0' else 'none'),
            drop00=measure %in% c('OR','RR'),level=90)
        for(n in c('b','se','pval','ci.lb','ci.ub','QE','QEp','I2'))
            expect_equal(as.numeric(fit[[n]]),as.numeric(reference[[n]]),tolerance=1e-10)
        expect_identical(a$results$state$key$method,'FE')
        expect_match(paste(a$results$model$state$note,collapse=' '),'Mantel',fixed=TRUE)
    }
    a <- mz_pool_analysis('dichotomous','peto','PETO',d)
    reference <- metafor::rma.peto(ai=d$ai,bi=d$bi,ci=d$ci,di=d$di,add=0,to='none',drop00=TRUE)
    expect_s3_class(a$results$state$context$fit,'rma.peto')
    expect_equal(as.numeric(a$results$state$context$fit$b),as.numeric(reference$b),tolerance=1e-10)
    expect_equal(a$results$state$context$fit$se,reference$se,tolerance=1e-10)
})

test_that('GLMM uses the binomial count likelihood without invented inverse-variance weights', {
    d <- mz_model_data();d$xi[1] <- 0;d$xi[2] <- d$ni[2]
    a <- mz_pool_analysis('proportions','glmm','PLO',d,list(forestTableShow=TRUE,
        permutationPlotShow=TRUE,selectionProfileShow=TRUE,trimfillPlotShow=TRUE))
    fit <- a$results$state$context$fit
    reference <- metafor::rma.glmm(xi=d$xi,ni=d$ni,measure='PLO',method='ML',test='z')
    expect_s3_class(fit,'rma.glmm')
    for(n in c('b','se','ci.lb','ci.ub','tau2','I2'))expect_equal(as.numeric(fit[[n]]),as.numeric(reference[[n]]),tolerance=1e-7)
    expect_equal(fit$k,nrow(d))
    expect_true(all(is.na(mz_service('mzSynthesisWeights')(a$results$state$context))))
    expect_true(is.na(a$results$heterogeneity$state$rows[[1]]$Q))
    for(n in c('permutationPlot','selectionProfile','trimfillPlot'))expect_false(a$results$get(n)$visible)
    expect_true(a$results$model$visible)
    expect_match(paste(a$results$model$state$note,collapse=' '),'GLMM fitted by ML',fixed=TRUE)
})

test_that('Continuity choices and double-zero exclusion agree with escalc', {
    d <- mz_model_data();d$ai[1:3] <- c(0,0,120);d$bi[1:3] <- c(100,100,0)
    d$ci[1:3] <- c(0,10,110);d$di[1:3] <- c(100,90,0)
    for(add in c(0,.5,1))for(to in c('none','only0','all','if0all'))for(drop in c(FALSE,TRUE)) {
        m <- suppressWarnings(mz_fit_model('dichotomous',d,list(measureDich='OR',continuityAdd=add,
            continuityTo=to,dropDoubleZero=drop)))
        ref <- suppressWarnings(metafor::escalc(measure='OR',ai=d$ai,bi=d$bi,ci=d$ci,di=d$di,
            add=add,to=to,drop00=drop))
        good <- is.finite(ref$yi)&is.finite(ref$vi)&ref$vi>0
        expect_equal(m$context$yi,as.numeric(ref$yi[good]))
        expect_equal(m$context$vi,as.numeric(ref$vi[good]))
        expect_identical(m$context$rows,which(good))
    }
    for(add in c(0,.5)) {
        m <- mz_fit_model('proportions',extra=list(measureProp='PLO',continuityAdd=add,continuityTo='all'))
        ref <- metafor::escalc(measure='PLO',xi=mz_model_data()$xi,ni=mz_model_data()$ni,add=add,to='all')
        expect_equal(m$context$yi,as.numeric(ref$yi));expect_equal(m$context$vi,as.numeric(ref$vi))
    }
})

test_that('Generic measure identification changes labels and display, not supplied effects', {
    for(measure in c('GEN','OR','RR','MD','SMD','ZCOR','PLO')) {
        m <- mz_fit_model('generic',extra=list(genericMeasure=measure,genericN='ni'))
        expect_identical(m$key$measure,measure)
        expect_equal(m$context$yi,mz_model_data()$yi)
        expect_equal(m$context$vi,mz_model_data()$vi)
        expect_equal(m$context$ni,mz_model_data()$ni)
    }
    expect_error(mz_fit_model('dichotomous',extra=list(pooling='mh',measureDich='AS')),'supported by the selected pooling')
    a <- mz_pool_analysis('dichotomous','mh','OR',extra=list(moderator='mod'))
    expect_null(a$results$state)
    expect_match(a$results$get('analysisNotice')$content,'do not support moderators',fixed=TRUE)
})

test_that('Raw-count MH retains single-zero studies even without study corrections', {
    d <- mz_model_data();d$ai[1:2] <- 0;d$ci[1] <- 0
    for(measure in c('OR','RR','RD'))for(drop in c(FALSE,TRUE)) {
        a <- mz_pool_analysis('dichotomous','mh',measure,d,list(continuityAdd=0,
            continuityTo='none',dropDoubleZero=drop,forestTableShow=TRUE))
        fit <- a$results$state$context$fit
        ref <- suppressWarnings(metafor::rma.mh(ai=d$ai,bi=d$bi,ci=d$ci,di=d$di,measure=measure,
            add=c(0,0),to=c('none','none'),drop00=rep(drop&&measure!='RD',2)))
        expect_equal(as.numeric(fit$b),as.numeric(ref$b));expect_equal(fit$se,ref$se)
        expect_identical(fit$k,ref$k)
        expect_equal(a$results$heterogeneity$state$rows[[1]]$df,ref$k.yi-1)
        expect_true(2L %in% a$results$state$context$rows)
        expect_true(is.na(a$results$state$context$yi[match(2,a$results$state$context$rows)] )||measure=='RD')
    }
})

test_that('GLMM and count pooling retain working native forest and funnel callbacks', {
    grDevices::pdf(NULL,width=15,height=12);on.exit(grDevices::dev.off(),add=TRUE)
    for(pool in c('mh','peto','glmm'))for(grouped in c(FALSE,TRUE)) {
        family <- if(pool=='glmm')'proportions' else 'dichotomous'
        measure <- if(pool=='glmm')'PLO' else if(pool=='peto')'PETO' else 'OR'
        a <- mz_pool_analysis(family,pool,measure,extra=list(forest=TRUE,funnel=TRUE,
            subgroup=if(grouped)'group' else NULL,moderator=if(pool=='glmm'&&!grouped)'mod' else character(),
            vifTableShow=TRUE,forestOrder='study',mainTitle='Count likelihood',shadeRows=TRUE,showweights=TRUE))
        expect_s3_class(a$results$state$context$fit,paste0('rma.',pool))
        if(pool=='glmm'&&!grouped) {
            expect_true(a$results$vifTable$visible)
            native <- metafor::vif(a$results$state$context$fit,btt=list(2),reestimate=FALSE,sim=FALSE)
            expect_equal(a$results$vifTable$state$rows[[1]]$vif,native$vif[[1]]$vif)
        }
        expect_no_error(a$.__enclos_env__$private$.mzForest(a$results$forest,NULL,NULL))
        if(pool=='glmm'&&!grouped)expect_false(a$results$funnel$visible) else
            expect_no_error(a$.__enclos_env__$private$.mzFunnel(a$results$funnel,NULL,NULL))
    }
})
