test_that('Native backends match direct metafor fits for every supported measure and inference', {
    measures <- list(dichotomous=c('RR','OR','PETO','RD','AS'),
        means=c('MD','SMD','SMDH','SMD1','SMD1H','ROM'),
        correlations=c('COR','UCOR','ZCOR'),reliability=c('ARAW','AHW','ABT'),
        proportions=c('PR','PLN','PLO','PAS','PFT','PRZ'),generic='GEN')
    fields <- c(dichotomous='measureDich',means='measureMeans',correlations='measureCor',
        reliability='measureAlpha',proportions='measureProp')
    for(family in names(measures))for(measure in measures[[family]])for(inference in c('z','t','knha','adhoc')) {
        args <- c(list(modelType=family,study='study',forest=FALSE,test=inference),as.list(mz_specs[[family]]$vars))
        if(family!='generic')args[[fields[[family]]]] <- measure
        analysis <- mz_test_analysis(do.call(mz_test_options,args),mz_model_data())
        analysis$run()
        fit <- analysis$results$state$context$fit
        expect_false(is.null(fit),info=paste(family,measure,inference))
        nativeArgs <- mz_native_args(family,extra=list(method='REML',test=inference))
        if(family!='generic')nativeArgs$measure <- measure
        if(measure %in% c('RR','OR'))nativeArgs <- c(nativeArgs,list(add=.5,to='only0',drop00=TRUE))
        if(measure=='PETO')nativeArgs <- c(nativeArgs,list(add=0,to='none',drop00=TRUE))
        reference <- do.call(metafor::rma,nativeArgs)
        for(name in c('yi','vi','b','se','zval','pval','ci.lb','ci.ub','tau2','I2','QE','QEp'))
            expect_equal(as.numeric(fit[[name]]),as.numeric(reference[[name]]),tolerance=1e-10,
                info=paste(family,measure,inference,name))
    }
})
