mzSynthesisVerifiedMetafor <- c('5.2.1')

# Contratti condivisi dei motori: i backend non implementano formule statistiche.
# La validazione R è autorevole; YAML e JS anticipano i vincoli nella UI e devono
# restare allineati tramite i test dei contratti e delle transizioni di pooling.
mzSynthesisOption <- function(options,name,default=NULL) {
    value <- options[[name]]
    if(is.null(value) || !length(value))default else value
}

mzSynthesisPooling <- function(options)mzSynthesisOption(options,'pooling','inverse')

mzSynthesisEffectCorrection <- function(options,family,measure,pooling='inverse') {
    if(!family %in% c('dichotomous','proportions'))return(NULL)
    if(measure=='PETO')return(list(add=0,to='none',drop00=TRUE))
    if(pooling=='glmm')return(list(add=.5,to='only0',drop00=family=='dichotomous' && isTRUE(mzSynthesisOption(options,'dropDoubleZero',TRUE))))
    list(add=mzSynthesisOption(options,'continuityAdd',.5),
         to=mzSynthesisOption(options,'continuityTo','only0'),
         drop00=family=='dichotomous' && measure %in% c('OR','RR') &&
             isTRUE(mzSynthesisOption(options,'dropDoubleZero',TRUE)))
}

mzSynthesisEngineFit <- function(prepared,key,mzTranslate=mzSynthesisIdentity) {
    . <- mzTranslate
    pooling <- if(is.null(key$pooling))'inverse' else key$pooling
    if(pooling=='inverse')stop('Internal engine dispatch requires an alternative pooling model.',call.=FALSE)
    if(pooling %in% c('mh','peto') && length(prepared$moderators))
        stop(.('Mantel–Haenszel and Peto pooling do not support moderators. Use inverse-variance pooling for meta-regression.'),call.=FALSE)
    args <- c(prepared$inputs,list(data=prepared$mods,slab=prepared$labels,level=key$level))
    correction <- key$effectCorrection
    if(pooling=='mh') {
        args$measure <- key$measure
        args$add <- c(correction$add,if(isTRUE(key$mhCorrection))correction$add else 0)
        args$to <- c(correction$to,if(isTRUE(key$mhCorrection))correction$to else 'none')
        args$drop00 <- rep(correction$drop00,2L)
        return(do.call('rma.mh',args,envir=asNamespace('metafor')))
    }
    if(pooling=='peto')return(do.call('rma.peto',c(args,list(add=0,to='none',drop00=c(TRUE,TRUE))),envir=asNamespace('metafor')))
    if(pooling=='glmm') {
        args$measure <- key$measure
        if(key$family=='proportions')args$mi <- NULL
        if(key$family=='dichotomous') {
            args$model <- key$glmmModel;args$nAGQ <- key$glmmPoints
            args$drop00 <- correction$drop00
        }
        args$method <- 'ML';args$test <- 'z'
        args$add <- .5;args$to <- 'only0'
        if(length(prepared$moderators))args$mods <- stats::reformulate(names(prepared$mods),env=baseenv())
        return(do.call('rma.glmm',args,envir=asNamespace('metafor')))
    }
    stop(.('The selected pooling method is not supported for this model.'),call.=FALSE)
}

# Il predittore GLMM è X beta sulla scala del legame. fitted.rma delega a
# predict(), che richiede anche limiti predittivi non supportati da questa classe.
mzSynthesisFitted <- function(context) {
    if(inherits(context$fit,'rma.glmm'))return(as.numeric(context$fit$X %*% context$fit$b))
    as.numeric(stats::fitted(context$fit))
}

mzSynthesisWeights <- function(context) {
    if(inherits(context$fit,'rma.glmm'))return(rep(NA_real_,length(context$yi)))
    as.numeric(stats::weights(context$fit))
}

mzSynthesisUnivariate <- function(context)inherits(context$fit,'rma.uni') &&
    !inherits(context$fit,'rma.uni.selmodel')

mzSynthesisEffectiveOptions <- function(options,context) {
    if(mzSynthesisUnivariate(context))return(options)
    . <- options$translate
    values <- if(inherits(options,'Options'))options$values() else options
    values$translate <- .
    values$method <- context$fit$method
    values$test <- context$fit$test
    values
}

mzSynthesisPooledPresent <- function(results,options,state) {
    # Questi metodi hanno verosimiglianze e classi diverse: non ristimarli
    # silenziosamente come rma.uni per offrire una diagnostica opzionale incompatibile.
    for(name in c('fitStats','estimatorComparison','estimatorPlot','trimfillPlot','trimfillTable',
        'selectionPlot','selectionTable','selectionFit','heterogeneityProfile','heterogeneityCI',
        'influence','qq','likelihood','scatter','radial','baujat','gosh','tost','tostSummary',
        'tostTests','tostIntervals','loo','looTable','cumulative','cumulativeTable','labbe',
        'biasTests','tesTable','tesPower','pcurve','puniformBias','puniformEstimate','report'))
        results$get(name)$setVisible(FALSE)
    results$classicState$setState(NULL)
    if(isTRUE(options$forestTableShow))mzSynthesisForestTable(results,options,state) else
        results$forestTable$setVisible(FALSE)
    if(isTRUE(options$showModelFit)) {
        stats <- as.matrix(state$context$fit$fit.stats)
        rows <- lapply(colnames(stats),function(method)list(label=method,
            likelihood=stats['ll',method],deviance=stats['dev',method],
            AIC=stats['AIC',method],BIC=stats['BIC',method],AICc=stats['AICc',method]))
        mzSynthesisTable(results,'fitStats',rows)
    }
    character()
}
