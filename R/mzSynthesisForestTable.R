# Trasferimento della tabella Forest di Metafora ai risultati Table di jamovi.
# Le descrittive degli input sono distinte dalle stime dei modelli già calcolati.
mzSynthesisForestOrder <- function(context, options, mzTranslate=mzSynthesisIdentity) {
    . <- mzTranslate
    ctx <- context; yi <- ctx$yi; vi <- ctx$vi
    predicted <- mzSynthesisFitted(ctx)
    criterion <- options$forestOrder
    if(!mzSynthesisUnivariate(ctx) && criterion %in% c('rstandard','abs.rstandard'))criterion <- 'none'
    indices <- switch(criterion,
        none=seq_along(yi),study=order(ctx$labels),studyDesc=order(ctx$labels,decreasing=TRUE),
        obs=order(yi),fit=order(predicted),prec=order(vi,yi),
        resid=order(yi-predicted,yi),
        rstandard=order(stats::rstandard(ctx$fit)$z,yi),
        abs.resid=order(abs(yi-predicted),yi),
        abs.rstandard=order(abs(stats::rstandard(ctx$fit)$z),yi))
    groups <- character(); labels <- NULL
    if(length(ctx$grouping)) {
        labels <- as.character(ctx$grouping)
        labels[is.na(labels)] <- .('Missing subgroup')
        groups <- if(is.factor(ctx$grouping))levels(droplevels(ctx$grouping)) else sort(unique(labels))
        if(anyNA(ctx$grouping))groups <- c(groups,.('Missing subgroup'))
        # L'ordine delle sezioni è distinto dal criterio degli studi. Filtrare
        # la stessa permutazione per gruppo conserva anche parità e righe associate.
        if(!isTRUE(options$ordSubgr))groups <- rev(groups)
        studyIndices <- indices
        indices <- unlist(lapply(groups,function(g)
            studyIndices[labels[studyIndices]==g]),use.names=FALSE)
    }
    list(indices=indices,groups=groups,labels=labels)
}

mzSynthesisForestInputs <- function(state) {
    ctx <- state$context; key <- state$key
    map <- switch(key$family,
        correlations=c(inputR='ri',inputN='ni'),
        reliability=c(inputAlpha='ai',inputItems='mi',inputAlphaN='ni'),
        singleMean=c(inputN1='ni',inputMean1='mi',inputSD1='sdi'),
        dichotomous=c(inputA='ai',inputB='bi',inputC='ci',inputD='di'),
        means=c(inputN1='n1i',inputMean1='m1i',inputSD1='sd1i',
                inputN2='n2i',inputMean2='m2i',inputSD2='sd2i'),
        proportions=c(inputEvents='xi',inputTotal='ni'),character())
    if(key$family!='generic')return(stats::setNames(lapply(map,function(n)ctx$inputs[[n]]),names(map)))
    # Conserva gli input originali: SE e limiti CI non si ricostruiscono da vi.
    mode <- if(is.null(key$uncertainty))'vimt' else key$uncertainty$type
    names <- switch(mode,vimt=c('inputEffect','inputVariance'),seimt=c('inputEffect','inputSE'),
                    cimt=c('inputEffect','inputLower','inputUpper'))
    stats::setNames(lapply(key$contract,function(n)as.numeric(jmvcore::toNumeric(key$data[[n]]))[ctx$rows]),names)
}

mzSynthesisForestInputSummary <- function(inputs, family, indices) {
    values <- lapply(inputs,function(x)x[indices])
    mzWeighted <- function(x,n)sum(x*n)/sum(n)
    mzPooledSD <- function(x,n)sqrt(sum((n-1)*x^2)/sum(n-1))
    switch(family,
        correlations=list(inputR=mzWeighted(values$inputR,values$inputN),inputN=sum(values$inputN)),
        reliability=list(inputAlpha=mzWeighted(values$inputAlpha,values$inputAlphaN),
            inputItems=stats::median(values$inputItems),inputAlphaN=sum(values$inputAlphaN)),
        singleMean=list(inputN1=sum(values$inputN1),inputMean1=mzWeighted(values$inputMean1,values$inputN1),
            inputSD1=mzPooledSD(values$inputSD1,values$inputN1)),
        means=list(inputN1=sum(values$inputN1),inputMean1=mzWeighted(values$inputMean1,values$inputN1),
            inputSD1=mzPooledSD(values$inputSD1,values$inputN1),inputN2=sum(values$inputN2),
            inputMean2=mzWeighted(values$inputMean2,values$inputN2),inputSD2=mzPooledSD(values$inputSD2,values$inputN2)),
        dichotomous=,proportions=lapply(values,sum),list())
}

# I riepiloghi convertiti non devono usare le etichette degli input osservati disabilitati.
mzSynthesisForestSummaryHeaders <- function(table,key,mzTranslate=mzSynthesisIdentity) {
    . <- mzTranslate
    if(!key$family %in% c('means','singleMean') || !length(key$meanSources))return(invisible(NULL))
    for(i in seq_along(key$meanSources))if(key$meanSources[i]!='reported') {
        table$columns[[paste0('inputMean',i)]]$setTitle(if(key$family=='singleMean').('Estimated mean') else
            jmvcore::format(.('Estimated mean — Group {group}'),group=i))
        table$columns[[paste0('inputSD',i)]]$setTitle(if(key$family=='singleMean').('Estimated SD') else
            jmvcore::format(.('Estimated SD — Group {group}'),group=i))
    }
    invisible(NULL)
}

mzSynthesisForestTable <- function(results, options, state) {
    . <- options$translate
    ctx <- state$context; key <- state$key; fit <- ctx$fit
    display <- mzSynthesisDisplay(key$measure,options$backTransform,options$translate)
    inputs <- mzSynthesisForestInputs(state)
    ordering <- mzSynthesisForestOrder(ctx,options,options$translate)
    weights <- mzSynthesisWeights(ctx)/100
    z <- stats::qnorm((1+options$level/100)/2)
    rows <- list()
    mzStudy <- function(i)c(list(study=ctx$labels[i],year=ctx$year[i],
        subgroup=if(length(ordering$labels))ordering$labels[i] else NA_character_),
        lapply(inputs,function(x)x[i]),list(effect=display$transform(ctx$yi[i]),
        lower=display$transform(ctx$yi[i]-z*sqrt(ctx$vi[i])),
        upper=display$transform(ctx$yi[i]+z*sqrt(ctx$vi[i])),weight=weights[i],
        variance=ctx$vi[i],se=sqrt(ctx$vi[i])))
    mzSummary <- function(label,indices,estimate,lower,upper,se,group=NA_character_)
        c(list(study=label,year=NA_character_,subgroup=group),
          mzSynthesisForestInputSummary(inputs,key$family,indices),
          list(effect=display$transform(estimate),lower=display$transform(lower),
               upper=display$transform(upper),weight=sum(weights[indices]),variance=se^2,se=se))
    if(length(ordering$groups)) {
        for(group in ordering$groups) {
            ix <- ordering$indices[ordering$labels[ordering$indices]==group]
            rows <- c(rows,lapply(ix,mzStudy))
            summaries <- Filter(function(x)identical(x$group,group),ctx$groups)
            if(!length(ctx$moderators) && length(summaries)) {
                summary <- summaries[[1]]
                rows[[length(rows)+1L]] <- mzSummary(.('Subgroup summary'),ix,
                    summary$estimate,summary$lower,summary$upper,summary$se,group)
            }
        }
    } else rows <- lapply(ordering$indices,mzStudy)
    # Come Metafora, la tabella ha riepiloghi soltanto per modelli senza moderatori.
    if(!length(ctx$moderators))rows[[length(rows)+1L]] <- mzSummary(.('Overall summary'),
        seq_along(ctx$yi),as.numeric(fit$b),fit$ci.lb,fit$ci.ub,fit$se)
    table <- results$forestTable
    # Le intestazioni degli input seguono i nomi scelti nel dataset, non gli ID interni.
    headerRoles <- switch(key$family,
        correlations=c(inputR='ri',inputN='corN'),
        reliability=c(inputAlpha='alpha',inputItems='items',inputAlphaN='alphaN'),
        singleMean=c(inputN1='n',inputMean1='mean',inputSD1='sd'),
        dichotomous=c(inputA='ai',inputB='bi',inputC='ci',inputD='di'),
        means=c(inputN1='n1i',inputMean1='m1i',inputSD1='sd1i',inputN2='n2i',inputMean2='m2i',inputSD2='sd2i'),
        proportions=c(inputEvents='xi',inputTotal='propN'),
        generic=c(inputEffect='yi',inputVariance='vi',inputSE='vi',inputLower='ciLower',inputUpper='ciUpper'))
    for(name in names(headerRoles)) {
        value <- options[[headerRoles[[name]]]]
        if(length(value)==1L && !is.na(value) && nzchar(value))table$columns[[name]]$setTitle(value)
    }
    mzSynthesisForestSummaryHeaders(table,key,.)
    for(name in c('study','year','subgroup')) {
        value <- options[[name]]
        if(length(value)==1L && !is.na(value) && nzchar(value))table$columns[[name]]$setTitle(value)
    }
    if(key$family=='dichotomous') {
        for(name in c('inputA','inputB'))table$columns[[name]]$setSuperTitle(.('Experimental Group'))
        for(name in c('inputC','inputD'))table$columns[[name]]$setSuperTitle(.('Control Group'))
    }
    for(name in c('lower','upper'))table$columns[[name]]$setSuperTitle(
        jmvcore::format(.('{level}% CI'),level=options$level))
    note <- paste(.('Study intervals use normal Wald limits. Display scale:'),display$scale,
        .('Variances and SEs remain on the analysis scale. Summary effects and confidence limits come from the fitted models.'),
        .('Input summaries are descriptive: counts are summed; means and correlations use sample-size weights; SDs pool within-study variances using N - 1; item counts use the median.'),
        .('Subgroup summary weights are shares of the overall model weights. No pooled-effect summary is shown with moderators.'))
    mzSynthesisTable(results,'forestTable',rows,note)
}
