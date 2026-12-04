# Sensibilità Classic: ogni stima proviene da un fit metafor sul sottoinsieme esplicito.
mzSynthesisSensitivity <- function(ctx,key,kind,options,mzTranslate=mzSynthesisIdentity,ordering=NULL) {
    . <- mzTranslate
    if(length(ctx$moderators))stop(.('Cumulative and leave-one-out analyses require a model without moderators.'),call.=FALSE)
    # La presenza del sottogruppo governa i fit; Subgroup order cambia soltanto la presentazione.
    grouping <- ctx$grouping
    groups <- if(length(grouping))split(seq_along(ctx$yi),droplevels(grouping)) else list(seq_along(ctx$yi))
    rows <- list()
    for(g in seq_along(groups)) {
        indices <- groups[[g]]
        if(kind=='cumulative') {
            # L'ordine definisce i prefissi inclusi nei refit, non la sola posizione grafica.
            orderValue <- switch(options$cumulativeOrder,se=sqrt(ctx$vi[indices]),
                study=if(identical(options$cumulativeDirection,'none'))indices else ctx$labels[indices],variable={
                    if(!length(ordering))stop(.('Select a cumulative ordering variable.'),call.=FALSE)
                    ordering[indices]
                })
            indices <- indices[order(orderValue,decreasing=options$cumulativeDirection=='desc',na.last=TRUE)]
        }
        for(i in seq_along(indices)) {
            selected <- if(kind=='loo')indices[-i] else indices[seq_len(i)]
            label <- ctx$labels[indices[i]]
            group <- if(length(grouping))names(groups)[g] else ''
            reference <- as.numeric(ctx$fit$b)
            if(length(grouping)) {
                groupIndex <- match(group,vapply(ctx$groups,`[[`,'','group'))
                reference <- if(is.na(groupIndex))NA_real_ else ctx$groups[[groupIndex]]$estimate
            }
            singleKey <- key
            if(length(selected)==1L)singleKey$test <- 'z'
            result <- tryCatch(mzSynthesisRefit(ctx,singleKey,selected,moderators=FALSE),error=identity)
            if(inherits(result,'error')) {
                warning(jmvcore::format(.('Sensitivity estimate unavailable for {study}: {reason}'),
                    study=label,reason=conditionMessage(result)),call.=FALSE)
                rows[[length(rows)+1L]] <- list(study=label,group=group,step=i,reference=reference,k=length(selected),estimate=NA_real_,
                    lower=NA_real_,upper=NA_real_,p=NA_real_,tau=NA_real_,tau2=NA_real_,I2=NA_real_,piLower=NA_real_,piUpper=NA_real_)
                next
            }
            prediction <- isTRUE(options[[if(kind=='loo')'leave1outPrediction' else 'cumulativePrediction']])
            pred <- if(prediction && key$method!='FE' && result$k>=2L)stats::predict(result) else NULL
            rows[[length(rows)+1L]] <- list(study=label,group=group,step=i,reference=reference,k=result$k,estimate=as.numeric(result$b),
                lower=result$ci.lb,upper=result$ci.ub,p=result$pval,
                tau=if(result$k>=2L && key$method!='FE')sqrt(result$tau2) else NA_real_,
                tau2=if(result$k>=2L && key$method!='FE')result$tau2 else NA_real_,I2=if(result$k>=2L)result$I2/100 else NA_real_,
                piLower=if(is.null(pred))NA_real_ else pred$pi.lb,
                piUpper=if(is.null(pred))NA_real_ else pred$pi.ub)
        }
    }
    if(kind=='loo') {
        # Il callback grafico usa solo statistiche già preparate e conservate in cache.
        prediction <- isTRUE(options$leave1outPrediction) && key$method!='FE'
        pred <- if(prediction)stats::predict(ctx$fit) else NULL
        attr(rows,'pooled') <- list(study='',group='',estimate=as.numeric(ctx$fit$b),
            lower=ctx$fit$ci.lb,upper=ctx$fit$ci.ub,p=ctx$fit$pval,
            I2=ctx$fit$I2/100,tau=sqrt(ctx$fit$tau2),tau2=ctx$fit$tau2,
            piLower=if(is.null(pred))NA_real_ else pred$pi.lb,
            piUpper=if(is.null(pred))NA_real_ else pred$pi.ub)
    }
    rows
}

mzSynthesisSensitivityRows <- function(rows,ctx,key,kind,options,display) {
    # Le vecchie cache prive di group vengono ricostruite dalla regia al cambio di schema.
    if(length(rows) && length(rows[[1]]$group)) {
        groups <- unique(vapply(rows,`[[`,'','group'))
        groups <- sort(groups,decreasing=isTRUE(options[[if(kind=='loo')'leave1outGroupOrder' else 'cumulativeGroupOrder']]))
        rows <- unlist(lapply(groups,function(group) {
            block <- rows[vapply(rows,function(r)identical(r$group,group),logical(1))]
            if(kind=='loo') {
                values <- switch(options$leave1outOrder,shift=vapply(block,function(r)-abs(r$estimate-r$reference),0),
                    estimate=vapply(block,`[[`,0,'estimate'),pval=vapply(block,`[[`,0,'p'),
                    study=vapply(block,`[[`,'','study'),studyDesc=vapply(block,`[[`,'','study'),NULL)
                if(!is.null(values))block <- block[order(values,
                    decreasing=options$leave1outOrder=='studyDesc',na.last=TRUE)]
            }
            block
        }),recursive=FALSE)
    }
    if(kind=='loo' && length(rows) && is.null(rows[[1]]$group)) {
        column <- switch(options$leave1outOrder,shift='estimate',estimate='estimate',pval='p',
            study='study',studyDesc='study',NULL)
        if(!is.null(column)) {
            values <- vapply(rows,function(r)r[[column]],if(column=='study')'' else 0)
            if(options$leave1outOrder=='shift')values <- -abs(values-as.numeric(ctx$fit$b))
            rows <- rows[order(values,decreasing=options$leave1outOrder=='studyDesc',na.last=TRUE)]
        }
    }
    lapply(rows,function(row) {
        for(name in c('estimate','lower','upper','piLower','piUpper'))row[[name]] <- display$transform(row[[name]])
        if(kind=='loo')row$k <- NULL
        if(kind=='loo')row$step <- NULL
        row$reference <- NULL
        row
    })
}
