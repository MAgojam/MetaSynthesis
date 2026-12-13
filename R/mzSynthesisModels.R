# Fit e sottogruppi: ricevono solo dati preparati e configurazione esplicita.
mzSynthesisFit <- function(prepared, key, mzTranslate=mzSynthesisIdentity) {
    yi <- prepared$yi
    vi <- prepared$vi
    mods <- prepared$mods
    moderators <- prepared$moderators
    fitArgs <- list(yi=yi,vi=vi,method=key$method,test=key$test,level=key$level,slab=prepared$labels)
    if(length(prepared$ni))fitArgs$ni <- prepared$ni
    # Un data.frame esplicito evita che metafor conservi l'ambiente R6 chiamante.
    fitArgs$data <- mods
    if(length(moderators)) {
        # La formula contiene soltanto nomi generati internamente.
        fitArgs$mods <- mzSynthesisModeratorFormula(mods,key)
    }
    # Il nome della funzione evita di incorporarne il corpo nella call salvata.
    fit <- if(is.null(key$pooling) || key$pooling=='inverse')mzSynthesisRma(fitArgs) else
        mzSynthesisEngineFit(prepared,key,mzTranslate)
    subgroups <- mzSynthesisSubgroups(prepared, key, mzTranslate)
    value <- list(fit=fit, yi=yi, vi=vi, labels=prepared$labels, year=prepared$year,
         inputs=prepared$inputs,ni=prepared$ni,grouping=prepared$grouping,
         rows=prepared$rows, excluded=prepared$excluded, scale=prepared$scale,
         moderators=moderators, groups=subgroups$groups,
         subgroupTest=subgroups$test,
         groupsMissing=subgroups$messages)
    if(length(prepared$conversions))value$conversions <- prepared$conversions
    if(length(key$interactions) || length(key$quadratics))value$modelFormula <- fitArgs$mods
    value
}

mzSynthesisSubgroups <- function(prepared, key, mzTranslate=mzSynthesisIdentity) {
    . <- mzTranslate
    groups <- list(); groupsMissing <- character(); groupTest <- NULL
    yi <- prepared$yi; vi <- prepared$vi
    if(length(key$subgroup)) {
        grouping <- prepared$grouping
        if(!is.factor(grouping))stop(.('Subgroup must be a nominal or ordinal variable.'),call.=FALSE)
        if(anyNA(grouping))groupsMissing <- .('Missing subgroup labels affect only subgroup estimates, not the overall model.')
        for(group in levels(droplevels(grouping))) {
            indices <- which(!is.na(grouping)&as.character(grouping)==group)
            if(length(indices)<2L) {
                groupsMissing <- c(groupsMissing,paste(.('Subgroup needs at least two studies:'),group))
                next
            }
            subfit <- tryCatch({
                if(is.null(key$pooling) || key$pooling=='inverse')
                    mzSynthesisRma(list(yi=yi[indices],vi=vi[indices],method=key$method,test=key$test,level=key$level)) else {
                    block <- prepared
                    block$inputs <- lapply(prepared$inputs,function(x)x[indices])
                    block$labels <- prepared$labels[indices]
                    block$moderators <- character();block$mods <- data.frame(row.names=seq_along(indices))
                    mzSynthesisEngineFit(block,key,mzTranslate)
                }
            },error=identity)
            if(inherits(subfit,'error')) {
                groupsMissing <- c(groupsMissing,paste(group,conditionMessage(subfit),sep=': '))
                next
            }
            predicted <- if(key$method!='FE' && !identical(key$pooling,'glmm'))stats::predict(subfit) else NULL
            groups[[length(groups)+1L]] <- list(group=group,k=subfit$k,Qdf=if(!length(subfit$QE))NA_real_ else
                if(length(subfit$k.yi))subfit$k.yi-subfit$p else subfit$k-subfit$p,
                estimate=as.numeric(subfit$b),lower=subfit$ci.lb,upper=subfit$ci.ub,
                se=subfit$se,p=subfit$pval,tau2=subfit$tau2,I2=subfit$I2/100,
                Q=if(length(subfit$QE))subfit$QE else NA_real_,Qp=if(length(subfit$QEp))subfit$QEp else NA_real_,
                piLower=if(is.null(predicted))NA_real_ else predicted$pi.lb,
                piUpper=if(is.null(predicted))NA_real_ else predicted$pi.ub)
        }
        if(nlevels(droplevels(grouping))>1L && !isTRUE(key$pooling %in% c('mh','peto','glmm'))) {
            complete <- !is.na(grouping)
            design <- stats::model.matrix(~group,data=data.frame(group=droplevels(grouping[complete])))
            difference <- tryCatch(mzSynthesisRma(list(yi=yi[complete],vi=vi[complete],
                mods=design[,-1L,drop=FALSE],method=key$method,test=key$test,level=key$level)),error=identity)
            if(inherits(difference,'error'))groupsMissing <- c(groupsMissing,conditionMessage(difference)) else
                groupTest <- list(statistic=difference$QM,df1=difference$QMdf[1],df2=difference$QMdf[2],p=difference$QMp)
        } else if(nlevels(droplevels(grouping))>1L)
            groupsMissing <- c(groupsMissing,.('The between-groups test is not available for this pooling method; subgroup estimates are fitted separately.'))
    }
    list(groups=groups, messages=groupsMissing,test=groupTest)
}

# Stessa variante SJ2 di Metafora Classic: inizializzazione HE, algoritmo SJ nativo.
# Ogni fit e sottogruppo riceve il proprio avvio; nessuna modifica al namespace metafor.
mzSynthesisRma <- function(args) {
    if(identical(args$method,'SJ2')) {
        initialArgs <- args
        initialArgs$method <- 'HE'
        initialArgs$control <- NULL
        initial <- do.call('rma',initialArgs,envir=asNamespace('metafor'))
        args$method <- 'SJ'
        if(is.null(args$control))args$control <- list()
        args$control$tau2.init <- initial$tau2
    }
    do.call('rma',args,envir=asNamespace('metafor'))
}

# Associazione termini/colonne del design, condivisa da etichette e regplot.
mzSynthesisModeratorTerms <- function(context) {
    fit <- context$fit
    design <- stats::model.matrix(mzSynthesisDesignFormula(context),data=fit$data)
    list(assignment=attr(design,'assign'),
        keep=if(length(fit$coef.na)==ncol(design))!fit$coef.na else rep(TRUE,ncol(design)))
}
