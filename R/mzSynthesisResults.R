# Presentazione nativa: tabelle, citazioni, messaggi e invalidazione dei grafici.
mzSynthesisNotice <- function(results, options, text, type=jmvcore::NoticeType$INFO,position=1L) {
    results$insert(position, jmvcore::Notice$new(options, name='analysisNotice',
        type=type, content=text, clearWith=character()))
}

# Un cambio del renderer non deve riusare l'immagine persistita della versione precedente.
mzSynthesisFunnelState <- function(image,key) {
    if(identical(image$state,key))return(invisible(FALSE))
    if(!identical(image$state$renderVersion,key$renderVersion)) {
        image$.setPath(NULL);image$.setPlot(NULL)
    }
    image$setState(key)
    invisible(TRUE)
}

mzSynthesisHide <- function(results,keepHelp=FALSE) {
    for(item in results$items)if(!inherits(item,'Notice') &&
        !(keepHelp && item$name=='gettingStarted'))item$setVisible(FALSE)
}

mzSynthesisTable <- function(results, name, rows, note=NULL) {
    table <- results$get(name)
    signature <- list(rows=rows,note=note)
    nativeMissing <- name %in% c('looTable','cumulativeTable','biasTests','trimfillTable','tesTable','tesPower',
        'selectionTable','selectionFit','tostSummary','tostTests','tostIntervals','puniformBias','puniformEstimate')
    if(nativeMissing)signature$missingPolicy <- 1L
    if(identical(table$state,signature) && table$rowCount==length(rows)) {
        table$setVisible(length(rows)>0L)
        return(invisible(table))
    }
    table$deleteRows()
    for(i in seq_along(rows)) {
        values <- rows[[i]]
        # Un campo non valorizzato è una cella mancante nativa; NA numerico diventa NaN nel client.
        if(nativeMissing)values <- values[!vapply(values,function(value)
            is.numeric(value) && length(value)==1L && is.na(value),logical(1))]
        table$addRow(rowKey=as.character(i), values=values)
    }
    for(key in names(table$notes))if(grepl('^analysis[0-9]*$',key))table$setNote(key,NULL)
    if(length(note))for(i in seq_along(note))table$setNote(
        if(i==1L)'analysis' else paste0('analysis',i),note[[i]],init=FALSE)
    table$setVisible(length(rows)>0L)
    table$setState(signature)
}

mzSynthesisReferences <- function(key)c('metafor','metaforPackage',
    if(key$method=='REML')'reml',if(key$method=='DL')'dl',
    if(key$test %in% c('knha','adhoc'))'knha',if(key$measure=='AHW')'ahw',
    if(key$measure=='PETO')'peto',if(key$measure=='AS')'arcsine')

# Presentazione dei soli fit già salvati; riutilizzabile anche per cache precedenti.
mzSynthesisSubgroupRows <- function(context,display,mzTranslate=mzSynthesisIdentity) {
    . <- mzTranslate
    mzQTest <- function(q,p)paste0(formatC(q,digits=2,format='f'),' (',
        if(p<.001)'p < 0.001' else paste0('p = ',formatC(p,digits=3,format='f')),')')
    rows <- lapply(context$groups,function(row) {
        for(column in c('estimate','lower','upper'))row[[column]] <- display$transform(row[[column]])
        # Il contesto conserva I² come proporzione: non dividerlo di nuovo per 100.
        row$I2 <- paste0(formatC(100*row$I2,digits=1,format='f'),'%')
        row$QTest <- mzQTest(row$Q,row$Qp)
        row[c('group','k','estimate','lower','upper','p','I2','QTest')]
    })
    if(!is.null(context$subgroupTest))rows[[length(rows)+1L]] <- list(
        group=.('Between Groups'),QTest=mzQTest(context$subgroupTest$statistic,context$subgroupTest$p))
    rows
}

# Nomi dei livelli come mzFormatCoefNames in Metafora, anche nelle cache con contrasti 2/3.
# assign identifica il termine: nessuna ambiguità fra mod1, mod10 o nomi di livelli numerici.
mzSynthesisCoefficientLabels <- function(context,mzTranslate=mzSynthesisIdentity) {
    . <- mzTranslate
    fit <- context$fit
    if(!length(context$moderators))return(rep(.('Intercept'),nrow(fit$b)))
    design <- mzSynthesisModeratorTerms(context)
    assignment <- design$assignment
    labels <- rep(.('Intercept'),length(assignment))
    for(i in seq_along(context$moderators)) {
        columns <- which(assignment==i)
        value <- fit$data[[i]]
        labels[columns] <- if(is.factor(value))paste0(context$moderators[i],' [',levels(value)[-1L],']') else
            context$moderators[i]
    }
    labels <- labels[design$keep]
    if(length(labels)!=nrow(fit$b))stop(.('Moderator labels do not match the fitted model coefficients.'),call.=FALSE)
    labels
}

mzSynthesisPresent <- function(results, options, state, data=NULL) {
    . <- options$translate
    o <- options
    key <- state$key
    measure <- key$measure
    ctx <- state$context
    fit <- ctx$fit
    display <- mzSynthesisDisplay(measure,o$backTransform,options$translate)
    # I coefficienti di meta-regressione non sono effetti medi da invertire.
    mzModelTransform <- if(length(ctx$moderators))identity else display$transform
    mzReferences <- mzSynthesisReferences(key)
    for(mzResult in c('model','heterogeneity','subgroups','forest','funnel'))
        results$get(mzResult)$setRefs(mzReferences)
    modelTitle <- if(length(ctx$moderators)).('Mixed-Effects Model') else
        if(key$method=='FE').('Fixed-Effects Model') else .('Random-Effects Model')
    results$model$setTitle(jmvcore::format(.('{model} (k={k})'),model=modelTitle,k=fit$k))
    for(name in c('model','subgroups'))for(column in c('lower','upper'))
        results$get(name)$columns[[column]]$setSuperTitle(jmvcore::format(.('{level}% CI'),level=o$level))
    terms <- mzSynthesisCoefficientLabels(ctx,options$translate)
    coefficientRows <- lapply(seq_along(fit$b),function(i)list(term=terms[i],
        estimate=mzModelTransform(as.numeric(fit$b[i])),se=fit$se[i],statistic=fit$zval[i],
        p=fit$pval[i],lower=mzModelTransform(fit$ci.lb[i]),upper=mzModelTransform(fit$ci.ub[i])))
    estimatorNames <- c(DL=.('DerSimonian-Laird'),HE=.('Hedges'),HS=.('Hunter-Schmidt'),
        SJ=.('Sidik-Jonkman'),SJ2=.('SJ (Alternative Init.)'),ML=.('Maximum-Likelihood'),
        REML=.('Restricted Maximum-Likelihood'),EB=.('Empirical Bayes'),PM=.('Paule-Mandel'))
    fitNote <- c(if(o$method!='FE')jmvcore::format(.('Tau² Estimator: {estimator}'),
        estimator=unname(estimatorNames[o$method])),
        if(o$method=='FE').('Test statistics: z-test (Fixed-Effects)') else
            jmvcore::format(.('Test statistics: {test}-test'),test=key$test))
    if(key$family=='generic' && !is.null(key$uncertainty) && key$uncertainty$type=='cimt')fitNote <- c(fitNote,
        .('Input CIs are interpreted as normal Wald intervals on the supplied effect scale; their level is independent of the output CI level.'))
    if(display$active)fitNote <- c(fitNote,
        if(length(ctx$moderators)) .('Meta-regression coefficients, SEs and tests remain on the analysis scale.') else
            paste(.('Estimates and CI limits are back-transformed to:'),display$scale,
                  .('SEs and tests remain on the analysis scale.')))
    if(measure=='PETO')fitNote <- c(fitNote,
        .('Peto study log odds ratios are pooled by the selected inverse-variance model; this is not rma.peto pooling. No continuity correction; double-zero and double-all-event studies are excluded.'))
    if(measure=='AS')fitNote <- c(fitNote,
        .('An arcsine difference has no unique back-transformation to a risk difference without a reference risk.'))
    if(measure=='PFT')fitNote <- c(fitNote,
        .('Freeman–Tukey results remain on the transformed scale; no reference sample size is chosen implicitly for an inverse.'))
    if(o$method=='SJ2')fitNote <- c(fitNote,
        .('Sidik–Jonkman with a Hedges initial estimate, as in Metafora Classic.'))
    mzSynthesisTable(results, 'model',coefficientRows,fitNote)
    # Come le celle composite Metafora: formattazione solo per Tau²/SE e percentuali.
    # Il fit salvato conserva tutti i numeri originali in doppia precisione.
    tau2Text <- as.character(round(fit$tau2,4))
    if(length(fit$se.tau2)==1L && is.finite(fit$se.tau2))tau2Text <-
        paste0(tau2Text,' (SE= ',round(fit$se.tau2,4),')')
    percent <- function(value)if(length(value)==1L && is.finite(value))paste0(round(value,2),'%') else NA_character_
    mzSynthesisTable(results, 'heterogeneity',list(list(tau=sqrt(fit$tau2),tau2=tau2Text,I2=percent(fit$I2),
        R2=if(length(ctx$moderators))percent(fit$R2) else NA_character_,H2=round(fit$H2,4),
        Q=fit$QE,df=fit$k-fit$p,p=fit$QEp)))
    # Identica presentazione di mzPopulateSubgroupTable in Metafora.
    mzSynthesisTable(results, 'subgroups',mzSynthesisSubgroupRows(ctx,display,options$translate))
    robNotes <- character()
    for(name in c('forest','funnel')) {
        image <- results$get(name)
        if(isTRUE(o[[name]])) {
            # Invalida il grafico nativo soltanto quando cambiano i suoi input.
            plotOptions <- if(name=='forest')c('addfit','addpred',
                'showweights','shadeRows','pchForest','mainTitle','forestOrder','xAxisTitle','ordSubgr','steps') else
                c('yaxis','yaxisInv','enhanceFunnel')
            values <- stats::setNames(lapply(plotOptions,function(n)o[[n]]),plotOptions)
            plotKey <- list(key=state$key,kind=name,options=values,
                backTransform=display$active && (name=='forest' || !length(ctx$moderators)))
            if(name=='funnel')plotKey$renderVersion <- 1L
            if(name=='forest')plotKey$renderVersion <- 1L
            if(name=='forest')plotKey$rob <- tryCatch(mzSynthesisRobCollect(ctx,o,data),error=function(e) {
                if(identical(e$code,'restart'))stop(e)
                robNotes <<- paste(.('Risk-of-bias annotations could not be prepared:'),conditionMessage(e))
                NULL
            })
            if(name=='forest')mzSynthesisForestState(image,plotKey) else
                mzSynthesisFunnelState(image,plotKey)
            image$setVisible(TRUE)
        } else image$setVisible(FALSE)
    }
    mzSunset <- mzSynthesisSunsetAvailable(o,ctx)
    # Power e Show plot governano due risultati indipendenti.
    if(mzSunset) {
        mzSynthesisSunsetPresent(results$sunset,state,o)
    } else results$sunset$setVisible(FALSE)
    mzExtraNotes <- mzSynthesisClassic(results,options,state,data)
    notes <- state$messages
    notes <- c(notes,mzExtraNotes,robNotes)
    if(length(ctx$groupsMissing))notes <- c(notes,ctx$groupsMissing)
    if(ctx$excluded>0L)notes <- c(notes,paste(ctx$excluded,.('rows excluded for missing or non-estimable analysis inputs.')))
    if(length(notes))mzSynthesisNotice(results, options, paste(unique(notes),collapse='\n'),jmvcore::NoticeType$WARNING)
}
