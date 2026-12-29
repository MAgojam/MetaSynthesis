# Presentazione nativa: tabelle, citazioni, messaggi e invalidazione dei grafici.
mzSynthesisNotice <- function(results, options, text, type=jmvcore::NoticeType$INFO,position=1L) {
    messages <- unique(trimws(unlist(strsplit(text,'\n',fixed=TRUE))))
    messages <- messages[nzchar(messages)]
    for(i in seq_along(messages)) {
        name <- if(i==1L)'analysisNotice' else paste0('analysisNotice',i)
        notice <- results$get(name)
        if(is.null(notice))results$insert(position+i-1L,
            jmvcore::Notice$new(options,name=name,type=type,content=messages[i],clearWith=character()))
        else {
            notice$set(type,messages[i])
            notice$setVisible(TRUE)
        }
    }
}

# Riusa gli avvisi nativi: Group$remove nel runtime supportato conserva l’elemento,
# quindi occorre evitare inserimenti ripetuti con lo stesso nome.
mzSynthesisClearNotices <- function(results) {
    for(item in results$items)if(grepl('^analysisNotice[0-9]*$',item$name)) {
        item$setContent('')
        item$setVisible(FALSE)
    }
    invisible(NULL)
}

mzSynthesisExclusionNotes <- function(context,key,data=NULL,mzTranslate=mzSynthesisIdentity) {
    . <- mzTranslate
    counts <- mzSynthesisExclusionCounts(context,key,data)
    if(is.na(counts['doubleZeroAllEvent']))return(jmvcore::format(
        if(counts['other']==1L).('{count} study excluded; exclusion details are unavailable.') else
        .('{count} studies excluded; exclusion details are unavailable.'),count=counts['other']))
    notes <- character()
    n <- counts['doubleZeroAllEvent']
    if(n>0L)notes <- c(notes,jmvcore::format(if(n==1L)
        .('{count} study excluded: double-zero or double-all-event counts.') else
        .('{count} studies excluded: double-zero or double-all-event counts.'),count=n))
    n <- counts['other']
    if(n>0L)notes <- c(notes,jmvcore::format(if(n==1L)
        .('{count} study excluded: missing or non-estimable analysis inputs.') else
        .('{count} studies excluded: missing or non-estimable analysis inputs.'),count=n))
    notes
}

# Isola le due operazioni Image dipendenti dal runtime e le verifica entrambe
# prima di modificare i campi: un runtime incompatibile non deve riusare grafici obsoleti.
mzSynthesisInvalidateImage <- function(image,mzTranslate=mzSynthesisIdentity) {
    . <- mzTranslate
    for(name in c('.setPath','.setPlot'))if(!is.function(image[[name]]))
        stop(.('The jamovi Image invalidation API is unavailable. Use the supported jamovi runtime or report this incompatibility.'),call.=FALSE)
    image$.setPath(NULL)
    image$.setPlot(NULL)
    invisible(NULL)
}

# Un errore grafico opzionale deve preservare il modello e gli altri risultati.
mzSynthesisOptionalPresentation <- function(result,analysis,compute,mzTranslate=mzSynthesisIdentity) {
    . <- mzTranslate
    result$setVisible(FALSE)
    tryCatch({compute();character()},error=function(e) {
        if(identical(e$code,'restart'))stop(e)
        result$setVisible(FALSE)
        jmvcore::format(.('{analysis} could not be computed: {reason}'),
            analysis=analysis,reason=conditionMessage(e))
    })
}

# Un cambio del renderer non deve riusare l'immagine persistita della versione precedente.
# Likelihood genera una curva per studio; influence contiene otto pannelli.
# Le soglie derivano da misure native, mantenendo vettoriali gli esempi piccoli.
mzSynthesisImageMode <- function(name,studies,vertices=NULL) {
    # La densità effettiva delle curve conta più del solo numero di studi.
    # Entro 150.000 vertici SVG evita il costo del PNG Windows e conserva il vettoriale.
    heavyLikelihood <- if(length(vertices)==1L && is.finite(vertices))vertices>150000L else studies>=100L
    if(name=='gosh' || (name=='likelihood' && heavyLikelihood) ||
       (name=='influence' && studies>=1000L))'raster' else 'vector'
}

mzSynthesisFunnelState <- function(image,key,invalidateOnChange=FALSE) {
    if(identical(image$state,key))return(invisible(FALSE))
    if(isTRUE(invalidateOnChange) ||
       !identical(image$state$renderVersion,key$renderVersion) ||
       !identical(image$state$renderMode,key$renderMode)) {
        mzSynthesisInvalidateImage(image)
    }
    image$setState(key)
    invisible(TRUE)
}

mzSynthesisHide <- function(results,keepHelp=FALSE) {
    mzSynthesisClearExclusionNotice(results)
    for(item in results$items)if(!inherits(item,'Notice') &&
        !(keepHelp && item$name=='gettingStarted'))item$setVisible(FALSE)
}

# Le regole di visibilità restano attive quando ricompaiono colonne prima vuote.
# Mantenere questo registro allineato ai sette .r.yaml e verificarlo nei test dei contratti.
mzSynthesisTableColumnRules <- function(results,name) {
    rules <- switch(name,
    heterogeneity=c(
        tau="(method != 'FE')",
        tau2="(method != 'FE')",
        tau2Se="(method != 'FE')",
        R2="(length(moderator) > 0)"),
    forestTable=c(
        year="(year)",
        subgroup="(subgroup)",
        inputR="(modelType:correlations)",
        inputN="(modelType:correlations)",
        inputAlpha="(modelType:reliability)",
        inputItems="(modelType:reliability)",
        inputAlphaN="(modelType:reliability)",
        inputA="(modelType:dichotomous)",
        inputB="(modelType:dichotomous)",
        inputC="(modelType:dichotomous)",
        inputD="(modelType:dichotomous)",
        inputN1="(modelType:means)",
        inputMean1="(modelType:means)",
        inputSD1="(modelType:means)",
        inputN2="(modelType:means)",
        inputMean2="(modelType:means)",
        inputSD2="(modelType:means)",
        inputEvents="(modelType:proportions)",
        inputTotal="(modelType:proportions)",
        inputEffect="(modelType:generic)",
        inputVariance="(modelType:generic && meaType:vimt)",
        inputSE="(modelType:generic && meaType:seimt)",
        inputLower="(modelType:generic && meaType:cimt)",
        inputUpper="(modelType:generic && meaType:cimt)"),
    cumulativeTable=c(
        group="(length(subgroup) > 0)",
        tau="(method != 'FE')",
        tau2="(method != 'FE')",
        piLower="(cumulativePrediction)",
        piUpper="(cumulativePrediction)"),
    looTable=c(
        group="(length(subgroup) > 0)",
        tau="(method != 'FE')",
        tau2="(method != 'FE')",
        piLower="(leave1outPrediction)",
        piUpper="(leave1outPrediction)"),
    character())
    if(name=='forestTable' && inherits(results,'mzSingleMeanResults'))
        rules[c('inputN1','inputMean1','inputSD1')] <- '(modelType:singleMean)'
    rules
}

mzSynthesisTableColumns <- function(results,name,rows) {
    table <- results$get(name)
    rules <- mzSynthesisTableColumnRules(results,name)
    hasValue <- function(value) {
        if(inherits(value,'Cell'))value <- value$value
        if(!length(value))return(FALSE)
        if(is.character(value) || is.factor(value))
            return(any(!is.na(value) & nzchar(trimws(as.character(value)))))
        any(!is.na(value))
    }
    presentNames <- character()
    columnNames <- names(table$columns)
    for(row in rows) {
        pending <- setdiff(intersect(names(row),columnNames),presentNames)
        presentNames <- c(presentNames,pending[vapply(row[pending],hasValue,logical(1))])
        if(length(presentNames)==length(columnNames))break
    }
    for(column in table$columns) {
        present <- column$name %in% presentNames
        rule <- unname(rules[column$name])
        if(!length(rule) || is.na(rule))rule <- TRUE
        column$setVisible(if(present)rule else FALSE)
    }
    invisible(table)
}

mzSynthesisTable <- function(results, name, rows, note=NULL, footnotes=NULL) {
    table <- results$get(name)
    signature <- list(rows=rows,note=note,columnPolicy=1L)
    mzSynthesisTableColumns(results,name,rows)
    if(length(footnotes))signature$footnotes <- footnotes
    nativeMissing <- name %in% c('model','forestTable','vifTable','permutationTable','predictionTable','asymmetryTable','heterogeneity','subgroups','looTable','cumulativeTable','biasTests','trimfillTable','tesTable','tesPower',
        'precisionBiasTable','maiveDiagnostics','maiveStudies','selectionTable','selectionFit','moderatorTests','contrastTable','hcTable','conversionTable','heterogeneityCI','tostSummary','tostTests','tostIntervals','puniformBias','puniformEstimate')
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
    for(footnote in footnotes)table$addFootnote(col=footnote$column,
        note=footnote$note,rowKey=as.character(footnote$row))
    for(key in names(table$notes))if(grepl('^analysis[0-9]*$',key))table$setNote(key,NULL)
    if(length(note))for(i in seq_along(note))table$setNote(
        if(i==1L)'analysis' else paste0('analysis',i),note[[i]],init=FALSE)
    table$setVisible(length(rows)>0L)
    table$setState(signature)
}

mzSynthesisReferences <- function(key)c('metafor','metaforPackage',
    if(key$method=='REML')'reml',if(key$method=='DL')'dl',
    if(key$test %in% c('knha','adhoc'))'knha',if(key$measure=='AHW')'ahw',
    if(key$measure=='PETO')'peto',if(key$measure=='AS')'arcsine',
    if(identical(key$pooling,'mh'))'mantelHaenszel',if(identical(key$pooling,'glmm'))'glmm')

mzSynthesisHeterogeneityRows <- function(context) {
    fit <- context$fit
    list(list(tau=sqrt(fit$tau2),tau2=fit$tau2,
        tau2Se=if(length(fit$se.tau2)==1L && is.finite(fit$se.tau2))fit$se.tau2 else NA_real_,
        I2=fit$I2,R2=if(length(context$moderators))fit$R2 else NA_real_,H2=fit$H2,
        Q=if(length(fit$QE))fit$QE else NA_real_,df=if(!length(fit$QE))NA_real_ else if(length(fit$k.yi))fit$k.yi-fit$p else fit$k-fit$p,
        p=if(length(fit$QEp))fit$QEp else NA_real_))
}

# Presentazione dei soli fit già salvati; riutilizzabile anche per cache precedenti.
mzSynthesisSubgroupRows <- function(context,display,mzTranslate=mzSynthesisIdentity) {
    . <- mzTranslate
    rows <- lapply(context$groups,function(row) {
        for(column in c('estimate','lower','upper'))row[[column]] <- display$transform(row[[column]])
        # Il contesto conserva I² come proporzione: non dividerlo di nuovo per 100.
        row$I2 <- 100*row$I2
        row$df1 <- if(length(row$Qdf))row$Qdf else row$k-1L
        row[c('group','k','estimate','lower','upper','p','I2','Q','Qp','df1')]
    })
    if(!is.null(context$subgroupTest))rows[[length(rows)+1L]] <- list(
        group=.('Between Groups'),Q=context$subgroupTest$statistic,Qp=context$subgroupTest$p,
        df1=context$subgroupTest$df1,df2=context$subgroupTest$df2)
    rows
}

# Nomi dei livelli come mzFormatCoefNames in Metafora, anche nelle cache con contrasti 2/3.
# assign identifica il termine: nessuna ambiguità fra mod1, mod10 o nomi di livelli numerici.
mzSynthesisCoefficientLabels <- function(context,mzTranslate=mzSynthesisIdentity) {
    . <- mzTranslate
    fit <- context$fit
    if(!length(context$moderators))return(rep(.('Intercept'),length(fit$b)))
    design <- mzSynthesisModeratorTerms(context)
    assignment <- design$assignment
    if(!is.null(context$modelFormula))return(mzSynthesisExtendedCoefficientLabels(context,.)[design$keep])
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

mzSynthesisInferenceNote <- function(fit,key,mzTranslate=mzSynthesisIdentity) {
    . <- mzTranslate
    if(key$method=='FE' && identical(fit$test,'z')).('Test statistics: z-test (Fixed-Effects)') else
        jmvcore::format(.('Test statistics: {test}-test'),test=fit$test)
}

mzSynthesisPresent <- function(results, options, state, data=NULL) {
    . <- options$translate
    o <- options
    key <- state$key
    measure <- key$measure
    ctx <- state$context
    fit <- ctx$fit
    options <- mzSynthesisEffectiveOptions(options,ctx)
    o <- options
    display <- mzSynthesisDisplay(measure,o$backTransform,options$translate)
    # I coefficienti di meta-regressione non sono effetti medi da invertire.
    mzModelTransform <- if(length(ctx$moderators))identity else display$transform
    mzReferences <- mzSynthesisReferences(key)
    for(mzResult in c('model','heterogeneity','subgroups','forest','funnel'))
        results$get(mzResult)$setRefs(mzReferences)
    modelTitle <- mzSynthesisModelTitle(key,ctx$moderators,.)
    results$model$setTitle(jmvcore::format(.('{model} (k={k})'),model=modelTitle,k=fit$k))
    for(name in c('model','subgroups'))for(column in c('lower','upper'))
        results$get(name)$columns[[column]]$setSuperTitle(jmvcore::format(.('{level}% CI'),level=o$level))
    terms <- mzSynthesisCoefficientLabels(ctx,options$translate)
    results$subgroups$columns$Q$setTitle(if(identical(fit$test,'z')).('Q') else .('Q / F'))
    coefficientRows <- lapply(seq_along(fit$b),function(i)list(term=terms[i],
        estimate=mzModelTransform(as.numeric(fit$b[i])),se=fit$se[i],statistic=fit$zval[i],
        df=if(identical(fit$test,'z') || !length(fit$ddf))NA_real_ else rep_len(fit$ddf,length(fit$b))[i],
        p=fit$pval[i],lower=mzModelTransform(fit$ci.lb[i]),upper=mzModelTransform(fit$ci.ub[i])))
    results$model$columns$statistic$setTitle(if(identical(fit$test,'z'))'z' else 't')
    estimatorNames <- c(DL=.('DerSimonian-Laird'),HE=.('Hedges'),HS=.('Hunter-Schmidt'),
        SJ=.('Sidik-Jonkman'),SJ2=.('SJ (Alternative Init.)'),ML=.('Maximum-Likelihood'),
        REML=.('Restricted Maximum-Likelihood'),EB=.('Empirical Bayes'),PM=.('Paule-Mandel'))
    fitNote <- c(if(o$method!='FE')jmvcore::format(.('Tau² Estimator: {estimator}'),
        estimator=unname(estimatorNames[o$method])),
        mzSynthesisInferenceNote(fit,key,.))
    if(identical(key$pooling,'glmm'))fitNote <- c(
        .('Generalized linear mixed model; ML estimation and z inference.'),
        if(key$family=='dichotomous')paste(.('GLMM model:'),key$glmmModel),
        .('Continuity additions apply only to descriptive study effects, not to the likelihood fitted to the counts.'))
    if(!identical(fit$test,'z'))fitNote <- c(fitNote,
        jmvcore::format(.('t-test degrees of freedom: {df}.'),df=fit$ddf))
    if(key$family=='generic' && !is.null(key$uncertainty) && key$uncertainty$type=='cimt')fitNote <- c(fitNote,
        .('Input CIs are interpreted as normal Wald intervals on the supplied effect scale; their level is independent of the output CI level.'))
    if(display$active)fitNote <- c(fitNote,
        if(length(ctx$moderators)) .('Meta-regression coefficients, SEs and tests remain on the analysis scale.') else
            paste(.('Estimates and CI limits are back-transformed to:'),display$scale,
                  .('SEs and tests remain on the analysis scale.')))
    if(measure=='PETO' && !identical(key$pooling,'peto'))fitNote <- c(fitNote,
        .('Peto study log odds ratios are pooled by the selected inverse-variance model; this is not rma.peto pooling. No continuity correction; double-zero and double-all-event studies are excluded.'))
    if(measure=='AS')fitNote <- c(fitNote,
        .('An arcsine difference has no unique back-transformation to a risk difference without a reference risk.'))
    if(measure=='PFT')fitNote <- c(fitNote,
        .('Freeman–Tukey results remain on the transformed scale; no reference sample size is chosen implicitly for an inverse.'))
    if(key$family=='singleMean')fitNote <- c(fitNote,
        if(measure=='MNLN')
            .('One-group log means: the zero null on the analysis scale corresponds to a mean of 1. Back-transformation exponentiates the fitted log mean; SEs, tests and heterogeneity remain on the log scale.') else
            .('One-group means: estimates and intervals use the original outcome units; tests refer to a mean of zero.'))
    if(o$method=='SJ2')fitNote <- c(fitNote,
        .('Sidik–Jonkman with a Hedges initial estimate, as in Metafora Classic.'))
    if(!is.null(key$pooling) && key$pooling!='inverse')fitNote <- c(fitNote,
        switch(key$pooling,mh=.('Mantel–Haenszel pooling; z inference. Study continuity corrections and corrections to the MH pooled estimator are selected separately.'),
            peto=.('Dedicated Peto pooling; z inference, no continuity correction.'),
            glmm=.('Binomial logit GLMM fitted by ML with z inference. Counts enter the likelihood without a continuity correction; corrected study estimates are descriptive only. Inverse-variance study weights and the rma.uni Q test are not reported.')))
    if(identical(key$pooling,'mh') && anyNA(ctx$yi))fitNote <- c(fitNote,
        .('Unestimable individual effects are left blank in study displays; their raw counts remain in the Mantel–Haenszel pooled calculation. Q uses only estimable individual effects.'))
    mzSynthesisPresentExclusions(results,options,state,data)
    mzSynthesisTable(results, 'model',coefficientRows,fitNote)
    if(key$family %in% c('means','singleMean')) {
        groupsConverted <- sum(key$meanSources!='reported')
        mzSynthesisTable(results,'conversionTable',if(length(ctx$conversions))ctx$conversions else list(),c(
        .('Means and SDs are estimated by native conv.fivenum (Luo/Wan/Shi methods), assuming a normal distribution. They are not reported study means/SDs. Conversion uncertainty is not propagated into the sampling variance; inspect skewness and sensitivity to the input assumptions.'),
        if(groupsConverted>0L)jmvcore::format(
            .('Summary conversion was attempted for {studies} studies and {groups} group(s) per study. Compare with an analysis restricted to reported means and SDs when available.'),
            studies=length(ctx$conversions)/groupsConverted,groups=groupsConverted)))
    }
    mzSynthesisTable(results,'heterogeneity',mzSynthesisHeterogeneityRows(ctx))
    # Identica presentazione di mzPopulateSubgroupTable in Metafora.
    mzSynthesisTable(results, 'subgroups',mzSynthesisSubgroupRows(ctx,display,options$translate),
        c(.('Subgroup estimates are unadjusted for moderators and use a separate heterogeneity estimate in each subgroup. The between-groups test assumes common heterogeneity.'),
          if(!identical(key$test,'z') && !is.null(ctx$subgroupTest))
              jmvcore::format(.('The between-groups F test uses df1 = {df1} and df2 = {df2}.'),
                  df1=ctx$subgroupTest$df1,df2=ctx$subgroupTest$df2)))
    robNotes <- character()
    for(name in c('forest','funnel')) {
        image <- results$get(name)
        if(isTRUE(o[[name]]) && !(name=='funnel' && inherits(fit,'rma.glmm') && length(ctx$moderators))) {
            # Invalida il grafico nativo soltanto quando cambiano i suoi input.
            plotOptions <- if(name=='forest')c('addfit','addpred',
                'showweights','shadeRows','pchForest','mainTitle','forestOrder','xAxisTitle','ordSubgr','steps') else
                c('yaxis','yaxisInv','enhanceFunnel')
            values <- stats::setNames(lapply(plotOptions,function(n)o[[n]]),plotOptions)
            plotKey <- list(key=mzSynthesisCacheKey(state$key),kind=name,options=values,
                backTransform=display$active && (name=='forest' || !length(ctx$moderators)))
            plotKey$locale <- mzSynthesisLocaleKey()
            if(name=='funnel')plotKey$renderVersion <- 1L
            if(name=='forest')plotKey$renderVersion <- 3L
            if(name=='forest')plotKey$rob <- tryCatch(mzSynthesisRobCollect(ctx,o,data),error=function(e) {
                if(identical(e$code,'restart'))stop(e)
                robNotes <<- paste(.('Risk-of-bias annotations could not be prepared:'),conditionMessage(e))
                NULL
            })
            if(name=='forest')robNotes <- c(robNotes,plotKey$rob$notes)
            if(name=='forest')mzSynthesisForestState(image,plotKey) else
                mzSynthesisFunnelState(image,plotKey)
            image$setVisible(TRUE)
        } else image$setVisible(FALSE)
    }
    mzSunset <- mzSynthesisSunsetAvailable(o,ctx)
    # Power e Show plot governano due risultati indipendenti.
    sunsetNotes <- character()
    if(mzSunset) {
        sunsetNotes <- mzSynthesisOptionalPresentation(results$sunset,.('Power'),
            function()mzSynthesisSunsetPresent(results$sunset,state,o),.)
    } else results$sunset$setVisible(FALSE)
    mzExtraNotes <- mzSynthesisClassic(results,options,state,data)
    mzExtraNotes <- c(mzExtraNotes,mzSynthesisRoadmap(results,options,state,data))
    if(key$family=='generic')mzExtraNotes <- c(mzExtraNotes,mzSynthesisPrecisionBiasPresent(results,options,state,data))
    notes <- state$messages
    notes <- c(notes,mzExtraNotes,robNotes,sunsetNotes)
    if(length(ctx$groupsMissing))notes <- c(notes,ctx$groupsMissing)
    notes <- c(notes,mzSynthesisExclusionNotes(ctx,key,data,.))
    if(length(notes))mzSynthesisNotice(results,options,unique(notes),jmvcore::NoticeType$WARNING)
}
