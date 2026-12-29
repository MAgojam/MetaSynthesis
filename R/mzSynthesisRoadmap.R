# Estensioni statistiche opzionali: calcoli nativi, dati compatti e nessun codice UI.
mzSynthesisWithSeed <- function(seed,compute) {
    had <- exists('.Random.seed',envir=.GlobalEnv,inherits=FALSE)
    if(had)previous <- get('.Random.seed',envir=.GlobalEnv,inherits=FALSE)
    on.exit(if(had)assign('.Random.seed',previous,envir=.GlobalEnv) else
        if(exists('.Random.seed',envir=.GlobalEnv,inherits=FALSE))rm('.Random.seed',envir=.GlobalEnv),add=TRUE)
    set.seed(seed)
    compute()
}

mzSynthesisVif <- function(context,options) {
    . <- options$translate
    if(!length(context$moderators))stop(.('VIF/GVIF requires moderators.'),call.=FALSE)
    terms <- mzSynthesisModeratorTerms(context)
    assignment <- terms$assignment[terms$keep]
    labels <- mzSynthesisTermLabels(context)
    blocks <- lapply(seq_along(labels),function(i)which(assignment==i))
    valid <- lengths(blocks)>0L
    if(!any(valid))stop(.('No estimable moderator coefficients are available.'),call.=FALSE)
    native <- metafor::vif(context$fit,btt=blocks[valid],reestimate=FALSE,sim=FALSE)
    rows <- lapply(seq_along(native$vif),function(i) {
        value <- native$vif[[i]]
        list(term=labels[valid][i],df=as.integer(value$m),
            vif=as.numeric(value$vif),sif=as.numeric(value$sif))
    })
    list(rows=rows,native=native)
}

mzSynthesisPermutations <- function(context,key,options) {
    . <- options$translate
    if(!mzSynthesisUnivariate(context) || key$method=='SJ2')
        stop(.('Permutation tests require an inverse-variance model with a native metafor estimator; SJ2 is not supported.'),call.=FALSE)
    mzSynthesisWithSeed(options$permutationSeed,function()
        metafor::permutest(context$fit,exact=FALSE,iter=as.integer(options$permutationIterations),
            progbar=FALSE,seed=options$permutationSeed))
}

mzSynthesisAsymmetry <- function(context,key,options) {
    . <- options$translate
    if(!mzSynthesisUnivariate(context))stop(.('This regression asymmetry test requires inverse-variance pooling.'),call.=FALSE)
    method <- mzSynthesisOption(options,'asymmetryMethod','egger')
    if(method=='ninv' && (key$measure!='OR' || !length(context$ni)))
        stop(.('Inverse-N regression requires log odds ratios and study sample sizes.'),call.=FALSE)
    if(method=='sampleSE' && (!key$measure %in% c('SMD','SMDH','SMD1','SMD1H') || !length(context$ni)))
        stop(.('The sample-size regression requires standardized mean differences and sample sizes.'),call.=FALSE)
    predictor <- switch(method,egger='sei',variance='vi',ninv='ninv',sampleSE='sqrtninv',
        stop(.('Unknown regression asymmetry method.'),call.=FALSE))
    model <- if(method %in% c('ninv','sampleSE'))'lm' else 'rma'
    value <- mzSynthesisDerived(mzTranslate=.,'regtest',context$fit,key,predictor=predictor,model=model,ret.fit=TRUE)
    x <- switch(predictor,sei=sqrt(context$vi),vi=context$vi,ninv=1/context$ni,sqrtninv=1/sqrt(context$ni))
    list(statistic=value$zval,p=value$pval,df=if(length(value$ddf))value$ddf else NA_real_,
        x=x,y=context$yi,fitted=as.numeric(stats::fitted(value$fit)),model=model,predictor=predictor,
        label=switch(method,egger=.('Egger regression'),variance=.('Variance regression'),
            ninv=.('Inverse sample-size regression (1/N)'),sampleSE=.('Sample-size regression (1/sqrt N)')))
}

mzSynthesisSelectionFit <- function(context,options) {
    args <- list(x=context$fit,type=options$selModelType,
        alternative=mzSynthesisOption(options,'selectionAlternative','greater'))
    if(options$selModelType=='stepfun')args$steps <- c(.01,.025,.05,1)
    do.call(metafor::selmodel,args)
}

mzSynthesisSelectionProfile <- function(context,options) {
    . <- options$translate
    if(!mzSynthesisUnivariate(context))stop(.('Selection-model profiles require inverse-variance pooling.'),call.=FALSE)
    fit <- mzSynthesisSelectionFit(context,options)
    parameter <- as.integer(options$selectionProfileParameter)
    if(parameter<1L || parameter>length(fit$delta) || fit$delta.fix[parameter])
        stop(.('Select a free selection parameter for the current function.'),call.=FALSE)
    value <- stats::profile(fit,delta=parameter,steps=as.integer(options$selectionProfileSteps),
        plot=FALSE,progbar=FALSE)
    list(x=value$delta,ll=value$ll,estimate=value$vc,maxll=value$maxll,parameter=parameter,
        failed=sum(!is.finite(value$ll)))
}

mzSynthesisPredictions <- function(context,key,options,points=NULL,
                                  focal=options$predictionModerator,by=options$predictionBy,
                                  focalValues=NULL) {
    . <- options$translate
    if(!mzSynthesisUnivariate(context))stop(.('Moderator prediction plots currently require inverse-variance pooling.'),call.=FALSE)
    if(length(focal)!=1L || !focal %in% context$moderators)
        stop(.('Assign one of the model moderators as the prediction moderator.'),call.=FALSE)
    if(length(by) && (!by %in% context$moderators || identical(by,focal)))
        stop(.('The prediction grouping variable must be another moderator in the fitted model.'),call.=FALSE)
    columns <- stats::setNames(paste0('mod',seq_along(context$moderators)),context$moderators)
    fit <- context$fit;data <- fit$data
    if(any(fit$coef.na))stop(.('Moderator predictions require a full-rank moderator design; remove redundant terms first.'),call.=FALSE)
    reference <- lapply(data,function(v)if(is.factor(v))levels(v)[which.max(tabulate(v))] else mean(v))
    focalColumn <- columns[[focal]];byColumn <- if(length(by))columns[[by]] else NULL
    if(is.null(points))points <- options$predictionPoints
    if(is.null(focalValues))focalValues <- if(is.factor(data[[focalColumn]]))levels(data[[focalColumn]]) else
        seq(min(data[[focalColumn]]),max(data[[focalColumn]]),length.out=as.integer(points))
    byValues <- if(is.null(byColumn))'' else if(is.factor(data[[byColumn]]))levels(data[[byColumn]]) else {
        v <- data[[byColumn]];unique(pmax(min(v),pmin(max(v),mean(v)+c(-1,0,1)*stats::sd(v))))
    }
    if(length(byValues)>12L)stop(.('Prediction plots support at most twelve grouping levels.'),call.=FALSE)
    grid <- data[rep(1L,length(focalValues)*length(byValues)),,drop=FALSE]
    for(name in names(data))grid[[name]][] <- reference[[name]]
    grid[[focalColumn]] <- rep(focalValues,times=length(byValues))
    if(length(byColumn))grid[[byColumn]] <- rep(byValues,each=length(focalValues))
    for(name in names(data))if(is.factor(data[[name]])) {
        grid[[name]] <- factor(grid[[name]],levels=levels(data[[name]]))
        stats::contrasts(grid[[name]]) <- stats::contrasts(data[[name]])
    }
    design <- stats::model.matrix(mzSynthesisDesignFormula(context),grid)
    colnames(design)[colnames(design)=='(Intercept)'] <- 'intrcpt'
    keep <- setdiff(colnames(fit$X),'intrcpt')
    predicted <- stats::predict(fit,newmods=design[,keep,drop=FALSE],level=options$level)
    display <- mzSynthesisDisplay(key$measure,options$backTransform,.)
    group <- if(length(byColumn))paste0(by,' = ',grid[[byColumn]]) else rep(.('Prediction'),nrow(grid))
    rows <- lapply(seq_len(nrow(grid)),function(i)list(at=as.character(grid[[focalColumn]][i]),
        group=group[i],estimate=display$transform(predicted$pred[i]),
        lower=display$transform(predicted$ci.lb[i]),upper=display$transform(predicted$ci.ub[i]),
        piLower=if(key$method=='FE')NA_real_ else display$transform(predicted$pi.lb[i]),
        piUpper=if(key$method=='FE')NA_real_ else display$transform(predicted$pi.ub[i])))
    fixed <- setdiff(context$moderators,c(focal,by))
    note <- if(length(fixed))paste(.('Other moderators held at:'),
        paste(vapply(fixed,function(n)paste0(n,' = ',format(reference[[columns[[n]]]],trim=TRUE)),''),collapse='; ')) else
            .('All moderators are represented in the prediction grid.')
    if(length(byColumn) && !is.factor(data[[byColumn]]))note <- paste(note,
        .('Continuous grouping values are mean minus SD, mean, and mean plus SD, restricted to the observed range.'))
    list(rows=rows,x=if(is.factor(data[[focalColumn]]))as.numeric(grid[[focalColumn]]) else grid[[focalColumn]],
        labels=if(is.factor(data[[focalColumn]]))levels(data[[focalColumn]]) else NULL,
        group=group,focal=focal,by=by,note=note,scale=display$scale,grid=grid,native=predicted)
}

# Identità e condizioni condivise da tabella e grafico, senza nuovi calcoli.
mzSynthesisPredictionDescription <- function(value,options,marker=FALSE) {
    . <- options$translate
    by <- if(is.null(value$by))options$predictionBy else value$by
    focal <- jmvcore::format(.('Prediction moderator: {moderator}.'),moderator=value$focal)
    if(marker)focal <- paste0('\u1d43 ',focal)
    c(focal,if(length(by))jmvcore::format(.('Grouping moderator: {moderator}.'),moderator=by),
        jmvcore::format(.('Effect scale: {scale}.'),scale=value$scale),value$note)
}

mzSynthesisPredictionTable <- function(results,value,options) {
    . <- options$translate
    table <- results$predictionTable
    by <- if(is.null(value$by))options$predictionBy else value$by
    rows <- value$rows
    if(!length(by))rows <- lapply(rows,function(row){row$group <- NULL;row})
    if(length(by)) {
        # La tabella nomina il moderatore nella nota; nelle celle bastano i livelli.
        prefix <- paste0(by,' = ')
        rows <- lapply(rows,function(row) {
            if(startsWith(row$group,prefix))row$group <- substring(row$group,nchar(prefix)+1L)
            row
        })
    }
    # Migrazione tramite API pubblica anche per risultati già salvati.
    if(!isTRUE(table$columns$group$combineBelow)) {
        table$addColumn('group',title=.('Combination'),type='text',combineBelow=TRUE)
        table$setState(NULL)
    }
    if(names(table$columns)[1]!='group')
        table$addColumn('group',index=1L,title=.('Combination'),type='text',combineBelow=TRUE)
    # L'API nativa espone footnote sulle celle; il titolo usa un richiamo
    # Unicode e il testo esplicativo resta una nota nativa, senza HTML.
    heading <- strsplit(.('Moderator\nvalue'),'\n',fixed=TRUE)[[1]]
    table$columns$at$setSuperTitle(heading[1])
    table$columns$at$setTitle(paste0(paste(heading[-1],collapse=' '),'\u1d43'))
    table$columns$group$setTitle(.('Combination'))
    heading <- strsplit(.('Predicted\neffect'),'\n',fixed=TRUE)[[1]]
    table$columns$estimate$setSuperTitle(heading[1])
    table$columns$estimate$setTitle(paste(heading[-1],collapse=' '))
    for(name in c('lower','upper','piLower','piUpper')) {
        table$columns[[name]]$setTitle(switch(name,lower=.('CI LL'),upper=.('CI UL'),
            piLower=.('PI LL'),piUpper=.('PI UL')))
        table$columns[[name]]$setSuperTitle(jmvcore::format(
            if(name %in% c('lower','upper')).('{level}% CI') else .('{level}% PI'),level=options$level))
    }
    mzSynthesisTable(results,'predictionTable',rows,c(
        mzSynthesisPredictionDescription(value,options,marker=TRUE),
        .('Estimates and interval limits follow the selected display scale. PI describes a new study true effect at the specified moderator values.')))
}

# Il bubble classico riusa il design delle predizioni, senza dipendere dai
# selettori del TAB Model. Conserva solo coordinate e limiti nativi nella cache.
mzSynthesisScatterPredictions <- function(context,key,options) {
    # Anche un pannello senza termine derivato deve usare le stesse condizioni
    # degli altri: media delle continue e livello modale dei fattori.
    affected <- key$covariates
    terms <- mzSynthesisModeratorTerms(context)
    affected <- affected[vapply(affected,function(name)
        any(terms$assignment[terms$keep]==match(name,context$moderators)),FALSE)]
    curves <- lapply(affected,function(name) {
        column <- paste0('mod',match(name,context$moderators))
        range <- range(context$fit$data[[column]])
        pad <- diff(range)*.04
        values <- seq(range[1]-pad,range[2]+pad,length.out=1000L)
        prediction <- mzSynthesisPredictions(context,key,options,focal=name,by=character(),focalValues=values)
        list(x=prediction$x,native=prediction$native,note=prediction$note)
    })
    stats::setNames(curves,affected)
}

# Tutti i calcoli aggiunti sono opzionali e hanno chiavi di cache compatte indipendenti.
mzSynthesisRoadmap <- function(results,options,state,data=NULL) {
    . <- options$translate
    o <- options;ctx <- state$context;key <- state$key
    base <- mzSynthesisCacheKey(key)
    cache <- results$roadmapState$state
    if(is.null(cache) || !identical(cache$key,base))cache <- list(key=base,entries=list())
    # Scarta le vecchie griglie condizionali ottenute da un disegno di rango non pieno.
    if(!identical(cache$predictionVersion,2L)) {
        cache$entries[c('predictions','predictionCurve')] <- NULL
        cache$predictionVersion <- 2L
    }
    notes <- character()
    calculate <- function(name,fields,compute,extra=NULL) {
        signature <- c(stats::setNames(lapply(fields,function(n)o[[n]]),fields),list(extra=extra,locale=mzSynthesisLocaleKey()))
        entry <- cache$entries[[name]]
        if(is.null(entry) || !identical(entry$signature,signature)) {
            warnings <- character()
            value <- tryCatch(withCallingHandlers(compute(),warning=function(w) {
                warnings <<- c(warnings,conditionMessage(w));invokeRestart('muffleWarning')
            }),error=function(e) {
                if(identical(e$code,'restart'))stop(e)
                list(mzError=conditionMessage(e))
            })
            entry <- list(signature=signature,value=value,warnings=unique(warnings))
            cache$entries[[name]] <<- entry
        }
        notes <<- c(notes,entry$warnings)
        if(!is.null(entry$value$mzError)) {
            notes <<- c(notes,entry$value$mzError);return(NULL)
        }
        entry$value
    }
    graph <- function(name,payload,settings=NULL) {
        # Con una firma compatta il payload resta una promessa: viene costruito
        # soltanto se cambiano gli input grafici, senza duplicarlo nello stato.
        signature <- if(is.null(settings))list(key=base,payload=payload,version=1L) else
            list(key=base,settings=settings,version=2L)
        tryCatch(mzSynthesisSvgPresent(results$get(name),signature,
            payload,mzSynthesisStaticScript(),'mz-ms-static'),error=function(e) {
                if(identical(e$code,'restart'))stop(e)
                notes <<- c(notes,conditionMessage(e));invisible(FALSE)
            })
    }
    for(name in c('vifTable','permutationPlot','permutationTable','residualPlot','blupPlot',
        'predictionPlot','predictionTable','robSummary','robTraffic','asymmetryPlot','asymmetryTable','selectionProfile','moderatorTests','contrastTable','hcTable'))
        results$get(name)$setVisible(FALSE)
    inverse <- mzSynthesisUnivariate(ctx)
    if(isTRUE(o$vifTableShow) && length(ctx$moderators)) {
        value <- calculate('vif',character(),function(){v <- mzSynthesisVif(ctx,o);v$native <- NULL;v})
        if(!is.null(value))mzSynthesisTable(results,'vifTable',value$rows,
            .('Native metafor VIF/GVIF and SIF/GSIF, grouped by moderator term; reestimate = FALSE. For a term with m coefficients, GSIF = GVIF^(1/(2m)); for one coefficient, SIF = sqrt(VIF).'))
    }
    if(inverse && length(ctx$moderators) && isTRUE(o$moderatorTestsShow)) {
        value <- calculate('jointTests',character(),function()mzSynthesisJointTests(ctx,.))
        if(!is.null(value)) {
            results$moderatorTests$columns$statistic$setTitle(if(ctx$fit$test=='z').('Wald chi-square') else 'F')
            mzSynthesisTable(results,'moderatorTests',value,
            .('Native Wald tests for each model term, conditional on the other terms. Main-effect tests in models with interactions refer to the reference coding; individual coefficient tests and the global permutation test are separate results.'))
        }
    }
    if(inverse && length(ctx$moderators) && isTRUE(o$contrastTableShow)) {
        value <- calculate('contrasts',c('contrastModerator','contrastAdjust'),function()mzSynthesisContrasts(ctx,o))
        if(!is.null(value)) {
            for(n in c('lower','upper'))results$contrastTable$columns[[n]]$setSuperTitle(paste0(o$level,'% CI'))
            results$contrastTable$columns$statistic$setTitle(if(ctx$fit$test=='z')'z' else 't')
            mzSynthesisTable(results,'contrastTable',value$rows,c(
            .('Contrasts are differences on the analysis scale. Confidence intervals are pointwise; p-values are adjusted across the displayed comparisons only.'),
            paste(.('P-value adjustment:'),o$contrastAdjust),
            if(nzchar(value$reference))paste(.('Other moderators held at:'),value$reference)))
        }
    }
    if(inverse && !length(ctx$moderators) && isTRUE(o$hcTableShow)) {
        value <- calculate('henmiCopas','backTransform',function()mzSynthesisHenmiCopas(ctx,o,key))
        if(!is.null(value)) {
            for(n in c('lower','upper'))results$hcTable$columns[[n]]$setSuperTitle(paste0(o$level,'% CI'))
            results$hcTable$columns$estimate$setTitle(mzSynthesisDisplay(key$measure,o$backTransform,.)$scale)
            mzSynthesisTable(results,'hcTable',value,
                .('Henmi–Copas is a separate sensitivity method using fixed-effect weights and DL heterogeneity in its uncertainty calculation. It does not replace the selected fit or provide evidence that publication bias is absent. SEs remain on the analysis scale.'))
        }
    }
    if(inverse && key$method!='SJ2' && (isTRUE(o$permutationTableShow) || isTRUE(o$permutationPlotShow))) {
        value <- calculate('permutations',c('permutationIterations','permutationSeed'),
            function(){v <- mzSynthesisPermutations(ctx,key,o);v$beta.perm <- NULL
                if(!isTRUE(v$int.only))v$zval.perm <- NULL;v})
        if(!is.null(value)) {
            if(isTRUE(o$permutationPlotShow))graph('permutationPlot',mzSynthesisPermutationPayload(value,o))
            if(isTRUE(o$permutationTableShow)) {
                labels <- mzSynthesisCoefficientLabels(ctx,.)
                rows <- lapply(seq_along(value$pval),function(i)list(term=labels[i],statistic=value$zval[i],p=value$pval[i]))
                if(!isTRUE(value$int.only))rows[[length(rows)+1L]] <- list(term=.('All moderators'),statistic=value$QM,p=value$QMp)
                mzSynthesisTable(results,'permutationTable',rows,c(
                    .('Native permutation tests: sign permutations for intercept-only models; moderator-row permutations otherwise. Exchangeability must be justified by the study design. No permutation confidence intervals are computed.'),
                    jmvcore::format(.('Seed: {seed}; evaluated permutations: {n}.'),seed=o$permutationSeed,n=length(value$QM.perm))))
            }
        }
    }
    if(inverse && isTRUE(o$residualPlotShow))graph('residualPlot',mzSynthesisResidualPayload(ctx,key,o),list(kind='residuals'))
    if(inverse && key$method!='FE' && isTRUE(o$blupPlotShow)) {
        value <- calculate('blup',character(),function()metafor::blup(ctx$fit,level=o$level))
        if(!is.null(value))graph('blupPlot',mzSynthesisBlupPayload(value,ctx,key,o),list(kind='blup',backTransform=o$backTransform))
    }
    if(inverse && length(ctx$moderators) && (isTRUE(o$predictionPlotShow) || isTRUE(o$predictionTableShow))) {
        predictValue <- function(points=NULL) {
            v <- mzSynthesisPredictions(ctx,key,o,points=points)
            v[c('native','grid')] <- NULL;v
        }
        if(isTRUE(o$predictionPlotShow)) {
            curve <- calculate('predictionCurve',c('predictionModerator','predictionBy','backTransform'),
                function()predictValue(101L),extra=list(points=101L,version=1L))
            if(!is.null(curve)) {
                if(is.null(curve$labels))curve$note <- paste(curve$note,
                    .('Curves use 101 native prediction points per group; Evaluation points controls the table.'))
                graph('predictionPlot',mzSynthesisPredictionPayload(curve,o))
            }
        }
        if(isTRUE(o$predictionTableShow)) {
            value <- calculate('predictions',c('predictionModerator','predictionBy','predictionPoints','backTransform'),
                function()predictValue())
            if(!is.null(value)) {
                mzSynthesisPredictionTable(results,value,o)
            }
        }
    }
    if(isTRUE(o$robSummaryShow) || isTRUE(o$robTrafficShow)) {
        ratings <- tryCatch(mzSynthesisRobCollect(ctx,o,data,requested=TRUE),error=function(e){notes <<- c(notes,conditionMessage(e));NULL})
        if(!is.null(ratings)) {
            notes <- c(notes,ratings$notes)
            ratingKey <- digest::digest(ratings,algo='sha256')
            if(isTRUE(o$robSummaryShow))graph('robSummary',mzSynthesisRobPayload(ratings,ctx,o,FALSE),list(kind='robSummary',ratings=ratingKey,layoutVersion=2L))
            if(isTRUE(o$robTrafficShow))graph('robTraffic',mzSynthesisRobPayload(ratings,ctx,o,TRUE),list(kind='robTraffic',ratings=ratingKey))
        }
    }
    if(inverse && (isTRUE(o$asymmetryTableShow) || isTRUE(o$asymmetryPlotShow))) {
        value <- calculate('asymmetry','asymmetryMethod',function()mzSynthesisAsymmetry(ctx,key,o))
        if(!is.null(value)) {
            if(isTRUE(o$asymmetryPlotShow) && !length(ctx$moderators))graph('asymmetryPlot',mzSynthesisAsymmetryPayload(value,key,o))
            if(isTRUE(o$asymmetryTableShow))mzSynthesisTable(results,'asymmetryTable',
                list(list(method=value$label,statistic=value$statistic,df=value$df,p=value$p)),
                c(.('Regression asymmetry does not establish publication bias. Effect–SE associations may also arise from the effect measure.'),
                    jmvcore::format(.('Native regtest model: {model}; predictor: {predictor}.'),model=value$model,predictor=value$predictor)))
        }
    }
    if(inverse && isTRUE(o$selectionProfileShow)) {
        value <- calculate('selectionProfile',c('selModelType','selectionAlternative','selectionProfileParameter','selectionProfileSteps'),
            function()mzSynthesisSelectionProfile(ctx,o))
        if(!is.null(value))graph('selectionProfile',mzSynthesisSelectionProfilePayload(value,o))
    }
    results$roadmapState$setState(cache)
    unique(notes)
}
