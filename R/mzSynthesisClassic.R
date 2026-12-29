# Risultati Classic opzionali: cache separata dal fit principale e dagli Image.
mzSynthesisClassic <- function(results, options, state, data=NULL) {
    . <- options$translate
    o <- options; ctx <- state$context; fit <- ctx$fit; key <- state$key
    if(!mzSynthesisUnivariate(ctx))return(mzSynthesisPooledPresent(results,options,state))
    cacheKey <- mzSynthesisCacheKey(key)
    display <- mzSynthesisDisplay(key$measure,o$backTransform,options$translate)
    cache <- results$classicState$state
    if(!is.null(cache$baseKey))cache$baseKey <- mzSynthesisCacheKey(cache$baseKey)
    if(is.null(cache) || !identical(cache$baseKey,cacheKey))cache <- list(baseKey=cacheKey,entries=list())
    if(!identical(cache$sensitivityVersion,3L)) {
        cache$entries[c('loo','cumulative')] <- NULL
        cache$sensitivityVersion <- 3L
    }
    if(!identical(cache$optionalVersion,3L)) {
        if(!isTRUE(cache$optionalVersion %in% c(1L,2L)))cache$entries['tes'] <- NULL
        if(!identical(cache$optionalVersion,2L))cache$entries['fsn'] <- NULL
        cache$entries['trimfill'] <- NULL
        cache$optionalVersion <- 3L
    }
    if(!identical(cache$staticVersion,2L)) {
        cache$entries[c('selection','trimfill')] <- NULL
        cache$selectionHistory <- NULL
        cache$staticVersion <- 2L
    }
    if(!identical(cache$tesVersion,1L)) {
        cache$entries['tes'] <- NULL
        cache$tesVersion <- 1L
    }
    if(!identical(cache$trimfillCacheVersion,1L)) {
        value <- cache$entries$trimfill$value
        if(!is.null(value) && is.null(value$mzError))
            cache$entries$trimfill$value <- mzSynthesisTrimfillCompact(value)
        cache$trimfillCacheVersion <- 1L
    }
    # Le cache precedenti non conservavano i limiti nativi dei CI.
    if(!identical(cache$estimatorVersion,1L)) {
        cache$entries['estimators'] <- NULL
        cache$estimatorVersion <- 1L
    }
    if(!identical(cache$selectionReportVersion,1L)) {
        cache$entries['selection'] <- NULL;cache$selectionHistory <- NULL
        cache$selectionReportVersion <- 1L
    }
    if(!identical(cache$labbeVersion,1L)) {
        cache$entries['labbe'] <- NULL
        cache$labbeVersion <- 1L
    }
    notes <- character()
    mzCalculate <- function(name, optionNames, compute) {
        signature <- stats::setNames(lapply(optionNames,function(n)o[[n]]),optionNames)
        if(name=='scatter')signature$locale <- mzSynthesisLocaleKey()
        if(name=='cumulative' && o$cumulativeOrder=='variable' && length(o$cumulativeSortVariable))
            signature$orderingValues <- data[[o$cumulativeSortVariable]][ctx$rows]
        entry <- cache$entries[[name]]
        selectionChanged <- name=='selection' &&
            (is.null(entry) || !identical(entry$options,signature))
        if(selectionChanged) {
            # Mantiene al massimo quattro stime numeriche, mai oggetti rma o
            # ambienti. La baseKey esterna separa dati/modello/misura diversi.
            history <- cache$selectionHistory
            if(!is.null(entry))history <- c(list(entry),Filter(function(x)
                !identical(x$options,entry$options),history))
            matched <- which(vapply(history,function(x)identical(x$options,signature),logical(1)))
            if(length(matched))entry <- history[[matched[1L]]]
        }
        if(is.null(entry) || !identical(entry$options,signature)) {
            warnings <- character()
            value <- tryCatch(withCallingHandlers(compute(),warning=function(w) {
                warnings <<- c(warnings,conditionMessage(w));invokeRestart('muffleWarning')
            }),error=function(e) {
                if(identical(e$code,'restart'))stop(e)
                list(mzError=conditionMessage(e))
            })
            entry <- list(options=signature,value=value,warnings=unique(warnings))
            cache$entries[[name]] <<- entry
        }
        if(selectionChanged) {
            history <- c(list(entry),Filter(function(x)!identical(x$options,signature),history))
            cache$selectionHistory <<- utils::head(history,4L)
            cache$entries[[name]] <<- entry
        }
        notes <<- c(notes,entry$warnings)
        if(is.list(entry$value) && !is.null(entry$value$mzError)) {
            label <- switch(name,tes=.('Test of excess significance'),selection=.('Selection model'),
                fsn=.('Fail-safe N'),trimfill=.('Trim-and-fill'),profile=.('Heterogeneity profile'),selectionCurve=.('Selection function'),gosh=.('GOSH'),
                influence=.('Influence diagnostics'),labbe=.('L’Abbé plot'),
                qq=.('Normal Q-Q plot'),likelihood=.('Likelihood plot'),baujat=.('Baujat plot'),
                cumulative=.('Cumulative analysis'),loo=.('Leave-one-out analysis'),
                egger=.('Egger regression'),ranktest=.('Rank correlation'),
                tost=.('Equivalence test (TOST)'),pcurve=.('p-curve'),puniform=.('p-uniform'),scatter=.('Moderator plot'),name)
            notes <<- c(notes,jmvcore::format(.('{analysis} could not be computed: {reason}'),
                analysis=label,reason=entry$value$mzError))
            return(NULL)
        }
        entry$value
    }
    mzPlot <- function(name,analysis,compute) {
        notes <<- c(notes,mzSynthesisOptionalPresentation(results$get(name),analysis,compute,.))
    }
    for(name in c('trimfillPlot','selectionPlot','heterogeneityProfile','estimatorPlot'))results$get(name)$setVisible(FALSE)
    trimModel <- NULL
    if((isTRUE(o$distabPBA) && !length(ctx$moderators)) || isTRUE(o$trimfillPlotShow))
        trimModel <- mzCalculate('trimfill',c('trimfillMethod','trimfillSide'),function()mzSynthesisTrimfill(fit,key,o))
    if(isTRUE(o$trimfillPlotShow) && !is.null(trimModel))
        mzPlot('trimfillPlot',.('Trim-and-fill'),function()
            mzSynthesisStaticPresent(results$get('trimfillPlot'),'trimfill',trimModel,fit,key,o))
    if(isTRUE(o$profilePlotShow)) {
        profile <- mzCalculate('profile','profileSteps',function()mzSynthesisProfile(fit,o))
        if(!is.null(profile))mzPlot('heterogeneityProfile',.('Heterogeneity profile'),function()
            mzSynthesisStaticPresent(results$get('heterogeneityProfile'),'profile',profile,fit,key,o))
    }
    mzTable <- function(name, rows, note=NULL) mzSynthesisTable(results,name,rows,note)
    results$get('heterogeneityCI')$setVisible(FALSE)
    if(isTRUE(o$heterogeneityCiShow) && !fit$method %in% c('FE','EE','CE') && !isTRUE(fit$tau2.fix)) {
        ci <- mzCalculate('heterogeneityCI',character(),function()mzSynthesisHeterogeneityCI(fit,o))
        if(!is.null(ci))mzSynthesisHeterogeneityCIPresent(results,ci,o)
    }
    mzImage <- function(name, visible, optionNames=character()) {
        image <- results$get(name)
        if(isTRUE(visible)) {
            if(name %in% c('loo','cumulative')) {
                layout <- mzSynthesisSensitivityPlotData(cache$entries[[name]]$value,ctx,key,o,name)
                # setSize conserva i fattori nativi di ridimensionamento dell'utente.
                image$setSize(1040,layout$height)
            }
            signature <- list(key=cacheKey,options=stats::setNames(lapply(optionNames,function(n)o[[n]]),optionNames),
                computed=cache$entries[[name]]$options)
            signature$renderMode <- mzSynthesisImageMode(name,fit$k,
                if(name=='likelihood')cache$entries$likelihood$value$vertices else NULL)
            image$setMode(signature$renderMode)
            signature$locale <- mzSynthesisLocaleKey()
            if(name %in% c('loo','cumulative'))
                signature$layoutSize <- list(width=1040L,height=layout$height)
            signature$renderVersion <- if(name %in% c('loo','cumulative','scatter'))3L else if(name %in% c('radial','gosh','pcurve','baujat','likelihood','qq'))2L else 1L
            # setState non elimina filePath: il Core altrimenti salta il disegno.
            # Per il bubble invalida ogni firma effettivamente cambiata, non i run identici.
            mzSynthesisFunnelState(image,signature,invalidateOnChange=name=='scatter')
        }
        image$setVisible(isTRUE(visible))
    }
    for(name in c('fitStats','estimatorComparison','looTable',
        'cumulativeTable','biasTests','trimfillTable','tesTable','tesPower','selectionTable','selectionFit','report',
        'tostSummary','tostTests','tostIntervals','puniformBias','puniformEstimate'))
        results$get(name)$setVisible(FALSE)
    if(isTRUE(o$showModelFit)) {
        # Il data.frame perde i nomi delle righe estraendo una colonna come vettore.
        # Conserva entrambe le dimensioni: ML e REML sono quelle del fit, come in Metafora.
        stats <- as.matrix(fit$fit.stats)
        labels <- c(ML=.('Maximum-Likelihood'),REML=.('Restricted Maximum-Likelihood'))
        rows <- lapply(names(labels),function(method)list(label=labels[[method]],
            likelihood=as.numeric(stats['ll',method]),deviance=as.numeric(stats['dev',method]),
            AIC=as.numeric(stats['AIC',method]),BIC=as.numeric(stats['BIC',method]),
            AICc=as.numeric(stats['AICc',method])))
        mzTable('fitStats',rows)
    }
    if(isTRUE(o$showHEC) || isTRUE(o$estimatorPlotShow)) {
        comparison <- mzCalculate('estimators',character(),function() {
            lapply(c('DL','HE','HS','SJ','SJ2','ML','REML','EB','PM','FE'),function(method) {
                k <- key;k$method <- method
                if(method=='FE')k$test <- 'z'
                result <- tryCatch(mzSynthesisRefit(ctx,k,seq_along(ctx$yi)),error=identity)
                if(inherits(result,'error'))return(list(method=method,error=conditionMessage(result)))
                list(method=method,estimate=as.numeric(result$b[1]),se=result$se[1],
                    lower=result$ci.lb[1],upper=result$ci.ub[1],
                    tau2=result$tau2,I2=result$I2/100)
            })
        })
        if(length(comparison)) {
            comparisonDisplay <- mzSynthesisEstimatorDisplay(ctx,key,o)
            # Etichette di presentazione: la cache conserva i codici dei metodi.
            labels <- c(DL=.('DerSimonian-Laird'),HE=.('Hedges/Cochran'),HS=.('Hunter-Schmidt'),
                SJ=.('Sidik-Jonkman'),SJ2=.('SJ (Alternative Init.)'),ML=.('Maximum-Likelihood'),
                REML=.('Restricted ML'),EB=.('Empirical Bayes'),PM=.('Paule-Mandel'),FE=.('Fixed-Effect'))
            failures <- character()
            rows <- lapply(comparison,function(row) {
                code <- row$method
                row$method <- paste0('[',code,'] ',labels[[code]])
                # Compatibilità con le cache precedenti, che contenevano Status.
                error <- if(!is.null(row$error))row$error else if(is.null(row$estimate))row$status
                if(length(error))failures <<- c(failures,paste0(row$method,': ',error))
                if(length(row$estimate))row$estimate <- comparisonDisplay$transform(row$estimate)
                row[c('status','error','lower','upper')] <- NULL
                row
            })
            note <- .('The same studies, moderators and inference are used for each estimator. With moderators, Estimate denotes the intercept on the analysis scale.')
            note <- paste(note,.('FE fixes tau² at zero and uses z inference.'))
            if(comparisonDisplay$active)note <- paste(note,
                jmvcore::format(.('Estimates are back-transformed to: {scale}. SE and tau² remain on the analysis scale.'),scale=comparisonDisplay$scale))
            else note <- paste(note,.('Estimates, SE and tau² remain on the analysis scale.'))
            if(length(failures)) {
                note <- paste(note,.('Estimators that could not be computed:'),paste(failures,collapse='; '))
                if(!isTRUE(o$showHEC))notes <- c(notes,note)
            }
            if(isTRUE(o$showHEC)) {
                table <- results$get('estimatorComparison')
                table$columns$estimate$setTitle(if(length(ctx$moderators))
                    jmvcore::format(.('Intercept ({measure})'),measure=comparisonDisplay$scale) else comparisonDisplay$scale)
                table$columns$se$setTitle(if(comparisonDisplay$active).('SE (analysis scale)') else .('SE'))
                mzTable('estimatorComparison',rows,note)
            }
            if(isTRUE(o$estimatorPlotShow))mzPlot('estimatorPlot',.('Estimator comparison'),function()
                mzSynthesisEstimatorPresent(results$get('estimatorPlot'),comparison,ctx,key,o))
        }
    }
    if(isTRUE(o$showTextRepo) && !length(ctx$moderators) && key$test %in% c('z','knha')) {
        # Invalida anche il vecchio HTML salvato quando cambia la presentazione del report.
        signature <- list(key=cacheKey,kind='report',presentationVersion=4L,locale=mzSynthesisLocaleKey())
        if(!identical(results$report$state,signature) || !nzchar(results$report$content)) {
            results$report$setContent(mzSynthesisReportHtml(state,options))
            results$report$setState(signature)
        }
        results$report$setVisible(TRUE)
    }
    if(isTRUE(o$forestTableShow)) {
        mzSynthesisForestTable(results,options,state)
    } else results$forestTable$setVisible(FALSE)
    # L'assenza di ni nel generico non deve causare un errore silenzioso nel render.
    if(isTRUE(o$funnel) && o$yaxis %in% c('ni','sqrtni','lni') && !length(fit$ni)) {
        results$funnel$setVisible(FALSE)
        notes <- c(notes,.('Sample-size funnel axes require sample sizes; use standard error or variance for generic effects.'))
    }
    mzInfluence <- NULL
    if(isTRUE(o$infDiagPlotShow))mzInfluence <- mzCalculate('influence',character(),
        function()mzSynthesisDerived(mzTranslate=.,'influence',fit,key))
    mzImage('influence',!is.null(mzInfluence))
    mzQQ <- if(isTRUE(o$infQQPlotShow))mzCalculate('qq',character(),function()mzSynthesisQQData(fit,.)) else NULL
    mzImage('qq',!is.null(mzQQ))
    if(isTRUE(o$lhPlotShow) && length(ctx$moderators))notes <- c(notes,
        .('Likelihood curves describe the individual studies on the analysis scale. No pooled reference line is shown when moderators are included.'))
    mzLikelihood <- if(isTRUE(o$lhPlotShow))mzCalculate('likelihood',character(),
        function()mzSynthesisLikelihoodPack(mzSynthesisLikelihoodData(ctx,key,o))) else NULL
    mzImage('likelihood',!is.null(mzLikelihood))
    scatterReady <- length(key$covariates)>0L
    if(scatterReady) {
        terms <- mzSynthesisModeratorTerms(ctx)
        scatterReady <- any(match(key$covariates,ctx$moderators) %in% terms$assignment[terms$keep])
    }
    if(isTRUE(o$scatterPlotShow) && !scatterReady)notes <- c(notes,
        .('The scatter / bubble plot requires at least one estimable Continuous covariate in Moderators. Constant or redundant covariates cannot be plotted. For a covariate, choose Continuous under Data > Setup > Measure type. Data type can be Integer or Decimal.'))
    if(isTRUE(o$scatterPlotShow) && scatterReady) {
        curves <- mzCalculate('scatter',character(),function()mzSynthesisScatterPredictions(ctx,key,o))
        scatterReady <- !is.null(curves)
        if(scatterReady)for(name in names(curves))notes <- c(notes,
            paste0(name,': ',curves[[name]]$note))
    }
    mzImage('scatter',o$scatterPlotShow && scatterReady,c('scatterPlotLegend','scatterPlotLabel',
        'scatterPlotGrid','scatterPlotPI','scatterPlotCI','scatterPlotScale','backTransform'))
    if(isTRUE(o$radialPlotShow) && o$radialPlotTransf!='none' &&
        identical(mzSynthesisRadialTransform(key,o$radialPlotTransf),FALSE))notes <- c(notes,
            .('The selected radial transformation does not apply to this effect measure; the plot uses the analysis scale.'))
    mzImage('radial',isTRUE(o$radialPlotShow) && !length(ctx$moderators),c('radialPlotCenter','radialPlotTransf','radialPlotSteps'))
    mzBaujat <- if(isTRUE(o$baujatPlotShow))mzCalculate('baujat',character(),
        function()mzSynthesisBaujatData(ctx,key,o)) else NULL
    mzImage('baujat',!is.null(mzBaujat),c('baujatPlotSymbol','baujatPlotGrid'))
    mzGosh <- NULL
    if(isTRUE(o$goshPlotShow) && !length(ctx$moderators))mzGosh <- mzCalculate('gosh','goshPlotSubsets',
        function()mzSynthesisDerived(mzTranslate=.,'gosh',fit,key,subsets=as.integer(o$goshPlotSubsets),
            progbar=FALSE,seed=20261129L))
    mzImage('gosh',!is.null(mzGosh),c('goshPlotSubsets','goshPlotHet','goshPlotOut'))
    mzTost <- NULL
    if(isTRUE(o$tostPlotShow) || isTRUE(o$showTost))mzTost <- mzCalculate('tost',
        c('tostLower','tostUpper','tostAlpha'),function()mzSynthesisTost(ctx,o))
    if(!is.null(mzTost) && isTRUE(o$showTost))mzSynthesisTostTables(results,ctx,mzTost,o)
    mzImage('tost',!is.null(mzTost) && isTRUE(o$tostPlotShow),c('tostLower','tostUpper','tostAlpha'))
    mzLOO <- NULL
    if(!length(ctx$moderators) && (o$leave1outTableShow || o$leave1outPlotShow))mzLOO <- mzCalculate('loo',
        'leave1outPrediction',function()
            mzSynthesisSensitivity(ctx,key,'loo',o,options$translate))
    mzCumulative <- NULL
    if(!length(ctx$moderators) && (o$cumulativeTableShow || o$cumulativePlotShow))mzCumulative <- mzCalculate('cumulative',
        c('cumulativeOrder','cumulativeDirection','cumulativeSortVariable','cumulativePrediction'),
        function()mzSynthesisSensitivity(ctx,key,'cumulative',o,options$translate,
            ordering=if(length(o$cumulativeSortVariable))data[[o$cumulativeSortVariable]][ctx$rows] else NULL))
    for(kind in c('loo','cumulative')) {
        value <- if(kind=='loo')mzLOO else mzCumulative
        optionName <- if(kind=='loo')'leave1outTableShow' else 'cumulativeTableShow'
        plotOption <- if(kind=='loo')'leave1outPlotShow' else 'cumulativePlotShow'
        if(length(value) && isTRUE(o[[optionName]])) {
            rows <- mzSynthesisSensitivityRows(value,ctx,key,kind,o,display)
            mzTable(paste0(kind,'Table'),rows,
                paste(.('Estimates and interval limits use the selected display scale; tests and heterogeneity remain on the analysis scale.'),
                    .('Cumulative and leave-one-out summaries are intercept-only models.'),
                    .('Heterogeneity and prediction intervals are not estimable at a single-study step.')))
        }
        mzImage(kind,length(value)>0L && isTRUE(o[[plotOption]]),
            if(kind=='loo')c('leave1outOrder','leave1outGroupOrder','leave1outPrediction','leave1outShade','backTransform') else
                c('cumulativeOrder','cumulativeDirection','cumulativeGroupOrder','cumulativePrediction','cumulativeShade','backTransform'))
    }
    mzLabbe <- NULL
    if(isTRUE(o$labbePlotShow) && key$family=='dichotomous' &&
       key$measure %in% c('RR','OR','RD','AS') && !length(ctx$moderators))mzLabbe <- mzCalculate('labbe',character(),function() {
        if(key$family!='dichotomous' || !key$measure %in% c('RR','OR','RD','AS') || length(ctx$moderators))
            stop(.('L’Abbé plots require a dichotomous model without moderators, using RR, OR, RD or AS.'),call.=FALSE)
        args <- c(list(measure=key$measure,method=key$method,test=key$test,level=key$level),ctx$inputs)
        if(length(key$effectCorrection))args <- c(args,key$effectCorrection)
        mzSynthesisRma(args)
    })
    labbeScaleValid <- !(key$measure=='RR' && o$labbeTransf=='plogis')
    if(!is.null(mzLabbe) && !labbeScaleValid)notes <- c(notes,
        .('For RR, choose the original or exponentiated L’Abbé scale. The logistic inverse applies to log odds.'))
    mzImage('labbe',!is.null(mzLabbe) && labbeScaleValid,c('labbePlotLegend','labbePlotGrid','labbePlotPI','labbePlotCI','labbeTransf'))
    if(isTRUE(o$distabPBA)) {
        rows <- list()
        biasNotes <- character()
        mzAddBias <- function(id,compute) {
            result <- mzCalculate(id,character(),compute)
            if(!is.null(result)) {
                rows[[length(rows)+1L]] <<- result
            }
        }
        mzAddBias('egger',function() {
            r <- mzSynthesisDerived(mzTranslate=.,'regtest',fit,key)
            list(test=.('Egger regression'),statistic=r$zval,p=r$pval)
        })
        if(!length(ctx$moderators)) {
            mzAddBias('ranktest',function() {
                r <- metafor::ranktest(fit)
                list(test=.('Rank correlation'),statistic=r$tau,p=r$pval)
            })
            trim <- if(!is.null(trimModel))list(count=as.integer(trimModel$k0),p=trimModel$pval,
                estimate=as.numeric(trimModel$b),lower=trimModel$ci.lb,upper=trimModel$ci.ub) else NULL
            if(!is.null(trim)) {
                for(n in c('estimate','lower','upper'))trim[[n]] <- display$transform(trim[[n]])
                mzTable('trimfillTable',list(trim),
                    .('The p-value tests the adjusted pooled effect against zero on the analysis scale. It does not test the number of imputed studies or establish publication bias.'))
            }
            fsn <- mzCalculate('fsn',c('fsntype','fsnExact'),function()mzSynthesisFsn(ctx,key,o))
            if(!is.null(fsn)) {
                label <- if(o$fsntype=='General') {
                    biasNotes <- c(biasNotes,.('General fail-safe N uses the model estimator and inference, alpha = 0.05, and additional studies averaging zero on the analysis scale.'))
                    if(identical(fsn$ub.sign,'>'))notes <- c(notes,
                        .('The fail-safe N exceeds the computational limit shown in the Value column.'))
                    if(isTRUE(o$fsnExact)).('Fail-safe N — General (exact)') else
                        .('Fail-safe N — General (approximate)')
                } else paste(.('Fail-safe N'),o$fsntype)
                rows <- c(list(list(test=label,statistic=as.numeric(fsn$fsnum),p=fsn$pval)),rows)
            }
        } else notes <- c(notes,.('Rank correlation, trim-and-fill and fail-safe N require a model without moderators.'))
        mzTable('biasTests',rows,c(
            .('These diagnostics do not establish the presence or absence of publication bias.'),biasNotes))
    }
    if(isTRUE(o$showTes)) {
        tesOptions <- c('tesAlternative','tesThetaSource','tesTest','tesAlpha')
        if(identical(o$tesThetaSource,'custom'))tesOptions <- c(tesOptions,'tesH0')
        tes <- mzCalculate('tes',tesOptions,function()mzSynthesisTes(ctx,o))
        if(!is.null(tes)) {
            mzTable('tesTable',list(list(observed=as.integer(tes$O),expected=tes$E,ratio=tes$OEratio,
                statistic=tes$X2,p=tes$pval)),
                c(if(identical(o$tesThetaSource,'custom'))
                    jmvcore::format(.('Assumed effect for power: θ = {theta} (custom, analysis scale).'),theta=tes$theta) else
                    if(length(ctx$moderators)).('Power uses the model-fitted effects on the analysis scale.') else
                    jmvcore::format(.('Assumed effect for power: θ = {theta} (model estimate, analysis scale).'),theta=signif(tes$theta,6)),
                  jmvcore::format(.('Study null effect: H₀ = 0; study alpha: {alpha}; study alternative: {alternative}; excess-significance test: {test}, alternative: Greater.'),
                    alpha=o$tesAlpha,alternative=o$tesAlternative,test=o$tesTest)))
            power <- stats::quantile(tes$power,probs=c(0,.25,.5,.75,1),na.rm=TRUE)
            mzTable('tesPower',list(list(minimum=power[1],q1=power[2],median=power[3],q3=power[4],maximum=power[5])))
        }
    }
    mzPcurve <- NULL
    if(isTRUE(o$pcurvePlotShow) && !length(ctx$moderators))mzPcurve <- mzCalculate('pcurve',character(),function() {
        if(length(ctx$moderators))stop(.('p-curve requires a model without moderators.'),call.=FALSE)
        value <- mzSynthesisPcurveStats(ctx$yi,ctx$vi,options$translate)
        if(is.null(value))stop(.('p-curve requires at least three significant study results (p < .05).'),call.=FALSE)
        value[c('pct','cleanp')] <- NULL
        value
    })
    mzImage('pcurve',!is.null(mzPcurve))
    if(isTRUE(o$showPuniform) && !length(ctx$moderators)) {
        value <- mzCalculate('puniform',c('methodPunif','alphaPunif','puniformSide'),
            function()mzSynthesisPuniform(ctx,key,o))
        if(!is.null(value)) {
            note <- c(.('Confidence intervals are fixed at 95% by the p-uniform library; alpha controls study selection.'),
                jmvcore::format(.('Method: {method}; alpha: {alpha}; direction: {side}.'),
                    method=o$methodPunif,alpha=o$alphaPunif,side=o$puniformSide),
                if(key$family=='correlations')
                    .('Correlation estimates and confidence limits are on the Fisher z scale, independently of the main model measure and back-transformation.') else
                    .('Results use the analysis scale.'))
            if(value$ksig<3L)notes <- c(notes,.('p-uniform results may be unreliable with fewer than three significant studies.'))
            mzTable('puniformBias',list(list(significant=as.integer(value$ksig),statistic=value$L.pb,p=value$pval.pb)),note)
            mzTable('puniformEstimate',list(list(estimate=value$est,lower=value$ci.lb,upper=value$ci.ub,
                statistic=value$L.0,p=value$pval.0)),note)
        }
    }
    if(isTRUE(o$showSelmodel) || isTRUE(o$selectionPlotShow)) {
        selection <- mzCalculate('selection',c('selModelType','selectionAlternative'),function() {
            r <- mzSynthesisSelectionFit(ctx,o)
            rows <- lapply(seq_along(r$b),function(i)list(term=rownames(r$b)[i],estimate=as.numeric(r$b[i]),
                se=r$se[i],lower=r$ci.lb[i],upper=r$ci.ub[i],p=r$pval[i]))
            for(i in seq_along(r$delta))rows[[length(rows)+1L]] <- list(term=paste('delta',i),
                estimate=r$delta[i],se=r$se.delta[i],lower=r$ci.lb.delta[i],upper=r$ci.ub.delta[i],p=r$pval.delta[i])
            # Conserva solo numeri: wi.fun del modello nativo cattura l'intero ambiente di fit.
            curve <- tryCatch(mzSynthesisSelectionCurve(r),error=function(e)list(mzError=conditionMessage(e)))
            list(curve=curve,rows=rows,fit=list(likelihood=r$ll,AIC=r$fit.stats['AIC','ML'],BIC=r$fit.stats['BIC','ML'],
                LRT=r$LRT,df=r$LRTdf,p=r$LRTp,k=as.integer(r$k),tau2=as.numeric(r$tau2),seTau2=if(length(r$se.tau2)==1L)as.numeric(r$se.tau2) else NA_real_))
        })
        if(!is.null(selection)) {
            if(isTRUE(o$showSelmodel)) {
                mzTable('selectionTable',mzSynthesisSelectionRows(ctx,selection$rows,.),.('Selection model parameters are on the analysis scale. Selection models use maximum likelihood (ML); fixed-effect models retain zero heterogeneity.'))
                mzTable('selectionFit',list(selection$fit),jmvcore::format(.('Function: {function}; alternative: {alternative}; estimation: ML. Heterogeneity refers to the selection model, not to the original meta-analysis.'),`function`=o$selModelType,alternative=o$selectionAlternative))
            }
            if(isTRUE(o$selectionPlotShow)) {
                curve <- selection$curve
                attr(curve,'summary') <- list(type=o$selModelType,parameters=mzSynthesisSelectionRows(ctx,selection$rows,.),fit=selection$fit,level=o$level)
                if(!is.null(curve$mzError))notes <- c(notes,jmvcore::format(
                    .('{analysis} could not be computed: {reason}'),analysis=.('Selection function'),reason=curve$mzError)) else
                    mzPlot('selectionPlot',.('Selection function'),function()
                        mzSynthesisStaticPresent(results$get('selectionPlot'),'selection',curve,fit,key,o))
            }
        }
    }
    results$classicState$setState(cache)
    # Le testate seguono il livello scelto, senza formattare i numeri in stringhe.
    for(table in results$items)if(inherits(table,'Table') && !table$name %in% c('tostIntervals','puniformEstimate'))
        for(column in table$columns)if(column$name %in% c('lower','upper','piLower','piUpper')) {
            kind <- if(startsWith(column$name,'pi')).('{level}% PI') else .('{level}% CI')
            column$setSuperTitle(jmvcore::format(kind,level=o$level))
        }
    unique(notes)
}

# Refit espliciti, privi di ambienti UI/R6 e con riavvio HE per ciascun SJ2.
mzSynthesisRefit <- function(ctx,key,indices,moderators=TRUE) {
    args <- list(yi=ctx$yi[indices],vi=ctx$vi[indices],method=key$method,
        test=key$test,level=key$level,slab=ctx$labels[indices])
    if(length(ctx$ni))args$ni <- ctx$ni[indices]
    if(moderators && !isTRUE(ctx$fit$int.only)) {
        args$mods <- ctx$fit$X[indices,,drop=FALSE]
        args$intercept <- FALSE
    }
    mzSynthesisRma(args)
}

# Variante SJ2 per i refit interni: copie locali dei metodi, namespace intatti.
mzSynthesisDerived <- function(kind,fit,key,...,mzTranslate=mzSynthesisIdentity) {
    . <- mzTranslate
    if(kind=='gosh') {
        hadSeed <- exists('.Random.seed',envir=.GlobalEnv,inherits=FALSE)
        if(hadSeed)seed <- get('.Random.seed',envir=.GlobalEnv)
        on.exit({if(hadSeed)assign('.Random.seed',seed,envir=.GlobalEnv) else
            if(exists('.Random.seed',envir=.GlobalEnv,inherits=FALSE))rm('.Random.seed',envir=.GlobalEnv)},add=TRUE)
    }
    # I modelli ordinari usano le funzioni generiche esportate; solo l’adattatore SJ2
    # richiede un metodo S3 registrato. GOSH usa ristime rma pubbliche anche per SJ2.
    if(key$method!='SJ2')return(switch(kind,
        influence=stats::influence(fit,...),gosh=metafor::gosh(fit,...),
        regtest=metafor::regtest(fit,...),trimfill=metafor::trimfill(fit,...),
        baujat=metafor::baujat(fit,...)))
    if(kind=='gosh')return(mzSynthesisGoshSJ2(fit,...))
    # L’aggancio locale alle ristime è limitato al motore verificato con i test
    # di regressione: un aggiornamento non deve cambiare silenziosamente SJ2.
    if(!as.character(utils::packageVersion('metafor')) %in% mzSynthesisVerifiedMetafor)stop(
        .('SJ2 diagnostic adapters require revalidation for this metafor version; choose a native estimator.'),call.=FALSE)
    method <- switch(kind,influence=utils::getS3method('influence','rma.uni',envir=asNamespace('metafor')),
        regtest=metafor::regtest,trimfill=utils::getS3method('trimfill','rma.uni',envir=asNamespace('metafor')),
        baujat=utils::getS3method('baujat','rma',envir=asNamespace('metafor')))
    if(key$method=='SJ2') {
        mzAdapt <- function(fun) {
            env <- new.env(parent=environment(fun))
            env$rma.uni <- function(...) {
                args <- list(...);args$method <- 'SJ2';mzSynthesisRma(args)
            }
            environment(fun) <- env
            fun
        }
        method <- mzAdapt(method)
    }
    method(fit,...)
}

# Conserva campionamento e risultati nativi dei sottoinsiemi; ogni stima SJ2 usa
# l’interfaccia rma pubblica con inizializzazione HE propria, senza funzioni private del profilo.
mzSynthesisGoshSJ2 <- function(fit,...) {
    baseArgs <- list(yi=fit$yi,vi=fit$vi,mods=fit$X,intercept=FALSE,
        method='FE',test='z',level=fit$level,slab=fit$slab)
    if(length(fit$ni))baseArgs$ni <- fit$ni
    scaffold <- mzSynthesisRma(baseArgs)
    value <- metafor::gosh(scaffold,...)
    for(i in seq_len(nrow(value$incl))) {
        args <- baseArgs
        args$method <- 'SJ2';args$test <- fit$test
        args$subset <- value$incl[i,]
        refit <- tryCatch(suppressWarnings(mzSynthesisRma(args)),error=function(e)NULL)
        value$fit[i] <- !is.null(refit)
        if(is.null(refit))value$res[i,] <- NA_real_ else {
            value$res[i,c('k','QE','I2','H2','tau2','tau')] <-
                c(refit$k,refit$QE,refit$I2,refit$H2,refit$tau2,sqrt(refit$tau2))
            value$res[i,seq.int(7L,ncol(value$res))] <- as.numeric(refit$b)
        }
    }
    value$method <- fit$method
    value$measure <- fit$measure
    value
}
