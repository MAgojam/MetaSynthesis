# Intestazioni native su due livelli: nessun HTML o CSS globale nei Results.
mzSynthesisPrecisionColumnTitle <- function(column,text) {
    words <- strsplit(text,' ',fixed=TRUE)[[1]]
    if(nchar(text)>16L && length(words)>1L) {
        cuts <- seq_len(length(words)-1L)
        widths <- vapply(cuts,function(i)max(nchar(paste(words[seq_len(i)],collapse=' ')),
            nchar(paste(words[-seq_len(i)],collapse=' '))),0L)
        split <- cuts[which.min(widths)]
        column$setSuperTitle(paste(words[seq_len(split)],collapse=' '))
        column$setTitle(paste(words[-seq_len(split)],collapse=' '))
    } else {column$setSuperTitle('');column$setTitle(text)}
}

# Metodi di precisione: dati e inferenza separati dal fit principale e dai backend.
mzSynthesisBiasData <- function(context,options,data,requireN=FALSE) {
    . <- options$translate
    if(length(context$moderators))stop(.('Precision-effect methods require a model without moderators.'),call.=FALSE)
    if(length(context$yi)<4L)stop(.('Precision-effect methods require at least four included estimates.'),call.=FALSE)
    if(!options$biasSE %in% c('cr0','cr1','cr2') || !options$biasDependence %in% c('independent','cluster'))
        stop(.('Choose a supported robust SE estimator and dependence setting.'),call.=FALSE)
    out <- data.frame(bs=context$yi,sebs=sqrt(context$vi))
    if(length(unique(out$sebs))<2L)stop(.('Precision-effect methods require variation in reported standard errors.'),call.=FALSE)
    id <- options$biasStudyId
    cluster <- identical(options$biasDependence,'cluster')
    if(cluster && !length(id))stop(.('Assign Bias study ID in Optional variables before selecting clustering.'),call.=FALSE)
    ids <- NULL
    if(length(id)) {
        if(is.null(data) || !id %in% names(data))stop(.('The selected Bias study ID column is unavailable.'),call.=FALSE)
        ids <- as.character(data[[id]][context$rows])
        if(anyNA(ids) || any(!nzchar(trimws(ids))))stop(.('Bias study IDs must be present for every included estimate.'),call.=FALSE)
        if(!cluster && anyDuplicated(ids))stop(.('Repeated Bias study IDs require Cluster by study inference.'),call.=FALSE)
    }
    if(cluster && length(unique(ids))<3L)stop(.('Clustered precision-effect methods require at least three independent studies.'),call.=FALSE)
    if(requireN) {
        n <- options$maiveN
        if(!length(n))stop(.('Assign MAIVE total N in Optional variables. Sample sizes are never inferred from standard errors.'),call.=FALSE)
        if(is.null(data) || !n %in% names(data))stop(.('The selected MAIVE total N column is unavailable.'),call.=FALSE)
        Ns <- data[[n]][context$rows]
        if(!is.numeric(Ns) || any(!is.finite(Ns)) || any(Ns<2 | Ns!=floor(Ns)))
            stop(.('MAIVE total N must contain finite integers of at least two for every included estimate.'),call.=FALSE)
        if(length(unique(Ns))<2L)stop(.('MAIVE requires variation in total sample size; instrumentation will not be silently disabled.'),call.=FALSE)
        out$Ns <- as.numeric(Ns)
        if(cluster && nrow(out)<length(unique(ids))+3L)
            stop(.('MAIVE requires at least three more estimates than study IDs when clustering is selected.'),call.=FALSE)
    }
    if(cluster)out$study_id <- ids
    attr(out,'cluster') <- if(cluster)ids else seq_len(nrow(out))
    out
}

# Le regressioni WLS e la varianza robusta usano soltanto API pubbliche native.
mzSynthesisPrecisionFit <- function(context,options,data) {
    . <- options$translate
    d <- mzSynthesisBiasData(context,options,data)
    cluster <- attr(d,'cluster');type <- toupper(options$biasSE)
    critical <- stats::qnorm((1+options$level/100)/2)
    fit <- function(power) {
        X <- cbind(1,d$sebs^power)/d$sebs;y <- d$bs/d$sebs
        model <- stats::lm(y~0+X)
        V <- clubSandwich::vcovCR(model,cluster=cluster,type=type)
        b <- as.numeric(stats::coef(model));se <- unname(sqrt(diag(V)))
        if(any(!is.finite(c(b,se))) || any(se<=0))stop(.('The precision-effect regression is not estimable for these data.'),call.=FALSE)
        list(estimate=b[1],se=unname(se[1]),slope=b[2],lower=b[1]-critical*se[1],
            upper=b[1]+critical*se[1],p=2*stats::pnorm(-abs(b[1]/se[1])))
    }
    pet <- fit(1);peese <- fit(2)
    chosen <- if(abs(pet$estimate/pet$se)>stats::qt(.975,nrow(d)-2L))'PEESE' else 'PET'
    values <- list(PET=pet,PEESE=peese,`PET-PEESE`=if(chosen=='PET')pet else peese)
    list(values=values,selected=chosen,k=nrow(d),studies=length(unique(cluster)),type=type)
}

mzSynthesisMaiveFit <- function(context,options,data) {
    . <- options$translate
    d <- mzSynthesisBiasData(context,options,data,requireN=TRUE)
    method <- match(options$maiveMethod,c('pet','peese','petpeese'))
    weight <- match(options$maiveWeight,c('equal','variance','adjusted'))-1L
    if(is.na(method) || is.na(weight) || !options$maiveFirstStage %in% c('log','levels') || !options$biasSE %in% c('cr0','cr1','cr2'))
        stop(.('Choose a supported MAIVE method, weighting scheme and robust SE estimator.'),call.=FALSE)
    if(isTRUE(options$maiveAR) && weight==1L)
        stop(.('Anderson-Rubin intervals are unavailable with reported inverse-variance weights.'),call.=FALSE)
    native <- MAIVE::maive(d,method=method,weight=weight,instrument=1L,
        studylevel=if(identical(options$biasDependence,'cluster'))2L else 0L,
        SE=match(options$biasSE,c('cr0','cr1','cr2'))-1L,AR=as.integer(isTRUE(options$maiveAR)),
        first_stage=if(identical(options$maiveFirstStage,'log'))1L else 0L,seed=NULL)
    number <- function(x)if(is.numeric(x) && length(x)==1L && is.finite(x))as.numeric(x) else NA_real_
    estimate <- number(native$beta);se <- number(native$SE)
    if(!is.finite(estimate) || !is.finite(se) || se<=0 || length(native$SE_instrumented)!=nrow(d) ||
       any(!is.finite(native$SE_instrumented) | native$SE_instrumented<=0))
        stop(.('MAIVE did not return finite estimates and positive instrumented standard errors.'),call.=FALSE)
    ar <- native$AR_CI
    if(!is.numeric(ar) || length(ar)!=2L || anyNA(ar))ar <- c(NA_real_,NA_real_)
    # Si conservano solo numeri e vettori: nessun modello o ambiente del pacchetto in cache.
    critical <- stats::qnorm((1+options$level/100)/2)
    list(estimate=estimate,se=se,p=2*stats::pnorm(-abs(estimate/se)),lower=estimate-critical*se,upper=estimate+critical*se,
        standard=number(native$beta_standard),standardSE=number(native$SE_standard),
        F=number(native[['F-test']]),hausman=number(native$Hausman),biasP=number(native[['pub bias p-value']]),
        arLower=ar[1],arUpper=ar[2],instrumented=as.numeric(native$SE_instrumented),
        slope=number(native$slope_coef),selected=if(method==3L)native$petpeese_selected else c('PET','PEESE')[method],
        Ns=d$Ns,cluster=if('study_id' %in% names(d))as.character(d$study_id) else NULL,
        k=nrow(d),studies=length(unique(attr(d,'cluster'))),version=as.character(utils::packageVersion('MAIVE')))
}

# Ogni risultato aggiuntivo ha errori e cache propri; nessuna modifica al modello principale.
mzSynthesisPrecisionBiasPresent <- function(results,options,state,data=NULL) {
    . <- options$translate;o <- options;ctx <- state$context
    names <- c('precisionBiasPlot','precisionBiasTable','maiveFunnel','maiveDiagnostics','maiveStudies')
    for(name in names)results$get(name)$setVisible(FALSE)
    classicOn <- isTRUE(o$precisionTableShow)||isTRUE(o$precisionPlotShow)
    maiveOn <- isTRUE(o$maiveTableShow)||isTRUE(o$maivePlotShow)||isTRUE(o$maiveStudyDetailsShow)
    if(!classicOn && !maiveOn)return(character())
    cache <- results$precisionBiasState$state;base <- mzSynthesisCacheKey(state$key)
    if(is.null(cache) || !identical(cache$key,base))cache <- list(key=base,entries=list())
    notes <- character()
    calculate <- function(name,fields,compute) {
        columns <- unique(c(o$biasStudyId,if(name=='maive')o$maiveN))
        present <- intersect(columns,names(data))
        extra <- if(length(present))data[ctx$rows,present,drop=FALSE] else NULL
        signature <- list(options=stats::setNames(lapply(fields,function(n)o[[n]]),fields),
            extra=digest::digest(extra,algo='sha256'),locale=mzSynthesisLocaleKey(),version=2L,
            package=if(name=='maive')as.character(utils::packageVersion('MAIVE')) else as.character(utils::packageVersion('clubSandwich')))
        entry <- cache$entries[[name]]
        if(is.null(entry)||!identical(entry$signature,signature)) {
            warnings <- character()
            value <- tryCatch(withCallingHandlers(compute(),warning=function(w) {
                warnings <<- c(warnings,conditionMessage(w));invokeRestart('muffleWarning')
            }),error=function(e) {if(identical(e$code,'restart'))stop(e);list(mzError=conditionMessage(e))})
            entry <- list(signature=signature,value=value,warnings=unique(warnings));cache$entries[[name]] <<- entry
        }
        notes <<- c(notes,entry$warnings)
        if(!is.null(entry$value$mzError)){notes <<- c(notes,entry$value$mzError);return(NULL)}
        entry$value
    }
    common <- c('biasSE','biasDependence','biasStudyId','level')
    classical <- if(classicOn)calculate('classical',common,function()mzSynthesisPrecisionFit(ctx,o,data)) else NULL
    maive <- if(maiveOn)calculate('maive',c(common,'maiveMethod','maiveWeight','maiveFirstStage','maiveAR','maiveN'),
        function()mzSynthesisMaiveFit(ctx,o,data)) else NULL
    display <- mzSynthesisDisplay(state$key$measure,isTRUE(o$backTransform),.)
    scaleNote <- if(display$active).('Effects and interval limits follow the selected display scale; SEs, tests and precision diagnostics remain on the analysis scale.') else
        .('Effects, SEs and intervals remain on the analysis scale.')
    rows <- list(list(method=.('Selected main model'),selected=paste(ctx$fit$method,ctx$fit$test),
        estimate=display$transform(as.numeric(ctx$fit$b[1])),se=ctx$fit$se[1],
        lower=display$transform(ctx$fit$ci.lb[1]),upper=display$transform(ctx$fit$ci.ub[1]),p=ctx$fit$pval[1]))
    addRow <- function(label,value,selected='')list(method=label,selected=selected,
        estimate=display$transform(value$estimate),se=value$se,lower=display$transform(value$lower),
        upper=display$transform(value$upper),p=if(length(value$p))value$p else NA_real_)
    if(!is.null(classical))for(name in names(classical$values))rows[[length(rows)+1L]] <-
        addRow(name,classical$values[[name]],if(name=='PET-PEESE')classical$selected else '')
    if(!is.null(maive)) {
        critical <- stats::qnorm((1+o$level/100)/2)
        comparator <- list(estimate=maive$standard,se=maive$standardSE,p=2*stats::pnorm(-abs(maive$standard/maive$standardSE)),
            lower=maive$standard-critical*maive$standardSE,upper=maive$standard+critical*maive$standardSE)
        rows[[length(rows)+1L]] <- addRow(.('Conventional (MAIVE)'),comparator)
        rows[[length(rows)+1L]] <- addRow(paste('MAIVE',switch(o$maiveMethod,pet='PET',peese='PEESE',petpeese='PET–PEESE')),maive,maive$selected)
        diagnostic <- list(list(estimates=maive$k,studies=maive$studies,F=maive$F,hausman=maive$hausman,
            biasP=maive$biasP,arLower=maive$arLower,arUpper=maive$arUpper))
        diagnosticNote <- c(.('First-stage F is an instrument-strength diagnostic; 10 is a screening guide, not a validity guarantee. The Hausman statistic compares auxiliary IV and conventional fits; it is not generally reconstructed from the displayed estimates. The bias p-value is the instrumented FAT slope test.'),
            .('Anderson-Rubin limits remain at 95% on the analysis scale, independently of the selected confidence level: MAIVE 0.3.0 provides no confidence-level argument for these limits. The joint interval returned by MAIVE is not cluster-robust; with study clustering, treat it as indicative. Missing limits mean no interval was requested or returned, not evidence of no bias.'),
            jmvcore::format(.('MAIVE {version}; method {method}; weights {weights}; first stage {stage}; robust SE {se}; dependence {dependence}.'),
                version=maive$version,method=o$maiveMethod,weights=o$maiveWeight,stage=o$maiveFirstStage,se=o$biasSE,dependence=o$biasDependence))
        if(isTRUE(o$maiveTableShow))mzSynthesisTable(results,'maiveDiagnostics',diagnostic,diagnosticNote)
        if(!is.finite(maive$F) || maive$F<10)notes <- c(notes,.('MAIVE has a weak or unidentified first stage. Point estimates and Wald intervals may be unreliable; inspect Anderson-Rubin limits and the instrument assumptions.'))
        if(identical(o$biasDependence,'cluster') && isTRUE(o$maiveAR))notes <- c(notes,
            .('The joint MAIVE Anderson-Rubin interval is not cluster-robust; it is indicative when study clustering is used.'))
        if(isTRUE(o$maiveStudyDetailsShow)) {
            detail <- lapply(seq_len(maive$k),function(i)list(study=ctx$labels[i],cluster=if(length(maive$cluster))maive$cluster[i] else '',
                N=maive$Ns[i],effect=display$transform(ctx$yi[i]),reportedSE=sqrt(ctx$vi[i]),
                instrumentedSE=maive$instrumented[i],relativeSE=sqrt(ctx$vi[i])/maive$instrumented[i]))
            mzSynthesisPrecisionColumnTitle(results$maiveStudies$columns$effect,display$scale)
            mzSynthesisTable(results,'maiveStudies',detail,c(scaleNote,
                .('N is the total number of observations behind each estimate, not effective N, cluster count or degrees of freedom. Relative SE is reported SE divided by instrumented SE. Rows use the same included estimates as the main model.')))
        }
    }
    valid <- !is.null(classical)||!is.null(maive)
    comparisonNote <- c(scaleNote,.('Additional precision-effect estimates are marginal analyses without moderators. They do not replace the selected main model or establish causality or the absence of publication bias.'),
        .('PET and PEESE use inverse-variance WLS with the selected CR0/CR1/CR2 covariance. PET-PEESE uses the robust PET intercept statistic and a two-sided 5% t threshold with k-2 df to select PEESE. All Wald intervals use the selected confidence level; additional intervals use normal critical values, while the main-model row retains its selected inference. Anderson-Rubin limits are reported separately at 95%.'),
        jmvcore::format(.('Robust covariance: {se}; dependence: {dependence}.'),se=o$biasSE,dependence=o$biasDependence))
    if(valid && (isTRUE(o$precisionTableShow)||isTRUE(o$maiveTableShow))) {
        mzSynthesisPrecisionColumnTitle(results$precisionBiasTable$columns$estimate,display$scale)
        for(column in c('lower','upper'))results$precisionBiasTable$columns[[column]]$setSuperTitle(
            jmvcore::format(.('{level}% CI'),level=o$level))
        mzSynthesisTable(results,'precisionBiasTable',rows,comparisonNote)
    }
    graph <- function(name,compute) {
        notes <<- c(notes,mzSynthesisOptionalPresentation(results$get(name),name,function() {
            payload <- compute()
            mzSynthesisSvgPresent(results$get(name),list(key=base,payload=payload,version=1L),payload,mzSynthesisStaticScript(),'mz-ms-static')
        },.))
    }
    if(valid && isTRUE(o$precisionPlotShow))graph('precisionBiasPlot',function()
        mzSynthesisPrecisionBiasPayload(rows,display,state$key,o))
    if(!is.null(maive) && isTRUE(o$maivePlotShow))graph('maiveFunnel',function()
        mzSynthesisMaivePayload(maive,ctx,state$key,o))
    results$precisionBiasState$setState(cache)
    unique(notes)
}
