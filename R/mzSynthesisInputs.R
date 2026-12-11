# Contratti, selezione e validazione degli input; nessuna scrittura nei Results.
mzSynthesisIdentity <- function(text, n=1)text

mzSynthesisContract <- function(options) {
    switch(options$modelType,
        correlations=c(ri='ri',ni='corN'),
        reliability=c(ai='alpha',mi='items',ni='alphaN'),
        dichotomous=c(ai='ai',bi='bi',ci='ci',di='di'),
        means=c(m1i='m1i',sd1i='sd1i',n1i='n1i',m2i='m2i',sd2i='sd2i',n2i='n2i'),
        proportions=c(xi='xi',ni='propN'), generic=if(options$meaType=='cimt')
            c(yi='yi',ciLower='ciLower',ciUpper='ciUpper') else c(yi='yi',vi='vi'))
}

mzSynthesisNeedsHelp <- function(options) {
    required <- c('study',unname(mzSynthesisContract(options)))
    any(vapply(required,function(name) {
        value <- options[[name]]
        length(value)!=1L || anyNA(value) || !nzchar(value)
    },logical(1)))
}

mzSynthesisRequest <- function(options, data) {
    . <- options$translate
    o <- options
    family <- o$modelType
    contract <- mzSynthesisContract(o)
    required <- c('study',unname(contract))
    mzSelected <- function(name) {
        value <- o[[name]]
        if(length(value)==0L || anyNA(value))character() else as.character(value[nzchar(value)])
    }
    missing <- required[vapply(required,function(n)length(mzSelected(n))!=1L,logical(1))]
    if(length(missing)>0L)
        return(list(ready=FALSE,reason='missing', message=.('Assign Study and all variables required by the selected model.')))
    moderators <- unique(mzSelected('moderator'))
    subgroup <- mzSelected('subgroup'); year <- mzSelected('year')
    columns <- unique(c(unlist(lapply(required,mzSelected)),year,subgroup,moderators))
    if(!all(columns %in% names(data)))
        return(list(ready=FALSE, message=.('Waiting for the selected dataset columns.')))
    if(nrow(data)==0L)
        return(list(ready=FALSE, message=.('The selected dataset contains no rows.')))
    # Come Metafora: il tipo di misura jamovi arriva a R come numerico o factor.
    # I codici numerici nominali/ordinali restano fattori, senza coercizione a covariata.
    factors <- moderators[vapply(moderators,function(n)is.factor(data[[n]]),logical(1))]
    covariates <- moderators[vapply(moderators,function(n)is.numeric(data[[n]]) && !is.factor(data[[n]]),logical(1))]
    if(length(setdiff(moderators,c(covariates,factors))))stop(
        .('Use continuous numeric or nominal/ordinal variables for moderators.'),call.=FALSE)
    measure <- switch(family,correlations=o$measureCor,reliability=o$measureAlpha,
        dichotomous=o$measureDich,means=o$measureMeans,proportions=o$measureProp,generic='GEN')
    key <- list(family=family,measure=measure,columns=columns,
        contract=lapply(unname(contract),mzSelected),study=mzSelected('study'),year=year,
        subgroup=subgroup,moderators=moderators,covariates=covariates,factors=factors,
        method=o$method,test=o$test,level=o$level,
        data=data[,columns,drop=FALSE])
    if(family=='generic' && o$meaType!='vimt')key$uncertainty <- list(type=o$meaType,
        level=if(o$meaType=='cimt')o$inputCiLevel else NULL)
    list(ready=TRUE, key=mzSynthesisKeyHash(key), contract=contract)
}

# Only the root retains the original inputs. A SHA-256 content hash includes
# their values and attributes, preventing stale results after data edits.
mzSynthesisKeyHash <- function(key) {
    if(!is.null(key$data) && is.null(key$inputHash))
        key$inputHash <- digest::digest(key$data,algo='sha256',serialize=TRUE)
    key
}

mzSynthesisCacheKey <- function(key) {
    key <- mzSynthesisKeyHash(key)
    key$data <- NULL
    key
}

# Presentation locale is separate from the numerical model key.
mzSynthesisLocaleKey <- function()list(language=Sys.getenv('LANGUAGE',unset=''),
    ctype=Sys.getlocale('LC_CTYPE'))

mzSynthesisCompactResultKeys <- function(results) {
    state <- results$state
    if(!is.null(state$key)) {
        state$key <- mzSynthesisKeyHash(state$key)
        results$setState(state)
    }
    for(item in results$items) {
        saved <- item$state
        if(!is.list(saved))next
        changed <- FALSE
        for(name in c('key','baseKey'))if(is.list(saved[[name]]) && !is.null(saved[[name]]$data)) {
            saved[[name]] <- mzSynthesisCacheKey(saved[[name]])
            changed <- TRUE
        }
        if(changed)item$setState(saved)
    }
    invisible(NULL)
}

mzSynthesisPrepare <- function(request, mzTranslate=mzSynthesisIdentity) {
    . <- mzTranslate
    key <- request$key
    contract <- request$contract
    data <- key$data
    mzNumericColumn <- function(name) {
        # Numeric factors must carry jamovi's numeric values, never level indices.
        source <- data[[name]]
        if(is.factor(source)) {
            values <- attr(source,'values',exact=TRUE)
            if(!is.numeric(values) || length(values)!=nlevels(source))
                stop(paste(.('Use a numeric variable for:'),name),call.=FALSE)
        }
        x <- jmvcore::toNumeric(source)
        if(!is.numeric(x) || is.factor(x))
            stop(paste(.('Use a numeric variable for:'),name),call.=FALSE)
        if(any(is.infinite(x)))stop(paste(.('Infinite values in:'),name),call.=FALSE)
        as.numeric(x)
    }
    inputs <- lapply(key$contract,mzNumericColumn)
    names(inputs) <- names(contract)
    labels <- as.character(data[[key$study]])
    usable <- stats::complete.cases(as.data.frame(inputs)) & !is.na(labels) & nzchar(trimws(labels))
    mods <- data.frame(row.names=seq_len(nrow(data)))
    moderators <- key$moderators
    for(i in seq_along(moderators)) {
        column <- moderators[i]
        value <- if(column %in% key$covariates)mzNumericColumn(column) else {
            if(!is.factor(data[[column]]))
                stop(paste(.('Set the measurement type to nominal or ordinal for factor:'),column),call.=FALSE)
            factor(data[[column]],ordered=FALSE)
        }
        mods[[paste0('mod',i)]] <- value
    }
    if(length(moderators))usable <- usable & stats::complete.cases(mods)
    if(sum(usable)<2L)stop(.('At least two complete studies are required.'),call.=FALSE)
    inputs <- lapply(inputs,function(x)x[usable])
    mzIntegerN <- function(x,minimum=1)all(is.finite(x)&x>=minimum&x==floor(x))
    mzFail <- function(message)stop(message,call.=FALSE)
    if(key$family=='correlations') {
        if(any(abs(inputs$ri)>=1) || !mzIntegerN(inputs$ni,4))
            mzFail(.('Correlations must be between -1 and 1; sample sizes must be integers of at least 4.'))
    } else if(key$family=='reliability') {
        if(any(inputs$ai>=1) || !mzIntegerN(inputs$mi,2) || !mzIntegerN(inputs$ni,3))
            mzFail(.('Alpha must be below 1; item counts must be integers of at least 2 and sample sizes at least 3.'))
    } else if(key$family=='dichotomous') {
        if(!all(vapply(inputs,mzIntegerN,logical(1),minimum=0)) ||
            any(inputs$ai+inputs$bi<=0 | inputs$ci+inputs$di<=0))
            mzFail(.('Counts must be non-negative integers with positive totals in both groups.'))
    } else if(key$family=='means') {
        if(!mzIntegerN(inputs$n1i,2) || !mzIntegerN(inputs$n2i,2) || any(inputs$sd1i<0|inputs$sd2i<0))
            mzFail(.('Sample sizes must be integers of at least 2 and SDs must be non-negative.'))
        if(key$measure=='ROM' && any(inputs$m1i<=0|inputs$m2i<=0))
            mzFail(.('The ratio of means requires positive means in both groups.'))
    } else if(key$family=='proportions') {
        if(!mzIntegerN(inputs$xi,0) || !mzIntegerN(inputs$ni,1) || any(inputs$xi>inputs$ni))
            mzFail(.('Events and sample sizes must be integers, with 0 ≤ events ≤ sample size.'))
    } else {
        inputType <- if(is.null(key$uncertainty))'vimt' else key$uncertainty$type
        if(inputType=='cimt') {
            if(any(inputs$ciLower>=inputs$ciUpper | inputs$yi<inputs$ciLower | inputs$yi>inputs$ciUpper))
                mzFail(.('Each effect must lie within its input confidence interval, with lower limit smaller than upper limit.'))
            z <- stats::qnorm((1+key$uncertainty$level/100)/2)
            inputs$vi <- ((inputs$ciUpper-inputs$ciLower)/(2*z))^2
            inputs[c('ciLower','ciUpper')] <- NULL
        } else if(inputType=='seimt') {
            if(any(inputs$vi<=0))mzFail(.('Standard errors must be positive.'))
            inputs$vi <- inputs$vi^2
        }
        if(any(inputs$vi<=0))mzFail(.('Sampling variances must be positive.'))
    }
    if(key$family=='generic')effects <- as.data.frame(inputs) else {
        args <- c(list(measure=key$measure),inputs)
        if(key$family=='dichotomous' && key$measure %in% c('RR','OR'))
            args <- c(args,list(add=0.5,to='only0',drop00=TRUE))
        if(key$family=='dichotomous' && key$measure=='PETO')
            args <- c(args,list(add=0,to='none',drop00=TRUE))
        effects <- do.call(metafor::escalc,args)
    }
    good <- is.finite(effects$yi)&is.finite(effects$vi)&effects$vi>0
    rows <- which(usable)[good]
    yi <- as.numeric(effects$yi[good]); vi <- as.numeric(effects$vi[good])
    if(length(yi)<2L)mzFail(.('At least two estimable studies with positive sampling variances are required.'))
    mods <- droplevels(mods[rows,,drop=FALSE])
    for(n in names(mods))if(is.factor(mods[[n]])) {
        if(nlevels(mods[[n]])<2L)mzFail(.('Each moderator factor must have at least two observed levels.'))
        stats::contrasts(mods[[n]]) <- stats::contr.treatment(nlevels(mods[[n]]))
    }
    years <- rep(NA_character_,length(rows))
    if(length(key$year)) {
        yearValues <- data[[key$year]]
        if(is.numeric(yearValues) && !is.factor(yearValues) &&
            any(!is.na(yearValues) & (!is.finite(yearValues) | yearValues!=floor(yearValues))))
            mzFail(.('Year must contain integers or text labels.'))
        years <- as.character(yearValues[rows])
    }
    list(yi=yi, vi=vi, labels=labels[rows], year=years, rows=rows,
         excluded=nrow(data)-length(rows), moderators=moderators, mods=mods,
         inputs=lapply(inputs,function(x)x[good]),
         ni=if(key$family %in% c('correlations','reliability','proportions'))inputs$ni[good] else
            if(key$family=='means')(inputs$n1i+inputs$n2i)[good] else
            if(key$family=='dichotomous')Reduce(`+`,inputs)[good] else NULL,
         grouping=if(length(key$subgroup))data[[key$subgroup]][rows] else NULL,
         scale=mzSynthesisScale(key$measure, mzTranslate))
}

mzSynthesisScale <- function(measure, mzTranslate=mzSynthesisIdentity) {
    . <- mzTranslate
    switch(measure,ZCOR=.('Fisher z'),COR=.('Correlation'),UCOR=.('Unbiased correlation'),
        AHW=.('Hakstian–Whalen alpha'),ARAW=.('Cronbach alpha'),ABT=.('Bonett transformed alpha'),
        RR=.('Log risk ratio'),OR=.('Log odds ratio'),PETO=.('Log odds ratio (Peto)'),
        RD=.('Risk difference'),AS=.('Arcsine difference'),MD=.('Mean difference'),
        SMD=.('Hedges g'),SMDH=.('Heteroscedastic standardized mean difference'),
        SMD1=.('Standardized mean difference (Group 2 SD)'),
        SMD1H=.('Heteroscedastic standardized mean difference (Group 2 SD)'),ROM=.('Log ratio of means'),
        PLO=.('Logit proportion'),PR=.('Proportion'),PLN=.('Log proportion'),
        PAS=.('Arcsine proportion'),PFT=.('Freeman–Tukey double arcsine proportion'),
        PRZ=.('Probit proportion'),GEN=.('Supplied effect scale'))
}
