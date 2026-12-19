# Contratti, selezione e validazione degli input; nessuna scrittura nei Results.
mzSynthesisIdentity <- function(text, n=1)text

mzSynthesisContract <- function(options) {
    switch(options$modelType,
        correlations=c(ri='ri',ni='corN'),
        reliability=c(ai='alpha',mi='items',ni='alphaN'),
        dichotomous=c(ai='ai',bi='bi',ci='ci',di='di'),
        means=mzSynthesisMeanContract(options,'means'),
        singleMean=mzSynthesisMeanContract(options,'singleMean'),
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
    genericN <- if(family=='generic')mzSelected('genericN') else character()
    columns <- unique(c(columns,genericN))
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
        dichotomous=o$measureDich,means=o$measureMeans,singleMean=o$measureSingleMean,proportions=o$measureProp,
        generic=mzSynthesisOption(o,'genericMeasure','GEN'))
    pooling <- mzSynthesisPooling(o)
    if(family=='singleMean' && (!measure %in% c('MN','MNLN') || pooling!='inverse'))
        stop(.('Choose Mean or Log mean with inverse-variance pooling for a one-group mean analysis.'),call.=FALSE)
    if((pooling=='mh' && (family!='dichotomous' || !measure %in% c('OR','RR','RD'))) ||
       (pooling=='peto' && (family!='dichotomous' || measure!='PETO')) ||
       (pooling=='glmm' && !((family=='proportions' && measure=='PLO') || (family=='dichotomous' && measure=='OR'))))
        stop(.('Choose an effect measure supported by the selected pooling method.'),call.=FALSE)
    if(!pooling %in% c('inverse','mh','peto','glmm'))stop(.('Unknown pooling method.'),call.=FALSE)
    # Un nuovo motore invalida fit e derivati salvati, conservando opzioni e istanze.
    key <- list(engineVersion=2L,metaforVersion=as.character(utils::packageVersion('metafor')),
        family=family,measure=measure,columns=columns,
        contract=lapply(unname(contract),mzSelected),study=mzSelected('study'),year=year,
        subgroup=subgroup,moderators=moderators,covariates=covariates,factors=factors,
        method=o$method,test=o$test,level=o$level,
        data=data[,columns,drop=FALSE],pooling=pooling,genericN=genericN)
    if(pooling!='inverse') {
        key$method <- if(pooling=='glmm')'ML' else 'FE'
        key$test <- 'z'
    }
    interactions <- mzSynthesisOption(o,'moderatorInteractions',list())
    interactions <- Filter(function(term)length(term)>1L,interactions)
    quadratics <- mzSynthesisOption(o,'quadraticModerators',character())
    if(length(interactions) || length(quadratics)) {
        if(pooling!='inverse')stop(.('Extended moderator terms require inverse-variance pooling.'),call.=FALSE)
        if(any(!unlist(interactions,use.names=FALSE) %in% moderators) ||
           any(vapply(interactions,function(term)anyDuplicated(term)>0L,logical(1))))
            stop(.('Every interaction must contain distinct moderators assigned to this model.'),call.=FALSE)
        if(any(!quadratics %in% covariates))
            stop(.('Quadratic terms require Continuous covariates assigned as moderators.'),call.=FALSE)
        if(length(interactions)) {
            # Conserva la gerarchia: un termine triplo include anche tutte le interazioni doppie.
            expanded <- list()
            for(term in interactions)for(order in seq.int(2L,length(term)))
                expanded <- c(expanded,utils::combn(term,order,simplify=FALSE))
            canonical <- vapply(expanded,function(term)paste(sort(match(term,moderators)),collapse=':'),'')
            key$interactions <- lapply(expanded[!duplicated(canonical)],function(term)moderators[sort(match(term,moderators))])
        }
        if(length(quadratics))key$quadratics <- quadratics
    }
    if(pooling=='glmm' && family=='dichotomous') {
        key$glmmModel <- mzSynthesisOption(o,'glmmModel','UM.FS')
        key$glmmPoints <- if(identical(key$glmmModel,'UM.RS'))1L else mzSynthesisOption(o,'glmmPoints',7L)
        if(!key$glmmModel %in% c('UM.FS','UM.RS','CM.AL','CM.EL') ||
           length(key$glmmPoints)!=1L || is.na(key$glmmPoints) || key$glmmPoints<1L ||
           key$glmmPoints>30L || key$glmmPoints!=floor(key$glmmPoints))
            stop(.('Choose a supported GLMM model and 1 to 30 quadrature points.'),call.=FALSE)
    }
    if(family %in% c('means','singleMean')) {
        sources <- vapply(seq_len(if(family=='singleMean')1L else 2L),function(i)
            mzSynthesisOption(o,paste0('meanSource',i),'reported'),'')
        if(any(sources!='reported')) {
            key$meanSources <- sources
            key$summarySkewTest <- isTRUE(mzSynthesisOption(o,'summarySkewTest',TRUE))
        }
    }
    key$effectCorrection <- mzSynthesisEffectCorrection(o,family,measure,pooling)
    if(pooling=='mh')key$mhCorrection <- isTRUE(o$mhCorrection)
    if(family=='generic' && o$meaType!='vimt')key$uncertainty <- list(type=o$meaType,
        level=if(o$meaType=='cimt')o$inputCiLevel else NULL)
    list(ready=TRUE, key=mzSynthesisKeyHash(key), contract=contract)
}

# Solo la chiave principale conserva gli input originali. L’impronta SHA-256 include
# valori e attributi, evitando risultati obsoleti dopo modifiche ai dati.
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

# La lingua di presentazione è separata dalla chiave numerica del modello.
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
        # I fattori numerici devono conservare i valori di jamovi, non gli indici dei livelli.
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
    conversions <- mzSynthesisConvertSummaries(inputs,key,labels[usable],which(usable),.)
    inputs <- conversions$inputs
    if(length(conversions$rows)) {
        finite <- stats::complete.cases(as.data.frame(inputs))
        if(sum(finite)<2L)stop(.('At least two studies must remain after summary conversion.'),call.=FALSE)
        original <- which(usable);usable[original[!finite]] <- FALSE
        inputs <- lapply(inputs,function(x)x[finite])
    }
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
    } else if(key$family=='singleMean') {
        if(!mzIntegerN(inputs$ni,2) || any(inputs$sdi<0))
            mzFail(.('Sample sizes must be integers of at least 2 and SDs must be non-negative.'))
        if(key$measure=='MNLN' && any(inputs$mi<=0))
            mzFail(.('The log mean requires positive study means.'))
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
        if(length(key$effectCorrection))args <- c(args,key$effectCorrection)
        effects <- do.call(metafor::escalc,args)
    }
    good <- is.finite(effects$yi)&is.finite(effects$vi)&effects$vi>0
    if(identical(key$pooling,'mh')) {
        # MH aggrega i conteggi grezzi anche se il singolo effetto logaritmico non corretto
        # non è stimabile: non escludere silenziosamente lo studio dalla stima aggregata.
        good <- rep(TRUE,nrow(effects))
        if(isTRUE(key$effectCorrection$drop00))good <- !((inputs$ai==0 & inputs$ci==0) |
            (inputs$bi==0 & inputs$di==0))
        invalid <- !is.finite(effects$yi) | !is.finite(effects$vi) | effects$vi<=0
        effects$yi[invalid] <- NA_real_;effects$vi[invalid] <- NA_real_
    }
    rows <- which(usable)[good]
    yi <- as.numeric(effects$yi[good]); vi <- as.numeric(effects$vi[good])
    if(length(yi)<2L)mzFail(.('At least two estimable studies with positive sampling variances are required.'))
    genericN <- if(length(key$genericN))mzNumericColumn(key$genericN)[rows] else NULL
    if(length(genericN) && !mzIntegerN(genericN,2))
        mzFail(.('Optional sample sizes must be non-missing integers of at least two for all included studies.'))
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
    value <- list(yi=yi, vi=vi, labels=labels[rows], year=years, rows=rows,
         excluded=nrow(data)-length(rows), moderators=moderators, mods=mods,
         inputs=lapply(inputs,function(x)x[good]),
         ni=if(key$family %in% c('correlations','reliability','proportions','singleMean'))inputs$ni[good] else
            if(key$family=='means')(inputs$n1i+inputs$n2i)[good] else
            if(key$family=='dichotomous')Reduce(`+`,inputs)[good] else genericN,
         grouping=if(length(key$subgroup))data[[key$subgroup]][rows] else NULL,
         scale=mzSynthesisScale(key$measure, mzTranslate))
    if(length(conversions$rows))value$conversions <- conversions$rows
    value
}

# Classifica solo le righe omesse dalla preparazione. Supporta anche i contesti
# salvati da versioni precedenti, senza ricalcolare effetti o ristimare modelli.
mzSynthesisExclusionCounts <- function(context,key,data=NULL) {
    total <- as.integer(context$excluded)
    if(!length(total) || total==0L)return(c(doubleZeroAllEvent=0L,other=0L))
    if(is.null(data) || is.null(context$rows))return(c(doubleZeroAllEvent=NA_integer_,other=total))
    omitted <- setdiff(seq_len(nrow(data)),context$rows)
    policy <- rep(FALSE,length(omitted))
    if(key$family=='dichotomous' && isTRUE(key$effectCorrection$drop00)) {
        required <- unique(c(key$study,unlist(key$contract,use.names=FALSE),key$moderators))
        if(!all(required %in% names(data)))return(c(doubleZeroAllEvent=NA_integer_,other=total))
        complete <- stats::complete.cases(data[,required,drop=FALSE]) &
            !is.na(data[[key$study]]) & nzchar(trimws(as.character(data[[key$study]])))
        counts <- stats::setNames(lapply(key$contract,function(name)as.numeric(jmvcore::toNumeric(data[[name]]))),c('ai','bi','ci','di'))
        special <- (counts$ai==0 & counts$ci==0) | (counts$bi==0 & counts$di==0)
        policy <- complete[omitted] & special[omitted]
        policy[is.na(policy)] <- FALSE
    }
    c(doubleZeroAllEvent=as.integer(sum(policy)),other=as.integer(length(omitted)-sum(policy)))
}

mzSynthesisScale <- function(measure, mzTranslate=mzSynthesisIdentity) {
    . <- mzTranslate
    switch(measure,ZCOR=.('Fisher z'),COR=.('Correlation'),UCOR=.('Unbiased correlation'),
        AHW=.('Hakstian–Whalen alpha'),ARAW=.('Cronbach alpha'),ABT=.('Bonett transformed alpha'),
        RR=.('Log risk ratio'),OR=.('Log odds ratio'),PETO=.('Log odds ratio (Peto)'),
        RD=.('Risk difference'),AS=.('Arcsine difference'),MD=.('Mean difference'),
        MN=.('Mean'),MNLN=.('Log mean'),
        SMD=.('Hedges g'),SMDH=.('Heteroscedastic standardized mean difference'),
        SMD1=.('Standardized mean difference (Group 2 SD)'),
        SMD1H=.('Heteroscedastic standardized mean difference (Group 2 SD)'),ROM=.('Log ratio of means'),
        PLO=.('Logit proportion'),PR=.('Proportion'),PLN=.('Log proportion'),
        PAS=.('Arcsine proportion'),PFT=.('Freeman–Tukey double arcsine proportion'),
        PRZ=.('Probit proportion'),GEN=.('Supplied effect scale'))
}
