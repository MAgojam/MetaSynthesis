# Adattato da Metafora/tests/testthat/helper-models.R.
# Fixture deterministiche, senza file utente, immagini o percorsi di sistema.
# Il runner locale può verificare i servizi sorgente prima della compilazione.
mz_test_source_root <- getOption('metasynthesis.test_source_root', '')
mz_test_services <- if (nzchar(mz_test_source_root)) {
    services <- new.env(parent=baseenv())
    for (file in c('mzSynthesisExtensions.R','mzSynthesisInputs.R','mzSynthesisModels.R','mzSynthesisEngine.R',
                   'mzSynthesisPrecisionBias.R','mzSynthesisPrecisionBiasPlots.R','mzSynthesisRoadmap.R','mzSynthesisRoadmapPlots.R','mzSynthesisExclusions.R',
                   'mzSynthesisDisplay.R','mzSynthesisHelp.R','mzSynthesisSensitivity.R',
                   'mzSynthesisClassic.R','mzSynthesisClassicPlots.R','mzSynthesisOptional.R',
                   'mzSynthesisPcurve.R','mzSynthesisStaticPlots.R',
                   'mzSynthesisForestColumns.R','mzSynthesisForestModerators.R','mzSynthesisForestTable.R',
                   'mzSynthesisPlots.R','mzSynthesisRob.R','mzSynthesisResults.R',
                   'mzSynthesisSunset.R','mzSynthesisD3Svg.R','mzSynthesisPresentation.R','mzSynthesisReport.R'))
        sys.source(file.path(mz_test_source_root,'R',file), envir=services)
    services
} else asNamespace('MetaSynthesis')

mz_service <- function(name) get(name, envir=mz_test_services, inherits=FALSE)


mz_analysis_names <- c(dichotomous='mzDichotomous',means='mzMeanDifferences',
    correlations='mzCorrelations',reliability='mzAlphas',proportions='mzProportions',generic='mzEffectSizes')
mz_test_options <- function(modelType='dichotomous',...) {
    generator <- get(paste0(mz_analysis_names[[modelType]],'Options'),asNamespace('MetaSynthesis'))
    args <- c(list(modelType=modelType),list(...))
    known <- names(formals(generator$public_methods$initialize))
    # Le fixture comuni passano i valori predefiniti delle misure; ogni costruttore
    # riceve solo il proprio contratto, senza alias di compatibilità in produzione.
    do.call(generator$new,args[names(args) %in% known])
}
mz_test_results <- function(options=mz_test_options()) {
    generator <- get(paste0(mz_analysis_names[[options$modelType]],'Results'),asNamespace('MetaSynthesis'))
    generator$new(options=options)
}
mz_test_analysis <- function(options,data,...) {
    generator <- get(paste0(mz_analysis_names[[options$modelType]],'Class'),asNamespace('MetaSynthesis'))
    generator$new(options=options,data=data,...)
}

mz_specs <- list(
    dichotomous=list(measure='RR', vars=c(ai='ai',bi='bi',ci='ci',di='di')),
    correlations=list(measure='ZCOR', vars=c(ri='ri',corN='ni')),
    reliability=list(measure='ARAW', vars=c(alpha='alpha',items='mi',alphaN='ni')),
    means=list(measure='SMD', vars=c(m1i='m1i',sd1i='sd1i',n1i='n1i',m2i='m2i',sd2i='sd2i',n2i='n2i')),
    proportions=list(measure='PR', vars=c(xi='xi',propN='ni')),
    generic=list(measure='GEN', vars=c(yi='yi',vi='vi')))

mz_model_data <- function() {
    i <- seq_len(13L)
    data.frame(study=paste0('Study ',i), ai=30+round(5*sin(i)),bi=200+10*i,
        ci=30+round(3*cos(i)),di=250+12*i,ri=.05+sin(i)/4,
        ni=100+10*i,alpha=.7+.08*sin(i),mi=5+i%%3,
        m1i=5+sin(i),m2i=5+cos(i)/3,sd1i=2+.1*i,sd2i=2.5+cos(i)/4,
        n1i=50+10*i,n2i=60+10*i,xi=20+round(6*sin(i)),
        yi=sin(i)/2+.1*i/13,vi=.1+.01*(i%%4),
        mod=i,group=factor(rep(c('Z','A'),length.out=13L)))
}

mz_model_options <- function(family, extra=list()) {
    utils::modifyList(c(list(modelType=family,study='study',year=NULL,subgroup=NULL,
        moderator=character(),method='REML',test='z',level=95,
        measureCor='ZCOR',measureAlpha='ARAW',measureDich='RR',
        measureMeans='SMD',measureProp='PR',meaType='vimt',inputCiLevel=95,
        translate=function(text) text),as.list(mz_specs[[family]]$vars)),extra)
}

mz_fit_model <- function(family, data=mz_model_data(), extra=list()) {
    options <- mz_model_options(family,extra)
    request <- mz_service('mzSynthesisRequest')(options,data)
    if (!isTRUE(request$ready)) stop(request$message)
    prepared <- mz_service('mzSynthesisPrepare')(request)
    list(options=options,key=request$key,prepared=prepared,
        context=mz_service('mzSynthesisFit')(prepared,request$key))
}

mz_native_args <- function(family, data=mz_model_data(), extra=list()) {
    # Nomi degli argomenti metafor, distinti dai nomi delle opzioni MetaSynthesis.
    vars <- switch(family,
        correlations=c(ri='ri',ni='ni'),reliability=c(ai='alpha',mi='mi',ni='ni'),
        proportions=c(xi='xi',ni='ni'),mz_specs[[family]]$vars)
    utils::modifyList(c(if (family!='generic') list(measure=mz_specs[[family]]$measure),
        list(method='REML',test='z',level=95),
        stats::setNames(lapply(vars,function(column) data[[column]]),names(vars))),extra)
}
