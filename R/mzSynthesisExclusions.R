# Provenienza delle righe effettivamente omesse dal modello, solo per la presentazione.
# Qui non si eseguono escalc, conversioni o ristime. I nomi originali delle righe
# forniti da jamovi sono conservati dopo i filtri (engine/readdf.cpp).
mzSynthesisExcludedRows <- function(context,key,data=NULL,mzTranslate=mzSynthesisIdentity) {
    . <- mzTranslate
    unavailable <- list(available=FALSE,rows=list())
    if(is.null(data))data <- key$data
    if(!is.data.frame(data) || is.null(context$rows))return(unavailable)
    included <- context$rows
    if(anyNA(included) || any(!is.finite(included)) || any(included!=floor(included)) ||
       any(included<1L | included>nrow(data)) || anyDuplicated(included))return(unavailable)
    omitted <- setdiff(seq_len(nrow(data)),included)
    if(length(context$excluded)!=1L || is.na(context$excluded) ||
       length(omitted)!=context$excluded)return(unavailable)
    if(!length(omitted))return(list(available=TRUE,rows=list(),total=nrow(data),included=length(included)))
    required <- unique(unlist(key$contract,use.names=FALSE))
    moderators <- key$moderators
    if(!all(c(key$study,required,moderators) %in% names(data)))return(unavailable)
    numeric <- function(name)as.numeric(jmvcore::toNumeric(data[[name]]))
    inputs <- stats::setNames(lapply(required,numeric),required)
    mods <- stats::setNames(lapply(moderators,function(name)
        if(name %in% key$covariates)numeric(name) else data[[name]]),moderators)
    labels <- as.character(data[[key$study]])
    missingLabel <- is.na(labels) | !nzchar(trimws(labels))
    missingInputs <- lapply(seq_len(nrow(data)),function(i)names(inputs)[vapply(inputs,function(x)is.na(x[i]),logical(1))])
    missingMods <- lapply(seq_len(nrow(data)),function(i)names(mods)[vapply(mods,function(x)is.na(x[i]),logical(1))])
    complete <- !missingLabel & lengths(missingInputs)==0L & lengths(missingMods)==0L
    conversionFailed <- rep(FALSE,nrow(data))
    # Le righe di conv.fivenum seguono l’ordine dei casi completi per ciascun gruppo
    # convertito: usare le posizioni, poiché le etichette degli studi possono ripetersi.
    candidates <- which(complete)
    converted <- context$conversions
    if(length(candidates) && length(converted) && length(converted)%%length(candidates)==0L) {
        mapping <- rep(candidates,length(converted)/length(candidates))
        for(j in seq_along(converted)) {
            entry <- converted[[j]]
            if(identical(as.character(entry$study),labels[mapping[j]]) &&
               length(entry$mean)==1L && length(entry$sd)==1L &&
               (!is.finite(entry$mean) || !is.finite(entry$sd)))
                conversionFailed[mapping[j]] <- TRUE
        }
    }
    doubleZero <- allEvent <- rep(FALSE,nrow(data))
    if(identical(key$family,'dichotomous') && isTRUE(key$effectCorrection$drop00) && length(key$contract)==4L) {
        counts <- lapply(key$contract,function(name)inputs[[name]])
        doubleZero <- complete & counts[[1L]]==0 & counts[[3L]]==0
        allEvent <- complete & counts[[2L]]==0 & counts[[4L]]==0
        doubleZero[is.na(doubleZero)] <- FALSE;allEvent[is.na(allEvent)] <- FALSE
    }
    identifiers <- suppressWarnings(as.numeric(rownames(data)))
    if(length(identifiers)!=nrow(data) || anyNA(identifiers) || any(!is.finite(identifiers)) ||
       any(identifiers<1 | identifiers>.Machine$integer.max | identifiers!=floor(identifiers)))
        identifiers <- seq_len(nrow(data))
    rows <- lapply(omitted,function(i) {
        reason <- character()
        if(missingLabel[i])reason <- c(reason,.('Missing study label.'))
        if(length(missingInputs[[i]]))reason <- c(reason,jmvcore::format(
            .('Missing analysis inputs: {variables}.'),variables=paste(missingInputs[[i]],collapse=', ')))
        if(length(missingMods[[i]]))reason <- c(reason,jmvcore::format(
            .('Missing moderator values: {variables}.'),variables=paste(missingMods[[i]],collapse=', ')))
        if(!length(reason)) {
            if(doubleZero[i])reason <- .('Double-zero study excluded by the selected pooling/correction policy.')
            else if(allEvent[i])reason <- .('Double-all-event study excluded by the selected pooling/correction policy.')
            else if(conversionFailed[i])reason <- .('Mean or SD could not be estimated from the reported summaries.')
            else reason <- .('Effect or sampling variance was not estimable for the selected measure.')
        }
        list(row=as.integer(identifiers[i]),study=if(missingLabel[i])NA_character_ else labels[i],
             reason=paste(reason,collapse=' '))
    })
    list(available=TRUE,rows=rows,total=nrow(data),included=length(included))
}

mzSynthesisClearExclusionNotice <- function(results) {
    notice <- results$get('excludedStudiesNotice')
    if(!is.null(notice))notice$setVisible(FALSE)
    invisible(NULL)
}

mzSynthesisPresentExclusions <- function(results,options,state,data=NULL) {
    table <- results$get('excludedStudies')
    if(is.null(table))return(invisible(NULL))
    mzSynthesisClearExclusionNotice(results)
    if(!isTRUE(mzSynthesisOption(options,'excludedStudiesShow',FALSE)) ||
       is.null(state$context) || is.null(state$key)) {
        table$setVisible(FALSE)
        return(invisible(NULL))
    }
    . <- options$translate
    details <- tryCatch(mzSynthesisExcludedRows(state$context,state$key,data,.),
        error=function(error) {
            if(identical(error$code,'restart'))stop(error)
            list(available=FALSE,rows=list())
        })
    note <- if(isTRUE(details$available))c(
        jmvcore::format(.('{excluded} of {total} input rows excluded; {included} included.'),
            excluded=length(details$rows),total=details$total,included=details$included),
        .('Row numbers use the identifiers supplied to the analysis, or sequential input-row numbers when unavailable. Rows filtered out by jamovi are not model exclusions.')) else NULL
    mzSynthesisTable(results,'excludedStudies',details$rows,note)
    if(!isTRUE(details$available) || !length(details$rows)) {
        message <- if(isTRUE(details$available)).('No studies were excluded.') else
            .('Exclusion details are unavailable for this saved analysis. Recalculate with the original input data.')
        notice <- results$get('excludedStudiesNotice')
        if(is.null(notice)) {
            notice <- jmvcore::Notice$new(options,name='excludedStudiesNotice',
                type=jmvcore::NoticeType$INFO,content=message,clearWith=c('excludedStudiesShow'))
            results$insert(1L,notice)
        } else {
            notice$setContent(message)
            notice$setVisible(TRUE)
        }
    }
    invisible(details)
}
