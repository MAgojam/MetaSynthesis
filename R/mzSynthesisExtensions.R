# Estensioni condivise: inferenza nativa e formule generate, senza valutare espressioni dell’utente.
mzSynthesisModeratorFormula <- function(data,key=NULL) {
    terms <- names(data)
    if(length(key$interactions))for(term in key$interactions)
        terms <- c(terms,paste0('mod',match(term,key$moderators),collapse=':'))
    if(length(key$quadratics))terms <- c(terms,paste0('I(mod',match(key$quadratics,key$moderators),'^2)'))
    stats::reformulate(terms,env=baseenv())
}

mzSynthesisDesignFormula <- function(context) {
    if(!is.null(context$modelFormula))context$modelFormula else
        stats::reformulate(names(context$fit$data),env=baseenv())
}

mzSynthesisReadableNames <- function(strings,moderators) {
    matches <- gregexpr('(?<![[:alnum:]_])mod[0-9]+(?![0-9])',strings,perl=TRUE)
    replacements <- lapply(regmatches(strings,matches),function(tokens)
        vapply(tokens,function(token)moderators[as.integer(sub('mod','',token,fixed=TRUE))],''))
    regmatches(strings,matches) <- replacements
    strings
}

mzSynthesisTermLabels <- function(context)
    mzSynthesisReadableNames(attr(stats::terms(mzSynthesisDesignFormula(context)),'term.labels'),context$moderators)

mzSynthesisExtendedCoefficientLabels <- function(context,mzTranslate=mzSynthesisIdentity) {
    matrix <- stats::model.matrix(context$modelFormula,context$fit$data)
    terms <- attr(stats::terms(context$modelFormula),'term.labels')
    assignment <- attr(matrix,'assign')
    vapply(seq_len(ncol(matrix)),function(j) {
        if(assignment[j]==0L)return(mzTranslate('Intercept'))
        template <- strsplit(terms[assignment[j]],':',fixed=TRUE)[[1]]
        parts <- strsplit(colnames(matrix)[j],':',fixed=TRUE)[[1]]
        labels <- vapply(seq_along(template),function(k) {
            column <- template[k]
            if(!grepl('^mod[0-9]+$',column))return(mzSynthesisReadableNames(column,context$moderators))
            index <- as.integer(sub('mod','',column,fixed=TRUE))
            data <- context$fit$data[[column]]
            if(!is.factor(data))return(context$moderators[index])
            suffix <- substring(parts[k],nchar(column)+1L)
            levelIndex <- match(suffix,colnames(stats::contrasts(data)))
            # La preparazione usa contrasti di trattamento con il primo livello come riferimento.
            paste0(context$moderators[index],' [',levels(data)[levelIndex+1L],']')
        },'')
        paste(labels,collapse=' × ')
    },'')
}

mzSynthesisJointTests <- function(context,mzTranslate=mzSynthesisIdentity) {
    . <- mzTranslate
    if(!mzSynthesisUnivariate(context) || !length(context$moderators))
        stop(.('Joint term tests require inverse-variance meta-regression.'),call.=FALSE)
    design <- mzSynthesisModeratorTerms(context)
    assignment <- design$assignment[design$keep]
    labels <- mzSynthesisTermLabels(context)
    rows <- lapply(seq_along(labels),function(i) {
        block <- which(assignment==i)
        if(!length(block))return(NULL)
        value <- stats::anova(context$fit,btt=block)
        list(term=labels[i],statistic=as.numeric(value$QM),df1=as.integer(value$QMdf[1]),
             df2=as.numeric(value$QMdf[2]),p=as.numeric(value$QMp))
    })
    Filter(Negate(is.null),rows)
}

# I contrasti sono condizionati ai valori dichiarati di tutti gli altri moderatori.
mzSynthesisContrasts <- function(context,options) {
    . <- options$translate;fit <- context$fit
    if(!mzSynthesisUnivariate(context))stop(.('Contrasts require inverse-variance meta-regression.'),call.=FALSE)
    if(any(fit$coef.na))stop(.('Contrasts require a full-rank moderator design; remove redundant terms first.'),call.=FALSE)
    moderator <- options$contrastModerator
    if(length(moderator)!=1L || !moderator %in% context$moderators)
        stop(.('Select a categorical moderator included in the fitted model.'),call.=FALSE)
    index <- match(moderator,context$moderators);column <- paste0('mod',index)
    if(!is.factor(fit$data[[column]]))stop(.('Pairwise contrasts require a categorical moderator.'),call.=FALSE)
    reference <- lapply(fit$data,function(v)if(is.factor(v))levels(v)[which.max(tabulate(v))] else mean(v))
    levels <- levels(fit$data[[column]])
    grid <- fit$data[rep(1L,length(levels)),,drop=FALSE]
    for(n in names(grid))grid[[n]][] <- reference[[n]]
    grid[[column]] <- factor(levels,levels=levels)
    for(n in names(grid))if(is.factor(grid[[n]])) {
        grid[[n]] <- factor(grid[[n]],levels=levels(fit$data[[n]]))
        stats::contrasts(grid[[n]]) <- stats::contrasts(fit$data[[n]])
    }
    X <- stats::model.matrix(mzSynthesisDesignFormula(context),grid)
    colnames(X)[colnames(X)=='(Intercept)'] <- 'intrcpt'
    X <- X[,colnames(fit$X),drop=FALSE]
    pairs <- utils::combn(seq_along(levels),2L)
    rows <- lapply(seq_len(ncol(pairs)),function(i) {
        pair <- pairs[,i];contrast <- X[pair[2],]-X[pair[1],]
        native <- stats::anova(fit,X=matrix(contrast,nrow=1))
        # predict fornisce il CI nativo della combinazione lineare; il contributo
        # dell’intercetta è nullo nella differenza tra due livelli.
        prediction <- stats::predict(fit,newmods=matrix(contrast[-1L],nrow=1),
                                     intercept=FALSE,level=options$level)
        list(comparison=paste0(levels[pair[2]],' - ',levels[pair[1]]),
            estimate=as.numeric(native$Xb),se=as.numeric(native$se),
            lower=as.numeric(prediction$ci.lb),upper=as.numeric(prediction$ci.ub),
            statistic=as.numeric(native$zval),df=if(fit$test=='z')NA_real_ else fit$ddf,
            p=as.numeric(native$pval))
    })
    adjusted <- stats::p.adjust(vapply(rows,`[[`,0.0,'p'),method=options$contrastAdjust)
    for(i in seq_along(rows))rows[[i]]$p <- adjusted[i]
    held <- setdiff(names(reference),column)
    list(rows=rows,reference=if(length(held))paste(vapply(held,function(n)
        paste0(context$moderators[match(n,names(reference))],' = ',format(reference[[n]],trim=TRUE)),''),collapse='; ') else '')
}

mzSynthesisHenmiCopas <- function(context,options,key) {
    . <- options$translate
    if(!mzSynthesisUnivariate(context) || length(context$moderators))
        stop(.('Henmi–Copas requires an inverse-variance model without moderators.'),call.=FALSE)
    native <- metafor::hc(context$fit)
    display <- mzSynthesisDisplay(key$measure,options$backTransform,.)
    row <- function(method,b,se,ll,ul)list(method=method,estimate=display$transform(as.numeric(b)),
        se=as.numeric(se),lower=display$transform(as.numeric(ll)),upper=display$transform(as.numeric(ul)))
    list(row(.('Selected model'),context$fit$b,context$fit$se,context$fit$ci.lb,context$fit$ci.ub),
         row(.('Henmi–Copas'),native$beta,native$se,native$ci.lb,native$ci.ub))
}

# Il contratto mantiene indipendenti gli input osservati e quelli convertiti dai riepiloghi.
mzSynthesisMeanContract <- function(options,family) {
    out <- character()
    count <- if(family=='singleMean')1L else 2L
    for(i in seq_len(count)) {
        source <- mzSynthesisOption(options,paste0('meanSource',i),'reported')
        n <- if(family=='singleMean')'ni' else paste0('n',i,'i')
        nOption <- if(family=='singleMean')'n' else n
        if(source=='reported') {
            block <- if(family=='singleMean')c(mi='mean',sdi='sd',ni='n') else
                stats::setNames(c(paste0('m',i,'i'),paste0('sd',i,'i'),n),c(paste0('m',i,'i'),paste0('sd',i,'i'),n))
        } else {
            fields <- switch(source,quartiles=c('Median','Q1','Q3'),range=c('Median','Min','Max'),
                five=c('Median','Q1','Q3','Min','Max'),stop('Unknown mean summary source.',call.=FALSE))
            block <- c(stats::setNames(paste0('summary',fields,i),paste0('summary',fields,i)),stats::setNames(nOption,n))
        }
        out <- c(out,block)
    }
    out
}

mzSynthesisConvertSummaries <- function(inputs,key,labels,rows,mzTranslate=mzSynthesisIdentity) {
    . <- mzTranslate;converted <- list()
    if(!length(key$meanSources))return(list(inputs=inputs,rows=converted))
    for(i in seq_along(key$meanSources)) {
        source <- key$meanSources[i]
        if(source=='reported')next
        nColumn <- if(key$family=='singleMean')'ni' else paste0('n',i,'i')
        n <- inputs[[nColumn]]
        if(any(n<2 | n!=floor(n)))stop(.('Summary conversion requires integer sample sizes of at least two.'),call.=FALSE)
        fields <- switch(source,quartiles=c('Median','Q1','Q3'),range=c('Median','Min','Max'),five=c('Median','Q1','Q3','Min','Max'))
        block <- inputs[paste0('summary',fields,i)]
        ordered <- switch(source,quartiles=c('Q1','Median','Q3'),range=c('Min','Median','Max'),five=c('Min','Q1','Median','Q3','Max'))
        values <- as.data.frame(inputs[paste0('summary',ordered,i)])
        if(any(apply(values,1,function(v)any(diff(v)<0))))
            stop(.('Summary values must be ordered: minimum, Q1, median, Q3, maximum.'),call.=FALSE)
        names(block) <- c(Median='median',Q1='q1',Q3='q3',Min='min',Max='max')[fields]
        value <- do.call(metafor::conv.fivenum,c(block,list(n=n,method='default',dist='norm',test=key$summarySkewTest)))
        meanColumn <- if(key$family=='singleMean')'mi' else paste0('m',i,'i')
        sdColumn <- if(key$family=='singleMean')'sdi' else paste0('sd',i,'i')
        inputs[[meanColumn]] <- value$mean;inputs[[sdColumn]] <- value$sd
        inputs[paste0('summary',fields,i)] <- NULL
        for(j in seq_along(n))converted[[length(converted)+1L]] <- list(study=labels[j],
            group=if(key$family=='singleMean').('One group') else paste(.('Group'),i),
            source=switch(source,quartiles=.('Median and quartiles'),range=.('Median and range'),five=.('Five-number summary')),
            n=as.integer(n[j]),mean=value$mean[j],sd=value$sd[j],
            status=if(is.finite(value$mean[j])&&is.finite(value$sd[j])).('Estimated') else .('Not estimated'))
    }
    list(inputs=inputs,rows=converted)
}

# Applica etichette leggibili anche alle righe numeriche salvate del modello di selezione.
mzSynthesisSelectionRows <- function(context,rows,mzTranslate=mzSynthesisIdentity) {
    . <- mzTranslate
    labels <- mzSynthesisCoefficientLabels(context,mzTranslate)
    for(i in seq_along(rows))rows[[i]]$term <- if(i<=length(labels))labels[i] else
        paste(.('Selection parameter'),i-length(labels))
    rows
}
