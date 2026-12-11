# Contratti statistici portati da mzOptionalMethodsService.R/mzHtmlService.R di Metafora.
# Le funzioni restituiscono numeri; la presentazione nativa non ricalcola il fit.
mzSynthesisFsn <- function(context,key,options) {
    . <- options$translate
    if(length(context$moderators))stop(.('Fail-safe N requires a model without moderators.'),call.=FALSE)
    if(identical(options$fsntype,'General')) {
        if(identical(key$method,'SJ2'))stop(
            .('General fail-safe N is not available for the SJ2 estimator. Choose a native metafor estimator.'),call.=FALSE)
        if(!identical(key$test,'z') && !isTRUE(options$fsnExact))stop(
            .('General fail-safe N requires Exact calculations with the selected inference. Select Exact or choose z test.'),call.=FALSE)
        return(metafor::fsn(x=context$fit,type='General',alpha=.05,
            exact=isTRUE(options$fsnExact),verbose=FALSE))
    }
    metafor::fsn(x=context$yi,vi=context$vi,type=options$fsntype)
}

mzSynthesisTost <- function(context,options) {
    . <- options$translate
    if(length(context$moderators))stop(.('TOST is available only for models without moderators. Testing the meta-regression intercept would address a different question. Remove the moderators to request this TOST.'),call.=FALSE)
    if(options$tostLower>=options$tostUpper)stop(.('The lower equivalence bound must be smaller than the upper bound.'),call.=FALSE)
    if(options$tostAlpha<=0 || options$tostAlpha>=.5)stop(.('TOST alpha must be between 0 and 0.5.'),call.=FALSE)
    if(context$fit$k<3L)stop(.('TOST requires at least three studies.'),call.=FALSE)
    TOSTER::TOSTmeta(ES=as.numeric(context$fit$b[1]),se=context$fit$se[1],
        low_eqbound_d=options$tostLower,high_eqbound_d=options$tostUpper,
        alpha=options$tostAlpha,plot=FALSE,verbose=FALSE)
}

mzSynthesisTostTables <- function(results,context,value,options) {
    . <- options$translate
    alpha <- options$tostAlpha
    se <- context$fit$se[1]
    equivalent <- max(value$TOST_p1,value$TOST_p2)<alpha
    nhst <- value$NHST_p<alpha
    interpretation <- if(equivalent && nhst)
        .('The effect differs from zero and is equivalent within the specified bounds.') else
        if(equivalent).('The effect does not differ significantly from zero and is equivalent within the specified bounds.') else
        if(nhst).('The effect differs from zero; equivalence within the specified bounds was not established.') else
            .('Neither a difference from zero nor equivalence within the specified bounds was established.')
    mzSynthesisTable(results,'tostSummary',list(list(estimate=value$ES,se=se,
        boundLower=value$low_eqbound_d,boundUpper=value$high_eqbound_d,alpha=alpha)),
        c(.('Effects, equivalence bounds and intervals use the analysis scale.'),
          .('TOST uses normal-distribution inference with the fitted model SE, independently of the selected model inference.'),interpretation))
    mzSynthesisTable(results,'tostTests',list(
        list(test=.('Lower bound test'),statistic=value$TOST_Z1,p=value$TOST_p1),
        list(test=.('Upper bound test'),statistic=value$TOST_Z2,p=value$TOST_p2),
        list(test=.('Zero null test (NHST)'),statistic=value$ES/se,p=value$NHST_p)))
    mzSynthesisTable(results,'tostIntervals',list(
        list(interval=jmvcore::format(.('TOST ({level}% CI)'),level=100*(1-2*alpha)),
            lower=value$LL_CI_TOST,upper=value$UL_CI_TOST),
        list(interval=jmvcore::format(.('NHST ({level}% CI)'),level=100*(1-alpha)),
            lower=value$LL_CI_ZTEST,upper=value$UL_CI_ZTEST)),
        .('Interval levels follow TOST alpha independently of the Model confidence level.'))
}

mzSynthesisPuniform <- function(context,key,options) {
    . <- options$translate
    if(length(context$moderators))stop(.('p-uniform requires a model without moderators.'),call.=FALSE)
    if(options$alphaPunif<=0 || options$alphaPunif>=1)stop(.('p-uniform alpha must be between 0 and 1.'),call.=FALSE)
    # Come Metafora: COR/UCOR/ZCOR usano ri/ni originali, non gli effetti trasformati.
    args <- if(key$family=='correlations')list(ri=context$inputs$ri,ni=context$inputs$ni) else
        list(yi=context$yi,vi=context$vi)
    do.call(puniform::puniform,c(args,list(side=options$puniformSide,
        method=options$methodPunif,alpha=options$alphaPunif)))
}

# Disegno Classic basato sui medesimi dati .mzPcurveStats di Metafora.
mzSynthesisPcurvePlot <- function(value,mzTranslate=mzSynthesisIdentity) {
    . <- mzTranslate
    previous <- graphics::par(no.readonly=TRUE);on.exit(graphics::par(previous),add=TRUE)
    graphics::par(mar=c(5.5,5.5,4.5,1))
    graphics::plot(value$x,value$blue,type='n',xlim=c(.008,.053),ylim=c(0,108),
        xlab=.('p-value'),ylab=.('Percentage of test results'),xaxt='n',yaxt='n',bty='l')
    graphics::axis(1,at=value$x,labels=c('.01','.02','.03','.04','.05'))
    graphics::axis(2,at=seq(0,100,25),labels=paste0(seq(0,100,25),'%'),las=1)
    graphics::abline(h=20,col='#e74c3c',lty=3,lwd=2)
    graphics::lines(value$x,value$green,col='#27ae60',lty=2,lwd=2)
    graphics::lines(value$x,value$blue,col='#3498db',lwd=2)
    graphics::points(value$x,value$blue,pch=21,bg='#3498db',col='white')
    graphics::text(value$x,value$blue+5,paste0(round(value$blue),'%'),cex=.8)
    graphics::legend('topright',legend=c(.('Observed p-curve'),.('Null of no effect'),.('Null of 33% power')),
        col=c('#3498db','#e74c3c','#27ae60'),lty=c(1,3,2),lwd=2,bty='n',cex=.8)
    pct <- function(x)paste0(round(100*x),'%')
    graphics::mtext(jmvcore::format(.('Power: {power}; 90% CI: {lower} to {upper}; significant studies: {k}'),
        power=pct(value$hat),lower=pct(value$lb),upper=pct(value$ub),k=value$ksig),side=3,line=2,cex=.75)
    graphics::mtext(jmvcore::format(.('Right-skewness p (full/half): {full} / {half}'),
        full=format.pval(value$p_Zppr,digits=3),half=format.pval(value$p_Zppr_half,digits=3)),side=3,line=.8,cex=.7)
    graphics::mtext(.('Two-sided significant results in both directions are included.'),side=1,line=4.5,cex=.65)
    graphics::mtext(jmvcore::format(.('Flatness p (full/half/binomial): {full} / {half} / {binomial}'),
        full=format.pval(value$p_Zpp33,digits=3),half=format.pval(value$p_Zpp33_half,digits=3),
        binomial=format.pval(value$binom_33,digits=3)),side=3,line=3.5,cex=.65)
    graphics::mtext(.('Two-sided Wald z p-values from study effects and sampling variances; interpret under the study-selection assumptions.'),
        side=1,line=4.2,cex=.65)
    invisible(TRUE)
}
mzSynthesisTes <- function(context,options) {
    args <- list(H0=0,alternative=options$tesAlternative,alpha=options$tesAlpha,
        test=options$tesTest,tes.alternative='greater',progbar=FALSE)
    if(identical(options$tesThetaSource,'custom')) {
        # tes(rma) sostituisce theta con beta/fitted: usare l'interfaccia numerica.
        args$x <- context$yi;args$vi <- context$vi
        args$theta <- options$tesH0;args$tau2 <- context$fit$tau2
    } else args$x <- context$fit
    do.call(metafor::tes,args)
}

# Intervalli nativi dell'eterogeneità, separati dal profilo di verosimiglianza.
mzSynthesisHeterogeneityCI <- function(fit,options) {
    . <- options$translate
    if(!inherits(fit,'rma.uni') || fit$method %in% c('FE','EE','CE') || isTRUE(fit$tau2.fix))
        stop(.('Heterogeneity confidence intervals require an estimated random-effects component.'),call.=FALSE)
    native <- stats::confint(fit,level=options$level,fixed=FALSE,random=TRUE)
    list(random=native$random,empty=isTRUE(native$ci.null),
        lowerSign=native$lb.sign,upperSign=native$ub.sign,
        method=if(fit$method %in% c('GENQ','GENQM'))'GENQ' else 'QP')
}

mzSynthesisHeterogeneityCIPresent <- function(results,value,options) {
    . <- options$translate
    parameters <- c('τ²','τ','I² (%)','H²')
    rows <- lapply(seq_len(nrow(value$random)),function(i)list(parameter=parameters[i],
        estimate=value$random[i,'estimate'],
        lower=if(value$empty)NA_real_ else value$random[i,'ci.lb'],
        upper=if(value$empty)NA_real_ else value$random[i,'ci.ub']))
    footnotes <- list()
    if(!value$empty)for(bound in c('lower','upper')) {
        sign <- value[[paste0(bound,'Sign')]]
        if(length(sign)==1L && nzchar(sign))for(i in seq_along(rows))
            footnotes[[length(footnotes)+1L]] <- list(column=bound,row=i,
                note=jmvcore::format(.('The confidence limit is outside the numerical search range; metafor reports {sign} relative to the displayed bound.'),sign=sign))
    }
    table <- results$get('heterogeneityCI')
    for(column in c('lower','upper'))table$columns[[column]]$setSuperTitle(
        jmvcore::format(.('{level}% CI'),level=options$level))
    note <- if(value$method=='QP').('Confidence intervals use the native Q-profile method.') else
        .('Confidence intervals use the native generalized Q-statistic method.')
    note <- c(note,.('Tau and tau² remain on the analysis scale; I² is reported in percent. With moderators, heterogeneity is residual. These intervals are separate from the likelihood-profile plot.'))
    if(value$empty)note <- c(note,.('The native engine returned an empty confidence set; interval limits are not reported.'))
    mzSynthesisTable(results,'heterogeneityCI',rows,note,footnotes)
}
