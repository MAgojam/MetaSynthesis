# Sunset: stessa opzione, gate e potenza normale bilaterale di Metafora.
# Calcoli R separati dal disegno D3; nessun refit, iframe o accesso al Results ospitante.
mzSynthesisSunsetAvailable <- function(options,context=NULL) {
    isTRUE(options$sunsetFunnel) && identical(options$yaxis,'sei') &&
        !length(options$moderator) &&
        (is.null(context) || (isTRUE(context$fit$int.only) && !length(context$moderators)))
}

mzSynthesisSunsetPower <- function(effect,se,alpha=.05) {
    z <- stats::qnorm(1-alpha/2)
    power <- stats::pnorm(abs(effect)/se-z)+stats::pnorm(-abs(effect)/se-z)
    power[se==0] <- if(effect==0)alpha else 1
    pmin(1,pmax(0,power))
}

# Le stesse quattro mappe del renderer Sunset Metafora; compatibilità con cache precedenti.
mzSynthesisSunsetPalette <- function(options) {
    value <- options$sunsetPalette
    if(length(value)==1L && value %in% c('viridis','cividis','magma','red-yellow-green'))value else 'red-yellow-green'
}

mzSynthesisSunsetData <- function(state,options) {
    . <- options$translate
    ctx <- state$context
    if(!mzSynthesisSunsetAvailable(options,ctx))stop(
        .('Power requires a standard-error axis and a model without moderators.'),call.=FALSE)
    if(any(!is.finite(ctx$yi) | !is.finite(ctx$vi) | ctx$vi<=0))stop(
        .('Power requires finite study effects and positive finite sampling variances for every included study.'),call.=FALSE)
    effect <- as.numeric(ctx$fit$b[1])
    se <- sqrt(ctx$vi)
    # Mantiene alpha=.05 come Metafora: non confonderlo con il livello CI del modello.
    alpha <- .05
    power <- mzSynthesisSunsetPower(effect,se,alpha)
    seMax <- max(se)*1.15
    curveSE <- seq(0,seMax,length.out=257L)
    critical <- stats::qnorm(1-c(.01,.05,.10)/2)
    # Regione pseudo-CI del funnel standard: centro pooled, SE dello studio,
    # livello del modello e nessuna aggiunta di tau² (metafor::funnel default).
    reference <- list(center=effect,level=state$key$level,
        z=stats::qnorm((1+state$key$level/100)/2))
    # Stessi estremi del Funnel Classic senza contorni: studi e pseudo-CI
    # alla SE massima, margine metafor del 10% e margine grafico R del 4%.
    # Simmetrizzare sul pooled conserva tutti gli estremi anche con outlier.
    classicExtent <- range(c(ctx$yi,effect+c(-1,1)*reference$z*max(se)))
    classicExtent <- classicExtent+c(-1,1)*diff(classicExtent)*.10
    classicExtent <- classicExtent+c(-1,1)*diff(classicExtent)*.04
    radius <- max(abs(classicExtent-effect))
    extent <- effect+c(-1,1)*radius
    # Con Significance contours includere entrambi gli imbuti e tutti gli studi.
    # Il padding del 7% conserva il criterio del renderer Metafora D3.
    if(isTRUE(options$enhanceFunnel)) {
        extent <- range(c(ctx$yi,-critical[1]*seMax,critical[1]*seMax,
            reference$center+c(-1,1)*reference$z*seMax))
        extent <- extent+c(-1,1)*diff(extent)*.07
    }
    display <- mzSynthesisDisplay(state$key$measure,options$backTransform,.)
    ticks <- pretty(extent,n=6)
    ticks <- ticks[ticks>=extent[1] & ticks<=extent[2]]
    # Mantiene la scala del fit anche per il back-transform: cambiano solo le etichette.
    groups <- if(length(ctx$grouping))as.character(ctx$grouping) else rep('',length(se))
    groups[is.na(groups)] <- .('Missing subgroup')
    studies <- lapply(seq_along(se),function(i)list(label=ctx$labels[i],
        effect=ctx$yi[i],displayEffect=display$transform(ctx$yi[i]),se=se[i],power=power[i],group=groups[i]))
    # Stesse definizioni descrittive calcPowerStats di Metafora, senza arrotondare i dati.
    expected <- sum(power)
    observed <- sum(2*stats::pnorm(-abs(ctx$yi/se))<=alpha)
    chi2 <- (observed-expected)^2/expected+(observed-expected)^2/max(length(se)-expected,.001)
    mzDelta <- function(target)tryCatch(stats::uniroot(function(d)
        stats::median(mzSynthesisSunsetPower(d,se,alpha))-target,
        lower=0,upper=10,extendInt='upX',tol=1e-10,maxiter=2000)$root,error=function(e)NA_real_)
    stats <- list(median=stats::median(power),expected=expected,observed=observed,
        pTES=stats::pchisq(chi2,df=1,lower.tail=FALSE),
        rIndex=max(0,min(1,2*stats::median(power)-observed/length(se))),d33=mzDelta(.33),d66=mzDelta(.66))
    caption <- paste0('α=0.05; δ=',formatC(effect,digits=2,format='f'),
        '; ',.('Median power'),'=',round(100*stats$median,1),'%; d33%=',round(stats$d33,2),
        '; d66%=',round(stats$d66,2),'; E=',round(stats$expected,2),'; O=',stats$observed,
        '; p_TES=',if(stats$pTES<.001)'<0.001' else round(stats$pTES,3),
        '; R-Index=',round(100*stats$rIndex,1),'%')
    list(studies=studies,effect=effect,displayEffect=display$transform(effect),seMax=seMax,
        palette=mzSynthesisSunsetPalette(options),
        inverse=isTRUE(options$yaxisInv),extent=extent,ticks=ticks,
        tickLabels=format(signif(display$transform(ticks),3),trim=TRUE),
        curve=lapply(seq_along(curveSE),function(i)list(se=curveSE[i],
            power=mzSynthesisSunsetPower(effect,curveSE[i],alpha))),
        contours=if(isTRUE(options$enhanceFunnel))
            lapply(seq_along(critical),function(i)list(z=critical[i],
                label=jmvcore::format(.('p = {p}'),p=c('0.01','0.05','0.10')[i]))) else list(),
        referenceFunnel=reference,
        hasGroups=length(ctx$grouping)>0L,stats=stats,
        text=list(title=.('Sunset plot'),
            model=paste0(mzSynthesisModelTitle(state$key,state$context$moderators,.),
                if(state$key$method!='FE')paste0(' [',state$key$method,']')),x=display$scale,
            y=if(isTRUE(options$yaxisInv)).('Precision (1/SE)') else .('Standard Error'),
            power=.('Power'),pooled=.('Pooled effect'),study=.('Study'),se=.('Standard Error'),
            zero=.('Zero on the analysis scale'),
            contour=.('Null contour'),caption=caption,
            reference=jmvcore::format(.('{level}% pseudo-confidence limits'),level=reference$level),
            note=.('Power conditional on the global pooled effect, not subgroup-specific power.'),
            alpha=.('Two-sided normal tests; alpha = 0.05. Effects and SEs on the analysis scale.')))
}

mzSynthesisSunsetPresent <- function(result,state,options) {
    # La firma esclude tab UI/Forest e gli assi incompatibili: nessun ricalcolo estraneo.
    signature <- list(key=mzSynthesisCacheKey(state$key),inverse=isTRUE(options$yaxisInv),
        contours=isTRUE(options$enhanceFunnel),
        backTransform=isTRUE(options$backTransform),palette=mzSynthesisSunsetPalette(options),
        language=options$translate('Sunset plot'),version=10L)
    mzSynthesisSvgPresent(result,signature,mzSynthesisSunsetData(state,options),mzSynthesisSunsetScript())
    result$setRefs(c(mzSynthesisReferences(state$key),'sunset'))
}
