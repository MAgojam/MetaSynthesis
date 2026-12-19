# Coordinate e annotazioni statistiche per il renderer SVG condiviso, senza formule in JS.
mzSynthesisPrecisionBiasPayload <- function(rows,display,key,options) {
    . <- options$translate
    undo <- if(!display$active)identity else switch(key$measure,OR=log,RR=log,ZCOR=atanh,PLO=stats::qlogis,identity)
    n <- length(rows);ys <- rev(seq_len(n));series <- list();annotations <- list()
    label <- mzSynthesisPlotLabel;top <- 56;bottom <- top+34*n;width <- 690L
    xr <- range(unlist(lapply(rows,function(r)undo(c(r$lower,r$upper)))),finite=TRUE)
    xr <- xr+c(-1,1)*max(diff(xr)*.07,.01)
    left <- 205;right <- 485;fmt <- function(v)formatC(v,format='f',digits=3)
    for(i in seq_len(n)) {
        r <- rows[[i]];colour <- if(grepl('^MAIVE ',r$method))'#cf623d' else if(i==1L)'#777777' else '#3f70af'
        s <- mzSynthesisSeries(undo(c(r$lower,r$upper)),rep(ys[i],2),'',colour);s$caps <- TRUE
        series[[length(series)+1L]] <- s
        series[[length(series)+1L]] <- mzSynthesisSeries(undo(r$estimate),ys[i],'',colour,TRUE)
        yy <- bottom-(ys[i]-.5)*(bottom-top)/n
        title <- if(grepl('^Conventional',r$method)).('Conventional (MAIVE)') else r$method
        annotations <- c(annotations,list(label(20,yy+4,title,size=13,weight=if(i==1L)'bold' else 'normal'),
            label(590,yy+4,paste0(fmt(r$estimate),' [',fmt(r$lower),', ',fmt(r$upper),']'),'middle',13)))
    }
    ticks <- pretty(xr,n=4);ticks <- ticks[ticks>=xr[1]&ticks<=xr[2]]
    p <- mzSynthesisXY('precisionBias',.('Precision-effect comparison'),display$scale,'',series,
        .('All Wald intervals use the selected confidence level. Additional intervals are normal Wald intervals with robust SEs; the main-model row uses its selected inference. These marginal bias analyses do not replace the main fit. MAIVE instrument strength and 95% Anderson-Rubin limits are reported separately.'),
        xRange=xr,yRange=c(.5,n+.5),xTicks=ticks,xLabels=fmt(display$transform(ticks)),yTicks=numeric(),yLabels=character(),
        width=width,height=as.integer(bottom+170),mzTranslate=.)
    p$layout <- list(left=left,right=right,top=top,bottom=bottom,legendY=bottom+65,noteY=bottom+82)
    p$displayWidth <- 610L
    p$cleanY <- TRUE;p$noteLeft <- 20;p$noteWidth <- width-40
    ciTitle <- jmvcore::format(.('{level}% CI'),level=options$level)
    p$annotations <- c(list(label(20,34,.('Method'),size=13,weight='bold'),
        label(590,34,paste0(.('Estimate'),' [',ciTitle,']'),'middle',13,'bold')),annotations)
    p
}

mzSynthesisMaivePayload <- function(value,context,key,options) {
    . <- options$translate
    d <- mzSynthesisDisplay(key$measure,isTRUE(options$backTransform),.)
    reported <- sqrt(context$vi);iv <- value$instrumented;series <- list()
    for(i in seq_along(iv))series[[length(series)+1L]] <- mzSynthesisSeries(rep(context$yi[i],2),c(reported[i],iv[i]),'','#d8dfe8')
    a <- mzSynthesisSeries(context$yi,reported,.('Reported SE'),'#777777',TRUE);a$hollow <- TRUE
    b <- mzSynthesisSeries(context$yi,iv,.('Instrumented SE'),'#3f70af',TRUE)
    tip <- vapply(seq_along(iv),function(i)paste0(context$labels[i],'; N=',value$Ns[i],
        '; ',.('Reported SE'),'=',signif(reported[i],4),'; ',.('Instrumented SE'),'=',signif(iv[i],4)),'')
    a$tips <- b$tips <- tip;series <- c(series,list(a,b))
    grid <- seq(0,max(c(reported,iv))*1.05,length.out=120L)
    curve <- value$estimate+value$slope*grid^(if(value$selected=='PEESE')2 else 1)
    series[[length(series)+1L]] <- mzSynthesisSeries(curve,grid,paste('MAIVE',value$selected),'#cf623d')
    p <- mzSynthesisXY('maiveFunnel',.('MAIVE: reported and instrumented precision'),d$scale,.('Standard error (analysis scale)'),series,
        .('Each paired point represents the same included estimate. Vertical connectors show the change from reported to instrumented SE; effect estimates are not moved. The curve is the native selected MAIVE precision-effect relation, not a confidence band. Sample size instruments precision; validity still requires the instrument assumptions.'),
        yRange=c(max(grid)*1.03,0),width=920L,height=660L,mzTranslate=.)
    p$xLabels <- formatC(d$transform(p$xTicks),format='f',digits=3)
    p$layout$top <- 65;p$layout$legendY <- 535;p$layout$noteY <- 580
    p$annotations <- list(mzSynthesisPlotLabel(105,27,paste0('k=',value$k,'; ',.('Studies'),'=',value$studies,
        '; F=',formatC(value$F,format='f',digits=2),'; MAIVE=',formatC(d$transform(value$estimate),format='f',digits=3)),size=13,weight='bold'))
    p
}
