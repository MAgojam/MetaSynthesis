# I callback leggono soltanto stato nativo; nessun accesso al DOM o al dataset vivo.
mzSynthesisClassicPlot <- function(image,state,cache,options) {
    . <- options$translate
    if(is.null(state$context))return(FALSE)
    ctx <- state$context;fit <- ctx$fit;key <- state$key;o <- options
    if(image$name=='tost' && length(ctx$moderators))return(FALSE)
    if(image$name=='scatter' && !length(key$covariates))return(FALSE)
    if(image$name=='radial' && length(ctx$moderators))return(FALSE)
    display <- mzSynthesisDisplay(key$measure,o$backTransform,options$translate)
    mzValue <- function(name)cache$entries[[name]]$value
    mzAxis <- if(display$active)display$transform else FALSE
    switch(image$name,
        tost={
            value <- mzValue('tost')
            TOSTER::TOSTmeta(ES=value$ES,se=ctx$fit$se[1],low_eqbound_d=value$low_eqbound_d,
                high_eqbound_d=value$high_eqbound_d,alpha=value$alpha,plot=TRUE,verbose=FALSE)
        },
        pcurve=mzSynthesisPcurvePlot(mzValue('pcurve'),options$translate),
        influence=graphics::plot(mzValue('influence')),
        qq={
            value <- mzValue('qq')
            if(is.null(value))mzSynthesisWithSeed(20261220L,function()
                stats::qqnorm(fit,grid=TRUE,seed=20261220L)) else mzSynthesisQQPlot(value)
        },
        likelihood=mzSynthesisLikelihoodPlot(ctx,key,o,mzValue('likelihood')),
        scatter={
            previous <- graphics::par(no.readonly=TRUE);on.exit(graphics::par(previous),add=TRUE)
            graphics::par(mfrow=c(ceiling(length(key$covariates)/2),min(2L,length(key$covariates))))
            terms <- mzSynthesisModeratorTerms(ctx)
            for(i in seq_along(key$covariates)) {
                coefficient <- which(terms$assignment[terms$keep]==match(key$covariates[i],ctx$moderators))
                if(!length(coefficient))next
                args <- list(x=fit,mod=coefficient,ci=o$scatterPlotCI,pi=o$scatterPlotPI,
                    legend=o$scatterPlotLegend,grid=o$scatterPlotGrid,label=if(o$scatterPlotLabel)'all' else FALSE,
                    psize=if(o$scatterPlotScale)'seinv' else 1,atransf=mzAxis,
                    xlab=key$covariates[i],ylab=display$scale,col='#3e6da9',bg='#b6c9e0')
                curve <- cache$entries$scatter$value[[key$covariates[i]]]
                if(is.null(curve))next
                args$pred <- curve$native;args$xvals <- curve$x
                do.call(metafor::regplot,args)
            }
        },
        radial=mzSynthesisRadialPlot(fit,key,o),
        baujat=mzSynthesisBaujatPlot(ctx,key,o,mzValue('baujat')),
        gosh=mzSynthesisGoshPlot(mzValue('gosh'),ctx,key,o),
        loo=mzSynthesisLooPlot(mzValue('loo'),ctx,key,o),
        cumulative=mzSynthesisSensitivityPlot(mzValue('cumulative'),ctx,key,o,'cumulative'),
        labbe=mzSynthesisLabbePlot(mzValue('labbe'),key,o),
        stop(.('Unknown native plot.'),call.=FALSE))
    TRUE
}

mzSynthesisLikelihoodPlot <- function(ctx,key,o,value=NULL) {
    . <- o$translate
    exact <- key$family=='dichotomous' && key$measure=='OR'
    args <- if(exact)c(list(measure='OR'),ctx$inputs) else
        list(measure='GEN',yi=ctx$yi,vi=ctx$vi)
    value <- mzSynthesisLikelihoodUnpack(value)
    if(is.null(value))do.call(metafor::llplot,c(args,list(refline=NA,lwd=1))) else {
        do.call(graphics::plot,value$axes)
        for(curve in value$curves)do.call(graphics::lines,c(list(x=value$x,y=curve$y),curve$style))
    }
    if(!length(ctx$moderators))
        graphics::abline(v=as.numeric(ctx$fit$b),col='firebrick',lwd=1.5,lty='dashed')
    graphics::mtext(if(exact).('Likelihood Distribution: OR (Non-Central Hypergeometric)') else
        .('Likelihood Distribution: GEN (Normal)'),side=3,adj=1,cex=.80,col='#3E6DA9',line=.3)
    TRUE
}

mzSynthesisBaujatPlot <- function(ctx,key,o,value=NULL) {
    . <- o$translate
    args <- list(symbol=if(o$baujatPlotSymbol=='pch')19 else o$baujatPlotSymbol,
        grid=isTRUE(o$baujatPlotGrid),col='#3E6DA9',bg='#3E6DA9',col.lab='#3E6DA9',font.lab=3)
    if(key$family!='dichotomous') {args$las <- 1;args$bty <- 'l'}
    if(is.null(value))do.call(mzSynthesisDerived,c(list(kind='baujat',fit=ctx$fit,key=key,mzTranslate=.),args)) else {
        xlab <- if(ctx$fit$method %in% c('FE','EE','CE')) {
            if(ctx$fit$int.only).('Contribution to Overall Heterogeneity') else .('Contribution to Residual Heterogeneity')
        } else .('Squared Pearson Residual')
        ylab <- if(ctx$fit$int.only).('Influence on Overall Result') else .('Influence on Fitted Value')
        graphics::plot(NA,xlim=range(value$x,na.rm=TRUE),ylim=range(value$y,na.rm=TRUE),
            xlab=xlab,ylab=ylab,col=args$col,col.lab=args$col.lab,font.lab=args$font.lab,
            las=if(key$family=='dichotomous')0 else 1,bty=if(key$family=='dichotomous')'o' else 'l')
        if(isTRUE(o$baujatPlotGrid)){graphics::grid(col='#cccccc');graphics::box(col=args$col,bty=if(key$family=='dichotomous')'o' else 'l')}
        if(o$baujatPlotSymbol=='pch')graphics::points(value$x,value$y,pch=19,col=args$col,cex=graphics::par('cex')*.8) else
            graphics::text(value$x,value$y,if(o$baujatPlotSymbol=='slab')value$slab else value$ids,
                col=args$col,cex=graphics::par('cex')*.8)
    }
    graphics::mtext(jmvcore::format(.('Baujat Plot [{measure}]'),measure=key$measure),
        side=3,adj=1,cex=.85,col='#3E6DA9',line=.3)
    TRUE
}

# Le coordinate diagnostiche native si calcolano una sola volta per modello.
# Il dispositivo nullo evita effetti sulla figura e non entra nella cache.
mzSynthesisBaujatData <- function(ctx,key,o) {
    grDevices::pdf(NULL);device <- grDevices::dev.cur()
    on.exit(grDevices::dev.off(device),add=TRUE)
    mzSynthesisDerived('baujat',ctx$fit,key,mzTranslate=o$translate,symbol='ids',grid=FALSE)
}

# Cattura solo le primitive restituite dal disegno pubblico llplot di metafor.
# La copia locale non modifica il namespace del pacchetto: griglia, densità,
# maschere, normalizzazione e stili restano esattamente quelli del motore nativo.
mzSynthesisLikelihoodData <- function(ctx,key,o) {
    . <- o$translate
    grDevices::pdf(NULL);device <- grDevices::dev.cur()
    on.exit(grDevices::dev.off(device),add=TRUE)
    axes <- NULL;xgrid <- NULL;curves <- list()
    native <- metafor::llplot;capture <- new.env(parent=environment(native))
    capture$plot <- function(...){axes <<- list(...);invisible(NULL)}
    capture$lines <- function(x,y,...) {
        if(is.null(xgrid))xgrid <<- x else if(!identical(xgrid,x))
            stop(.('Native likelihood curves do not share the expected drawing grid.'),call.=FALSE)
        curves[[length(curves)+1L]] <<- list(y=y,style=list(...));invisible(NULL)
    }
    environment(native) <- capture
    exact <- key$family=='dichotomous' && key$measure=='OR'
    args <- if(exact)c(list(measure='OR'),ctx$inputs) else list(measure='GEN',yi=ctx$yi,vi=ctx$vi)
    do.call(native,c(args,list(refline=NA,lwd=1)))
    if(is.null(axes)||!length(curves))stop(.('Native likelihood drawing data are unavailable.'),call.=FALSE)
    list(axes=axes,x=xgrid,curves=curves)
}

# Compressione senza perdita: conserva ogni bit delle coordinate native,
# limitando lo stato trasferito dal Core e salvato nel file OMV.
mzSynthesisLikelihoodPack <- function(value)list(format='native-ll-xz-1',
    vertices=sum(vapply(value$curves,function(curve)sum(is.finite(curve$y)),0)),
    payload=memCompress(serialize(value,NULL),type='xz'))

mzSynthesisLikelihoodUnpack <- function(value) {
    if(is.list(value)&&identical(value$format,'native-ll-xz-1'))
        unserialize(memDecompress(value$payload,type='xz')) else value
}

# Anche l'inviluppo QQ è un calcolo nativo simulato: il resize non deve
# ripetere la simulazione né cambiare le bande dello stesso risultato.
mzSynthesisQQData <- function(fit,mzTranslate=mzSynthesisIdentity) {
    . <- mzTranslate
    grDevices::pdf(NULL);device <- grDevices::dev.cur()
    on.exit(grDevices::dev.off(device),add=TRUE)
    points <- NULL;pointArgs <- NULL;polygon <- NULL;lines <- list();diagonal <- NULL;grid <- NULL
    native <- utils::getS3method('qqnorm','rma.uni',envir=asNamespace('metafor'))
    capture <- new.env(parent=environment(native))
    capture$qqnorm <- function(y,...) {
        args <- list(...);value <- stats::qqnorm(y,...)
        if(!identical(args$plot.it,FALSE)){points <<- value;pointArgs <<- args}
        value
    }
    capture$polygon <- function(...){polygon <<- list(...);invisible(NULL)}
    capture$lines <- function(...){lines[[length(lines)+1L]] <<- list(...);invisible(NULL)}
    capture$abline <- function(...){diagonal <<- list(...);invisible(NULL)}
    capture$grid <- function(...){grid <<- list(...);invisible(NULL)}
    environment(native) <- capture
    mzSynthesisWithSeed(20261220L,function()native(fit,grid=TRUE,seed=20261220L))
    if(is.null(points)||!length(points$x)||is.null(pointArgs))
        stop(.('Native Q-Q drawing data are unavailable.'),call.=FALSE)
    list(points=points,pointArgs=pointArgs,polygon=polygon,lines=lines,diagonal=diagonal,grid=grid)
}

mzSynthesisQQPlot <- function(value) {
    if(is.null(value))return(FALSE)
    args <- value$pointArgs
    # Titoli e limiti sono quelli del qqnorm pubblico richiamato dal motore.
    do.call(stats::qqnorm,c(list(y=value$points$y),args))
    if(length(value$polygon))do.call(graphics::polygon,value$polygon)
    for(line in value$lines)do.call(graphics::lines,line)
    if(length(value$grid)){do.call(graphics::grid,value$grid);graphics::box(bty='l')}
    if(length(value$diagonal))do.call(graphics::abline,value$diagonal)
    do.call(graphics::points,c(list(x=value$points$x,y=value$points$y),args[c('pch','col','bg')]))
    TRUE
}

# Stile Classic Metafora; la pendenza resta nella geometria standardizzata nativa.
mzSynthesisRadialPlot <- function(fit,key,o) {
    . <- o$translate
    originalMargins <- graphics::par('mar')
    transform <- mzSynthesisRadialTransform(key,o$radialPlotTransf)
    args <- list(x=fit,center=isTRUE(o$radialPlotCenter),steps=o$radialPlotSteps,
        col='#3E6DA9',col.lab='#3E6DA9',font.lab=3)
    if(is.function(transform))args$transf <- transform
    if(key$family=='dichotomous') {
        args$bg <- '#3E6DA9';args$back <- '#E8E8E8';args$cex.lab <- .9
    } else args$las <- 1
    do.call(metafor::radial,args)
    # metafor 5.0-1 ripristina mar e pty prima di restituire, cambiando plt.
    # Ricostruire la sua regione quadrata prima di aggiungere la linea al grafico.
    restored <- graphics::par(c('mar','pty','usr','plt'))
    graphics::par(mar=pmax(1,originalMargins+c(0,4,0,6)),pty='s')
    margins <- graphics::par('mai');figure <- graphics::par('fin')
    available <- figure-c(sum(margins[c(2,4)]),sum(margins[c(1,3)]))
    side <- min(available)
    center <- c((margins[2]+available[1]/2)/figure[1],
        (margins[1]+available[2]/2)/figure[2])
    graphics::par(plt=c(center[1]+c(-1,1)*side/(2*figure[1]),
        center[2]+c(-1,1)*side/(2*figure[2])))
    # radial.rma centra yi sottraendo beta; transf riguarda soltanto i tick dell'arco.
    graphics::abline(a=0,b=if(isTRUE(o$radialPlotCenter))0 else as.numeric(fit$b),
        col='firebrick',lwd=1.5,lty='dashed')
    graphics::par(restored)
    graphics::mtext(jmvcore::format(.('Radial Plot [{measure}]'),measure=key$measure),
        side=3,adj=1,cex=.85,col='#3E6DA9',line=.3)
    TRUE
}

# Stesso renderer GOSH dei sei callback Classic di Metafora.
mzSynthesisGoshPlot <- function(value,ctx,key,o) {
    . <- o$translate
    # Il fit su yi/vi ha misura GEN: correggere solo i metadati della copia grafica.
    # plot.gosh.rma ricava da measure l'etichetta dell'asse sulla scala di analisi.
    value$measure <- key$measure
    args <- list(x=value,het=o$goshPlotHet,breaks=50,col='#3E6DA9')
    if(o$goshPlotOut>0 && o$goshPlotOut<=ctx$fit$k) {
        args$out <- as.integer(o$goshPlotOut)
        args$col <- c('#3E6DA9','#E87352')
    }
    if(key$family!='dichotomous') {args$las <- 1;args$bty <- 'l'}
    do.call(graphics::plot,args)
    graphics::mtext(jmvcore::format(.('GOSH Plot [{measure}]'),measure=key$measure),
        side=3,adj=1,cex=.85,col='#3E6DA9',line=.3)
    TRUE
}

# Coordinate labbe.rma verificate: X usa ci/di (Control), Y ai/bi (Experimental).
mzSynthesisLabbePlot <- function(value,key,o) {
    . <- o$translate
    transform <- if(key$measure %in% c('OR','RR'))switch(o$labbeTransf,
        exp=exp,plogis=if(key$measure=='OR')stats::plogis,FALSE) else FALSE
    scale <- switch(key$measure,OR=if(identical(transform,exp)).('Odds') else
        if(identical(transform,stats::plogis)).('Risk (0–1)') else .('Log odds'),
        RR=if(identical(transform,exp)).('Risk (0–1)') else .('Log risk'),
        RD=.('Risk (0–1)'),AS=.('Arcsine-transformed risk'))
    metafor::labbe(value,ci=o$labbePlotCI,pi=o$labbePlotPI,
        legend=o$labbePlotLegend,grid=o$labbePlotGrid,transf=transform,
        xlab=jmvcore::format(.('{scale} (Control Group)'),scale=scale),
        ylab=jmvcore::format(.('{scale} (Experimental Group)'),scale=scale),
        col.lab='#3E6DA9',font.lab=3,col='#3E6DA9',bg='#3E6DA9')
    graphics::mtext(jmvcore::format(.('L’Abbé Plot [{measure}]'),measure=key$measure),
        side=3,adj=1,cex=.85,col='#3E6DA9',line=.3)
    TRUE
}

# Adattamento dei Classic Metafora: ordinamento condiviso con le tabelle native.
mzSynthesisLooPlotData <- function(raw,ctx,key,o)mzSynthesisSensitivityPlotData(raw,ctx,key,o,'loo')
mzSynthesisSensitivityPlotData <- function(raw,ctx,key,o,kind) {
    . <- o$translate
    rows <- mzSynthesisSensitivityRows(raw,ctx,key,kind,o,list(transform=identity))
    groups <- unique(vapply(rows,function(r)r$group,''))
    prediction <- isTRUE(o[[if(kind=='loo')'leave1outPrediction' else 'cumulativePrediction']]) && key$method!='FE'
    pitch <- if(prediction)2.2 else 1.5
    parts <- list();positions <- numeric();headers <- list();sections <- list();cursor <- 0
    fields <- c('estimate','lower','upper','p','I2','tau','tau2','piLower','piUpper')
    for(group in groups) {
        block <- rows[vapply(rows,function(r)identical(r$group,group),logical(1))]
        if(nzchar(group)) {
            cursor <- cursor+1
            headers[[length(headers)+1L]] <- list(label=group,position=cursor)
            # Una sola riga compatta per il titolo, indipendente dalle due righe CI/PI.
            cursor <- cursor+1.25-pitch
        }
        q <- if(!nzchar(group)) {
            if(kind=='loo')attr(raw,'pooled') else list(estimate=as.numeric(ctx$fit$b))
        } else {
            index <- match(group,vapply(ctx$groups,`[[`,'','group'))
            if(!is.na(index))ctx$groups[[index]] else NULL
        }
        if(!is.null(q) && kind=='loo') {
            if(is.null(q[['tau',exact=TRUE]]))q$tau <- sqrt(q$tau2)
            q$study <- if(nzchar(group)).('Original subgroup estimate') else .('Original Pooled Estimate')
        }
        sections[[length(sections)+1L]] <- list(start=length(positions)+1L,
            end=length(positions)+length(block),estimate=if(is.null(q))NA_real_ else q$estimate)
        records <- c(block,if(!is.null(q) && kind=='loo')list(q))
        parts[[length(parts)+1L]] <- do.call(rbind,lapply(seq_along(records),function(i) {
            r <- records[[i]]
            values <- lapply(fields,function(n)if(is.null(r[[n]]))NA_real_ else as.numeric(r[[n]]))
            names(values) <- fields
            data.frame(label=r$study,as.data.frame(values),summary=i>length(block))
        }))
        positions <- c(positions,cursor+pitch*seq_along(block));cursor <- cursor+pitch*length(block)
        if(!is.null(q) && kind=='loo') {cursor <- cursor+pitch+.4;positions <- c(positions,cursor)}
        cursor <- cursor+1.8
    }
    y <- cursor+1-positions
    headers <- lapply(headers,function(h)list(label=h$label,y=cursor+1-h$position))
    # forest.default colloca titolo e separatore a ylim[2]-1 e ylim[2]-2.
    # Riservare lo spazio SOPRA il primo titolo di sottogruppo, non sopra il primo studio.
    ylim <- c(0,max(c(y,vapply(headers,`[[`,0,'y')))+4)
    list(rows=do.call(rbind,parts),y=y,piY=y-.95,headers=headers,ylim=ylim,
        height=max(750L,as.integer(ceiling(diff(ylim)*15+150))),
        sections=sections,
        prediction=prediction,common=key$method=='FE',
        model=paste0(if(key$method=='FE').('Common-effect model') else .('Random-effects model'),
            ' [',key$method,']'))
}

mzSynthesisLooPlot <- function(raw,ctx,key,o)mzSynthesisSensitivityPlot(raw,ctx,key,o,'loo')
mzSynthesisSensitivityPlot <- function(raw,ctx,key,o,kind) {
    . <- o$translate
    data <- mzSynthesisSensitivityPlotData(raw,ctx,key,o,kind);r <- data$rows
    display <- mzSynthesisDisplay(key$measure,o$backTransform,o$translate)
    trans <- display$transform
    fmt <- function(x,id='estimate')vapply(x,function(value) {
        if(!is.finite(value))return('\u2014')
        if(id=='p')return(if(value<.001)'< .001' else sprintf('%.3f',value))
        sprintf(if(id %in% c('tau','tau2'))'%.4f' else if(id=='I2')'%.1f' else '%.3f',value)
    },'')
    lo <- trans(r$lower);hi <- trans(r$upper)
    columns <- cbind(paste0(fmt(trans(r$estimate)),' [',fmt(pmin(lo,hi)),', ',fmt(pmax(lo,hi)),']'),
        fmt(r$p,'p'),fmt(r$I2*100,'I2'),fmt(r$tau,'tau'),fmt(r$tau2,'tau2'))
    shortScale <- if(display$active)display$scale else switch(key$measure,
        OR=.('Log OR'),RR=.('Log RR'),ROM=.('Log ratio of means'),display$scale)
    labels <- list(paste0(shortScale,' [',key$level,'% CI]'),
        .('p-value'),quote(I^2~'(%)'),quote(tau),quote(tau^2))
    widths <- c(55,51,54,54)
    if(data$common) {columns <- columns[,1:3,drop=FALSE];labels <- labels[1:3];widths <- widths[1:2]}
    bounds <- c(r$lower,r$upper,if(data$prediction)c(r$piLower,r$piUpper))
    bounds <- bounds[is.finite(bounds)];if(!length(bounds))return(FALSE)
    axis <- range(pretty(range(bounds),n=4));unit <- diff(axis)/310
    labelWidth <- min(320,max(210,nchar(r$label)*6+42))
    ends <- 188+c(0,cumsum(widths))
    limits <- c(axis[1]-unit*(labelWidth+20),axis[2]+unit*(utils::tail(ends,1)+20))
    args <- list(x=r$estimate,ci.lb=r$lower,ci.ub=r$upper,rows=data$y,
        slab=ifelse(r$summary,'',r$label),annotate=FALSE,
        header=if(kind=='loo').('Study omitted') else .('Study added'),
        alim=axis,xlim=limits,ylim=data$ylim,xlab=display$scale,
        atransf=if(display$active)trans else FALSE,psize=1,
        pch=ifelse(r$summary,NA_integer_,15L),col='#3e6da9',
        ilab=columns,ilab.xpos=axis[2]+unit*ends,ilab.pos=2,
        ilab.lab=as.expression(labels),cex=.95,refline=NA_real_)
    if(isTRUE(o[[if(kind=='loo')'leave1outShade' else 'cumulativeShade']])) {
        selected <- which(!r$summary&cumsum(!r$summary)%%2L==1L)
        # forest.default ombreggia una fascia alta un'unita per coordinata:
        # le due fasce adiacenti coprono entrambe le righe dello stesso studio.
        args$shade <- if(data$prediction)as.vector(rbind(data$y[selected],data$piY[selected])) else data$y[selected]
        args$colshade <- '#e5e5e5'
    }
    previous <- options(na.action='na.pass');on.exit(options(previous),add=TRUE)
    if(kind=='cumulative' && data$common) {
        margins <- graphics::par('mar');on.exit(graphics::par(mar=margins),add=TRUE)
        graphics::par(mar=margins+c(1.5,0,0,0))
    }
    do.call(metafor::forest,args)
    for(header in data$headers)graphics::text(limits[1],header$y,header$label,pos=4,col='#3e6da9',font=2,cex=.85)
    if(kind=='cumulative') {
        for(section in data$sections)if(is.finite(section$estimate))
            graphics::segments(section$estimate,data$y[section$end]-.55,
                section$estimate,data$y[section$start]+.5,lty=2)
        graphics::mtext(data$model,side=1,line=4,adj=0,cex=.75,font=2)
    }
    pooled <- which(r$summary);starts <- c(1L,utils::head(pooled,-1L)+1L)
    for(j in seq_along(pooled)) {
        i <- pooled[j]
        if(is.finite(r$estimate[i])) {
            graphics::segments(r$estimate[i],data$y[i]-.55,r$estimate[i],data$y[starts[j]]+.5,col='#e87352',lty=2)
            metafor::addpoly(r$estimate[i],ci.lb=r$lower[i],ci.ub=r$upper[i],rows=data$y[i],
                annotate=FALSE,mlab='',col='#e87352',border='#e87352',cex=.95)
        }
        graphics::text(limits[1],data$y[i],r$label[i],pos=4,font=2,cex=.95)
        graphics::text(limits[1],data$y[i]-.95,data$model,pos=4,col='#666666',cex=.75)
    }
    if(data$prediction) {
        valid <- is.finite(r$piLower)&is.finite(r$piUpper)
        graphics::segments(r$piLower[valid],data$piY[valid],r$piUpper[valid],data$piY[valid],col='#507980',lwd=2)
        a <- trans(r$piLower[valid]);b <- trans(r$piUpper[valid])
        graphics::text(args$ilab.xpos[1],data$piY[valid],
            paste0('PI [',fmt(pmin(a,b)),', ',fmt(pmax(a,b)),']'),pos=2,col='#507980',cex=.85)
    }
    if(data$common)graphics::mtext(.('Common-effect model: tau-squared and tau are not estimated.'),
        side=1,line=if(kind=='cumulative')5 else 4,adj=0,cex=.65,col='#666666')
    TRUE
}

# Unione dei menu dei sei modelli originali; le inverse restano sulla scala pertinente.
mzSynthesisRadialTransform <- function(key,choice) {
    allowed <- switch(key$family,correlations=if(key$measure=='ZCOR')'ztor',
        reliability=switch(key$measure,AHW='iahw',ABT='iabt'),
        dichotomous=if(key$measure %in% c('OR','RR','PETO'))'exp',
        means=if(key$measure=='ROM')'exp',singleMean=if(key$measure=='MNLN')'exp',generic=if(key$measure=='GEN')c('exp','ilogit','ztor') else
            switch(key$measure,OR='exp',RR='exp',ZCOR='ztor',PLO='ilogit'),
        proportions=switch(key$measure,PLN='exp',PLO='ilogit',PAS='iarcsin',PRZ='iprobit'))
    if(!choice %in% allowed)return(FALSE)
    switch(choice,exp=exp,ztor=metafor::transf.ztor,iahw=metafor::transf.iahw,
        iabt=metafor::transf.iabt,ilogit=metafor::transf.ilogit,
        iarcsin=metafor::transf.iarcsin,iprobit=metafor::transf.iprobit,FALSE)
}
