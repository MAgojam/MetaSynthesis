# Rendering metafor: riceve contesto e dimensioni dal ciclo nativo jamovi.
mzSynthesisForestLayout <- function(context, level, measure='GEN', backTransform=FALSE,
                              mzTranslate=mzSynthesisIdentity, options=NULL) {
    if(is.null(context))return(FALSE)
    ctx <- context
    display <- mzSynthesisDisplay(measure,backTransform,mzTranslate)
    mzAxis <- if(display$active)display$transform else FALSE
    # Il fit su yi/vi conserva GEN: il renderer deve conoscere la misura degli studi.
    # La copia locale lascia intatta la cache statistica e usa le etichette native metafor.
    plotFit <- ctx$fit
    plotFit$measure <- measure
    args <- list(x=plotFit,slab=ctx$labels,atransf=mzAxis,xlab=display$scale,
        col='black',border='black',header=TRUE,top=4)
    if(!is.null(options)) {
        o <- options
        hasYear <- !is.na(ctx$year) & nzchar(ctx$year)
        args$slab[hasYear] <- paste0(ctx$labels[hasYear],' (',ctx$year[hasYear],')')
        args$addfit <- isTRUE(o$addfit) && !length(ctx$moderators)
        args$addpred <- args$addfit && isTRUE(o$addpred) && o$method!='FE'
        # Intervallo nativo a linea: nessun selettore di stile nel nuovo tab Forest.
        if(args$addpred)args$predstyle <- 'line'
        args$showweights <- o$showweights
        if(isTRUE(o$shadeRows)) {args$shade <- 'zebra';args$colshade <- '#e5e5e5'}
        args$pch <- c(eSquare=0,eCircle=1,eTriangle=2,eDiamond=5,bSquare=15,
            bCircle=16,bTriangle=17,bDiamond=18)[[o$pchForest]]
        args$steps <- o$steps
        args$ylim <- c(-4,length(ctx$yi)+4)
        if(nzchar(o$xAxisTitle))args$xlab <- o$xAxisTitle
        ordering <- mzSynthesisForestOrder(ctx,o,mzTranslate)
        # do.call interpreta il vettore come valori: i ranghi conservano l'ordine deciso.
        orderRanks <- integer(length(ctx$yi));orderRanks[ordering$indices] <- seq_along(orderRanks)
        args$order <- orderRanks
    }
    if(inherits(ctx$fit,'rma.glmm')) {
        args$psize <- 1;args$showweights <- FALSE;args$addpred <- FALSE
    }
    groups <- list()
    if(length(ctx$grouping) && !is.null(options)) {
        mzGroup <- ordering$labels
        levels <- ordering$groups
        # Stesse riserve di mzForestPlotAll: summary, eterogeneità, etichetta e gap.
        total <- length(ctx$yi)+4*length(levels)-1
        positions <- numeric();cursor <- total
        for(group in levels) {
            n <- sum(mzGroup==group)
            groups[[length(groups)+1L]] <- list(name=group,header=cursor,
                summary=cursor-n-1,heterogeneity=cursor-n-2)
            positions <- c(positions,cursor-seq_len(n))
            cursor <- cursor-n-4
        }
        args$order <- orderRanks;args$rows <- positions
        args$ylim <- c(-4,total+4)
        if(!isTRUE(o$shadeRows)) {
            args$shade <- vapply(groups,`[[`,numeric(1),'header')
            args$colshade <- if(isTRUE(o$ordSubgr))'#FFF3E0' else '#E3F2FD'
        }
        args$addfit <- FALSE;args$addpred <- FALSE;args$predstyle <- NULL
    }
    list(args=args,groups=groups,axis=mzAxis)
}

# Il titolo nativo usa la stessa area orizzontale dei bordi del Forest, incluso il RoB.
# Cambia soltanto il margine destro durante title(); ripristina subito la geometria.
mzSynthesisForestMainTitle <- function(text,margins,robLayout=NULL) {
    if(is.null(text) || !nzchar(text))return(invisible(NULL))
    old <- graphics::par('mar');on.exit(graphics::par(mar=old),add=TRUE)
    if(!is.null(robLayout)) {
        lineIn <- graphics::par('cin')[2]*graphics::par('mex')
        margins[4] <- margins[4]-(robLayout$widthIn-.08)/lineIn
    }
    graphics::par(mar=margins)
    graphics::title(main=text,adj=.5)
    # title usa plt/fig aggiornati; la trasformazione usr resta quella del Forest già disegnato.
    figure <- graphics::par('fig');plot <- graphics::par('plt')
    invisible(list(boundsIn=(figure[1]+plot[1:2]*diff(figure[1:2]))*grDevices::dev.size('in')[1]))
}

mzSynthesisForest <- function(context,level,measure='GEN',backTransform=FALSE,
                             mzTranslate=mzSynthesisIdentity,options=NULL,rob=NULL) {
    . <- mzTranslate
    if(is.null(context))return(FALSE)
    options <- mzSynthesisEffectiveOptions(options,context)
    ctx <- context
    robLayout <- NULL
    if(length(ctx$moderators) || !is.null(rob)) {
        old <- graphics::par(no.readonly=TRUE);on.exit(graphics::par(old),add=TRUE)
    }
    if(!is.null(rob)) {
        robLayout <- mzSynthesisRobLayout(rob,mzTranslate)
        margins <- graphics::par('mar');lineIn <- graphics::par('cin')[2]*graphics::par('mex')
        margins[4] <- margins[4]+robLayout$widthIn/lineIn
        margins[1] <- margins[1]+robLayout$heightIn/lineIn
        size <- grDevices::dev.size('in')
        if(size[1]-sum(margins[c(2,4)])*lineIn<1.5 || size[2]-sum(margins[c(1,3)])*lineIn<1)
            stop(.('Increase the forest figure size using the native resize handle to display risk-of-bias domains.'),call.=FALSE)
        graphics::par(mar=margins)
    }
    layout <- mzSynthesisForestLayout(ctx,level,measure,backTransform,mzTranslate,options)
    args <- layout$args;groups <- layout$groups;mzAxis <- layout$axis
    if(length(groups)) {
        # Il cex automatico di metafor conta gli studi, non le righe vuote dei sottogruppi.
        rowHeight <- graphics::par('pin')[2]/diff(args$ylim)
        args$cex <- min(1,.8*rowHeight/graphics::strheight('M',units='inches',cex=1))
    }
    columns <- if(!is.null(options))mzSynthesisForestColumns(ctx,options,mzTranslate) else NULL
    if(!is.null(columns))args <- mzSynthesisForestGeometry(args,columns,args$slab,ctx,robLayout)$args
    moderator <- if(length(ctx$moderators))mzSynthesisForestModeratorPrepare(args,ctx,robLayout,mzTranslate) else NULL
    if(!is.null(moderator))args <- moderator$args
    actualMargins <- if(is.null(moderator))pmax(graphics::par('mar')-c(0,3,1,1),0) else moderator$margins
    drawArgs <- args
    glmm <- inherits(ctx$fit,'rma.glmm')
    if(glmm) {
        # forest.rma requests rma.uni-style predictive bounds from GLMM fits.
        # Draw the descriptive study effects with forest.default, then add only
        # the native fitted mean and its native CI; no GLMM PI or weights.
        drawArgs$x <- ctx$yi;drawArgs$vi <- ctx$vi;drawArgs$level <- level
        drawArgs$addfit <- drawArgs$addpred <- drawArgs$border <- NULL
        drawArgs$header <- c(.('Study'),paste0(mzSynthesisDisplay(measure,backTransform,.)$scale,
            ' [',level,'% CI]'))
    }
    plotted <- do.call(metafor::forest,drawArgs)
    # forest.rma ripristina mar all'uscita: riattiva la regione usata per il disegno.
    if(!is.null(moderator) || !is.null(rob))graphics::par(mar=actualMargins)
    # Delimita sempre l'area degli studi: metafor omette row 0 senza addfit globale.
    if(!isTRUE(args$addfit) || length(groups) || length(ctx$moderators))
        graphics::segments(plotted$xlim[1],0,plotted$xlim[2],0)
    if(length(groups)) {
        left <- min(plotted$textpos)
        groupColor <- if(isTRUE(options$ordSubgr))'#FFF3E0' else '#E3F2FD'
        plotted$mzHeaderShading <- list(col=groupColor)
        for(group in groups) {
            if(isTRUE(options$shadeRows))graphics::rect(plotted$xlim[1],group$header-.5,
                plotted$xlim[2],group$header+.5,col=groupColor,border=NA)
            graphics::text(left,group$header,paste0(options$subgroup,': ',group$name),
                pos=4,font=4,cex=plotted$cex)
            summary <- Filter(function(r)identical(r$group,group$name),ctx$groups)
            if(length(summary)) {
                r <- summary[[1]]
                if(!length(ctx$moderators) && isTRUE(options$addfit)) {
                    # Limiti PI già in cache: nessuna stima durante il callback Image.
                    pred <- isTRUE(options$addpred) && options$method!='FE'
                    metafor::addpoly(r$estimate,ci.lb=r$lower,ci.ub=r$upper,
                        pi.lb=if(pred)r$piLower else NULL,pi.ub=if(pred)r$piUpper else NULL,
                        rows=group$summary,atransf=mzAxis,mlab='',predstyle='line',
                        col=groupColor,border='black',cex=plotted$cex)
                    graphics::text(left,group$summary,.('Summary'),pos=4,font=4,cex=plotted$cex)
                }
                graphics::text(left,group$heterogeneity,
                    mzSynthesisForestHeterogeneity(r$tau2,100*r$I2,r$Q,if(length(r$Qdf))r$Qdf else r$k-1,r$Qp,
                        options$method,mzTranslate=mzTranslate),pos=4,font=4,cex=plotted$cex*.8)
            }
        }
        if(isTRUE(options$addfit) && !length(ctx$moderators) && mzSynthesisUnivariate(ctx))metafor::addpoly(ctx$fit,row=-1,
            atransf=mzAxis,addpred=isTRUE(options$addpred) && options$method!='FE',
            predstyle='line',
            col='black',border='black',cex=plotted$cex)
    }
    if((glmm || (!mzSynthesisUnivariate(ctx) && length(groups))) &&
       isTRUE(options$addfit) && !length(ctx$moderators))metafor::addpoly(
        as.numeric(ctx$fit$b),ci.lb=ctx$fit$ci.lb,ci.ub=ctx$fit$ci.ub,row=-1,
        atransf=mzAxis,mlab=if(options$method=='FE').('Fixed-Effects Model') else .('Random-Effects Model'),col='black',border='black',cex=plotted$cex)
    if(!is.null(columns))mzSynthesisForestAnnotations(columns,ctx,args,plotted,groups,options,mzTranslate)
    footer <- if(!is.null(moderator))mzSynthesisForestModeratorDraw(moderator,plotted,args,mzTranslate) else NULL
    if(!is.null(rob))mzSynthesisRobDraw(rob,robLayout,ctx,args,plotted,mzTranslate,groups,footer)
    if(!is.null(options))mzSynthesisForestMainTitle(options$mainTitle,actualMargins,robLayout)
    TRUE
}

mzSynthesisFunnel <- function(context, level, mzTranslate=mzSynthesisIdentity,
                              measure='GEN', backTransform=FALSE, options=NULL) {
    . <- mzTranslate
    if(is.null(context))return(FALSE)
    ctx <- context
    display <- mzSynthesisDisplay(measure,backTransform && !length(ctx$moderators),mzTranslate)
    # Il funnel con moderatori mostra residui: non retrotrasformarli come effetti.
    args <- list(x=ctx$fit,xlab=if(length(ctx$moderators)).('Residual effect — analysis scale') else display$scale,
        atransf=if(display$active)display$transform else FALSE,col='#3e6da9',pch=19)
    if(!is.null(options)) {
        axis <- options$yaxis
        if(isTRUE(options$yaxisInv))axis <- switch(axis,sei='seinv',vi='vinv',ni='ninv',sqrtni='sqrtninv',axis)
        args$yaxis <- axis
        if(options$enhanceFunnel && options$yaxis %in% c('sei','vi')) {
            args$level <- c(90,95,99);args$shade <- c('white','#dce5ef','#b8c9dd')
            args$refline <- 0
            args$legend <- TRUE
        }
    }
    do.call(metafor::funnel,args)
    TRUE
}

