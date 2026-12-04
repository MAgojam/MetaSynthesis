# Percorso Classic con moderatori, adattato da mzForestPlotAll in Metafora.
# Le tre linee sono descrittive degli effetti osservati, non stime aggiustate.
mzSynthesisForestReferences <- function(fit,mzTranslate=mzSynthesisIdentity) {
    . <- mzTranslate
    if(isTRUE(fit$int.only))return(NULL)
    keep <- is.finite(fit$yi) & is.finite(fit$vi) & fit$vi>0
    yi <- fit$yi[keep];vi <- fit$vi[keep]
    if(!length(yi))return(NULL)
    w <- min(vi)/vi
    centre <- sum(w*yi)/sum(w)
    spread <- sqrt(sum(w*(yi-centre)^2)/sum(w))
    list(values=c(centre-spread,centre,centre+spread),
        colours=c('#98A2B3','#3E6DA9','#98A2B3'),
        prefixes=c(.('Blue:'),.('Descriptive only:')),
        notes=c(.('inverse-variance weighted mean; grey: mean +/- weighted SD (effects on the analysis scale).'),
                .('not moderator-adjusted effects, confidence limits or prediction limits.')))
}

# Il wrapping usa le misure del device corrente, anche per le traduzioni.
mzSynthesisForestWrap <- function(text,width,cex,font=1) {
    lines <- character()
    for(paragraph in text) {
        words <- strsplit(paragraph,' ',fixed=TRUE)[[1]];line <- ''
        for(word in words) {
            candidate <- if(nzchar(line))paste(line,word) else word
            if(nzchar(line) && graphics::strwidth(candidate,units='inches',cex=cex,font=font)>width) {
                lines <- c(lines,line);line <- word
            } else line <- candidate
        }
        if(nzchar(line))lines <- c(lines,line)
    }
    lines
}

mzSynthesisForestReferenceNotes <- function(references,width,cex) {
    out <- list(prefix=character(),body=character(),indent=numeric())
    for(i in seq_along(references$notes)) {
        prefix <- references$prefixes[i]
        indent <- graphics::strwidth(prefix,units='inches',cex=cex,font=2)+
            graphics::strwidth(' ',units='inches',cex=cex)
        lines <- mzSynthesisForestWrap(references$notes[i],width-indent,cex)
        out$prefix <- c(out$prefix,c(prefix,rep('',length(lines)-1L)))
        out$body <- c(out$body,lines);out$indent <- c(out$indent,rep(indent,length(lines)))
    }
    out
}

# Riserva il footer nel margine, senza righe pooled vuote né setSize dell'Image.
mzSynthesisForestModeratorPrepare <- function(args,context,robLayout=NULL,mzTranslate=mzSynthesisIdentity) {
    . <- mzTranslate
    references <- mzSynthesisForestReferences(context$fit,mzTranslate)
    if(is.null(references))return(NULL)
    cex <- args$cex
    margins <- graphics::par('mar')
    lineIn <- graphics::par('cin')[2]*graphics::par('mex')
    effectiveMargins <- pmax(margins-c(0,3,1,1),0)
    width <- graphics::par('fin')[1]-sum(effectiveMargins[c(2,4)])*lineIn
    height <- max(graphics::strheight('Mg',units='inches',cex=cex,font=1),
        graphics::strheight('Mg',units='inches',cex=cex,font=2))
    leading <- max(height*1.45,.12);gap <- max(height*.65,.06)
    notes <- mzSynthesisForestReferenceNotes(references,width-.15,cex)
    fit <- context$fit
    stats <- mzSynthesisForestHeterogeneity(fit$tau2,fit$I2,fit$QE,fit$k-fit$p,fit$QEp,
        fit$method,mzTranslate=mzTranslate)
    statsLines <- length(mzSynthesisForestWrap(stats,max(.6,width*.20),cex))+
        length(mzSynthesisForestWrap(.('Residual heterogeneity'),max(.6,width*.20),cex,2))
    # .setlab è il generatore usato da forest.rma nella 5.0-1 verificata.
    title <- if(is.null(args$xlab))utils::getFromNamespace('.setlab','metafor')(
        args$x$measure,deparse(FALSE),deparse(args$atransf),gentype=1) else args$xlab
    labelCex <- args$cex.lab;axisCex <- args$cex.axis
    titleHeight <- max(graphics::strheight(title,units='inches',cex=labelCex))
    axisDepth <- max((graphics::par('mgp')[1]-.5)*lineIn+titleHeight,
        graphics::par('mgp')[2]*lineIn+graphics::strheight('Mg',units='inches',cex=axisCex))+.25*lineIn
    # Due distacchi distinti: row 0 → titolo residuo e blocco superiore → note.
    reserve <- max(axisDepth,statsLines*leading)+2*gap+length(notes$body)*leading+.15
    margins[1] <- (reserve+if(is.null(robLayout))0 else robLayout$heightIn)/lineIn
    graphics::par(mar=margins)
    args$ylim[1] <- -.25
    args$refline <- NA_real_
    args$xlab <- ''
    list(args=args,references=references,stats=stats,title=title,cex=cex,
        height=height,leading=leading,gap=gap,lineIn=lineIn,axisDepth=axisDepth,
        labelCex=labelCex,axisCex=axisCex,margins=pmax(margins-c(0,3,1,1),0))
}

mzSynthesisForestModeratorDraw <- function(plan,plotted,args,mzTranslate=mzSynthesisIdentity) {
    . <- mzTranslate
    ref <- plan$references
    order <- c(1L,3L,2L)
    # Come i riferimenti nativi forest.rma: termina sul bordo dell'asse X, sotto row 0.
    graphics::segments(x0=ref$values[order],x1=ref$values[order],y0=graphics::par('usr')[3],
        y1=plotted$ylim[2]-(args$top-1),col=ref$colours[order],lty='dotted',lwd=c(.8,.8,1.4))
    x <- min(plotted$textpos)+graphics::strwidth('M',cex=plan$cex)*.5
    left <- graphics::grconvertX(x,'user','inches')
    bottom <- graphics::grconvertY(graphics::par('usr')[3],'user','inches')
    top <- graphics::grconvertY(0,'user','inches')
    ticks <- plotted$at
    if(is.function(args$atransf))ticks <- args$atransf(ticks)
    tickLabels <- format(ticks,digits=8,trim=TRUE)
    halfTick <- max(graphics::strwidth(tickLabels,units='inches',cex=plan$axisCex))*.5
    axisLeft <- graphics::grconvertX(min(plotted$at),'user','inches')-halfTick
    width <- axisLeft-plan$gap-left
    if(width<=graphics::strwidth('heterogeneity',units='inches',cex=plan$cex))
        stop(.('Increase the forest figure width using the native resize handle to display residual heterogeneity.'),call.=FALSE)
    header <- mzSynthesisForestWrap(.('Residual heterogeneity'),width,plan$cex,2)
    stats <- mzSynthesisForestWrap(plan$stats,width,plan$cex)
    labels <- c(header,stats);fonts <- c(rep(2L,length(header)),rep(1L,length(stats)))
    residualTop <- top-plan$gap
    centres <- residualTop-plan$height/2-(seq_along(labels)-1)*plan$leading
    graphics::text(x=x,y=graphics::grconvertY(centres,'inches','user'),labels=labels,
        adj=c(0,.5),cex=plan$cex,font=fonts,xpd=TRUE)
    residualBottom <- min(centres)-plan$height/2
    notes <- mzSynthesisForestReferenceNotes(ref,graphics::par('pin')[1]-
        (left-graphics::grconvertX(graphics::par('usr')[1],'user','inches'))-.08,plan$cex)
    noteTop <- min(bottom-plan$axisDepth,residualBottom)-plan$gap
    tickBottom <- bottom-(graphics::par('mgp')[2]+.35)*plan$lineIn-
        graphics::strheight('Mg',units='inches',cex=plan$axisCex)/2
    titleHeight <- max(graphics::strheight(plan$title,units='inches',cex=plan$labelCex))
    titleCentre <- (tickBottom+noteTop)/2
    if(tickBottom-noteTop<=titleHeight)
        stop(.('Increase the forest figure height using the native resize handle to display the axis title and notes.'),call.=FALSE)
    graphics::text(x=mean(range(plotted$at)),y=graphics::grconvertY(titleCentre,'inches','user'),
        labels=plan$title,adj=c(.5,.5),cex=plan$labelCex,xpd=TRUE)
    noteCentres <- noteTop-plan$height/2-(seq_along(notes$body)-1)*plan$leading
    noteBottom <- min(noteCentres)-plan$height/2
    figureBottom <- graphics::par('fig')[3]*grDevices::dev.size('in')[2]
    if(noteBottom<figureBottom+.05)
        stop(.('Increase the forest figure width or height using the native resize handle to display the footer notes.'),call.=FALSE)
    first <- nzchar(notes$prefix)
    graphics::text(x=x,y=graphics::grconvertY(noteCentres[first],'inches','user'),
        labels=notes$prefix[first],adj=c(0,.5),cex=plan$cex,font=2,xpd=TRUE)
    graphics::text(x=graphics::grconvertX(left+notes$indent,'inches','user'),
        y=graphics::grconvertY(noteCentres,'inches','user'),labels=notes$body,
        adj=c(0,.5),cex=plan$cex,font=1,xpd=TRUE)
    # Geometria misurabile dai test, senza stato o opzioni aggiuntive nel modulo.
    invisible(list(heterogeneity=list(top=residualTop,row0=top,bottom=residualBottom,left=left,
        right=left+max(vapply(seq_along(labels),function(i)graphics::strwidth(labels[i],
            units='inches',cex=plan$cex,font=fonts[i]),numeric(1)))),
        axis=list(left=axisLeft,tickBottom=tickBottom),title=list(centre=titleCentre,height=titleHeight),
        notes=list(top=noteTop,bottom=noteBottom),figureBottom=figureBottom))
}
