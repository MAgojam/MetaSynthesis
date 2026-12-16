# RoB Classic di Metafora: giudizi forniti dall'utente, separati dal fit numerico.
mzSynthesisForestState <- function(image,key) {
    if(identical(image$state,key))return(invisible(FALSE))
    # robDomains non è una dipendenza incondizionata dell'immagine. Cambiano
    # percorso e oggetto grafico soltanto se cambiano le annotazioni effettive.
    if(!identical(image$state$rob,key$rob) || !identical(image$state$renderVersion,key$renderVersion)) {
        mzSynthesisInvalidateImage(image)
    }
    image$setState(key)
    invisible(TRUE)
}

mzSynthesisRobCollect <- function(context, options, data,requested=isTRUE(options$forestRobShow)) {
    if(!isTRUE(requested) || !options$modelType %in% c('dichotomous','means','singleMean','generic') ||
       !length(options$robDomains))return(NULL)
    . <- options$translate
    variables <- options$robDomains
    if(length(variables)>6L)stop(.('Select at most six risk-of-bias domains.'),call.=FALSE)
    if(is.null(data) || !all(variables %in% names(data)))
        stop(.('Risk-of-bias ratings are unavailable for the selected dataset columns.'),call.=FALSE)
    mzClassify <- function(x) {
        if(is.na(x))return('na')
        value <- gsub('\\s+',' ',tolower(trimws(as.character(x))))
        if(grepl('^(low|l|yes|\\+|1|low risk( of bias)?)$',value))return('low')
        if(grepl('^(high|h|no|-|3|high risk( of bias)?)$',value))return('high')
        if(grepl('^(unclear|some concerns?|moderate|u|\\?|2|unclear risk( of bias)?)$',value))return('unclear')
        'na'
    }
    values <- lapply(variables,function(name)
        unname(vapply(data[[name]][context$rows],mzClassify,character(1))))
    escape <- function(x) {
        for(pair in list(c('&','&amp;'),c('<','&lt;'),c('>','&gt;'),c('"','&quot;')))
            x <- gsub(pair[1],pair[2],x,fixed=TRUE)
        x
    }
    notes <- character()
    for(i in seq_along(variables)) {
        raw <- as.character(data[[variables[i]]][context$rows])
        unknown <- values[[i]]=='na' & !is.na(raw) & nzchar(trimws(raw))
        if(any(unknown))notes <- c(notes,jmvcore::format(
            .('Risk of bias: {count} unrecognised values in {domain} are shown as missing (examples: {values}).'),
            count=sum(unknown),domain=escape(variables[i]),
            values=escape(paste(utils::head(unique(raw[unknown]),3L),collapse=', '))))
    }
    list(names=variables,values=values,sourceRows=context$rows,notes=notes)
}

mzSynthesisRobLayout <- function(rob, mzTranslate=mzSynthesisIdentity) {
    . <- mzTranslate
    variables <- rob$names;headings <- variables
    overall <- which(tolower(trimws(variables))=='overall')
    if(length(overall)==1L && !any(tolower(variables[-overall])=='oa'))headings[overall] <- 'OA'
    else overall <- integer()
    for(i in which(nchar(headings,type='width')>9L)) {
        heading <- paste0('R',i)
        while(heading %in% headings[-i])heading <- paste0('R',heading)
        headings[i] <- heading
    }
    full <- variables
    if(length(overall))full[overall] <- .('Overall risk of bias')
    keyed <- headings!=variables
    mapping <- if(any(keyed))paste(paste0(headings[keyed],' = ',full[keyed]),collapse='; ') else ''
    mapping <- gsub('(.{60})','\\1 ',mapping,perl=TRUE)
    lines <- if(nzchar(mapping))strwrap(mapping,width=70) else character()
    widths <- pmax(.30,(nchar(headings,type='width')*.095+.16)*.85)
    gapsBefore <- rep(0,length(variables))
    if(length(overall) && overall>1L)gapsBefore[overall] <- .08
    list(headings=headings,widths=widths,gapsBefore=gapsBefore,
         widthIn=max(1.1,sum(widths)+sum(gapsBefore)+.32),
         mappingLines=lines,heightIn=.55+.22*length(lines))
}

# Le posizioni provengono dal renderer metafor; gli ID restano indici, non etichette.
mzSynthesisRobRows <- function(context, forestArgs, plotted, mzTranslate=mzSynthesisIdentity) {
    . <- mzTranslate
    order <- if(is.null(forestArgs$order))seq_along(context$yi) else base::order(forestArgs$order)
    rows <- if(is.null(forestArgs$rows))rev(seq_along(context$yi)) else forestArgs$rows
    result <- list(index=rev(order),rows=rev(rows))
    if(!isTRUE(all.equal(as.numeric(result$rows),as.numeric(plotted$rows))))
        stop(.('Risk-of-bias rows do not match the native forest plot.'),call.=FALSE)
    result
}

mzSynthesisRobDraw <- function(rob, layout, context, args, plotted,
                               mzTranslate=mzSynthesisIdentity,groups=list(),footer=NULL) {
    . <- mzTranslate
    positions <- mzSynthesisRobRows(context,args,plotted,mzTranslate)
    colors <- c(low='#1a9850',unclear='#eca038',high='#c0392b',na='#bbbbbb')
    marks <- c(low='+',unclear='?',high='-',na='')
    right <- graphics::grconvertX(graphics::par('usr')[2],'user','inches')
    centers <- right+(layout$widthIn-sum(layout$widths)-sum(layout$gapsBefore))/2+
        cumsum(layout$widths+layout$gapsBefore)-layout$widths/2
    xpos <- graphics::grconvertX(centers,'inches','user')
    # Stessa quota del bordo superiore nativo e delle intestazioni degli studi.
    top <- plotted$ylim[2]-(args$top-1)
    headerY <- top+1
    old <- graphics::par(xpd=NA);on.exit(graphics::par(old),add=TRUE)
    panelRight <- graphics::grconvertX(right+layout$widthIn-.08,'inches','user')
    if(identical(args$shade,'zebra')) {
        selected <- seq_along(positions$rows) %% 2L == 1L
        graphics::rect(plotted$xlim[2],positions$rows[selected]-.5,panelRight,
            positions$rows[selected]+.5,col=args$colshade,border=NA)
    }
    if(length(groups)) {
        rows <- vapply(groups,`[[`,numeric(1),'header')
        graphics::rect(plotted$xlim[2],rows-.5,panelRight,rows+.5,
            col=plotted$mzHeaderShading$col,border=NA)
    }
    cex <- plotted$cex
    graphics::text(mean(range(xpos)),headerY+1,.('Risk of bias'),font=2,cex=cex)
    graphics::text(xpos,headerY,layout$headings,font=2,cex=cex)
    graphics::segments(plotted$xlim[2],top,panelRight,top)
    # Row 0 chiude sempre anche il RoB, semplice o raggruppato, con/senza moderatori.
    graphics::segments(plotted$xlim[2],0,panelRight,0)
    mzDraw <- function(x,y,values,rowHeight=NULL) {
        radius <- graphics::strheight('M',units='inches',cex=cex)*.82
        if(!is.null(rowHeight))radius <- min(radius,rowHeight*.4)
        graphics::symbols(x,y,circles=rep(1,length(values)),inches=radius,add=TRUE,
            bg=unname(colors[values]),fg='white',lwd=.7)
        markerCex <- min(cex*.95,radius*1.5/graphics::strheight('M',units='inches',cex=1))
        graphics::text(x,y,unname(marks[values]),cex=markerCex,font=2,col='white')
    }
    rowHeight <- abs(diff(graphics::grconvertY(c(0,1),'user','inches')))
    for(i in seq_along(rob$names))mzDraw(rep(xpos[i],length(positions$rows)),positions$rows,
        rob$values[[i]][positions$index],rowHeight)
    # Come mzRobService di Metafora: verticale sotto Overall; con moderatori dopo le note.
    labels <- c(.('Low risk'),.('Some concerns / Unclear'),.('High risk'),.('Missing / Unrecognized'))
    leading <- max(.22,graphics::strheight('Mg',units='inches',cex=cex)*1.5)
    left <- graphics::grconvertX(min(plotted$textpos),'user','inches')+
        graphics::strwidth('M',units='inches',cex=cex)*.5
    horizontal <- !is.null(footer)
    if(horizontal) {
        left <- footer$heterogeneity$left
        y <- footer$notes$bottom-leading*.85
        graphics::text(graphics::grconvertX(left,'inches','user'),
            graphics::grconvertY(y,'inches','user'),.('Risk of bias:'),adj=c(0,.5),font=2,cex=cex)
        cursor <- left+graphics::strwidth(.('Risk of bias:'),units='inches',cex=cex,font=2)+.2
        legendX <- legendY <- numeric(4)
        for(i in seq_along(labels)) {
            width <- .17+graphics::strwidth(labels[i],units='inches',cex=cex*.95)+.24
            if(cursor+width>grDevices::dev.size('in')[1]-.15) {
                cursor <- left+.08;y <- y-leading
            }
            legendX[i] <- cursor;legendY[i] <- y;cursor <- cursor+width
        }
    } else {
        y <- graphics::grconvertY(-2,'user','inches')-leading*1.2
        graphics::text(graphics::grconvertX(left,'inches','user'),
            graphics::grconvertY(y,'inches','user'),.('Risk of bias'),adj=c(0,.5),font=2,cex=cex)
        legendX <- rep(left+.08,4)
        legendY <- y-leading*seq_len(4)
    }
    ux <- graphics::grconvertX(legendX,'inches','user')
    uy <- graphics::grconvertY(legendY,'inches','user')
    mzDraw(ux,uy,names(colors))
    graphics::text(graphics::grconvertX(legendX+.17,'inches','user'),uy,
        labels,adj=c(0,.5),cex=cex*.95)
    if(length(layout$mappingLines))graphics::text(
        graphics::grconvertX(left,'inches','user'),
        graphics::grconvertY(min(legendY)-leading*seq_along(layout$mappingLines),'inches','user'),
        layout$mappingLines,adj=c(0,.5),cex=cex*.95)
    invisible(c(positions,list(headings=layout$headings,centresIn=centers,plotRightIn=right,
        panelRight=panelRight,top=top,bottom=0,legendTopIn=if(horizontal)max(legendY) else y,
        legendRowsIn=legendY,legendXIn=legendX,legendHorizontal=horizontal,
        legendBottomIn=min(legendY)-leading*length(layout$mappingLines)-
            graphics::strheight('Mg',units='inches',cex=cex*.95)/2)))
}
