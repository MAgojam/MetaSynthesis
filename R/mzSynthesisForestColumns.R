# Colonne Classic dei sei backend Metafora, con gli stessi riepiloghi del servizio tabella.
mzSynthesisForestColumns <- function(context,options,mzTranslate=mzSynthesisIdentity) {
    . <- mzTranslate
    family <- options$modelType
    inputs <- context$inputs
    map <- switch(family,correlations=c(ri=.('Corr.'),ni=.('Sample')),
        reliability=c(ni=.('Sample'),mi=.('Items'),ai=.('Alpha')),
        dichotomous=c(ai='(+)',bi='(-)',ci='(+)',di='(-)'),
        means=c(n1i='N',m1i='M',sd1i='SD',n2i='N',m2i='M',sd2i='SD'),
        singleMean=c(ni='N',mi='M',sdi='SD'),
        proportions=c(xi=.('Events'),ni=.('Sample')),character())
    if(length(map))values <- stats::setNames(lapply(names(map),function(n)inputs[[n]]),names(map)) else
        values <- list(ES=context$yi,Variance=context$vi)
    headings <- if(length(map))unname(map) else c(.('ES'),.('Variance'))
    if(family=='proportions') {
        values$proportion <- inputs$xi/inputs$ni
        headings <- c(headings,.('Prop.'))
    }
    groups <- switch(family,dichotomous=list(labels=c(.('Experimental'),.('Control')),sizes=c(2L,2L)),
        means=list(labels=c(.('Group One'),.('Group Two')),sizes=c(3L,3L)),NULL)
    format <- function(v) {
        digits <- if(family %in% c('correlations','reliability','proportions','generic'))3L else 2L
        text <- ifelse(abs(v-round(v))<1e-12,formatC(v,format='f',digits=0),
            formatC(v,format='f',digits=digits))
        tiny <- is.finite(v) & v!=0 & round(v,digits)==0
        text[tiny] <- formatC(v[tiny],format='g',digits=3)
        text[is.na(v)] <- ''
        text
    }
    summarize <- function(indices) {
        mzWeighted <- function(x,n)sum(x[indices]*n[indices])/sum(n[indices])
        mzSD <- function(x,n)sqrt(sum((n[indices]-1)*x[indices]^2)/sum(n[indices]-1))
        switch(family,
            correlations=c(mzWeighted(inputs$ri,inputs$ni),sum(inputs$ni[indices])),
            reliability=c(sum(inputs$ni[indices]),stats::median(inputs$mi[indices]),mzWeighted(inputs$ai,inputs$ni)),
            singleMean=c(sum(inputs$ni[indices]),mzWeighted(inputs$mi,inputs$ni),mzSD(inputs$sdi,inputs$ni)),
            dichotomous=vapply(values,function(x)sum(x[indices]),numeric(1)),
            means=c(sum(inputs$n1i[indices]),mzWeighted(inputs$m1i,inputs$n1i),mzSD(inputs$sd1i,inputs$n1i),
                sum(inputs$n2i[indices]),mzWeighted(inputs$m2i,inputs$n2i),mzSD(inputs$sd2i,inputs$n2i)),
            proportions=c(sum(inputs$xi[indices]),sum(inputs$ni[indices]),sum(inputs$xi[indices])/sum(inputs$ni[indices])),
            rep(NA_real_,length(values)))
    }
    list(values=do.call(cbind,lapply(values,format)),headings=headings,groups=groups,
        summary=function(indices)format(summarize(indices)))
}

# Misure fisiche delle colonne: lo spazio degli studi e dei dati precede l'asse degli effetti.
mzSynthesisForestGeometry <- function(args,columns,labels,context,robLayout=NULL) {
    z <- stats::qnorm(1-context$fit$level/2)
    # Espansione esplicita di entrambi gli estremi, indipendente dalla parità degli studi.
    limits <- range(context$yi-z*sqrt(context$vi),context$yi+z*sqrt(context$vi),finite=TRUE)
    if(isTRUE(args$addpred)) {
        prediction <- stats::predict(context$fit)
        limits <- range(limits,prediction$pi.lb,prediction$pi.ub,finite=TRUE)
    }
    ticks <- pretty(limits,n=if(is.null(args$steps))5 else args$steps)
    limits <- range(ticks)
    span <- diff(limits)
    if(span<=0)span <- 1
    cex <- if(is.null(args$cex)).95 else min(.95,args$cex)
    mzWidths <- function(cex) {
        label <- max(graphics::strwidth(c(labels,'Random-Effects Model'),units='inches',cex=cex))+.12
        data <- vapply(seq_len(ncol(columns$values)),function(i)
            max(graphics::strwidth(c(columns$values[,i],columns$headings[i]),units='inches',cex=cex))+.13,numeric(1))
        if(!is.null(columns$groups)) {
            end <- cumsum(columns$groups$sizes);start <- c(1L,utils::head(end,-1L)+1L)
            for(i in seq_along(end)) {
                ix <- start[i]:end[i]
                required <- graphics::strwidth(columns$groups$labels[i],units='inches',cex=cex,font=2)+.16
                if(sum(data[ix])<required)data[ix] <- data[ix]+(required-sum(data[ix]))/length(ix)
            }
        }
        annotation <- max(graphics::strwidth(c('100.00%  -00.00 [-00.00, -00.00]',
            paste0('Estimate [',100*(1-context$fit$level),'% CI]')),units='inches',cex=cex))+.16
        list(label=label,data=data,right=annotation)
    }
    size <- mzWidths(cex)
    available <- graphics::par('pin')[1]
    if(!is.null(robLayout)) {
        # forest.rma riduce i margini prima del disegno: misura la regione effettiva.
        margins <- pmax(graphics::par('mar')-c(0,3,1,1),0)
        lineIn <- graphics::par('cin')[2]*graphics::par('mex')
        available <- graphics::par('fin')[1]-sum(margins[c(2,4)])*lineIn
    }
    minimum <- if(is.null(robLayout))1.15 else max(1.5,available*.30)
    while(available-size$label-sum(size$data)-size$right<minimum && cex>.55) {
        cex <- cex-.025;size <- mzWidths(cex)
    }
    panel <- available-size$label-sum(size$data)-size$right-.18
    if(panel<.75)stop(.('Increase the native forest figure width to display study data and confidence intervals.'),call.=FALSE)
    scale <- span/panel
    left <- size$label+sum(size$data)+.12
    xlim <- c(limits[1]-left*scale,limits[2]+size$right*scale)
    positions <- xlim[1]+(size$label+cumsum(size$data)-size$data/2)*scale
    args$alim <- limits;args$at <- ticks;args$xlim <- xlim
    args$ilab <- columns$values;args$ilab.lab <- columns$headings;args$ilab.xpos <- positions
    args$cex <- cex;args$cex.axis <- cex;args$cex.lab <- cex
    args$refline <- if(!length(context$moderators))as.numeric(context$fit$b[1]) else NA_real_
    list(args=args,positions=positions)
}

mzSynthesisForestAnnotations <- function(columns,context,args,plotted,groups,options,mzTranslate=mzSynthesisIdentity) {
    . <- mzTranslate
    cex <- plotted$cex
    if(!is.null(columns$groups)) {
        end <- cumsum(columns$groups$sizes);start <- c(1L,utils::head(end,-1L)+1L)
        # Come drawTopHeaders in Metafora: estende fino a metà dello spazio fra gruppi.
        # Il piccolo distacco è misurato sul device, indipendente dalla scala degli effetti.
        gap <- min(args$ilab.xpos[start[-1L]]-args$ilab.xpos[utils::head(end,-1L)])
        offset <- max(0,gap/2-graphics::strwidth('M',cex=cex)*.15)
        for(i in seq_along(end)) {
            positions <- args$ilab.xpos[start[i]:end[i]]
            topLine <- plotted$ylim[2]-(args$top-1)
            graphics::text(mean(positions),topLine+2,columns$groups$labels[i],font=2,cex=cex,xpd=TRUE)
            graphics::segments(min(positions)-offset,topLine+1.5,
                max(positions)+offset,topLine+1.5,lwd=1.2,xpd=TRUE)
        }
    }
    if(!length(context$moderators)) {
        if(isTRUE(options$addfit))graphics::text(args$ilab.xpos,-1,
            columns$summary(seq_along(context$yi)),cex=cex*.85,font=3)
        for(group in groups)if(isTRUE(options$addfit)) {
            ix <- which(as.character(context$grouping)==group$name)
            if(length(ix)) {
                graphics::text(args$ilab.xpos,group$summary,columns$summary(ix),cex=cex*.75,font=4)
                # Separazione delle descrittive per Experimental/Control o per singola colonna.
                spans <- if(is.null(columns$groups))as.list(seq_along(args$ilab.xpos)) else {
                    ends <- cumsum(columns$groups$sizes);starts <- c(1L,utils::head(ends,-1L)+1L)
                    Map(seq.int,starts,ends)
                }
                offset <- if(length(args$ilab.xpos)>1L)min(.5,max(.02,diff(args$ilab.xpos)[1]/2)) else .1
                for(span in spans)graphics::segments(min(args$ilab.xpos[span])-offset,group$summary+.4,
                    max(args$ilab.xpos[span])+offset,group$summary+.4,col='darkblue',lwd=.8)
            }
        }
    }
    # Con moderatori il footer misurato è quello del percorso Classic dedicato.
    if(length(context$moderators))return(invisible(NULL))
    fit <- context$fit
    text <- mzSynthesisForestHeterogeneity(fit$tau2,fit$I2,fit$QE,if(length(fit$k.yi))fit$k.yi-fit$p else fit$k-fit$p,fit$QEp,
        options$method,if(length(context$moderators)).('Residual heterogeneity: ') else .('Overall: '),mzTranslate)
    # Il PI nativo a linea condivide la riga del diamante, senza una riga testuale separata.
    row <- -2
    left <- if(length(plotted$textpos))min(plotted$textpos) else plotted$xlim[1]
    graphics::text(left,row,text,adj=c(0,.5),cex=cex*.8,font=4,xpd=TRUE)
    invisible(NULL)
}

# Formato Classic condiviso per il riepilogo globale e per ciascun sottogruppo.
mzSynthesisForestHeterogeneity <- function(tau2,I2,Q,df,p,method,prefix='',mzTranslate=mzSynthesisIdentity) {
    . <- mzTranslate
    if(length(Q)!=1L || !is.finite(Q) || length(p)!=1L || !is.finite(p))return(
        paste0(prefix,if(method!='FE')paste0('tau²=',formatC(tau2,digits=3,format='f'),'; ') else '',
            'I²=',formatC(I2,digits=1,format='f'),'%'))
    pText <- if(p<.0001).('p < 0.0001') else paste0('p=',formatC(p,digits=3,format='f'))
    paste0(prefix,if(method!='FE')paste0('tau²=',formatC(tau2,digits=3,format='f'),'; ') else '',
        'I²=',formatC(I2,digits=1,format='f'),'%; Q(df=',df,')=',formatC(Q,digits=2,format='f'),', ',pText)
}
