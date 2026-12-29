# Dati SVG statici condivisi: solo geometria, ogni valore inferenziale proviene da R.
mzSynthesisSeries <- function(x,y,label='',colour='#3f70af',points=FALSE,dash='')
    list(x=as.numeric(x),y=as.numeric(y),label=label,colour=colour,points=points,dash=dash)

mzSynthesisXY <- function(kind,title,xlabel,ylabel,series,note,refs=list(),
    xRange=NULL,yRange=NULL,width=820L,height=560L,xTicks=NULL,xLabels=NULL,yTicks=NULL,yLabels=NULL,rects=list(),mzTranslate=mzSynthesisIdentity) {
    . <- mzTranslate
    finiteRange <- function(values) {
        values <- values[is.finite(values)]
        if(!length(values))stop(.('No finite coordinates are available for this plot.'),call.=FALSE)
        r <- range(values);pad <- max(diff(r)*.05,.001);r+c(-pad,pad)
    }
    if(is.null(xRange))xRange <- finiteRange(unlist(lapply(series,`[[`,'x')))
    if(is.null(yRange))yRange <- finiteRange(unlist(lapply(series,`[[`,'y')))
    if(is.null(xTicks)){xTicks <- pretty(xRange,n=5);xTicks <- xTicks[xTicks>=min(xRange)&xTicks<=max(xRange)]}
    if(is.null(yTicks)){yTicks <- pretty(range(yRange),n=5);yTicks <- yTicks[yTicks>=min(yRange)&yTicks<=max(yRange)]}
    if(is.null(xLabels))xLabels <- format(signif(xTicks,4),trim=TRUE)
    if(is.null(yLabels))yLabels <- format(signif(yTicks,4),trim=TRUE)
    list(kind=kind,width=width,height=height,responsive=TRUE,noTitle=TRUE,
        layout=list(left=105,right=width-35,top=28,bottom=height-175,legendY=height-115,noteY=height-65),
        text=list(title=title,xlabel=xlabel,ylabel=ylabel,note=note),
        xRange=xRange,yRange=yRange,xTicks=xTicks,xLabels=xLabels,yTicks=yTicks,yLabels=yLabels,
        series=series,refs=refs,rects=rects)
}

# Etichette quantitative comuni ai riepiloghi diagnostici statici.
mzSynthesisPlotLabel <- function(x,y,label,anchor='start',size=12,weight='normal',colour='#333333')
    list(x=x,y=y,label=label,anchor=anchor,size=size,weight=weight,colour=colour)

mzSynthesisResidualPayload <- function(context,key,options) {
    . <- options$translate
    native <- stats::rstandard(context$fit)
    fitted <- as.numeric(stats::fitted(context$fit));residual <- as.numeric(native$z)
    k <- length(residual);flagged <- is.finite(residual)&abs(residual)>2
    constant <- diff(range(fitted))<=sqrt(.Machine$double.eps)*max(1,max(abs(fitted)))
    fmt <- function(v)formatC(v,format='f',digits=3)
    label <- mzSynthesisPlotLabel
    note <- .('Native standardized marginal residuals on the analysis scale. The reference values ±2 are descriptive screening guides, not multiplicity-adjusted tests or confidence limits. This diagnostic does not establish publication bias.')
    annotations <- list()
    if(constant) {
        rows <- rev(seq_len(k));left <- min(320,max(175,max(nchar(context$labels))*7+15))
        right <- left+340;width <- as.integer(right+260);top <- 72;bottom <- top+25*k
        height <- as.integer(bottom+220);xr <- range(c(-2.3,2.3,residual),finite=TRUE);xr <- xr+c(-.1,.1)
        series <- lapply(seq_len(k),function(i)mzSynthesisSeries(c(0,residual[i]),rep(rows[i],2),'','#c5ced8'))
        for(flag in c(FALSE,TRUE)) {
            ix <- which(flagged==flag);v <- mzSynthesisSeries(residual[ix],rows[ix],if(flag).('Absolute residual > 2') else .('Studies'),if(flag)'#c0392b' else '#3f70af',TRUE)
            v$radius <- 4;series[[length(series)+1L]] <- v
        }
        bands <- lapply(seq_len(k),function(i)list(x0=xr[1],x1=xr[2],y0=rows[i]-.5,y1=rows[i]+.5,colour=if(i%%2)'#f1f4f7' else '#ffffff'))
        p <- mzSynthesisXY(mzTranslate=.,'residuals',.('Residuals versus fitted values'),.('Standardized marginal residual'),'',series,
            paste(.('All studies have the same fitted effect; residuals are therefore displayed by study without horizontal jitter.'),note),
            width=width,height=height,xRange=xr,yRange=c(.5,k+.5),yTicks=rows,yLabels=context$labels,rects=bands,
            refs=list(list(x=0,label=.('Zero residual'),colour='#777777',dash='4 3'),list(x=-2,label=.('Reference ±2'),colour='#c28c42',dash='3 4'),list(x=2,label='',colour='#c28c42',dash='3 4')))
        p$layout <- list(left=left,right=right,top=top,bottom=bottom,legendY=bottom+65,noteY=bottom+120)
        p$cleanY <- TRUE;p$legendRight <- width-20;p$noteWidth <- width-left-20
        annotations <- list(label(left-10,49,.('Study'),'end',13,'bold'),label(right+30,49,.('Fitted'),size=13,weight='bold'),label(right+145,49,.('Residual'),size=13,weight='bold'))
        for(i in seq_len(k)) {
            yy <- top+(i-.5)*25+4
            annotations <- c(annotations,list(label(right+30,yy,fmt(fitted[i])),label(right+145,yy,fmt(residual[i]),colour=if(flagged[i])'#c0392b' else '#333333')))
        }
    } else {
        series <- list(mzSynthesisSeries(fitted,residual,.('Studies'),points=TRUE))
        if(any(flagged))series[[2]] <- mzSynthesisSeries(fitted[flagged],residual[flagged],.('Absolute residual > 2'),'#c0392b',TRUE)
        yr <- range(c(-2.3,2.3,residual),finite=TRUE);yr <- yr+c(-.1,.1)
        p <- mzSynthesisXY(mzTranslate=.,'residuals',.('Residuals versus fitted values'),paste0(.('Fitted'),' — ',mzSynthesisScale(key$measure,.)),
            .('Standardized marginal residual'),series,note,width=1040L,height=620L,yRange=yr,
            refs=list(list(y=0,label=.('Zero residual'),colour='#777777',dash='4 3'),list(y=-2,label=.('Reference ±2'),colour='#c28c42',dash='3 4'),list(y=2,label='',colour='#c28c42',dash='3 4')))
        p$layout <- list(left=90,right=595,top=72,bottom=435,legendY=500,noteY=555)
        p$legendRight <- 1015;p$noteWidth <- 925
        annotations <- list(label(625,81,.('Largest absolute residuals'),size=13,weight='bold'),label(625,105,.('Study'),weight='bold'),label(865,105,.('Fitted'),'end',weight='bold'),label(1010,105,.('Residual'),'end',weight='bold'))
        ix <- utils::head(order(abs(residual),decreasing=TRUE,na.last=NA),8L)
        for(j in seq_along(ix)) {
            i <- ix[j];yy <- 132+(j-1)*29
            annotations <- c(annotations,list(label(625,yy,paste0(i,'. ',context$labels[i]),size=11),label(865,yy,fmt(fitted[i]),'end'),label(1010,yy,fmt(residual[i]),'end',colour=if(flagged[i])'#c0392b' else '#333333')))
            # Numera il punto effettivo corrispondente senza spostarne la coordinata stimata.
            px <- 90+(fitted[i]-p$xRange[1])/diff(p$xRange)*505
            py <- 435-(residual[i]-p$yRange[1])/diff(p$yRange)*363
            annotations <- c(annotations,list(label(px+6,py-5,as.character(i),size=10,colour='#555555')))
        }
    }
    caption <- paste0('k = ',k,'; ',.('Absolute residual > 2'),': ',sum(flagged))
    if(constant)caption <- paste0(caption,'; ',.('Fitted'),' = ',fmt(fitted[1]),' (',mzSynthesisScale(key$measure,.),')')
    annotations <- c(list(label(p$layout$left,23,caption,size=12,weight='bold')),annotations)
    p$annotations <- annotations;p$nativeFitted <- fitted;p$nativeResiduals <- residual
    p$constantFitted <- constant;p$flagged <- which(flagged)
    p
}

mzSynthesisBlupPayload <- function(value,context,key,options) {
    . <- options$translate
    k <- length(context$yi);rows <- rev(seq_len(k));series <- list()
    z <- stats::qnorm(1-(1-options$level/100)/2)
    low <- context$yi-z*sqrt(context$vi);high <- context$yi+z*sqrt(context$vi)
    display <- mzSynthesisDisplay(key$measure,options$backTransform,.)
    fmt <- function(v)formatC(display$transform(v),format='f',digits=3)
    interval <- function(v,lo,hi)paste0(fmt(v),' [',fmt(lo),', ',fmt(hi),']')
    label <- mzSynthesisPlotLabel
    for(i in seq_len(k)) {
        a <- mzSynthesisSeries(c(low[i],high[i]),rep(rows[i]+.21,2),'','#777777');a$caps <- TRUE
        b <- mzSynthesisSeries(c(value$pi.lb[i],value$pi.ub[i]),rep(rows[i]-.21,2),'','#3f70af');b$caps <- TRUE
        series <- c(series,list(a,b))
    }
    a <- mzSynthesisSeries(context$yi,rows+.21,.('Observed effect with Wald CI'),'#777777',TRUE);a$hollow <- TRUE
    b <- mzSynthesisSeries(value$pred,rows-.21,.('BLUP with prediction interval'),'#3f70af',TRUE)
    series <- c(series,list(a,b))
    xr <- range(c(low,high,value$pi.lb,value$pi.ub),finite=TRUE);pad <- max(diff(xr)*.05,.001);xr <- xr+c(-pad,pad)
    xt <- pretty(xr,n=5);xt <- xt[xt>=xr[1]&xt<=xr[2]]
    left <- min(360,max(170,max(nchar(context$labels))*7+15))+115;right <- left+350
    width <- as.integer(right+275);top <- 76;bottom <- top+36*k;height <- as.integer(bottom+170)
    bands <- lapply(seq_len(k),function(i)list(x0=xr[1],x1=xr[2],y0=rows[i]-.5,y1=rows[i]+.5,colour=if(i%%2)'#f1f4f7' else '#ffffff'))
    refs <- if(isTRUE(context$fit$int.only))list(list(x=as.numeric(context$fit$b),label=.('Pooled estimate'),colour='#e77955',dash='4 3')) else list()
    p <- mzSynthesisXY(mzTranslate=.,'blup',.('Observed effects and study-specific BLUPs'),display$scale,'',series,
        .('Observed intervals are normal Wald confidence intervals from the study sampling variances. BLUPs and their prediction intervals describe study-specific true effects and come from metafor::blup. Positions use the analysis scale; numeric labels follow the selected display scale.'),
        width=width,height=height,yRange=c(.5,k+.5),yTicks=numeric(),yLabels=character(),xRange=xr,
        xTicks=xt,xLabels=formatC(display$transform(xt),format='f',digits=3),rects=bands,refs=refs)
    p$layout <- list(left=left,right=right,top=top,bottom=bottom,legendY=bottom+65,noteY=bottom+118)
    p$cleanY <- TRUE;p$legendRight <- width-20;p$noteWidth <- width-40;p$noteLeft <- 20
    annotations <- list(label(20,49,.('Study'),size=13,weight='bold'),label(left-100,49,.('Effect'),size=13,weight='bold'),
        label(right+22,49,paste0(.('Estimate'),' [',options$level,'% CI / PI]'),size=13,weight='bold'),
        label(20,22,paste0('k = ',k,'; τ² = ',formatC(context$fit$tau2,format='f',digits=3),'; I² = ',formatC(context$fit$I2,format='f',digits=3),'%'),size=12))
    for(i in seq_len(k)) {
        yy <- top+(i-.5)*36
        annotations <- c(annotations,list(label(20,yy-3.5,context$labels[i]),
            label(left-100,yy-3.5,.('Observed (CI)'),size=11,colour='#666666'),label(left-100,yy+11.5,.('BLUP (PI)'),size=11,colour='#3f70af'),
            label(right+22,yy-3.5,interval(context$yi[i],low[i],high[i])),label(right+22,yy+11.5,interval(value$pred[i],value$pi.lb[i],value$pi.ub[i]),colour='#3f70af')))
    }
    p$annotations <- annotations
    p
}

mzSynthesisPermutationPayload <- function(value,options) {
    . <- options$translate
    omnibus <- !isTRUE(value$int.only)
    distribution <- if(omnibus)value$QM.perm else as.numeric(value$zval.perm[[1]])
    observed <- if(omnibus)value$QM else value$zval[1]
    distribution <- distribution[is.finite(distribution)]
    if(length(distribution)<2L)stop(.('Too few finite permutation statistics are available.'),call.=FALSE)
    histogram <- graphics::hist(distribution,breaks='FD',plot=FALSE)
    rects <- lapply(seq_along(histogram$counts),function(i)list(x0=histogram$breaks[i],
        x1=histogram$breaks[i+1],y0=0,y1=histogram$counts[i],colour='#92aed2'))
    mzSynthesisXY(mzTranslate=.,'permutations',.('Permutation distribution'),if(omnibus).('Omnibus moderator statistic') else
        .('Intercept test statistic'),.('Frequency'),list(),
        jmvcore::format(.('Native permutation distribution; seed {seed}; {n} evaluated statistics. The observed statistic is highlighted. Permutation p-values are reported in the native table; exchangeability is a study-design assumption.'),
            seed=options$permutationSeed,n=length(distribution)),
        refs=list(list(x=observed,label=.('Observed statistic'),colour='#e77955',dash='4 3')),
        xRange=range(c(histogram$breaks,observed)),yRange=c(0,max(histogram$counts)*1.1),rects=rects)
}

mzSynthesisPredictionPayload <- function(value,options) {
    . <- options$translate
    groups <- unique(value$group);colours <- grDevices::hcl.colors(length(groups),'Dark 3')
    series <- list()
    for(i in seq_along(groups)) {
        ix <- which(value$group==groups[i]);x <- value$x[ix]
        field <- function(name)vapply(value$rows[ix],`[[`,0,name)
        by <- if(is.null(value$by))options$predictionBy else value$by
        label <- if(length(by))groups[i] else .('Predicted effect')
        series[[length(series)+1L]] <- mzSynthesisSeries(x,field('estimate'),label,colours[i],!is.null(value$labels))
        if(is.null(value$labels)) {
            series[[length(series)+1L]] <- mzSynthesisSeries(x,field('lower'),'',colours[i],FALSE,'4 3')
            series[[length(series)+1L]] <- mzSynthesisSeries(x,field('upper'),'',colours[i],FALSE,'4 3')
        } else {
            # Categorie nominali: intervalli separati, senza collegare i livelli.
            lower <- field('lower');upper <- field('upper')
            for(j in seq_along(x))series[[length(series)+1L]] <-
                mzSynthesisSeries(rep(x[j],2),c(lower[j],upper[j]),'',colours[i])
        }
    }
    p <- mzSynthesisXY(mzTranslate=.,'predictions',.('Moderator predictions'),value$focal,
        jmvcore::format(.('Predicted effect ({scale})'),scale=value$scale),series,
        paste(c(mzSynthesisPredictionDescription(value,options),
            jmvcore::format(if(is.null(value$labels))
                .('Solid lines: predicted effects; dashed lines: {level}% confidence intervals. Prediction intervals are not shown in this plot.') else
                .('Points: predicted effects; vertical bars: {level}% confidence intervals. Prediction intervals are not shown in this plot.'),
                level=options$level)),collapse=' '))
    if(length(value$labels)){p$xTicks <- seq_along(value$labels);p$xLabels <- value$labels}
    # Riserva spazio a tutte le etichette dei gruppi per evitare sovrapposizioni con la nota.
    extra <- max(0,ceiling(length(groups)/2)-2)*20
    p$height <- p$height+extra;p$layout$noteY <- p$layout$noteY+extra
    # Più moderatori richiedono spazio per dichiarare tutti i valori fissi.
    lines <- max(1L,length(strwrap(p$text$note,width=max(20L,floor((p$layout$right-p$layout$left)/6.5)))))
    p$height <- max(p$height,p$layout$noteY+15L*lines+20L)
    p
}

mzSynthesisRobPayload <- function(ratings,context,options,traffic=FALSE) {
    . <- options$translate
    codes <- c('low','unclear','high','na');colours <- c('#168b50','#e89d2d','#c0392b','#a8adb3')
    labels <- c(.('Low risk'),.('Some concerns / Unclear'),.('High risk'),.('Missing / Unrecognized'))
    k <- length(context$labels);domains <- length(ratings$names)
    counts <- lapply(ratings$values,function(values)vapply(codes,function(code)sum(values==code),0L))
    percentages <- lapply(counts,function(n)100*n/k)
    annotations <- list()
    add <- function(x,y,label,anchor='middle',size=12,weight='normal',colour='#333333') {
        annotations[[length(annotations)+1L]] <<- list(x=x,y=y,label=label,anchor=anchor,size=size,weight=weight,colour=colour)
    }
    labelWidth <- min(300,max(if(traffic)160 else 80,
        max(nchar(if(traffic)context$labels else ratings$names))*7+20))
    if(traffic) {
        rowHeight <- 25L;width <- max(650L,as.integer(labelWidth+domains*65+30));height <- max(360L,as.integer(180+k*rowHeight))
        top <- 52;bottom <- top+k*rowHeight;right <- width-25
        series <- lapply(seq_along(codes),function(c) {
            xx <- yy <- numeric()
            for(j in seq_len(domains)) {
                ix <- which(ratings$values[[j]]==codes[c]);xx <- c(xx,rep(j,length(ix)));yy <- c(yy,k+1-ix)
            }
            v <- mzSynthesisSeries(xx,yy,labels[c],colours[c],TRUE);v$radius <- 8
            v$symbol <- c('+','?','−','·')[c];v
        })
        bands <- lapply(seq_len(k),function(i)list(x0=.5,x1=domains+.5,y0=k+1-i-.5,y1=k+1-i+.5,colour=if(i%%2)'#f1f4f7' else '#ffffff'))
        p <- mzSynthesisXY(mzTranslate=.,'robTraffic',.('Risk-of-bias traffic light'),'','',series,
            .('User-supplied ratings: + low risk; ? some concerns or unclear; − high risk; grey dot missing or unrecognized. No assessment is inferred by the module.'),
            width=width,height=height,xRange=c(.5,domains+.5),yRange=c(.5,k+.5),xTicks=numeric(),xLabels=character(),
            yTicks=rev(seq_len(k)),yLabels=context$labels,rects=bands)
        p$layout <- list(left=labelWidth,right=right,top=top,bottom=bottom,legendY=bottom+32,noteY=bottom+88)
        p$cleanAxes <- TRUE
        add(labelWidth-10,30,.('Study'),'end',13,'bold')
        for(j in seq_len(domains))add(labelWidth+(j-.5)*(right-labelWidth)/domains,30,ratings$names[j],size=13,weight='bold')
        overall <- which(tolower(ratings$names)=='overall')
        if(length(overall)==1 && overall>1)p$guides <- list(list(x=overall-.5,colour='#b7c1cc'))
    } else {
        # Un solo decimale visualizzato; dati e larghezze delle barre mantengono
        # le percentuali esatte. La tabella usa il contenuto per distanziare le colonne.
        cells <- lapply(seq_len(domains),function(j)vapply(seq_along(codes),function(c)
            paste0(counts[[j]][c],' (',format(round(percentages[[j]][c],1),trim=TRUE,scientific=FALSE),'%)'),''))
        columnWidth <- max(80L,max(nchar(unlist(cells)))*7L+8L)
        rowHeight <- 48L;top <- 64;bottom <- top+domains*rowHeight;right <- labelWidth+300
        tableLeft <- right+18L;width <- as.integer(tableLeft+4L*columnWidth+16L)
        height <- as.integer(240+domains*rowHeight)
        rects <- list()
        for(j in seq_len(domains)) {
            start <- c(0,utils::head(cumsum(percentages[[j]]),-1))
            for(c in seq_along(codes))if(counts[[j]][c]>0)rects[[length(rects)+1L]] <- list(x0=start[c],x1=start[c]+percentages[[j]][c],y0=domains+1-j-.3,y1=domains+1-j+.3,colour=colours[c])
        }
        series <- lapply(seq_along(codes),function(c){v <- mzSynthesisSeries(numeric(),numeric(),labels[c],colours[c],TRUE);v$legendOnly <- TRUE;v})
        p <- mzSynthesisXY(mzTranslate=.,'robSummary',.('Risk-of-bias summary'),.('Studies (%)'),'',series,
            .('Counts and unweighted percentages use all included studies as the denominator, including missing or unrecognized ratings. Ratings are supplied by the user.'),
            width=width,height=height,xRange=c(0,100),yRange=c(.5,domains+.5),yTicks=rev(seq_len(domains)),yLabels=ratings$names,rects=rects)
        p$layout <- list(left=labelWidth,right=right,top=top,bottom=bottom,legendY=bottom+68,noteY=bottom+120)
        p$cleanY <- TRUE;p$legendLeft <- 16L;p$legendRight <- width-16L
        p$noteLeft <- 16L;p$noteWidth <- width-32L
        add(labelWidth-10,30,.('Domain'),'end',13,'bold')
        add((labelWidth+right)/2,30,paste0('k = ',k),size=13,weight='bold')
        headers <- c(.('Low risk'),.('Unclear'),.('High risk'),.('Missing'))
        for(c in seq_along(codes)) {
            cx <- tableLeft+(c-.5)*columnWidth
            add(cx,25,headers[c],size=12,weight='bold',colour=colours[c]);add(cx,43,'n (%)',size=11)
            for(j in seq_len(domains))add(cx,top+(j-.5)*rowHeight+4,
                cells[[j]][c])
        }
    }
    p$annotations <- annotations;p$counts <- counts;p$percentages <- percentages
    p
}

mzSynthesisAsymmetryPayload <- function(value,key,options) {
    . <- options$translate
    ix <- order(value$x)
    mzSynthesisXY(mzTranslate=.,'asymmetry',.('Regression asymmetry'),switch(value$predictor,
        sei=.('Standard error'),vi=.('Sampling variance'),ninv=.('Inverse sample size'),sqrtninv=.('Inverse square-root sample size')),
        mzSynthesisScale(key$measure,.),list(mzSynthesisSeries(value$x,value$y,.('Studies'),points=TRUE),
            mzSynthesisSeries(value$x[ix],value$fitted[ix],value$label,'#e77955')),
        .('The line connects fitted values from the native regression test, on the analysis scale. The test coefficient is reported in the table; this is not proof of publication bias.'))
}

mzSynthesisSelectionProfilePayload <- function(value,options) {
    . <- options$translate
    keep <- is.finite(value$x)&is.finite(value$ll)
    if(sum(keep)<2L)stop(.('The selection profile has fewer than two converged evaluations.'),call.=FALSE)
    mzSynthesisXY(mzTranslate=.,'selectionProfile',.('Selection parameter profile'),paste0('δ',value$parameter),.('Profile log-likelihood'),
        list(mzSynthesisSeries(value$x[keep],value$ll[keep],.('Native profile log-likelihood')),
            mzSynthesisSeries(value$estimate,value$maxll,.('Fitted maximum'),'#e77955',TRUE)),
        jmvcore::format(.('Native likelihood profile for free selection parameter δ{parameter}; {failed} evaluations failed. A flat or irregular profile may indicate weak identification. No confidence interval is inferred from this grid.'),
            parameter=value$parameter,failed=value$failed),
        refs=list(list(x=value$estimate,label=.('Fitted parameter'),colour='#e77955',dash='4 3')))
}
