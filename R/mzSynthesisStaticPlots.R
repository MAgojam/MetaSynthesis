# Statistiche e coordinate prodotte in R; D3 presenta soltanto l'SVG nativo.
mzSynthesisTrimfillCompact <- function(value) {
    # Il risultato nativo può contenere data come ambiente e una call che lo
    # incorpora. Non persistono: nessun grafico/tabella li utilizza.
    fields <- c('yi','vi','fill','b','ci.lb','ci.ub','pval','k0','side','k0.est')
    stats::setNames(lapply(fields,function(name)value[[name]]),fields)
}

mzSynthesisTrimfill <- function(fit,key,options) {
    . <- options$translate
    if(!isTRUE(fit$int.only))stop(.('Trim-and-fill requires a model without moderators.'),call.=FALSE)
    method <- if(is.null(options$trimfillMethod))'L0' else options$trimfillMethod
    side <- if(is.null(options$trimfillSide) || options$trimfillSide=='auto')NULL else options$trimfillSide
    bounds <- switch(key$measure,COR=c(-1,1),PR=c(0,1),RD=c(-1,1),
        PAS=c(0,pi/2),PFT=c(0,pi/2),AS=c(-pi/2,pi/2),
        PLN=c(-Inf,0),ARAW=c(-Inf,1),AHW=c(-Inf,1),NULL)
    args <- list(kind='trimfill',fit=fit,key=key,estimator=method,side=side)
    if(length(bounds))args$ilim <- bounds
    mzSynthesisTrimfillCompact(do.call(mzSynthesisDerived,args))
}

mzSynthesisSelectionCurve <- function(model) {
    # Usa la funzione di peso pubblica di metafor, senza ricostruirla in JavaScript.
    grDevices::pdf(file=NULL)
    device <- grDevices::dev.cur()
    on.exit(grDevices::dev.off(device),add=TRUE)
    curve <- graphics::plot(model,n=201,ci=FALSE,rug=FALSE)
    attr(curve,"alternative") <- model$alternative
    attr(curve,"step") <- model$type %in% c("stepfun","stepcon")
    curve
}

mzSynthesisProfile <- function(fit,options) {
    . <- options$translate
    if(!fit$method %in% c('ML','REML') || isTRUE(fit$tau2.fix))
        stop(.('The heterogeneity profile requires ML or REML with an estimated between-study variance.'),call.=FALSE)
    steps <- if(is.null(options$profileSteps))20L else options$profileSteps
    stats::profile(fit,steps=steps,plot=FALSE,progbar=FALSE)
}

mzSynthesisStaticPayload <- function(kind,value,fit,key,options) {
    . <- options$translate
    display <- mzSynthesisDisplay(key$measure,options$backTransform,.)
    line <- function(x,y,label,colour='#3f70af',dash='',points=FALSE,hollow=FALSE)
        list(x=as.numeric(x),y=as.numeric(y),label=label,colour=colour,dash=dash,points=points,hollow=hollow)
    series <- list();refs <- list();note <- '';xtransform <- identity
    if(kind=='trimfill') {
        filled <- as.logical(value$fill);se <- sqrt(value$vi)
        mu <- as.numeric(value$b);original <- as.numeric(fit$b)
        z <- stats::qnorm(1-(1-key$level/100)/2)
        ymax <- max(se)*1.08;ys <- seq(0,ymax,length.out=101)
        series <- list(line(value$yi[!filled],se[!filled],.('Observed studies'),points=TRUE),
            line(value$yi[filled],se[filled],.('Imputed studies'),'#e77955',points=TRUE,hollow=TRUE),
            line(mu-z*ys,ys,.('Pseudo-confidence limits'),'#777777','4 3'),
            line(mu+z*ys,ys,'','#777777','4 3'))
        xr <- range(c(value$yi,mu+c(-1,1)*z*ymax,0),finite=TRUE)
        yr <- c(ymax,0)
        refs <- list(list(x=original,label=jmvcore::format(.('Original pooled effect: {effect}'),effect=formatC(display$transform(original),format='f',digits=3)),colour='#3f70af',dash='5 3'),
            list(x=mu,label=jmvcore::format(.('Adjusted pooled effect: {effect}'),effect=formatC(display$transform(mu),format='f',digits=3)),colour='#e77955',dash=''),
            list(x=0,label=.('Null effect'),colour='#777777',dash='2 3'))
        title <- .('Trim-and-fill plot');xlabel <- display$scale;ylabel <- .('Standard error')
        xtransform <- display$transform
        effectiveSide <- switch(value$side,left=.('Left'),right=.('Right'))
        requestedSide <- if(is.null(options$trimfillSide) || options$trimfillSide=='auto')
            jmvcore::format(.('Automatic ({side})'),side=effectiveSide) else effectiveSide
        note <- jmvcore::format(.('Estimator: {estimator}; missing studies: {side}; imputed studies: {count}; pseudo-confidence level: {level}%.'),
            estimator=value$k0.est,side=requestedSide,count=value$k0,level=key$level)
        if(value$k0==0L)note <- paste(note,.('No studies were imputed; the observed points and pooled estimate are unchanged.'))
        note <- paste(note,.('Imputed studies are hypothetical. This sensitivity analysis does not establish publication bias. Limits are centred on the adjusted pooled effect; standard errors remain on the analysis scale.'))
    } else if(kind=='selection') {
        keep <- is.finite(value$xs)&is.finite(value$ys)
        if(!any(keep))stop(.('The selection function has no finite values.'),call.=FALSE)
        xs <- value$xs[keep];ys <- value$ys[keep]
        if(isTRUE(attr(value,'step')) && length(xs)>1L) {
            # plot.rma.uni.selmodel usa type="S": verticale, poi orizzontale.
            idx <- seq_len(length(xs)-1L)
            ys <- c(ys[1],as.vector(rbind(ys[idx+1L],ys[idx+1L])))
            xs <- c(xs[1],as.vector(rbind(xs[idx],xs[idx+1L])))
        }
        series <- list(line(xs,ys,.('Estimated selection function')))
        xr <- c(0,1);yr <- range(c(0,1,value$ys[keep]))
        title <- .('Selection function');xlabel <- .('Study p-value');ylabel <- .('Relative selection weight')
        note <- .('Selection models use maximum likelihood (ML); fixed-effect models retain zero heterogeneity. Weights describe the fitted selection mechanism and do not establish publication bias. No confidence band is shown.')
        alternative <- switch(attr(value,'alternative'),greater=.('Greater'),less=.('Less'),two.sided=.('Two sided'))
        note <- paste(jmvcore::format(.('Alternative: {alternative}.'),alternative=alternative),note)
    } else {
        keep <- is.finite(value$tau2)&is.finite(value$ll)
        if(sum(keep)<2L)stop(.('The heterogeneity profile has fewer than two finite evaluation points.'),call.=FALSE)
        series <- list(line(value$tau2[keep],value$ll[keep],.('Profile log-likelihood')))
        fittedLL <- as.numeric(fit$fit.stats['ll',fit$method])
        xr <- range(c(0,value$tau2[keep],fit$tau2))
        yr <- range(c(value$ll[keep],fittedLL));yr <- yr+c(-1,1)*max(diff(yr)*.05,.001)
        if(sum(keep)<=40L) {
            dots <- line(value$tau2[keep],value$ll[keep],.('Evaluation points'),points=TRUE)
            dots$radius <- 1.8;series[[length(series)+1L]] <- dots
        }
        peak <- line(fit$tau2,fittedLL,.('Fitted model maximum'),'#e77955',points=TRUE)
        peak$radius <- 4;series[[length(series)+1L]] <- peak
        refs <- list(list(x=fit$tau2,label=jmvcore::format(.('Estimated τ²: {value}'),
            value=format(signif(fit$tau2,5),trim=TRUE,scientific=FALSE)),colour='#e77955',dash='5 3'))
        title <- .('Heterogeneity profile');xlabel <- .('Between-study variance (tau²)')
        ylabel <- if(fit$method=='REML').('Restricted profile log-likelihood') else .('Profile log-likelihood')
        note <- .('Each evaluation point refits the remaining parameters with tau² fixed. The highlighted maximum is the fitted model log-likelihood. Segments connect evaluated points; no profile confidence interval is inferred from this grid.')
    }
    xt <- pretty(xr,n=5);xt <- xt[xt>=min(xr)&xt<=max(xr)]
    yt <- pretty(range(yr),n=5);yt <- yt[yt>=min(yr)&yt<=max(yr)]
    labels <- function(x)format(signif(x,4),trim=TRUE,scientific=FALSE)
    list(kind=kind,height=if(kind=='profile')520L else 590L,text=list(title=title,xlabel=xlabel,ylabel=ylabel,note=note),
        xRange=xr,yRange=yr,xTicks=xt,xLabels=labels(xtransform(xt)),yTicks=yt,yLabels=labels(yt),
        series=series,refs=refs)
}

mzSynthesisStaticPresent <- function(result,kind,value,fit,key,options) {
    signature <- list(key=mzSynthesisCacheKey(key),kind=kind,value=value,backTransform=options$backTransform,
        language=options$translate("Selection function"),version=if(kind=='profile')6L else 5L)
    if(kind=='trimfill')signature$trimfillOptions <- list(method=options$trimfillMethod,side=options$trimfillSide)
    mzSynthesisSvgPresent(result,signature,
        mzSynthesisStaticPayload(kind,value,fit,key,options),mzSynthesisStaticScript(),'mz-ms-static')
}

mzSynthesisStaticScript <- function() r"---(
(() => {
    'use strict';
    const array = x => x == null ? [] : Array.isArray(x) ? x : [x];
    for (const root of document.querySelectorAll('svg.mz-ms-static:not([data-mz-ready])')) {
        const p = JSON.parse(root.querySelector('metadata.mz-ms-data').textContent);
        const profile = p.kind === 'profile';
        const svg = d3.select(root), box = {left:90,right:665,top:55,bottom:profile?350:390};
        const x = d3.scaleLinear().domain(p.xRange).range([box.left,box.right]);
        const y = d3.scaleLinear().domain(p.yRange).range([box.bottom,box.top]);
        const text = (xx,yy,s,size=13) => mzSynthesisSvg.text(svg,xx,yy,s,size);
        svg.append('rect').attr('width',700).attr('height',p.height||590).attr('fill','white');
        svg.append('title').text(p.text.title);svg.append('desc').text(p.text.note);
        text(350,27,p.text.title,17).attr('text-anchor','middle').attr('font-weight',600);
        const xt = array(p.xTicks), xl = array(p.xLabels), yt = array(p.yTicks), yl = array(p.yLabels);
        if(profile)svg.append('g').selectAll('line').data(yt).enter().append('line')
            .attr('x1',box.left).attr('x2',box.right).attr('y1',v=>y(v)).attr('y2',v=>y(v))
            .attr('stroke','#e7ebef').attr('stroke-width',1);
        svg.append('g').attr('transform',`translate(0,${box.bottom})`).call(d3.axisBottom(x)
            .tickValues(xt).tickFormat((v,i)=>xl[i])).attr('font-size',profile?13:12);
        svg.append('g').attr('transform',`translate(${box.left},0)`).call(d3.axisLeft(y)
            .tickValues(yt).tickFormat((v,i)=>yl[i])).attr('font-size',profile?13:12);
        text(375,box.bottom+40,p.text.xlabel).attr('text-anchor','middle');
        const middle=profile?(box.top+box.bottom)/2:225;
        text(20,middle,p.text.ylabel).attr('text-anchor','middle').attr('transform',`rotate(-90,20,${middle})`);
        // A per-SVG clip avoids IDs shared by independent saved results.
        const clip = svg.append('defs').append('clipPath');
        const id = mzSynthesisSvg.uniqueId('mz-static');
        clip.attr('id',id).append('rect').attr('x',box.left).attr('y',box.top)
            .attr('width',box.right-box.left).attr('height',box.bottom-box.top);
        const plot = svg.append('g').attr('clip-path',`url(#${id})`);
        const entries = [];
        for(const ref of array(p.refs)) {
            plot.append('line').attr('x1',x(ref.x)).attr('x2',x(ref.x)).attr('y1',box.top)
                .attr('y2',box.bottom).attr('stroke',ref.colour).attr('stroke-width',1.3).attr('stroke-dasharray',ref.dash);
            entries.push(ref);
        }
        for(const s of array(p.series)) {
            const xs=array(s.x), ys=array(s.y), pairs=xs.map((v,i)=>[v,ys[i]]);
            if(s.points) plot.selectAll(null).data(pairs).enter().append('circle')
                .attr('cx',d=>x(d[0])).attr('cy',d=>y(d[1])).attr('r',s.radius||3.6)
                .attr('fill',s.hollow?'white':s.colour).attr('stroke',s.colour).attr('stroke-width',1.3);
            else plot.append('path').datum(pairs).attr('d',d3.line().x(d=>x(d[0])).y(d=>y(d[1])))
                .attr('fill','none').attr('stroke',s.colour).attr('stroke-width',1.6).attr('stroke-dasharray',s.dash);
            if(s.label && pairs.length)entries.push(s);
        }
        entries.forEach((s,i)=>{
            const xx=90+(i%2)*285, yy=(profile?414:454)+Math.floor(i/2)*20;
            if(s.points)svg.append('circle').attr('cx',xx+10).attr('cy',yy-4).attr('r',3.6)
                .attr('fill',s.hollow?'white':s.colour).attr('stroke',s.colour);
            else svg.append('line').attr('x1',xx).attr('x2',xx+22).attr('y1',yy-4).attr('y2',yy-4)
                .attr('stroke',s.colour).attr('stroke-dasharray',s.dash);
            text(xx+29,yy,s.label,11);
        });
        mzSynthesisSvg.wrap(text,90,profile?474:526,p.text.note,570,11,15);
        root.querySelector('metadata.mz-ms-data').remove();
        root.setAttribute('data-mz-ready','true');
    }
})();
)---"

# Confronto: tutti i valori inferenziali provengono dai refit R nativi.
mzSynthesisEstimatorDisplay <- function(context,key,options)
    mzSynthesisDisplay(key$measure,isTRUE(options$backTransform)&&!length(context$moderators),options$translate)

mzSynthesisEstimatorPayload <- function(comparison,context,key,options) {
    . <- options$translate
    moderated <- length(context$moderators)>0L
    display <- mzSynthesisEstimatorDisplay(context,key,options)
    labels <- c(DL=.('DerSimonian-Laird'),HE=.('Hedges/Cochran'),HS=.('Hunter-Schmidt'),
        SJ=.('Sidik-Jonkman'),SJ2=.('SJ (Alternative Init.)'),ML=.('Maximum-Likelihood'),
        REML=.('Restricted ML'),EB=.('Empirical Bayes'),PM=.('Paule-Mandel'),FE=.('Fixed-Effect'))
    rows <- lapply(comparison,function(row) {
        valid <- is.null(row$error) && length(row$estimate)==1L &&
            all(is.finite(c(row$estimate,row$lower,row$upper,row$tau2))) &&
            length(row$lower)==1L && length(row$upper)==1L
        list(code=row$method,label=unname(labels[row$method]),valid=valid,
            active=identical(row$method,key$method),fixed=identical(row$method,'FE'),
            estimate=if(valid)row$estimate else NULL,lower=if(valid)row$lower else NULL,
            upper=if(valid)row$upper else NULL,tau2=if(valid)row$tau2 else NULL,
            I2=if(valid && length(row$I2)==1L && is.finite(row$I2))row$I2 else NULL,
            I2Label=if(valid && length(row$I2)==1L && is.finite(row$I2))
                paste0(formatC(100*row$I2,format='f',digits=1),'%') else '',
            interval=if(valid)paste0(formatC(display$transform(row$estimate),format='f',digits=3),
                ' [',formatC(display$transform(row$lower),format='f',digits=3),', ',
                formatC(display$transform(row$upper),format='f',digits=3),']') else .('Not estimable'),
            tauLabel=if(valid)if(row$method=='FE').('0 (fixed)') else
                format(signif(row$tau2,4),trim=TRUE,scientific=FALSE) else '',
            error=if(is.null(row$error))'' else row$error)
    })
    usable <- Filter(function(row)row$valid,rows)
    if(!length(usable))stop(.('No estimator has finite estimates and confidence limits.'),call.=FALSE)
    xr <- range(unlist(lapply(usable,function(row)c(row$lower,row$upper))))
    pad <- max(diff(xr)*.07,.001);xr <- xr+c(-pad,pad)
    xt <- pretty(xr,n=4);xt <- xt[xt>=xr[1]&xt<=xr[2]]
    note <- .('The same studies, moderators, confidence level and selected inference are used for each model. FE fixes tau² at zero and uses z inference. The selected model is highlighted; its estimate is the dashed reference. This comparison is a sensitivity analysis, not a ranking of estimators.')
    if(moderated)note <- paste(note,.('With moderators, the effect shown is the intercept on the analysis scale.'))
    else if(display$active)note <- paste(note,.('Effects and CI labels are back-transformed; positions retain the analysis scale. Tau² remains on the analysis scale.'))
    else note <- paste(note,.('Tau² remains on the analysis scale.'))
    list(kind='estimators',width=900L,displayWidth=820L,responsive=TRUE,
        height=as.integer(215+length(rows)*42),rows=rows,
        xRange=xr,xTicks=xt,xLabels=format(signif(display$transform(xt),4),trim=TRUE,scientific=FALSE),
        reference=as.numeric(context$fit$b[1]),text=list(title=.('Estimator comparison'),
            estimator=.('Estimator'),effect=if(moderated).('Intercept') else display$scale,
            ci=jmvcore::format(.('Estimate [{level}% CI]'),level=key$level),
            tau=.('Between-study variance (tau²)'),selected=.('Selected model'),note=note))
}

mzSynthesisEstimatorPresent <- function(result,comparison,context,key,options) {
    signature <- list(key=mzSynthesisCacheKey(key),value=comparison,backTransform=options$backTransform,
        language=options$translate('Estimator comparison'),version=7L)
    mzSynthesisSvgPresent(result,signature,
        mzSynthesisEstimatorPayload(comparison,context,key,options),mzSynthesisEstimatorScript(),'mz-ms-estimators')
}

mzSynthesisEstimatorScript <- function() r"---(
(() => {
    'use strict';
    const array = x => x == null ? [] : Array.isArray(x) ? x : [x];
    for (const root of document.querySelectorAll('svg.mz-ms-estimators:not([data-mz-ready])')) {
        const p=JSON.parse(root.querySelector('metadata.mz-ms-data').textContent),svg=d3.select(root);
        const rows=array(p.rows),step=42,top=55,bottom=top+(rows.length-1)*step+22;
        const x=d3.scaleLinear().domain(p.xRange).range([230,495]);
        const text=(xx,yy,s,size=13,anchor='start')=>mzSynthesisSvg.text(svg,xx,yy,s,size,anchor);
        const line=(x1,y1,x2,y2,c,w=1)=>mzSynthesisSvg.line(svg,x1,y1,x2,y2,c,w);
        svg.append('rect').attr('width',p.width).attr('height',p.height).attr('fill','white');
        svg.append('title').text(p.text.title);svg.append('desc').text(p.text.note);
        text(18,27,p.text.estimator,13).attr('font-weight',600);
        text(605,27,p.text.ci,13,'middle').attr('font-weight',600);
        text(755,27,'τ²',14,'middle').attr('font-weight',600);
        text(840,27,'I² (%)',14,'middle').attr('font-weight',600);
        line(18,37,882,37,'#555');
        rows.forEach((r,i)=>{
            const y=top+i*step,c=r.active?'#df754f':'#3f70af';
            if(r.active || i%2===0)svg.append('rect').attr('x',15).attr('y',y-17).attr('width',870)
                .attr('height',38).attr('fill',r.active?'#fff0e8':'#f1f4f7');
            const label=text(22,y+4,r.code+' · '+r.label,14);
            if(r.active)label.attr('font-weight',700);
            if(!r.valid){text(605,y+4,r.interval,14,'middle');return;}
            line(x(r.lower),y,x(r.upper),y,c,1.8);
            [r.lower,r.upper].forEach(v=>line(x(v),y-5,x(v),y+5,c));
            svg.append('rect').attr('x',x(r.estimate)-3.5).attr('y',y-3.5).attr('width',7).attr('height',7).attr('fill',c);
            text(605,y+4,r.interval,14,'middle').attr('class','mz-estimator-interval');
            text(755,y+4,r.tauLabel,14,'middle').attr('class','mz-estimator-tau-value');
            text(840,y+4,r.I2Label,14,'middle').attr('class','mz-estimator-i2-value');
        });
        if(Number.isFinite(p.reference)&&p.reference>=p.xRange[0]&&p.reference<=p.xRange[1])
            line(x(p.reference),top-17,x(p.reference),bottom,'#df754f',1.1).attr('stroke-dasharray','4 4');
        const xt=array(p.xTicks),xl=array(p.xLabels);
        svg.append('g').attr('transform',`translate(0,${bottom})`).call(d3.axisBottom(x).tickValues(xt).tickFormat((v,i)=>xl[i])).attr('font-size',11);
        text(362,bottom+42,p.text.effect,12,'middle');
        line(20,bottom+68,42,bottom+68,'#df754f',2);text(50,bottom+72,p.text.selected,12);
        mzSynthesisSvg.wrap(text,20,bottom+101,p.text.note,855,11,15);
        root.querySelector('metadata.mz-ms-data').remove();
        root.setAttribute('data-mz-ready','true');
    }
})();
)---"
