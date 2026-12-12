# Il Core carica scripts da R/<pacchetto>/ e adotta l'SVG nel proprio result Svg.
# Il metadata conserva dati escapati; il codice eseguibile non contiene testo del dataset.
mzSynthesisD3Svg <- function(payload,script,className="mz-ms-sunset") {
    mzEscape <- function(text) {
        for(pair in list(c('&','&amp;'),c('<','&lt;'),c('>','&gt;'),c('"','&quot;')))
            text <- gsub(pair[1],pair[2],text,fixed=TRUE)
        text
    }
    data <- jsonlite::toJSON(payload,auto_unbox=TRUE,digits=NA,na='null',null='null')
    height <- if(is.null(payload$height))590L else as.integer(payload$height)
    width <- if(is.null(payload$width))700L else as.integer(payload$width)
    displayWidth <- if(is.null(payload$displayWidth))width else as.integer(payload$displayWidth)
    displayHeight <- height*displayWidth/width
    sizing <- if(isTRUE(payload$responsive))' style="max-width:100%;height:auto" preserveAspectRatio="xMinYMin meet"' else ''
    paste0('<svg xmlns="http://www.w3.org/2000/svg" class="',className,'" ',
        'width="',displayWidth,'" height="',displayHeight,'" viewBox="0 0 ',width,' ',height,'"',sizing,' role="img" ',
        'aria-label="',mzEscape(payload$text$title),'">',
        '<metadata class="mz-ms-data">',mzEscape(data),'</metadata></svg>',
        '<script>',script,'</script>')
}

# Cache, assets e inizializzazione condivisi da tutti i risultati SVG D3.
# Gli argomenti payload/script sono valutati soltanto quando il contenuto cambia.
mzSynthesisSvgPresent <- function(result,signature,payload,script,className="mz-ms-sunset") {
    signature$svgVersion <- 2L
    signature$locale <- mzSynthesisLocaleKey()
    if(!identical(result$state,signature)||!nzchar(result$content)) {
        result$setContent(mzSynthesisD3Svg(payload,script,className))
        result$setScripts(c('extdata/d3.min.js','extdata/mz-svg.js'))
        result$setState(signature)
    }
    result$setVisible(TRUE)
}

# Sorgente leggibile, non minificato: solo elementi del nostro SVG, nessun bridge.
mzSynthesisSunsetScript <- function() r"---(
(() => {
    'use strict';
    for (const root of document.querySelectorAll('svg.mz-ms-sunset:not([data-mz-ready])')) {
        const data = JSON.parse(root.querySelector('metadata.mz-ms-data').textContent);
        const svg = d3.select(root);
        const text = data.text;
        // ID locali univoci anche con più analisi o grafici sullo stesso documento.
        const token = mzSynthesisSvg.uniqueId('mz-ms');
        root.setAttribute('id',token);
        const bgId = token + '-background', barId = token + '-power', clipId = token + '-plot';
        const left=76, top=48, width=500, height=330, bottom=top+height;
        const x=d3.scaleLinear().domain(data.extent).range([left,left+width]);
        // Con asse reciproco il gradiente è campionato su 1/SE; SE=0 resta al limite.
        const minSE=d3.min(data.studies,d=>d.se)/1.15;
        const y=data.inverse ? d3.scaleLinear().domain([1/data.seMax,1/minSE]).range([bottom,top]) :
            d3.scaleLinear().domain([0,data.seMax]).range([top,bottom]);
        const sy=se=>data.inverse?y(1/Math.max(minSE,se)):y(se);
        const line=d3.line().x(d=>x(d[0])).y(d=>sy(d[1]));
        // Stesse definizioni e punti di colore di Metafora, anche per la barra Power.
        const palettes={viridis:d3.interpolateViridis,cividis:d3.interpolateCividis,magma:d3.interpolateMagma,
            'red-yellow-green':d3.scaleLinear().domain([0,.25,.5,.75,1])
                .range(['#d73027','#fdae61','#ffffbf','#a6d96a','#1a9850']).clamp(true)};
        const color=palettes[data.palette]||palettes['red-yellow-green'];
        svg.attr('font-family','Arial, sans-serif').attr('font-size',12).attr('fill','#222');
        svg.append('rect').attr('width',700).attr('height',590).attr('fill','white');
        svg.append('title').text(text.title);
        svg.append('desc').text(text.note+' '+text.alpha);
        const label=(x,y,value,size=12,anchor='start')=>
            mzSynthesisSvg.text(svg,x,y,value,size,anchor,null,null);
        label(350,23,text.model,15,'middle').attr('font-weight','bold');
        label(left+width,40,'k = '+data.studies.length,11,'end');
        const defs=svg.append('defs');
        defs.append('clipPath').attr('id',clipId).attr('clipPathUnits','userSpaceOnUse')
            .append('rect').attr('x',left).attr('y',top).attr('width',width).attr('height',height);
        const gradient=defs.append('linearGradient').attr('id',bgId).attr('gradientUnits','userSpaceOnUse')
            .attr('x1',0).attr('x2',0).attr('y1',top).attr('y2',bottom);
        const curve=data.curve.filter(d=>!data.inverse||d.se>=minSE);
        if(data.inverse) {
            // Interpolazione della sola mappa colore, non dei risultati statistici.
            const power=d3.scaleLinear().domain(data.curve.map(d=>d.se)).range(data.curve.map(d=>d.power)).clamp(true);
            curve.push({se:minSE,power:power(minSE)});
        }
        curve.sort((a,b)=>sy(a.se)-sy(b.se));
        gradient.selectAll('stop').data(curve).join('stop')
            .attr('offset',d=>Math.max(0,Math.min(1,(sy(d.se)-top)/height))).attr('stop-color',d=>color(d.power));
        svg.append('rect').attr('class','mz-power-background').attr('x',left).attr('y',top)
            .attr('width',width).attr('height',height).attr('fill',`url(#${bgId})`);
        svg.append('line').attr('class','mz-zero-line').attr('clip-path',`url(#${clipId})`)
            .attr('x1',x(0)).attr('x2',x(0)).attr('y1',top).attr('y2',bottom)
            .attr('stroke','#5b6268').attr('stroke-width',1).attr('stroke-dasharray','4,4')
            .append('title').text(text.zero);
        const contourSE=data.curve.filter(d=>!data.inverse||d.se>=minSE).map(d=>d.se);
        if(data.inverse)contourSE.unshift(minSE);
        // Imbuto del pooled sempre presente; i contorni del null si aggiungono.
        for(const sign of [-1,1])svg.append('path').attr('class','mz-reference-funnel')
            .attr('clip-path',`url(#${clipId})`)
            .attr('d',line(contourSE.map(se=>[data.referenceFunnel.center+sign*data.referenceFunnel.z*se,se])))
            .attr('fill','none').attr('stroke','#445b6e').attr('stroke-width',1.2).attr('stroke-dasharray','3,3');
        const colors=['#1b2631','#2874a6','#c0392b'],dash=['15,6','10,5','5,3'];
        for(const [i,c] of data.contours.entries()) {
            for(const sign of [-1,1])svg.append('path').attr('class','mz-null-contour')
                .attr('clip-path',`url(#${clipId})`)
                .attr('d',line(contourSE.map(se=>[sign*c.z*se,se]))).attr('fill','none')
                .attr('stroke',colors[i]).attr('stroke-width',1.5).attr('stroke-dasharray',dash[i]);
        }
        svg.append('line').attr('class','mz-pooled-line').attr('x1',x(data.effect)).attr('x2',x(data.effect))
            .attr('y1',top).attr('y2',bottom).attr('stroke','#245b9e').attr('stroke-width',2)
            .append('title').text(text.pooled+': '+d3.format('.3~g')(data.displayEffect)+'\n'+text.note);
        const groups=[...new Set(data.studies.map(d=>d.group))];
        const symbols=[d3.symbolCircle,d3.symbolSquare,d3.symbolTriangle,d3.symbolDiamond,d3.symbolCross,d3.symbolStar];
        const groupColor=d3.scaleOrdinal(groups,d3.schemeTableau10);
        svg.append('g').selectAll('path').data(data.studies).join('path').attr('class','mz-study')
            .attr('d',d=>d3.symbol(symbols[groups.indexOf(d.group)%symbols.length],45)())
            .attr('transform',d=>`translate(${x(d.effect)},${sy(d.se)})`)
            .attr('fill',d=>data.hasGroups?groupColor(d.group):'#222').attr('stroke','white').attr('stroke-width',.7)
            .append('title').text(d=>d.label+'\n'+text.x+': '+d3.format('.3~g')(d.displayEffect)+
                '\n'+text.se+': '+d3.format('.3~g')(d.se)+'\n'+text.power+': '+d3.format('.1%')(d.power));
        const tickMap=new Map(data.ticks.map((v,i)=>[v,data.tickLabels[i]]));
        svg.append('g').attr('transform',`translate(0,${bottom})`)
            .call(d3.axisBottom(x).tickValues(data.ticks).tickFormat(v=>tickMap.get(v)));
        svg.append('g').attr('transform',`translate(${left},0)`).call(d3.axisLeft(y).ticks(6));
        label(left+width/2,bottom+42,text.x,12,'middle');
        label(0,0,text.y,12,'middle').attr('transform',`translate(20,${top+height/2}) rotate(-90)`);
        // Asse Power: soglie realmente attraversate dalla curva, senza tick inventati.
        svg.append('line').attr('x1',left+width).attr('x2',left+width)
            .attr('y1',top).attr('y2',bottom).attr('stroke','#888');
        let lastPowerY=-Infinity;
        const powerTicks=[];
        for(const target of d3.range(.1,1.001,.1)){
            for(let i=0;i<curve.length-1;i++){
                const a=curve[i],b=curve[i+1];
                if(target>=Math.min(a.power,b.power)&&target<=Math.max(a.power,b.power)&&a.power!==b.power){
                    powerTicks.push({value:target,y:sy(a.se)+(sy(b.se)-sy(a.se))*(target-a.power)/(b.power-a.power)});break;
                }
            }
        }
        powerTicks.sort((a,b)=>a.y-b.y).forEach(t=>{
            if(t.y-lastPowerY<13)return;lastPowerY=t.y;
            svg.append('line').attr('x1',left+width).attr('x2',left+width+5).attr('y1',t.y).attr('y2',t.y).attr('stroke','#888');
            label(left+width+9,t.y+4,d3.format('.0%')(t.value),10);
        });
        label(0,0,text.power,12,'middle').attr('transform',`translate(647,${top+height/2}) rotate(90)`);
        {
            svg.append('line').attr('class','mz-reference-legend').attr('x1',left).attr('x2',left+23)
                .attr('y1',430).attr('y2',430).attr('stroke','#445b6e').attr('stroke-dasharray','3,3');
            label(left+29,434,text.reference,10).attr('class','mz-reference-legend');
        }
        const pooledLegendX=left+280;
        svg.append('line').attr('class','mz-pooled-legend').attr('x1',pooledLegendX).attr('x2',pooledLegendX+23)
            .attr('y1',430).attr('y2',430).attr('stroke','#245b9e').attr('stroke-width',2);
        label(pooledLegendX+29,434,text.pooled,10).attr('class','mz-pooled-legend');
        // Contorni del null e linea pooled sono distinti; legenda interamente nel nostro SVG.
        data.contours.forEach((c,i)=>{
            const lx=left+i*168;
            svg.append('line').attr('x1',lx).attr('x2',lx+23).attr('y1',444).attr('y2',444)
                .attr('stroke',colors[i]).attr('stroke-dasharray',dash[i]);
            label(lx+29,448,c.label,10).attr('class','mz-null-contour-label');
        });
        const bar=defs.append('linearGradient').attr('id',barId);
        bar.selectAll('stop').data(d3.range(0,1.001,.025)).join('stop')
            .attr('offset',d=>d).attr('stop-color',d=>color(d));
        svg.append('rect').attr('x',215).attr('y',465).attr('width',260).attr('height',12)
            .attr('fill',`url(#${barId})`).attr('stroke','#888').attr('stroke-width',.5);
        label(205,475,text.power,11,'end');
        const bs=d3.scaleLinear().domain([0,1]).range([215,475]);
        svg.append('g').attr('transform','translate(0,477)').call(d3.axisBottom(bs).ticks(5).tickFormat(d3.format('.0%')));
        // Wrapping misurato nel nostro SVG: non impone dimensioni al contenitore jamovi.
        const wrap=(value,y,font=10)=>mzSynthesisSvg.wrap(label,30,y,value,640,font,14);
        let next=wrap(text.caption,518);
        next=wrap(text.note,next+18);next=wrap(text.alpha,next+15);
        if(data.hasGroups){
            let gx=30,gy=next+19;
            for(const [i,group] of groups.entries()){
                const item=label(gx+16,gy,group,10);const itemWidth=item.node().getComputedTextLength()+40;
                if(gx+itemWidth>670&&gx>30){gx=30;gy+=17;item.attr('x',gx+16).attr('y',gy);}
                svg.append('path').attr('d',d3.symbol(symbols[i%symbols.length],35)())
                    .attr('transform',`translate(${gx+5},${gy-4})`).attr('fill',groupColor(group));
                gx+=itemWidth;
            }
            const fullHeight=Math.max(590,gy+18);
            svg.attr('height',fullHeight).attr('viewBox',`0 0 700 ${fullHeight}`);
        }
        // Rimuove i soli dati di supporto dall'SVG esportabile dopo il disegno.
        svg.select('metadata.mz-ms-data').remove();
        root.setAttribute('data-mz-ready','true');
    }
})();
)---"
