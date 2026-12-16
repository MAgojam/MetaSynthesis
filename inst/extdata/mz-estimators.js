// Renderer condiviso: legge solo i dati dell’SVG e conserva i calcoli statistici in R.
globalThis.mzSynthesisRenderEstimators = () => {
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
};
