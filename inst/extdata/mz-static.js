// Renderer condiviso: legge solo i dati dell’SVG e conserva i calcoli statistici in R.
globalThis.mzSynthesisRenderStatic = () => {
    'use strict';
    const array = x => x == null ? [] : Array.isArray(x) ? x : [x];
    for (const root of document.querySelectorAll('svg.mz-ms-static:not([data-mz-ready])')) {
        const p = JSON.parse(root.querySelector('metadata.mz-ms-data').textContent);
        const profile = p.kind === 'profile';
        const svg = d3.select(root), box = p.layout || {left:90,right:665,top:55,bottom:profile?350:390};
        const x = d3.scaleLinear().domain(p.xRange).range([box.left,box.right]);
        const y = d3.scaleLinear().domain(p.yRange).range([box.bottom,box.top]);
        const text = (xx,yy,s,size=13) => mzSynthesisSvg.text(svg,xx,yy,s,size);
        svg.append('rect').attr('width',p.width||700).attr('height',p.height||590).attr('fill','white');
        svg.append('title').text(p.text.title);svg.append('desc').text(p.text.note);
        if(!p.noTitle)text(350,27,p.text.title,17).attr('text-anchor','middle').attr('font-weight',600);
        const xt = array(p.xTicks), xl = array(p.xLabels), yt = array(p.yTicks), yl = array(p.yLabels);
        if(profile)svg.append('g').selectAll('line').data(yt).enter().append('line')
            .attr('x1',box.left).attr('x2',box.right).attr('y1',v=>y(v)).attr('y2',v=>y(v))
            .attr('stroke','#e7ebef').attr('stroke-width',1);
        const xAxis=svg.append('g').attr('transform',`translate(0,${box.bottom})`).call(d3.axisBottom(x)
            .tickValues(xt).tickFormat((v,i)=>xl[i])).attr('font-size',profile?13:12);
        const yAxis=svg.append('g').attr('transform',`translate(${box.left},0)`).call(d3.axisLeft(y)
            .tickValues(yt).tickFormat((v,i)=>yl[i])).attr('font-size',profile?13:12);
        if(p.cleanAxes)xAxis.remove();
        if(p.cleanAxes||p.cleanY){yAxis.select('.domain').remove();yAxis.selectAll('.tick line').remove();yAxis.attr('font-size',13);}
        if(p.text.xlabel)text(p.layout?(box.left+box.right)/2:375,box.bottom+40,p.text.xlabel).attr('text-anchor','middle');
        const middle=p.layout?(box.top+box.bottom)/2:profile?(box.top+box.bottom)/2:225;
        if(p.text.ylabel)text(20,middle,p.text.ylabel).attr('text-anchor','middle').attr('transform',`rotate(-90,20,${middle})`);
        // Un ritaglio per SVG evita ID condivisi tra risultati salvati indipendenti.
        const clip = svg.append('defs').append('clipPath');
        const id = mzSynthesisSvg.uniqueId('mz-static');
        clip.attr('id',id).append('rect').attr('x',box.left).attr('y',box.top)
            .attr('width',box.right-box.left).attr('height',box.bottom-box.top);
        const plot = svg.append('g').attr('clip-path',`url(#${id})`);
        const entries = [];
        for(const bar of array(p.rects))plot.append('rect')
            .attr('x',Math.min(x(bar.x0),x(bar.x1))).attr('y',Math.min(y(bar.y0),y(bar.y1)))
            .attr('width',Math.abs(x(bar.x1)-x(bar.x0))).attr('height',Math.abs(y(bar.y1)-y(bar.y0)))
            .attr('fill',bar.colour).attr('stroke','white').attr('stroke-width',.5);
        for(const ref of array(p.refs)) {
            const horizontal=ref.y!==undefined;
            plot.append('line').attr('x1',horizontal?box.left:x(ref.x)).attr('x2',horizontal?box.right:x(ref.x))
                .attr('y1',horizontal?y(ref.y):box.top).attr('y2',horizontal?y(ref.y):box.bottom)
                .attr('stroke',ref.colour).attr('stroke-width',1.3).attr('stroke-dasharray',ref.dash);
            if(ref.label)entries.push(ref);
        }
        for(const guide of array(p.guides))plot.append('line').attr('x1',x(guide.x)).attr('x2',x(guide.x)).attr('y1',box.top).attr('y2',box.bottom).attr('stroke',guide.colour);
        for(const s of array(p.series)) {
            const xs=array(s.x), ys=array(s.y), pairs=xs.map((v,i)=>[v,ys[i],array(s.tips)[i]]).filter(d=>Number.isFinite(d[0])&&Number.isFinite(d[1]));
            if(s.points) plot.selectAll(null).data(pairs).enter().append('circle')
                .attr('cx',d=>x(d[0])).attr('cy',d=>y(d[1])).attr('r',s.radius||3.6)
                .attr('fill',s.hollow?'white':s.colour).attr('stroke',s.colour).attr('stroke-width',1.3)
                .append('title').text(d=>d[2]||'');
            else plot.append('path').datum(pairs).attr('d',d3.line().x(d=>x(d[0])).y(d=>y(d[1])))
                .attr('fill','none').attr('stroke',s.colour).attr('stroke-width',1.6).attr('stroke-dasharray',s.dash);
            if(s.caps)for(const d of pairs)plot.append('line').attr('x1',x(d[0])).attr('x2',x(d[0])).attr('y1',y(d[1])-3).attr('y2',y(d[1])+3).attr('stroke',s.colour);
            if(s.symbol)for(const d of pairs)text(x(d[0]),y(d[1])+4,s.symbol,13).attr('text-anchor','middle').attr('fill',s.symbol==='·'?'#ffffff':'white').attr('font-weight','bold');
            if(s.label && (pairs.length||s.legendOnly))entries.push(s);
        }
        entries.forEach((s,i)=>{
            const legendLeft=p.legendLeft??box.left;
            const xx=legendLeft+(i%2)*(p.layout?((p.legendRight||box.right)-legendLeft)/2:285), yy=(box.legendY||(profile?414:454))+Math.floor(i/2)*20;
            if(s.points)svg.append('circle').attr('cx',xx+10).attr('cy',yy-4).attr('r',3.6)
                .attr('fill',s.hollow?'white':s.colour).attr('stroke',s.colour);
            else svg.append('line').attr('x1',xx).attr('x2',xx+22).attr('y1',yy-4).attr('y2',yy-4)
                .attr('stroke',s.colour).attr('stroke-dasharray',s.dash);
            if(s.symbol)text(xx+10,yy,s.symbol,11).attr('text-anchor','middle').attr('fill','white').attr('font-weight','bold');
            text(xx+29,yy,s.label,11);
        });
        for(const a of array(p.annotations))text(a.x,a.y,a.label,a.size||12).attr('text-anchor',a.anchor||'middle').attr('font-weight',a.weight||'normal').attr('fill',a.colour||'#333');
        mzSynthesisSvg.wrap(text,p.noteLeft||box.left,box.noteY||(profile?474:526),p.text.note,p.noteWidth||(p.layout?box.right-box.left:570),11,15);
        root.querySelector('metadata.mz-ms-data').remove();
        root.setAttribute('data-mz-ready','true');
    }
};
