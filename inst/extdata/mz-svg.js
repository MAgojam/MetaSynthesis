// Shared SVG presentation primitives. Data and inference remain in R.
// Only the SVG passed by its renderer is modified; no events or network access.
(() => {
    'use strict';
    const text = (svg, x, y, value, size=13, anchor=null, font='sans-serif', colour='#333') => {
        const node=svg.append('text').attr('x',x).attr('y',y).attr('font-size',size);
        if(anchor!==null)node.attr('text-anchor',anchor);
        if(font!==null)node.attr('font-family',font);
        if(colour!==null)node.attr('fill',colour);
        return node.text(value);
    };
    const line = (svg,x1,y1,x2,y2,colour,width=1) => svg.append('line')
        .attr('x1',x1).attr('y1',y1).attr('x2',x2).attr('y2',y2)
        .attr('stroke',colour).attr('stroke-width',width);
    const wrap = (label,x,y,value,width,size=11,step=15) => {
        const node=label(x,y,'',size);let row='',count=0;
        let span=node.append('tspan').attr('x',x).attr('dy',0);
        for(const word of value.split(/\s+/)) {
            const trial=row?row+' '+word:word;span.text(trial);
            const measured=span.node().getComputedTextLength();
            const length=measured>0?measured:trial.length*size*.6;
            if(length>width&&row) {
                span.text(row);span=node.append('tspan').attr('x',x).attr('dy',step).text(word);
                count++;row=word;
            } else row=trial;
        }
        return y+count*step;
    };
    let sequence=0;
    const uniqueId = prefix => {
        let id;
        do {id=prefix+'-'+(++sequence);} while(document.getElementById(id));
        return id;
    };
    globalThis.mzSynthesisSvg=Object.freeze({text,line,wrap,uniqueId});
})();
