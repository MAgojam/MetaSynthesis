
'use strict';
// One sizing rule for native combos: longest translated option plus native
// padding/arrow; the cell remains the upper bound. Never use width:0.
const contexts=new WeakMap();
module.exports=function sizeNativeCombos(ui){
    const root=ui.mzPanel?.el;if(!root)return;
    let context=contexts.get(root);
    if(!context){context=root.ownerDocument.createElement('canvas').getContext('2d');contexts.set(root,context);}
    for(const input of root.querySelectorAll('select')){
        const style=root.ownerDocument.defaultView.getComputedStyle(input);
        context.font=style.font;
        const width=Math.ceil(Math.max(0,...Array.from(input.options,o=>context.measureText(o.textContent).width))+
            parseFloat(style.paddingLeft||0)+parseFloat(style.paddingRight||0)+28);
        const margins=parseFloat(style.marginLeft||0)+parseFloat(style.marginRight||0);
        input.style.setProperty('--mz-ms-select-width',width+'px');
        input.style.setProperty('--mz-ms-select-margins',margins+'px');
        input.classList.add('mz-ms-measured-select');
        const grid=input.parentElement?.parentElement;
        if(grid&&grid.children.length===2)grid.classList.add('mz-ms-native-field');
        else if(grid?.tagName==='JMV-BORDERGRID')grid.classList.add('mz-ms-combo-body');
    }
    const paired=[ui.pchForest?.input,ui.forestOrder?.input].filter(Boolean);
    if(paired.length===2){
        const preferred=Math.max(...paired.map(e=>parseFloat(e.style.getPropertyValue('--mz-ms-select-width'))));
        let labelWidth=0;
        for(const e of paired){const grid=e.parentElement?.parentElement;
            const label=grid?.querySelector('label');if(label){const style=root.ownerDocument.defaultView.getComputedStyle(label);context.font=style.font;const extra=['marginLeft','marginRight','paddingLeft','paddingRight'].reduce((sum,key)=>sum+(parseFloat(style[key])||0),0);labelWidth=Math.max(labelWidth,Math.ceil(context.measureText(label.textContent).width+extra+2));}}
        for(const e of paired){e.style.setProperty('--mz-ms-select-width',preferred+'px');
            const grid=e.parentElement?.parentElement;if(grid){grid.classList.add('mz-ms-forest-order-pair');grid.style.setProperty('--mz-ms-forest-label-width',labelWidth+'px');}}
    }
    const selection=[ui.selModelType?.input,ui.selectionAlternative?.input].filter(Boolean);
    if(selection.length===2){
        let width=0;
        for(const e of selection){const label=e.parentElement?.parentElement?.querySelector('label');
            if(label){const style=root.ownerDocument.defaultView.getComputedStyle(label);context.font=style.font;
                const extra=['marginLeft','marginRight','paddingLeft','paddingRight'].reduce((sum,key)=>sum+(parseFloat(style[key])||0),0);
                width=Math.max(width,Math.ceil(context.measureText(label.textContent).width+extra+2));}}
        for(const e of selection){const grid=e.parentElement?.parentElement;if(grid){grid.classList.add('mz-ms-aligned-fields');grid.style.setProperty('--mz-ms-label-width',width+'px');}}
    }

};
