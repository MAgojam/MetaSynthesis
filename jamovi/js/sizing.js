
'use strict';
// Una sola regola per le combo: testo tradotto più lungo, con spazi e freccia
// nativi; la cella limita la larghezza massima. Non usare width:0.
const onDispose=require('./lifecycle');
const contexts=new WeakMap(), alignments=new WeakMap(), optionalSources=new WeakMap();
// Il Core misura il supplier prima del restyling: segue il bordo del ricevitore finale.
function alignOptionalSource(ui,root){
    const group=ui.supplier_common?.el,last=ui.biasStudyId?.el;
    if(!group||!ui.maiveN?.el||!last)return;
    let alignment=optionalSources.get(root);
    if(!alignment){
        const update=()=>{
            const source=group.querySelector('jmv-selectgrid.silky-variable-supplier');
            if(!source||last.getBoundingClientRect().width===0)return;
            const height=last.getBoundingClientRect().bottom-source.getBoundingClientRect().top;
            const previous=parseFloat(source.style.getPropertyValue('--mz-ms-optional-source-height'))||0;
            if(height>0&&Math.abs(height-previous)>.2)
                source.style.setProperty('--mz-ms-optional-source-height',height+'px');
        };
        const Observer=root.ownerDocument.defaultView.ResizeObserver;
        alignment={update,observer:typeof Observer==='function'?new Observer(update):null};
        alignment.observer?.observe(group);alignment.observer?.observe(last);
        optionalSources.set(root,alignment);
        onDispose(ui.mzPanel,()=>{alignment.observer?.disconnect();optionalSources.delete(root);});
    }
    alignment.update();
}
function alignModelChecks(ui,root){
    const group=ui.mzEstimatorChecks?.el,diagnostics=ui.mzRoadmapChecks?.el,vif=ui.vifTableShow?.el;
    if(!group||!diagnostics||!vif)return;
    let alignment=alignments.get(root);
    if(!alignment){
        const update=()=>{
            const plot=group.querySelector('input[type="checkbox"]'),input=vif.querySelector('input[type="checkbox"]'),cell=vif.parentElement;
            if(!plot||!input||plot.getBoundingClientRect().width===0)return;
            const previous=parseFloat(cell.style.getPropertyValue('--mz-ms-vif-offset'))||0;
            const base=input.getBoundingClientRect().left-cell.getBoundingClientRect().left-previous;
            const offset=plot.getBoundingClientRect().left-cell.getBoundingClientRect().left-base;
            if(Math.abs(offset-previous)>.2)cell.style.setProperty('--mz-ms-vif-offset',offset+'px');
        };
        const Observer=root.ownerDocument.defaultView.ResizeObserver;
        alignment={update,observer:typeof Observer==='function'?new Observer(update):null};
        alignment.observer?.observe(group);alignments.set(root,alignment);
        onDispose(ui.mzPanel,()=>{
            alignment.observer?.disconnect();
            alignments.delete(root);contexts.delete(root);
        });
    }
    alignment.update();
}
module.exports=function sizeNativeCombos(ui){
    const root=ui.mzPanel?.el;if(!root)return;
    let context=contexts.get(root);
    if(!context){context=root.ownerDocument.createElement('canvas').getContext('2d');if(!context)return;contexts.set(root,context);}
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
    alignModelChecks(ui,root);
    alignOptionalSource(ui,root);
};
