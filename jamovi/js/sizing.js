
'use strict';
// La larghezza comprende il testo tradotto più lungo e la corsia della freccia.
// La cella limita la larghezza; l'altezza rimane quella del select nativo.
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
    const inputs=[...root.querySelectorAll('select')].filter(input=>input.options.length);
    // Tre fasi condivise: togliere lo stile, leggere le misure native, poi
    // leggere le misure decorate. Evita un layout forzato per ogni singola combo.
    for(const input of inputs){
        input.classList.add('mz-ms-measured-select');
        input.classList.remove('mz-ms-styled-select');
    }
    const nativeSizes=inputs.map(input=>{
        const height=input.getBoundingClientRect().height;
        const native=root.ownerDocument.defaultView.getComputedStyle(input);
        const extra=['paddingTop','paddingBottom','borderTopWidth','borderBottomWidth'].reduce((sum,key)=>sum+(parseFloat(native[key])||0),0);
        return {input,height,line:Math.max(0,height-extra)};
    });
    for(const {input,height,line} of nativeSizes){
        if(height>0)input.style.setProperty('--mz-ms-select-line-height',line+'px');
        input.classList.add('mz-ms-styled-select');
    }
    const measured=inputs.map(input=>{
        const style=root.ownerDocument.defaultView.getComputedStyle(input);
        // Il font del canvas non deve dipendere dalla shorthand con line-height.
        context.font=[style.fontStyle,style.fontWeight,style.fontSize,style.fontFamily].join(' ');
        const width=Math.ceil(Math.max(0,...Array.from(input.options,o=>context.measureText(o.textContent).width))+
            // Conserva la corsia anche quando il Core sta completando lo stile.
            Math.max(8,parseFloat(style.paddingInlineStart)||0)+Math.max(28,parseFloat(style.paddingInlineEnd)||0)+
            parseFloat(style.borderLeftWidth||0)+parseFloat(style.borderRightWidth||0)+2);
        const margins=parseFloat(style.marginLeft||0)+parseFloat(style.marginRight||0);
        return {input,width,margins};
    });
    for(const {input,width,margins} of measured){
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
        // Il limite comprende label, scelta più lunga, freccia e margini.
        // Le due piste centrali possono restringersi, ma non assorbire lo spazio dei titoli.
        const margins=Math.max(...paired.map(e=>parseFloat(e.style.getPropertyValue('--mz-ms-select-margins'))||0));
        ui.mzOptionsGrid_forest?.el?.style.setProperty('--mz-ms-forest-half-column',
            ((labelWidth+preferred+margins)/2)+'px');
        // Il titolo RoB si estende sulle prime due colonne: non deve aumentare
        // il minimo della prima colonna quando si restringono le combo centrali.
        const checks=[ui.forest?.el,ui.forestTableShow?.el].filter(e=>e&&e.getBoundingClientRect().width>0);
        if(checks.length){const width=Math.max(...checks.map(e=>{const style=root.ownerDocument.defaultView.getComputedStyle(e),cell=root.ownerDocument.defaultView.getComputedStyle(e.parentElement);
            return e.getBoundingClientRect().width+(parseFloat(style.marginLeft)||0)+(parseFloat(style.marginRight)||0)+
                (parseFloat(cell.paddingLeft)||0)+(parseFloat(cell.paddingRight)||0);}));
            ui.mzOptionsGrid_forest?.el?.style.setProperty('--mz-ms-forest-first-half',(width/2)+'px');}
    }
    const selection=[ui.selModelType?.input,ui.selectionAlternative?.input].filter(Boolean);
    if(selection.length===2){
        const preferred=Math.max(...selection.map(e=>parseFloat(e.style.getPropertyValue('--mz-ms-select-width'))));
        let width=0;
        for(const e of selection){const label=e.parentElement?.parentElement?.querySelector('label');
            if(label){const style=root.ownerDocument.defaultView.getComputedStyle(label);context.font=style.font;
                const extra=['marginLeft','marginRight','paddingLeft','paddingRight'].reduce((sum,key)=>sum+(parseFloat(style[key])||0),0);
                width=Math.max(width,Math.ceil(context.measureText(label.textContent).width+extra+2));}}
        for(const e of selection){e.style.setProperty('--mz-ms-select-width',preferred+'px');
            const grid=e.parentElement?.parentElement;if(grid){grid.classList.add('mz-ms-aligned-fields');grid.style.setProperty('--mz-ms-label-width',width+'px');}}
    }
    // I due metodi affiancati nei gruppi Bias condividono la larghezza richiesta.
    const methods=[ui.asymmetryMethod?.input,ui.methodPunif?.input].filter(Boolean);
    if(methods.length===2){
        const width=Math.max(...methods.map(e=>parseFloat(e.style.getPropertyValue('--mz-ms-select-width'))));
        for(const e of methods)e.style.setProperty('--mz-ms-select-width',width+'px');
    }
    const parameter=ui.selectionProfileParameter?.input;
    if(parameter)parameter.style.setProperty('--mz-ms-select-width',Math.max(64,parseFloat(parameter.style.getPropertyValue('--mz-ms-select-width')))+'px');
    // Le due celle della direzione seguono il testo tradotto, non un vecchio limite fisso.
    const direction=ui.cumulativeDirection?.input,row=direction?.closest('.mz-ms-cumulative-order-row');
    if(row){
        const width=parseFloat(direction.style.getPropertyValue('--mz-ms-select-width'));
        const margins=parseFloat(direction.style.getPropertyValue('--mz-ms-select-margins'))||0;
        row.style.setProperty('--mz-direction-slot',Math.ceil((width+margins+6)/2)+'px');
    }
    alignModelChecks(ui,root);
    alignOptionalSource(ui,root);
};
