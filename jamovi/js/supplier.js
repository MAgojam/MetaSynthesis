'use strict';

// Una riserva usa pullItem/pushItem del supplier nativo: il Core gestisce
// visibilità, ricerca e selezione. Nessuna modifica alle opzioni dell'analisi.
const instances = new WeakMap();
const required = {
    dichotomous: ['study_dichotomous','ai','bi','ci','di'],
    means: ['study_means','n1i','m1i','sd1i','n2i','m2i','sd2i'],
    singleMean: ['study_singleMean','n','mean','sd'],
    correlations: ['study_correlations','ri','corN'],
    reliability: ['study_reliability','alpha','items','alphaN'],
    proportions: ['study_proportions','xi','propN'],
    generic_vimt: ['study_generic_vimt','yi_vimt','vi_vimt'],
    generic_seimt: ['study_generic_seimt','yi_seimt','vi_seimt'],
    generic_cimt: ['study_generic_cimt','yi_cimt','ciLower_cimt','ciUpper_cimt']
};

function requiredTargets(ui){
    const family=ui.modelType?.value();
    const key=family==='generic'?'generic_'+ui.meaType.value():family;
    if(!['means','singleMean'].includes(family))return required[key]||[];
    let names=[family==='means'?'study_means':'study_singleMean'];
    for(let i=1;i<=(family==='means'?2:1);i++){
        const mode=ui['meanSource'+i]?.value()||'reported';
        names.push(family==='means'?'n'+i+'i':'n');
        if(mode==='reported')names.push(...(family==='means'?['m'+i+'i','sd'+i+'i']:['mean','sd']));
        else{
            const fields=mode==='quartiles'?['Median','Q1','Q3']:mode==='range'?['Median','Min','Max']:['Median','Q1','Q3','Min','Max'];
            names.push(...fields.map(f=>'summary'+f+i));
        }
    }
    return names;
}

// Advanced sources are subsets of the assigned moderators, using the native
// common supplier's metadata. These sources keep native drag/drop and selection.
function updateModeratorSources(ui) {
    const source=ui.supplier_common;
    if (!source || !ui.moderator) return;
    const selected=ui.moderator.value()||[], items=source.value()||[];
    const byName=new Map(items.map(item=>[item.value.toString(),item]));
    // Do not clear saved assignments while native column metadata is loading.
    if (selected.some(name=>!byName.has(name))) return;
    const candidates=selected.map(name=>byName.get(name));
    const definitions=[
        ['supplier_quadratic','quadraticModerators',true,item=>item.properties?.measureType==='continuous' && ['integer','decimal'].includes(item.properties.dataType)],
        ['supplier_contrasts','contrastModerator',false,item=>['nominal','ordinal'].includes(item.properties?.measureType)],
        ['supplier_predictions','predictionModerator',false,item=>['continuous','nominal','ordinal'].includes(item.properties?.measureType)]
    ];
    const signature=list=>JSON.stringify(list.map(item=>[item.value.toString(),item.properties?.measureType,item.properties?.dataType]));
    const populate=(target,eligible)=>{
        if (target && signature(target.value()||[])!==signature(eligible))
            target.setValue(eligible.map(item=>({value:item.value,properties:{...item.properties,permitted:true}})));
    };
    // Native variable rows draw their own type icons from these same metadata.
    populate(ui.mzTermSupplier,candidates);
    for (const [sourceName,optionName,multiple,accept] of definitions) {
        const target=ui[sourceName], control=ui[optionName];
        if (!target || !control) continue;
        const eligible=candidates.filter(accept);
        populate(target,eligible);
        const allowed=new Set(eligible.map(item=>item.value.toString()));
        const value=control.value(), kept=multiple?(value||[]).filter(name=>allowed.has(name)):(allowed.has(value)?value:null);
        if (JSON.stringify(kept)!==JSON.stringify(value)) control.setValue(kept);
    }
    if (ui.supplier_predictions && ui.predictionBy) {
        const allowed=new Set(ui.supplier_predictions.value().map(item=>item.value.toString()));
        const by=ui.predictionBy.value();
        if (by!=null && (!allowed.has(by) || by===ui.predictionModerator.value())) ui.predictionBy.setValue(null);
    }
}

function update(ui) {
    const source = ui.supplier_common;
    if (!source || !ui.modelType) return;
    let state = instances.get(source);
    if (!state) {
        state = { reservations: new Map(), disposed: false };
        instances.set(source,state);
        const refresh = () => update(ui);
        const trigger = source.getTrigger('value');
        source.on(trigger,refresh);
        const owner = ui.mzPanel, previous = owner.onDisposed;
        owner.onDisposed = function(...args) {
            state.disposed = true;
            source.off(trigger,refresh);
            instances.delete(source);
            if (typeof previous === 'function') previous.apply(this,args);
        };
    }
    if (state.disposed) return;
    updateModeratorSources(ui);
    const family = ui.modelType.value();
    const key = family === 'generic' ? 'generic_' + ui.meaType.value() : family;
    const blocked = new Set(requiredTargets(ui).flatMap(name => {
        const value = ui[name] ? ui[name].value() : null;
        return (Array.isArray(value) ? value : [value]).filter(v => typeof v === 'string' && v !== '');
    }));
    const items = source.value(), current = new Map(items.map(item => [item.value.toString(),item]));
    let changed = false;
    for (const [name,item] of state.reservations) {
        if (current.get(name) !== item || !blocked.has(name)) {
            if (current.get(name) === item) source.pushItem(item.value);
            state.reservations.delete(name);
            changed = true;
        }
    }
    for (const [name,item] of current) {
        if (blocked.has(name) && state.reservations.get(name) !== item) {
            source.pullItem(item.value);
            state.reservations.set(name,item);
            changed = true;
        }
    }
    if (changed) {
        if (source.getSelectedItems().some(item => blocked.has(item.value.toString())))
            source.dropTargetElement().clearSelection();
        source.filterSuppliersList();
    }
}

module.exports = update;
module.exports.requiredTargets=requiredTargets;

module.exports.updateModeratorSources=updateModeratorSources;
