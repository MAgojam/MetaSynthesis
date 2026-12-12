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
    const family = ui.modelType.value();
    const key = family === 'generic' ? 'generic_' + ui.meaType.value() : family;
    const blocked = new Set((required[key] || []).flatMap(name => {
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
