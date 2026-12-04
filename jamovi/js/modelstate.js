'use strict';

// I campi visibili sono il profilo attivo. Gli altri profili vengono conservati
// in Array/Group nativi: serializzazione OMV e rinomina colonne restano al Core.
// Non usare localStorage né JSON in una String per i riferimenti alle variabili.
const instances = new WeakMap();
const clone = value => value === undefined ? null : JSON.parse(JSON.stringify(value));

function observe(ui) {
    if (!ui.modelType || !ui.modelSettings) return;
    const state = instances.get(ui);
    if (state && state.restoring) return;
    // loaded/update sono batch del Core (apertura OMV, undo/redo, dati esterni):
    // i loro campi attivi sono già autorevoli, non vanno sovrascritti.
    instances.set(ui, { family: ui.modelType.value(), restoring: false });
}

function switchModel(ui) {
    if (!ui.modelType || !ui.modelSettings) return;
    const state = instances.get(ui);
    const family = ui.modelType.value();
    if (!state || state.restoring || state.family === family) return;
    const option = ui.modelSettings.getOption();
    const options = option.options;
    const fields = option.getProperties([0]).elements.filter(field => field.name !== 'family');
    const profiles = clone(ui.modelSettings.value() || []);
    const previous = { family: state.family };
    for (const field of fields) previous[field.name] = clone(options.getOption(field.name).getValue());
    const saved = profiles.findIndex(profile => profile.family === state.family);
    if (saved < 0) profiles.push(previous);
    else profiles[saved] = previous;
    const target = profiles.find(profile => profile.family === family);

    state.restoring = true;
    state.family = family;
    // Lo stesso edit scope del ModeSelector invia al server un solo batch
    // coerente: famiglia nuova, campi ripristinati e profili conservati.
    option.runInEditScope(() => {
        try {
            ui.modelSettings.setValue(profiles);
            for (const field of fields) {
                const value = target && Object.prototype.hasOwnProperty.call(target, field.name)
                    ? target[field.name] : field.default;
                options.setOptionValue(field.name, clone(value));
            }
        } finally {
            state.restoring = false;
        }
    });
}

module.exports = { observe, switchModel, restoring: ui => instances.get(ui)?.restoring === true };
