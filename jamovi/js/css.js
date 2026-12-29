'use strict';
// Estetica Metafora richiesta dall'autore, circoscritta al supplier MetaSynthesis.
// Binding e trasferimenti restano nativi; nessuna modifica al documento Results.
module.exports = `
.mz-ms-panel { min-width: 0; max-width: 100%; --mz-ms-accent: #3e6da9; --mz-ms-text: #365f95; --mz-ms-hover: #1565c0; --mz-ms-rule: rgba(62,109,169,.5); --mz-ms-rule-strong: rgba(62,109,169,.7); }
.mz-ms-panel .jmv-content-selector .tablist {
    display: flex; flex-wrap: nowrap; align-items: center; white-space: nowrap;
    min-width: 0; max-width: 100%;
}
.mz-ms-panel .jmv-content-selector .tablist button {
    flex: 0 0 auto; min-width: 0; font-size: 13px;
    margin: 2px; padding: 6px 8px; line-height: 1.35;
}
/* Il selettore dei sei TAB e il checkbox del report condividono la testata. */
.mz-ms-panel .mz-ms-tab-report-layout { grid-template-columns:minmax(0,1fr) max-content !important; column-gap:8px; }
.mz-ms-panel .mz-ms-tab-selector-cell,
.mz-ms-panel .mz-ms-tab-selector { display:contents !important; }
.mz-ms-panel .mz-ms-tab-selector > .layout-cell:first-child { grid-row:1 !important; grid-column:1 !important; min-width:0; }
/* Lo spazio sotto la linea appartiene al corpo dei TAB, non alla testata col report. */
.mz-ms-panel .mz-ms-tab-selector > .layout-cell:last-child { grid-row:2 !important; grid-column:1 / -1 !important; min-width:0; padding-block-start:8px !important; }
.mz-ms-panel .mz-ms-tab-report-cell { grid-row:1 !important; grid-column:2 !important; align-self:stretch !important; align-items:center !important; justify-content:flex-end !important; padding-inline:0 !important; }
.mz-ms-panel .mz-ms-tab-report-cell label { white-space:nowrap !important; }
.mz-ms-panel .mz-ms-tab-selector > .layout-cell:first-child .selector-body { border-bottom:none; }
.mz-ms-panel .mz-ms-tab-selector > .layout-cell:first-child .tablist button { padding-inline:clamp(4px,1vw,8px); }
.mz-ms-panel .mz-ms-tab-report-layout::before { content:''; grid-row:1; grid-column:1 / -1; align-self:end; border-bottom:1px solid #bdbbbb; pointer-events:none; }
.mz-ms-panel .mz-ms-vif-cell { box-sizing:border-box; }
.mz-ms-panel .mz-ms-vif-cell .silky-option-checkbox { margin-inline-start:var(--mz-ms-vif-offset,0px) !important; }
.mz-ms-panel .mz-ms-measure-row select { width: clamp(110px, calc(100vw - 330px), 240px); }
.mz-ms-panel .mz-ms-pooling-row {
    grid-template-columns: max-content minmax(0, 1fr) max-content minmax(0, 1.3fr) repeat(2, max-content) !important;
    column-gap: 4px; align-items: center;
}
.mz-ms-panel .mz-ms-pooling-row .layout-cell { padding: 0; }
.mz-ms-panel .mz-ms-pooling-row .multi-cell-wrapper,
.mz-ms-panel .mz-ms-inline-parameters .multi-cell-wrapper {
    grid-template-columns: max-content minmax(0, 1fr) !important; column-gap: 3px;
    width: 100%; min-width: 0; max-width: 100%;
}
.mz-ms-panel .mz-ms-native-field,
.mz-ms-panel .mz-ms-combo-body {
    grid-template-columns: max-content minmax(0, 1fr) !important;
    min-width: 0; max-width: 100%; column-gap: 5px;
}
.mz-ms-panel .mz-ms-radial-parameters { grid-template-columns: max-content minmax(0,1fr) max-content max-content !important; }
.mz-ms-panel .mz-ms-options-grid select { width: 100%; max-width: 220px; min-width: 0; }
/* Tutti i tab usano il perimetro del contenitore nativo, inclusi i margini.
   I minimi max-content del Core non devono allargare le due colonne Model. */
.mz-ms-panel .mz-ms-options-grid { min-width: 0; max-width: 100%; box-sizing: border-box; }
.mz-ms-panel .mz-ms-model-additional {
    grid-template-columns: repeat(4, minmax(0, 1fr)) !important;
}
.mz-ms-panel .mz-ms-model-additional > * { min-width: 0; }
.mz-ms-panel .mz-ms-options-grid .silky-control-label { white-space: normal !important; }
.mz-ms-panel .mz-ms-options-grid .silky-option-combo-label,
.mz-ms-panel .mz-ms-options-grid .silky-option-text-label { white-space: normal !important; }
/* Label e campo nativi condividono la cella senza imporre la larghezza max-content. */
.mz-ms-panel .mz-ms-options-grid .multi-cell-wrapper {
    grid-template-columns: minmax(0, 1fr) minmax(0, 1fr) !important;
}
/* I campi combo usano tutta la cella: la label non trattiene metà della riga.
   I vecchi massimi del contenitore non devono troncare il testo con spazio libero. */
.mz-ms-panel .mz-ms-native-field {
    max-width:100% !important; width:100%;
}
.mz-ms-panel .mz-ms-options-grid .multi-cell-wrapper.mz-ms-native-field {
    grid-template-columns:max-content minmax(0,1fr) !important;
}
/* La testata fissa segue due righe logiche; Confidence rimane sotto Inference. */
.mz-ms-panel .mz-ms-model-header-grid { grid-template-columns:repeat(2,minmax(0,3fr)) repeat(2,minmax(0,2fr)) !important; }
.mz-ms-panel .mz-ms-model-header-left-cell { grid-column:1 / span 2 !important; min-width:0; align-self:start; }
.mz-ms-panel .mz-ms-model-header-right-cell { grid-column:3 / span 2 !important; min-width:0; align-self:start; }
.mz-ms-panel .mz-ms-model-field .multi-cell-wrapper,
.mz-ms-panel .mz-ms-model-summary .multi-cell-wrapper {
    grid-template-columns: max-content minmax(0, 1fr) !important;
    column-gap: 6px;
}
.mz-ms-panel .mz-ms-estimator-checks {
    display: flex !important; justify-content: center; align-items: center;
    width: 100%; gap: 16px;
}
.mz-ms-panel .mz-ms-model-summary-check { margin-inline-start: 6px; }
.mz-ms-panel .mz-ms-estimator-section .mz-ms-section-heading {
    margin: 0; min-height: 2.1em;
}
.mz-ms-panel .mz-ms-options-grid .silky-options-collapse-button { white-space: normal; }
.mz-ms-panel .mz-ms-back-transform-icon {
    display: inline-block; width: 14px; height: 14px;
    margin-inline-start: 5px; vertical-align: -2px;
}

/* La misura segue l’ultimo ricevitore visibile, senza altezze fisse per modello. */
.mz-ms-panel .mz-ms-maive-inputs .mz-ms-source {
    height: var(--mz-ms-optional-source-height,auto) !important; min-height: 0 !important;
}
.mz-ms-panel .mz-ms-source {
    border: 2px solid var(--mz-ms-accent); border-radius: 8px; box-shadow: none;
}
/* La pista si ferma prima degli angoli; il bordo del thumb lascia aria laterale. */
.mz-ms-panel .mz-ms-source::-webkit-scrollbar,
.mz-ms-panel .mz-ms-target.multi-item::-webkit-scrollbar { width: 10px; }
.mz-ms-panel .mz-ms-source::-webkit-scrollbar-track:vertical,
.mz-ms-panel .mz-ms-target.multi-item::-webkit-scrollbar-track:vertical {
    margin-top: 8px; margin-bottom: 8px; background: transparent;
}
.mz-ms-panel .mz-ms-source::-webkit-scrollbar-thumb,
.mz-ms-panel .mz-ms-target.multi-item::-webkit-scrollbar-thumb {
    background: rgba(62,109,169,.45); background-clip: padding-box;
    border: 2px solid transparent; border-radius: 8px;
}
.mz-ms-panel .mz-ms-source::-webkit-scrollbar-thumb:hover,
.mz-ms-panel .mz-ms-target.multi-item::-webkit-scrollbar-thumb:hover {
    background-color: rgba(62,109,169,.7);
}
.mz-ms-panel .mz-ms-source::-webkit-scrollbar-button,
.mz-ms-panel .mz-ms-target.multi-item::-webkit-scrollbar-button { display: none; }
.mz-ms-panel .mz-ms-source::-webkit-scrollbar-corner,
.mz-ms-panel .mz-ms-target.multi-item::-webkit-scrollbar-corner { background: transparent; }
/* Piccolo switch applicato al checkbox reale, senza controlli o eventi paralleli. */
.mz-ms-panel .mz-ms-toggle input[type="checkbox"] {
    appearance: none; -webkit-appearance: none; position: relative;
    width: 30px; height: 17px; border: 1px solid #b7bec7; border-radius: 12px;
    background: #c9cdd2; margin-inline-end: 7px; vertical-align: middle;
    cursor: pointer; box-sizing: border-box;
}
.mz-ms-panel .mz-ms-toggle input[type="checkbox"]::before {
    content: ''; position: absolute; width: 11px; height: 11px;
    top: 2px; left: 2px; border-radius: 50%; background: #fff;
    box-shadow: 0 1px 2px rgba(0,0,0,.18);
}
.mz-ms-panel .mz-ms-toggle input[type="checkbox"]:checked {
    background: #3e6da9; border-color: var(--mz-ms-accent);
}
.mz-ms-panel .mz-ms-toggle input[type="checkbox"]:checked::before { left: 15px; }
.mz-ms-panel .mz-ms-toggle input[type="checkbox"]:focus-visible {
    outline: 2px solid var(--mz-ms-accent); outline-offset: 3px;
}
.mz-ms-panel .mz-ms-toggle input[type="checkbox"]:disabled { opacity: .45; cursor: default; }
@media (forced-colors: active) {
    .mz-ms-panel .mz-ms-toggle input[type="checkbox"] { appearance: auto; }
    .mz-ms-panel .mz-ms-toggle input[type="checkbox"]::before { display: none; }
}
.mz-ms-panel .mz-ms-target {
    border-radius: 8px; box-sizing: border-box; overflow: hidden;
}
.mz-ms-panel .mz-ms-target.multi-item {
    overflow-x: hidden; overflow-y: auto;
}
.mz-ms-panel .mz-ms-required.mz-ms-empty {
    border: 2px solid rgba(62,109,169,.6);
}
.mz-ms-panel .mz-ms-required.mz-ms-filled {
    border: 2px solid var(--mz-ms-accent);
}
.mz-ms-panel .mz-ms-optional.mz-ms-empty {
    border: 2px dashed rgba(148,163,184,.65);
}
.mz-ms-panel .mz-ms-optional.mz-ms-filled {
    border: 2px solid #eca038;
}
.mz-ms-panel .mz-ms-target .column-ghost-label {
    font-style: italic; font-weight: 400; white-space: pre-line;
}
.mz-ms-panel .mz-ms-required .column-ghost-label {
    color: var(--mz-ms-text);
}
.mz-ms-panel .mz-ms-optional .column-ghost-label {
    color: #61718a;
}
.mz-ms-panel .mz-ms-transfer {
    border: 1px solid rgba(62,109,169,.45); border-radius: 6px;
    background: rgba(62,109,169,.05); box-shadow: 0 1px 3px rgba(62,109,169,.12);
}
/* Le interazioni usano solo la freccia combo nativa; il doppio clic nel ricevitore
   elimina il termine selezionato. Gli effetti principali sono già inclusi. */
.mz-ms-panel .mz-ms-interactions-supplier .jmv-variable-transfer,
.mz-ms-interactions-menu [data-name="maineffects"] { display:none !important; }
/* Mantiene i riempitivi nativi nelle proprie liste, sotto i menu del documento. */
.mz-ms-panel .mz-ms-compact-model-supplier .mz-ms-target,
.mz-ms-panel .mz-ms-compact-model-supplier .mz-ms-source { isolation: isolate; }
.mz-ms-panel .mz-ms-transfer.jmv-variable-interaction-transfer {
    display: flex; align-items: center; justify-content: center; gap: 1px;
}
.mz-ms-panel .mz-ms-transfer.jmv-variable-interaction-transfer > .jmv-toolbar-button-icon {
    width: 20px; flex: 0 0 20px;
}
.mz-ms-panel .mz-ms-transfer:hover {
    border-color: var(--mz-ms-accent); background: rgba(62,109,169,.1);
}
.mz-ms-panel .mz-ms-transfer > .jmv-toolbar-button-icon {
    width: 22px; height: 22px; background-position: center;
    background-repeat: no-repeat; opacity: .8;
}
.mz-ms-panel .jmv-toolbar.arrow-right .jmv-toolbar-button.mz-ms-transfer > .jmv-toolbar-button-icon,
.mz-ms-panel .mz-ms-interactions-supplier .jmv-toolbar.arrow-left .jmv-variable-interaction-transfer.mz-ms-transfer > .jmv-toolbar-button-icon {
    background-image: url("data:image/svg+xml,%3Csvg xmlns='http://www.w3.org/2000/svg' viewBox='0 0 24 24' fill='none'%3E%3Cpath d='M11 6.3 16.7 12 11 17.7' stroke='%233E6DA9' stroke-width='3.75' stroke-linecap='round' stroke-linejoin='round'/%3E%3Cpath d='M5.3 6.3 11 12 5.3 17.7' stroke='%23ECA038' stroke-width='3.75' stroke-linecap='round' stroke-linejoin='round'/%3E%3C/svg%3E");
}
.mz-ms-panel .jmv-toolbar.arrow-left .jmv-toolbar-button.mz-ms-transfer > .jmv-toolbar-button-icon {
    background-image: url("data:image/svg+xml,%3Csvg xmlns='http://www.w3.org/2000/svg' viewBox='0 0 24 24' fill='none'%3E%3Cpath d='M11 6.3 5.3 12 11 17.7' stroke='%23ECA038' stroke-width='3.75' stroke-linecap='round' stroke-linejoin='round'/%3E%3Cpath d='M18.7 6.3 13 12 18.7 17.7' stroke='%233E6DA9' stroke-width='3.75' stroke-linecap='round' stroke-linejoin='round'/%3E%3C/svg%3E");
}
.mz-ms-panel .mz-ms-checkbox-pairs .silky-option-checkbox > label {
    display: flex; align-items: center; white-space: normal !important; min-width: 0;
}
.mz-ms-panel .mz-ms-checkbox-pairs input { flex-shrink: 0; }
.mz-ms-panel .mz-ms-checkbox-pairs span { min-width: 0; }
/* Le tre coppie Scatter hanno la stessa larghezza e le stesse due colonne.
   I minimi max-content di ciascuna riga non devono spostare la seconda colonna. */
.mz-ms-panel .mz-ms-scatter-group {
    width: 100%; box-sizing: border-box;
    margin-block: 0 !important;
    grid-template-columns: repeat(4, minmax(0, 1fr)) !important;
}
.mz-ms-panel input.mz-ms-flex-title { width: 0; min-width: 100px; flex: 1 1 0; }
/* La seconda colonna condivide lo spazio disponibile con i titoli:
   il testo più lungo della combo non può assorbire tutta la terza colonna.
   Label e campi conservano le piste native e le posizioni già approvate. */
.mz-ms-panel .mz-ms-forest-grid {
    grid-template-columns: repeat(2,minmax(0,var(--mz-ms-forest-first-half,45px))) repeat(2,minmax(0,var(--mz-ms-forest-half-column,155px))) max-content minmax(110px,1fr) !important;
}
.mz-ms-panel .mz-ms-scatter-group .silky-option-checkbox > label,
.mz-ms-panel .mz-ms-scatter-group .silky-control-label { white-space: nowrap !important; }
.mz-ms-panel .mz-ms-options-grid label.mz-ms-tost-key-label { width: 7ch; min-width: 7ch; max-width: 7ch; white-space: nowrap !important; }
.mz-ms-panel .mz-ms-standard-checks { padding-bottom: 16px; }
.mz-ms-panel .mz-ms-section-heading {
    display: flex; align-items: center; gap: 7px; align-self: stretch;
    min-width: 0; max-width: 100%; margin: 12px 0 6px;
    color: var(--mz-ms-text); font-weight: 600;
}
.mz-ms-panel .mz-ms-section-heading::before,
.mz-ms-panel .mz-ms-section-heading::after {
    content: ''; flex: 1 1 12px; min-width: 8px;
    border-top: 1px solid currentColor; opacity: .6;
}
.mz-ms-panel .mz-ms-section-heading > span {
    flex: 0 1 auto; white-space: normal; text-align: center;
}
.mz-ms-panel .mz-ms-section-heading > span::before { content: '[ '; }
.mz-ms-panel .mz-ms-section-heading > span::after { content: ' ]'; }
.mz-ms-panel .mz-ms-section-heading-plain > span::before,
.mz-ms-panel .mz-ms-section-heading-plain > span::after { content: none; }
/* Info & Notes Metafora, adattato al button e allo stato ARIA del Core. */
.mz-ms-panel .mz-ms-info-accordion { margin-top: 8px; align-self: start; }
.mz-ms-panel .mz-ms-accordion-header-cell { min-height: 2.1em; align-items: center !important; }
.mz-ms-panel .mz-ms-info-accordion:not(.view-colapsed) { row-gap: 3px; }
.mz-ms-panel .mz-ms-info-accordion .mz-ms-section-heading { margin-top: 3px; margin-bottom: 3px; }
.mz-ms-panel .mz-ms-accordion-body { grid-template-rows: repeat(4, minmax(2.4em, max-content)) !important; }
/* Due corpi della stessa riga: ingombro stabile anche se uno resta chiuso.
   Il minimo comune include la pila di tre radio e le due righe parametri TES. */
.mz-ms-panel .mz-ms-bias-accordion-body { min-height: 14em; box-sizing: border-box; align-content: start; }
.mz-ms-panel .mz-ms-fsn-methods { row-gap: .45em; }
.mz-ms-panel .mz-ms-diagnostics-grid { grid-template-columns: repeat(4, minmax(0, 1fr)) !important; }
/* Arc scale richiede 32px nativi: riservarli alla stessa riga di entrambi
   i corpi mantiene identica l'altezza anche con una sola CBox aperta. */
.mz-ms-panel .mz-ms-diagnostics-grid .mz-ms-accordion-body {
    grid-template-rows: repeat(2, minmax(2.4em, max-content)) minmax(2.5em, max-content) minmax(2.4em, max-content) !important;
}
.mz-ms-panel .mz-ms-diagnostics-inline { grid-template-columns: repeat(6, minmax(0, 1fr)) !important; min-height: 2.5em; }
/* La sezione sempre visibile riserva l'altezza del Radial espanso:
   header 2.1em + corpo 9.7em + distacchi, senza spostare L'Abbé al toggle. */
.mz-ms-panel .mz-ms-baujat-section, .mz-ms-panel .mz-ms-radial-section { margin-top: 8px; padding-top: 6px; min-height: 7.3em; box-sizing: border-box; align-content: start; }
.mz-ms-panel .mz-ms-baujat-section .mz-ms-section-heading, .mz-ms-panel .mz-ms-radial-section .mz-ms-section-heading { margin: 0; min-height: 2.1em; }
.mz-ms-panel .mz-ms-diagnostics-grid > .mz-ms-labbe-cell { grid-column: 1 / span 2 !important; }
.mz-ms-panel .mz-ms-diagnostics-grid > .mz-ms-profile-cell { grid-column: 1 / span 2 !important; }
.mz-ms-panel .mz-ms-options-grid select.mz-ms-compact-axis { width: 130px; max-width: 100%; }
/* Righe comuni: plot/tabella, ordine, direzione, sottogruppi, opzioni grafiche. */
.mz-ms-panel .mz-ms-sensitivity-body { grid-template-rows: repeat(4, minmax(2.4em, max-content)) !important; }
.mz-ms-panel .mz-ms-cumulative-order-row {
    --mz-direction-slot: 41px;
    grid-template-columns: var(--mz-direction-slot) var(--mz-direction-slot) repeat(2, minmax(0, 1fr)) !important;
}
.mz-ms-panel .mz-ms-cumulative-order-row.mz-ms-study-order { --mz-direction-slot: 41px; }
.mz-ms-panel .mz-ms-gosh-body {
    grid-template-columns: repeat(2, minmax(0, 1fr)) !important;
    grid-template-rows: repeat(2, minmax(2.4em, max-content)) !important;
}
.mz-ms-panel .mz-ms-ordering-variable .mz-ms-cumulative-body {
    grid-template-rows: repeat(4, minmax(2.4em, max-content)) minmax(8em, max-content) !important;
}
.mz-ms-panel .mz-ms-options-grid select.mz-ms-compact-leave1outOrder { width: 180px; }
.mz-ms-panel .mz-ms-options-grid select.mz-ms-compact-cumulativeOrder { width: 88px; }
.mz-ms-panel .mz-ms-options-grid select.mz-ms-compact-cumulativeDirection { width: 82px; }
.mz-ms-panel .mz-ms-study-order select.mz-ms-compact-cumulativeDirection { width: 82px; }
.mz-ms-panel .mz-ms-options-grid select.mz-ms-compact-goshPlotHet { width: 52px; }
.mz-ms-panel .mz-ms-options-grid select.mz-ms-compact-baujatPlotSymbol { width: 100px; }
.mz-ms-panel .mz-ms-gosh-body input[type="text"],
.mz-ms-panel .mz-ms-gosh-body input[type="number"] { width: 48px; padding-inline: 1px; }
.mz-ms-panel .mz-ms-info-accordion .mz-ms-section-heading-plain > span { white-space: nowrap; }
.mz-ms-panel .mz-ms-info-accordion .silky-options-collapse-button {
    border: none; background: transparent; padding: 4px 0; border-radius: 0;
    font-size: 12px; font-weight: 500; color: var(--mz-ms-text); text-align: start;
    display: flex; align-items: center; width: 100%; min-width: 0;
    white-space: normal !important; cursor: pointer; transition: all .3s ease;
}
.mz-ms-panel .mz-ms-info-accordion .silky-options-collapse-button:hover {
    color: var(--mz-ms-hover); background: transparent;
}
.mz-ms-panel .mz-ms-info-accordion .silky-options-collapse-button[aria-expanded="true"] { font-weight: 700; }
.mz-ms-panel .mz-ms-info-accordion .silky-options-collapse-button:focus-visible {
    outline: 2px solid var(--mz-ms-accent); outline-offset: 2px;
}
.mz-ms-panel .mz-ms-info-accordion .silky-options-collapse-icon {
    display: flex !important; align-items: center; justify-content: center;
    width: 24px; height: 18px; flex: 0 0 24px; box-sizing: border-box;
    margin-inline-end: 6px; padding-inline-end: 6px;
    border-inline-end: 1px solid var(--mz-ms-rule);
}
.mz-ms-panel .mz-ms-plus-minus-icon { width: 12px; height: 12px; }
.mz-ms-panel .mz-ms-plus-minus-icon line {
    transition: transform .3s ease, opacity .3s ease; transform-origin: center;
}
.mz-ms-panel .mz-ms-info-accordion button[aria-expanded="true"] .mz-ms-plus-minus-icon .vertical {
    transform: rotate(90deg); opacity: 0;
}
.mz-ms-panel .mz-ms-accordion-title { display: flex; align-items: center; flex: 1; min-width: 0; white-space: nowrap; }
.mz-ms-panel .mz-ms-accordion-title::before,
.mz-ms-panel .mz-ms-accordion-title::after {
    content: ''; height: 1px; background: var(--mz-ms-rule);
    flex: 0 1 30px; min-width: 4px; transition: all .3s ease;
}
.mz-ms-panel .mz-ms-accordion-title::before { margin: 0 8px; }
.mz-ms-panel .mz-ms-accordion-title::after { margin-inline-start: 8px; }
.mz-ms-panel .mz-ms-info-accordion button[aria-expanded="true"] .mz-ms-accordion-title::before,
.mz-ms-panel .mz-ms-info-accordion button[aria-expanded="true"] .mz-ms-accordion-title::after {
    height: 2px; background: var(--mz-ms-rule-strong);
}
.mz-ms-panel .mz-ms-info-accordion button[aria-expanded="true"] .mz-ms-accordion-title::after { flex-grow: 1; }

.mz-ms-panel select.mz-ms-compact-radialPlotTransf { width: 96px; max-width: 100%; }
.mz-ms-panel input.mz-ms-compact-radialPlotSteps { width: 25px; min-width: 0; max-width: 25px; }
/* Solo il supplier dell'ordine cumulativo: quattro elementi e scroll nativo. */
.mz-ms-panel .mz-ms-paired-grid { grid-template-columns: repeat(4, minmax(0, 1fr)) !important; }
.mz-ms-panel .mz-ms-paired-grid .mz-ms-section-heading,
.mz-ms-panel .mz-ms-diagnostics-grid .mz-ms-section-heading { min-height: 2.1em; margin-top: 0; }
.mz-ms-panel .mz-ms-corrections-body {
    grid-template-columns: max-content minmax(0, 1fr) !important; min-width: 0; max-width: 100%;
}
.mz-ms-panel .mz-ms-corrections-body .mz-ms-correction-checkbox-cell { grid-column: 1 / -1 !important; min-width: 0; }
.mz-ms-panel .mz-ms-corrections-body .silky-option-checkbox { min-width: 0; max-width: 100%; }
.mz-ms-panel .mz-ms-corrections-body label { white-space: normal !important; }
.mz-ms-panel .mz-ms-inline-checks { display: flex !important; align-items: center; gap: 16px; }
.mz-ms-panel .mz-ms-inline-parameters { grid-template-columns: repeat(4,max-content) !important; column-gap: 2px; justify-content:space-between; }
.mz-ms-panel .mz-ms-inline-parameters-cell, .mz-ms-panel .mz-ms-inline-parameters .layout-cell { padding: 0 !important; }
.mz-ms-panel .mz-ms-options-grid .mz-ms-inline-parameters label { white-space:nowrap !important; }
.mz-ms-panel .mz-ms-inline-parameters input { width: 40px; min-width: 28px; max-width: 44px; }
.mz-ms-panel select.mz-ms-measured-select {
    width: min(var(--mz-ms-select-width), calc(100% - var(--mz-ms-select-margins))) !important;
    max-width: calc(100% - var(--mz-ms-select-margins)) !important;
    min-width: 0; flex: 0 1 auto; box-sizing: border-box;
}
/* Solo l'aspetto del select: menu, selezione e tastiera restano nativi. */
.mz-ms-panel select.mz-ms-styled-select {
    appearance:none; -webkit-appearance:none;
    line-height:var(--mz-ms-select-line-height,normal);
    padding-inline-start:8px; padding-inline-end:28px;
    border:1px solid #9298a0; border-radius:3px;
    background-color:#fff; color:#24292f;
    background-image:url("data:image/svg+xml,%3Csvg xmlns='http://www.w3.org/2000/svg' width='12' height='12' viewBox='0 0 12 12'%3E%3Cpath d='M2 4l4 4 4-4' fill='none' stroke='%23434b56' stroke-width='1.5' stroke-linecap='round' stroke-linejoin='round'/%3E%3C/svg%3E");
    background-repeat:no-repeat; background-size:12px 12px; background-position:right 8px center;
}
.mz-ms-panel select.mz-ms-styled-select:enabled:hover { border-color:#68798c; }
.mz-ms-panel select.mz-ms-styled-select:focus-visible { outline:2px solid var(--mz-ms-accent); outline-offset:1px; border-color:var(--mz-ms-accent); }
.mz-ms-panel select.mz-ms-styled-select:disabled { background-color:#ededed; color:#969696; border-color:#c3c6ca; }
.mz-ms-panel:dir(rtl) select.mz-ms-styled-select { background-position:left 8px center; }
.mz-ms-panel .mz-ms-diagnostics-grid .mz-ms-labbe-body {
    grid-template-columns: repeat(2,max-content) repeat(2,minmax(0,1fr)) !important;
    grid-template-rows: repeat(3,minmax(2.4em,max-content)) !important;
    align-items:center;
}
.mz-ms-panel .mz-ms-forest-order-pair { grid-template-columns:var(--mz-ms-forest-label-width) minmax(0,1fr) !important; }
.mz-ms-panel .mz-ms-options-grid .mz-ms-forest-order-pair .silky-option-combo-label { white-space:nowrap !important; }
.mz-ms-panel .mz-ms-prediction-supplier { grid-template-columns:minmax(0,1fr) 34px minmax(130px,1.3fr) !important; }
.mz-ms-panel .mz-ms-prediction-supplier label { white-space:nowrap !important; }
.mz-ms-panel .mz-ms-prediction-supplier .jmv-toolbar-button.jmv-variable-transfer { width:30px; margin-inline:2px; box-sizing:border-box; }
/* La sorgente delle predizioni deve contenere i due ricevitori singoli senza
   debordare dal supplier e coprire i controlli delle righe successive. */
.mz-ms-panel .mz-ms-prediction-supplier .mz-ms-source {
    height: 124px !important; min-height: 124px !important; max-height: 124px !important;
    overflow-y: auto !important; box-sizing: border-box;
}
.mz-ms-panel .mz-ms-ordering-supplier .mz-ms-source {
    height: 96px !important; min-height: 0 !important; max-height: 96px !important;
    overflow-y: auto;
}

.mz-ms-panel .mz-ms-ordering-supplier .silky-variable-type-img,
.mz-ms-panel .mz-ms-ordering-supplier .silky-variablelist-icons { display: none !important; }

.mz-ms-panel .mz-ms-independent-column { align-self: start; align-content: start; }
.mz-ms-panel .mz-ms-gosh-body input.mz-ms-gosh-highlight { width: 28px; }

.mz-ms-panel .mz-ms-gosh-top { grid-template-columns: repeat(2,minmax(0,.7fr)) repeat(2,minmax(0,1.3fr)) !important; }
.mz-ms-panel .mz-ms-gosh-bottom { grid-template-columns: repeat(2,minmax(0,1.1fr)) repeat(2,minmax(0,.9fr)) !important; }

@media (max-width:1100px) {
 .mz-ms-panel input.mz-ms-flex-title { min-width:40px; }
}
/* Il tema appartiene al client jamovi: la preferenza del sistema operativo
   non deve ridipingere soltanto il pannello del modulo. */
@media (forced-colors: active) {
 .mz-ms-panel { --mz-ms-accent: LinkText; --mz-ms-text: LinkText; --mz-ms-hover: Highlight; --mz-ms-rule: ButtonText; --mz-ms-rule-strong: ButtonText; }
 .mz-ms-panel .silky-layout-cell.selected { color: HighlightText !important; }
 .mz-ms-panel select.mz-ms-styled-select { appearance:auto; -webkit-appearance:auto; background-image:none; padding-inline-end:8px; background-color:Canvas; color:CanvasText; border-color:ButtonText; }
 .mz-ms-panel select.mz-ms-styled-select:disabled { color:GrayText; border-color:GrayText; }
}

/* Le aggiunte comuni mantengono le etichette su una riga e il pannello a due colonne. */
.mz-ms-panel .mz-ms-paired-grid > .layout-cell { min-width:0; align-self:start; }
.mz-ms-panel .mz-ms-paired-grid label,
.mz-ms-panel .mz-ms-summary-supplier label { white-space:nowrap; }
.mz-ms-panel .mz-ms-summary-supplier .mz-ms-source { height:280px !important; min-height:0 !important; max-height:280px !important; overflow-y:auto; }

/* Rispetta le due colonne native del supplier e la corsia delle frecce da 54 px. */
.mz-ms-panel .mz-ms-single-summary-source-row {
    grid-template-columns:minmax(0,1fr) 54px minmax(0,1fr) !important;
    column-gap:0 !important; align-items:center;
}
.mz-ms-panel .mz-ms-single-summary-source-row > .layout-cell:last-child { grid-column:3 / span 1 !important; }
.mz-ms-panel .mz-ms-single-summary-source-row > .layout-cell { min-width:0; padding-inline:0 !important; }
.mz-ms-panel .mz-ms-single-summary-source-row .silky-option-checkbox { min-width:0; max-width:100%; }
.mz-ms-panel .mz-ms-single-summary-source-row .silky-option-checkbox label { display:flex; align-items:center; min-width:0; max-width:100%; white-space:nowrap; }
.mz-ms-panel .mz-ms-single-summary-source-row .silky-option-checkbox input { flex-shrink:0; }
.mz-ms-panel .mz-ms-single-summary-source-row .silky-option-checkbox span { min-width:0; overflow:hidden; text-overflow:ellipsis; white-space:nowrap; }

/* Le etichette della griglia Model approvata rimangono su una sola riga. */
.mz-ms-panel .mz-ms-options-grid.mz-ms-model-header-grid label,
.mz-ms-panel .mz-ms-advanced-model-grid .mz-ms-moderator-column label { white-space:nowrap !important; }

/* Allinea etichetta e checkbox diagnostici alle righe Confidence/Heterogeneity. */
.mz-ms-panel .mz-ms-model-diagnostics-section { margin-block:0 !important; }
.mz-ms-panel .mz-ms-model-diagnostics-section .mz-ms-section-heading { margin:0 !important; min-height:23px; }
.mz-ms-panel .mz-ms-model-header-grid .mz-ms-section-heading > span { white-space:nowrap; }

/* Liste native compatte e allineate; i quattro controlli dei contrasti
   formano una pila accanto al proprio supplier. */
.mz-ms-panel .mz-ms-compact-model-supplier .silky-variable-supplier,
.mz-ms-panel .mz-ms-compact-model-supplier .silky-list,
.mz-ms-panel .mz-ms-compact-model-supplier .mz-ms-source,
.mz-ms-panel .mz-ms-compact-model-supplier .mz-ms-target.multi-item {
    /* Cinque righe native da 24 px, oltre ai due bordi da 2 px. */
    height:124px !important; min-height:124px !important; max-height:124px !important;
    box-sizing:border-box; overflow-y:auto;
}
.mz-ms-panel .mz-ms-compact-model-supplier .silky-list-item {
    height:24px; min-height:24px; box-sizing:border-box;
}
.mz-ms-panel .mz-ms-contrast-stack { align-content:start; }
.mz-ms-panel .mz-ms-contrast-stack label { white-space:nowrap !important; }
.mz-ms-panel .mz-ms-forest-grid > .mz-ms-forest-rob-cell { grid-column:1 / span 4 !important; }
.mz-ms-panel .mz-ms-funnel-grid { grid-template-columns:repeat(2,minmax(0,.65fr)) repeat(2,minmax(0,1.3fr)) repeat(2,minmax(0,1.05fr)) !important; }
.mz-ms-panel input.mz-ms-permutation-seed { width:11ch !important; min-width:11ch !important; max-width:11ch !important; }
.mz-ms-panel .mz-ms-funnel-grid > .mz-ms-funnel-trimfill-cell { grid-column:1 / span 4 !important; }
.mz-ms-panel .mz-ms-trimfill-side-cell { grid-column:1 / -1 !important; }
.mz-ms-panel .mz-ms-independent-grid { grid-template-columns:repeat(4,minmax(0,1fr)) !important; }
.mz-ms-panel .mz-ms-independent-grid > .mz-ms-independent-left-cell { grid-column:1 / span 2 !important; min-width:0; align-self:start; }
.mz-ms-panel .mz-ms-independent-grid > .mz-ms-independent-right-cell { grid-column:3 / span 2 !important; min-width:0; align-self:start; }
.mz-ms-panel .mz-ms-independent-column > .mz-ms-hc-cell { grid-column:1 / -1 !important; }
/* Testate chiuse di pari altezza; l’apertura estende soltanto la propria colonna. */
.mz-ms-panel .mz-ms-moderator-column { grid-template-rows:repeat(2,minmax(calc(2.1em + 18px),max-content)) !important; grid-auto-rows:max-content; }
/* Il gruppo Terms a tutta larghezza contiene due coppie di supplier allineate. */
.mz-ms-panel .mz-ms-moderator-terms-body { grid-template-columns:repeat(4,minmax(0,1fr)) !important; }
.mz-ms-panel .mz-ms-moderator-terms-body > .layout-cell { min-width:0; align-self:start; }
.mz-ms-panel .mz-ms-moderator-terms-body > .layout-cell:nth-child(1) { grid-column:1 / span 2 !important; }
.mz-ms-panel .mz-ms-moderator-terms-body > .layout-cell:nth-child(2) { grid-column:3 / span 2 !important; }
/* Le sei righe della sorgente corrispondono alla pila comune di ricevitori e controlli. */
.mz-ms-panel .mz-ms-side-stack-supplier .silky-variable-supplier,
.mz-ms-panel .mz-ms-side-stack-supplier .mz-ms-source {
    height:148px !important; min-height:148px !important; max-height:148px !important;
    margin-block-start:1.2em; box-sizing:border-box; overflow-y:auto !important;
}
.mz-ms-panel .mz-ms-side-stack-supplier .silky-list-item { height:24px; min-height:24px; box-sizing:border-box; }
.mz-ms-panel .mz-ms-side-stack { grid-template-rows:30px 22px 30px 33px 33px !important; row-gap:0 !important; align-content:start; }
.mz-ms-panel .mz-ms-side-stack > .layout-cell { align-self:stretch !important; align-items:center !important; min-width:0; }
.mz-ms-panel .mz-ms-side-stack label { white-space:nowrap !important; }
.mz-ms-panel .mz-ms-side-stack-row { align-items:center !important; }
.mz-ms-panel .mz-ms-side-stack-row > .layout-cell { align-self:center; min-width:0; }
.mz-ms-panel .mz-ms-prediction-points-row { grid-template-columns:minmax(0,1fr) !important; }
/* Campo numerico e checkbox Table condividono la colonna destra del ricevitore. */
.mz-ms-panel .mz-ms-options-grid .multi-cell-wrapper.mz-ms-prediction-points { width:100% !important; max-width:100% !important; margin-inline:0 !important; box-sizing:border-box; grid-template-columns:minmax(0,1fr) 44px !important; column-gap:2px; }
.mz-ms-panel .mz-ms-prediction-points > .layout-cell:first-child { padding-inline:0 !important; }
.mz-ms-panel .mz-ms-prediction-points > .layout-cell:last-child { padding-inline:0 !important; }
.mz-ms-panel .mz-ms-prediction-points input { width:44px; min-width:0; max-width:44px; margin-inline:0 !important; box-sizing:border-box; }
.mz-ms-panel .mz-ms-prediction-points label { min-width:0; overflow:hidden; text-overflow:ellipsis; }
.mz-ms-panel .mz-ms-options-grid .mz-ms-prediction-show-row { grid-template-columns:minmax(0,1fr) 44px !important; column-gap:4px; }
.mz-ms-panel .mz-ms-prediction-show-row > .layout-cell:first-child { grid-column:1 !important; }
.mz-ms-panel .mz-ms-prediction-show-row > .layout-cell:last-child { grid-column:2 !important; padding-inline:0 !important; }
.mz-ms-panel .mz-ms-prediction-table { margin-inline:0 !important; }
.mz-ms-panel .mz-ms-prediction-table input { margin-inline:0 2px !important; }

.mz-ms-panel .mz-ms-hc-cell > .mz-ms-one-line-group { margin-inline-end:5px !important; }
/* I gruppi chiusi riservano solo la testata; i corpi aperti condividono le righe. */
.mz-ms-panel .mz-ms-sensitivity-pair-cell { min-height:0; align-self:start; }
.mz-ms-panel .mz-ms-sensitivity-pair-body { grid-template-rows:repeat(2,36px) !important; align-content:start; }
.mz-ms-panel .mz-ms-sensitivity-pair-row { min-height:36px; grid-template-rows:36px !important; align-items:center !important; }
.mz-ms-panel .mz-ms-sensitivity-pair-row > .layout-cell { align-self:center; }
.mz-ms-panel .mz-ms-sensitivity-pair-row label { white-space:nowrap !important; }
.mz-ms-panel .mz-ms-aligned-fields { grid-template-columns:var(--mz-ms-label-width) minmax(0,1fr) !important; }
.mz-ms-panel .mz-ms-aligned-fields label { white-space:nowrap !important; }

/* Mantiene affiancati i due gruppi Model anche nei pannelli stretti o ingranditi. */
.mz-ms-panel .mz-ms-advanced-group-cell {
    min-width:0; align-self:start;
}
.mz-ms-panel .mz-ms-compact-model-supplier {
    grid-template-columns:minmax(0,1fr) 34px minmax(130px,1fr) !important;
}
/* Le due pile Model condividono la geometria; il campo Adjust p deve poter
   accogliere anche Benjamini–Hochberg quando la colonna offre spazio sufficiente. */
.mz-ms-panel .mz-ms-side-stack-supplier {
    grid-template-columns:minmax(0,1fr) 34px minmax(130px,1.5fr) !important;
}
.mz-ms-panel .mz-ms-compact-model-supplier .jmv-toolbar-button.jmv-variable-transfer,
.mz-ms-panel .mz-ms-compact-model-supplier .jmv-toolbar-button.jmv-variable-interaction-transfer {
    width:30px; margin-inline:2px; box-sizing:border-box;
}

.mz-ms-panel .mz-ms-options-grid .mz-ms-inline-parameters .multi-cell-wrapper {
    grid-template-columns:max-content max-content !important; column-gap:3px;
}
.mz-ms-panel select.mz-ms-profile-parameter {
    width:var(--mz-ms-select-width,64px) !important;
    min-width:64px !important; max-width:none !important;
}
`;
