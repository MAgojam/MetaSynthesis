'use strict';
// Controlli e binding rimangono nativi; gli stili sono limitati a questo supplier.
const mzCss = require('./css');
const mzSizeCombos = require('./sizing');
const mzToggle = require('./toggle');
const mzStyleAccordion = require('./accordion');
const mzRequiredSupplier = require('./supplier');
const mzExtendedOptions = require('./extended');
const mzRobTargets = ['robDomains'];
const mzOptional = new Set(['moderatorInteractions','summaryMedian1','summaryQ11','summaryQ31','summaryMin1','summaryMax1','summaryMedian2','summaryQ12','summaryQ32','summaryMin2','summaryMax2','contrastModerator','quadraticModerators','year', 'subgroup', 'moderator',
    'cumulativeSortVariable','genericN','maiveN','biasStudyId','predictionModerator','predictionBy', ...mzRobTargets]);
const mzTargets = ['moderatorInteractions','summaryMedian1','summaryQ11','summaryQ31','summaryMin1','summaryMax1','summaryMedian2','summaryQ12','summaryQ32','summaryMin2','summaryMax2','contrastModerator','quadraticModerators','study_dichotomous','study_means','study_singleMean','mean','sd','n','study_correlations','study_reliability',
    'study_proportions','study_generic_vimt','study_generic_seimt','study_generic_cimt',
    'year', 'subgroup', 'moderator',
    'ri', 'corN', 'alpha', 'items', 'alphaN', 'ai', 'bi', 'ci', 'di',
    'm1i', 'sd1i', 'n1i', 'm2i', 'sd2i', 'n2i', 'xi', 'propN', 'yi', 'vi','cumulativeSortVariable',
    'yi_vimt','vi_vimt','yi_seimt','vi_seimt','yi_cimt','ciLower_cimt','ciUpper_cimt',
    'genericN','maiveN','biasStudyId','predictionModerator','predictionBy',...mzRobTargets];

// Study ammette None; gli altri criteri richiedono un verso esplicito.
const mzCumulativeBusy = new WeakSet();
const mzInteractionMenus = new WeakSet();
const mzRadialBusy = new WeakSet();
function mzRadialOptions(ui) {
    const control=ui.radialPlotTransf;
    if(!control||!ui.modelType||mzRadialBusy.has(ui))return;
    mzRadialBusy.add(ui);
    queueMicrotask(()=>{
        try {
            const family=ui.modelType.value();
            const measure=({dichotomous:ui.measureDich,means:ui.measureMeans,singleMean:ui.measureSingleMean,
                correlations:ui.measureCor,reliability:ui.measureAlpha,proportions:ui.measureProp,generic:ui.genericMeasure}[family])?.value();
            const allowed=family==='generic'?(measure==='GEN'?['exp','ilogit','ztor']:
                ({OR:['exp'],RR:['exp'],ZCOR:['ztor'],PLO:['ilogit']}[measure]||[])):
                family==='dichotomous'&&['OR','RR','PETO'].includes(measure)?['exp']:
                family==='means'&&measure==='ROM'?['exp']:
                family==='singleMean'&&measure==='MNLN'?['exp']:
                family==='correlations'&&measure==='ZCOR'?['ztor']:
                family==='reliability'?({AHW:['iahw'],ABT:['iabt']}[measure]||[]):
                family==='proportions'?({PLN:['exp'],PLO:['ilogit'],PAS:['iarcsin'],PRZ:['iprobit']}[measure]||[]):[];
            const titles={none:control.translate('Analysis scale'),exp:control.translate('Exponential'),
                ztor:control.translate("Fisher's z to r"),iahw:control.translate('Inverse Hakstian-Whalen'),
                iabt:control.translate('Inverse Bonett'),ilogit:control.translate('Inverse Logit'),
                iarcsin:control.translate('Inverse Arcsine'),iprobit:control.translate('Inverse Probit')};
            const choices=['none',...allowed].map(name=>({name,title:titles[name]}));
            if(!choices.some(c=>c.name===control.value()))control.setValue('none');
            if(JSON.stringify(control.getPropertyValue('options'))!==JSON.stringify(choices))
                control.setPropertyValue('options',choices);
        } finally {mzRadialBusy.delete(ui);}
    });
}
function mzLabbeOptions(ui) {
    if(!ui.modelType||ui.modelType.value()!=='dichotomous')return;
    const control=ui.labbeTransf;
    if(!control||!ui.measureDich)return;
    const measure=ui.measureDich.value();
    const choices=measure==='OR'?[{name:'log',title:control.translate('Log odds')},
        {name:'exp',title:control.translate('Odds')},{name:'plogis',title:control.translate('Risk (0–1)')}]:
        measure==='RR'?[{name:'log',title:control.translate('Log risk')},
            {name:'exp',title:control.translate('Risk (0–1)')}]:
        [{name:'log',title:measure==='RD'?control.translate('Risk (0–1)'):
            measure==='AS'?control.translate('Arcsine scale'):control.translate('Analysis scale')}];
    if(!choices.some(c=>c.name===control.value()))control.setValue('log');
    if(JSON.stringify(control.getPropertyValue('options'))!==JSON.stringify(choices))
        control.setPropertyValue('options',choices);
}
function mzApplicableLists(ui) {
    if(ui.yaxis&&ui.modelType) {
        const c=ui.yaxis;
        const choices=[{name:'sei',title:c.translate('Standard Error')},
            {name:'vi',title:c.translate('Sampling Variance')}];
        if(ui.modelType.value()!=='generic'||!!ui.genericN?.value())choices.push(
            {name:'ni',title:c.translate('Sample Size')},
            {name:'sqrtni',title:c.translate('√ Sample Size')},
            {name:'lni',title:c.translate('Log Sample Size')});
        if(!choices.some(o=>o.name===c.value()))c.setValue('sei');
        if(JSON.stringify(c.getPropertyValue('options'))!==JSON.stringify(choices))c.setPropertyValue('options',choices);
    }
    if(ui.goshPlotHet&&ui.method) {
        const c=ui.goshPlotHet;
        const choices=[{name:'I2',title:'I²'},{name:'H2',title:'H²'},{name:'QE',title:'Q'}];
        if(ui.method.value()!=='FE')choices.push({name:'tau2',title:'τ²'},{name:'tau',title:'τ'});
        if(!choices.some(o=>o.name===c.value()))c.setValue('I2');
        if(JSON.stringify(c.getPropertyValue('options'))!==JSON.stringify(choices))c.setPropertyValue('options',choices);
    }
}
function mzCumulativeOrdering(ui) {
    const order = ui.cumulativeOrder, direction = ui.cumulativeDirection;
    if (!order || !direction || mzCumulativeBusy.has(ui)) return;
    mzCumulativeBusy.add(ui);
    // updateOptions può caricare più valori insieme: attendere la fine del batch
    // prima di aggiornare le scelte dipendenti e correggere None fuori da Study.
    queueMicrotask(() => {
        try {
            if (order.value() !== 'study' && direction.value() === 'none') direction.setValue('asc');
            const studyOrder = order.value() === 'study';
            const directionChoices = [{name:'asc',title:direction.translate('Ascend')},{name:'desc',title:direction.translate('Descend')}];
            if (studyOrder) directionChoices.unshift({name:'none',title:direction.translate('None')});
            if (JSON.stringify(direction.getPropertyValue('options')) !== JSON.stringify(directionChoices))
                direction.setPropertyValue('options',directionChoices);
            if (ui.mzCumulativeOrderingRow && ui.mzCumulativeOrderingRow.el)
                ui.mzCumulativeOrderingRow.el.classList.toggle('mz-ms-study-order',studyOrder);
        } finally { mzCumulativeBusy.delete(ui); }
    });
}

function mzForestVisibility(ui) {
    if (!ui.modelType || !ui.forestRobShow) return;
    const mzSupported = ['dichotomous', 'means', 'singleMean', 'generic'].includes(ui.modelType.value());
    const mzRob = ui.mzRobOptionalTarget;
    if (mzRob) {
        // TargetLayoutBox occupa tre celle native, senza un unico elemento radice.
        // Si nascondono insieme titolo, freccia e contenitore, conservando i valori.
        [mzRob.label,mzRob.buttons,mzRob.container && mzRob.container.el].forEach(element => {
            const cell = element && element.parentElement;
            if (cell && typeof cell.setVisibility === 'function') cell.setVisibility(mzSupported,true);
        });
    }
    // La proprietà nativa governa la cella, non soltanto l'aspetto del checkbox.
    ui.forestRobShow.setPropertyValue('contentLink', mzSupported);
    const mzDomains = ui.robDomains ? ui.robDomains.value() : [];
    ui.forestRobShow.setPropertyValue('enable', mzSupported && Array.isArray(mzDomains) && mzDomains.length > 0);
}

// Conserva le icone native dei tipi suggeriti anche nei ricevitori dei termini.
function mzModeratorTypeHints(ui) {
    const types={moderator:['continuous','nominal','ordinal'],
        predictionModerator:['continuous','nominal','ordinal'],predictionBy:['continuous','nominal','ordinal'],
        moderatorInteractions:['continuous','nominal','ordinal'],quadraticModerators:['continuous'],
        contrastModerator:['nominal','ordinal']};
    for (const [name,allowed] of Object.entries(types)) {
        const control=ui[name];
        if (!control?.el) continue;
        let icons=control.el.querySelector('.silky-variablelist-icons');
        if (!icons && name==='moderatorInteractions') {
            const doc=control.el.ownerDocument;
            icons=doc.createElement('div');icons.className='silky-variablelist-icons mz-ms-term-type-icons';
            for (const type of allowed) {
                const icon=doc.createElement('div');
                icon.className='silky-variable-type-img silky-variable-type-'+type;
                icon.style.display='inline-block';icon.style.overflow='hidden';
                icons.appendChild(icon);
            }
            control.el.appendChild(icons);
        }
        if (!icons) continue;
        const hint=name==='moderatorInteractions'?control.translate('Interaction between at least two assigned moderators: continuous, nominal or ordinal.'):
            name==='quadraticModerators'?control.translate('Assigned continuous numeric covariate.'):
            name==='contrastModerator'?control.translate('Assigned categorical moderator: nominal or ordinal.'):
            name==='moderator'?control.translate('Continuous covariates; nominal or ordinal factors.'):
            control.translate('Assigned moderator: continuous, nominal or ordinal.');
        icons.title=hint;icons.setAttribute('role','img');icons.setAttribute('aria-label',hint);
        for (const icon of icons.children) icon.setAttribute('aria-hidden','true');
    }
}

function mzKeepInteractions(ui) {
    const control=ui.moderatorInteractions;
    if (!control) return;
    const variables=ui.moderator.value()||[], terms=control.value()||[];
    const kept=terms.filter(t=>Array.isArray(t)&&t.length>=2&&new Set(t).size===t.length&&t.every(v=>variables.includes(v)));
    if (JSON.stringify(kept)!==JSON.stringify(terms)) control.setValue(kept);
}

function mzUpdateNativeOptions(ui) {
    mzKeepInteractions(ui);
    mzExtendedOptions(ui);
    mzRequiredSupplier(ui);
    mzRadialOptions(ui);
    mzLabbeOptions(ui);
    mzApplicableLists(ui);
    mzCumulativeOrdering(ui);
    mzForestVisibility(ui);
}

function mzStyleSupplier(ui) {
    const mzRoot = ui.mzPanel && ui.mzPanel.el;
    if (!mzRoot) return;
    mzRoot.classList.add('mz-ms-panel');
    if (ui.mzOptionalVariablesAccordion && ui.mzOptionalVariablesAccordion.el)
        ui.mzOptionalVariablesAccordion.el.classList.add('mz-ms-optional-accordion');
    if (ui.supplier_common && ui.supplier_common.el) {
        ui.supplier_common.el.classList.add('mz-ms-optional-variables');
        ui.supplier_common.el.classList.toggle('mz-ms-maive-inputs',!!ui.maiveN?.el && !!ui.biasStudyId?.el);
    }
    mzStyleAccordion.style(ui.mzOptionalVariablesAccordion);
    ['mzRequiredVariablesAccordion','mzRequiredVariablesAccordion_vimt',
        'mzRequiredVariablesAccordion_seimt','mzRequiredVariablesAccordion_cimt']
        .forEach(name => mzStyleAccordion.style(ui[name]));
    ['correlations','reliability','dichotomous','means','singleMean','proportions','generic'].forEach(mzFamily => {
        const mzRow = ui['mzMeasureRow_' + mzFamily];
        if (mzRow && mzRow.el) {
            mzRow.el.classList.add('mz-ms-measure-row');
            if(['dichotomous','proportions'].includes(mzFamily))mzRow.el.classList.add('mz-ms-pooling-row');
        }
    });
    ['model','modelAdditional','forest','funnel','diagnostics','sensitivity','bias'].forEach(mzSection => {
        const mzGrid = ui['mzOptionsGrid_' + mzSection];
        if (mzGrid && mzGrid.el) mzGrid.el.classList.add('mz-ms-options-grid');
    });
    ['mzRoadmapModelGrid','mzRoadmapModelBottom','mzEffectCorrections','mzRoadmapDiagnostics','mzRoadmapPermutations','mzRoadmapRob'].forEach(name => {
        if(ui[name]?.el)ui[name].el.classList.add('mz-ms-options-grid');
    });
    for(const [name,control] of Object.entries(ui)){
        if((name.startsWith('mzField_')||name.startsWith('mzForestCell_'))&&control?.el)control.el.classList.add('mz-ms-native-field');
    }
    if(ui.mzTabbedOptions?.el)ui.mzTabbedOptions.el.classList.add('mz-ms-tab-report-layout');
    if(ui.uiSection?.el){
        ui.uiSection.el.classList.add('mz-ms-tab-selector');
        ui.uiSection.el.parentElement.classList.add('mz-ms-tab-selector-cell');
    }
    if(ui.showTextRepo?.el)ui.showTextRepo.el.parentElement.classList.add('mz-ms-tab-report-cell');
    if(ui.vifTableShow?.el)ui.vifTableShow.el.parentElement.classList.add('mz-ms-vif-cell');
    if(ui.mzRadialParametersRow?.el)ui.mzRadialParametersRow.el.classList.add('mz-ms-radial-parameters');
    if(ui.mzOptionsGrid_model?.el)ui.mzOptionsGrid_model.el.classList.add('mz-ms-model-header-grid');
    if(ui.mzRoadmapChecks?.el)ui.mzRoadmapChecks.el.classList.add('mz-ms-model-diagnostics-section');
    for(const [name,side] of [['mzModelEstimation','left'],['mzModelSummaryRow','left'],['mzEstimatorComparison','right'],['mzRoadmapChecks','right']]) {
        if(ui[name]?.el)ui[name].el.parentElement.classList.add('mz-ms-model-header-'+side+'-cell');
    }
    if (ui.mzModelSummaryRow && ui.mzModelSummaryRow.el) {
        ui.mzModelSummaryRow.el.classList.add('mz-ms-model-summary');
        ui.mzModelSummaryRow.el.parentElement.classList.add('mz-ms-model-summary-cell');
    }
    ['mzField_method','mzField_test'].forEach(name => {
        if(ui[name] && ui[name].el)ui[name].el.classList.add('mz-ms-model-field');
    });
    if(ui.mzEstimatorComparison && ui.mzEstimatorComparison.el)
        ui.mzEstimatorComparison.el.classList.add('mz-ms-estimator-section');
    if(ui.mzEstimatorChecks && ui.mzEstimatorChecks.el)
        ui.mzEstimatorChecks.el.classList.add('mz-ms-estimator-checks');
    ['showModelFit','excludedStudiesShow'].forEach(name => {
        if(ui[name] && ui[name].el)ui[name].el.classList.add('mz-ms-model-summary-check');
    });
    if (ui.mzOptionsGrid_modelAdditional && ui.mzOptionsGrid_modelAdditional.el)
        ui.mzOptionsGrid_modelAdditional.el.classList.add('mz-ms-model-additional');
    if (ui.mzOptionsGrid_forest && ui.mzOptionsGrid_forest.el)
        ui.mzOptionsGrid_forest.el.classList.add('mz-ms-forest-grid');
    if (ui.mzOptionsGrid_bias && ui.mzOptionsGrid_bias.el)
        ui.mzOptionsGrid_bias.el.classList.add('mz-ms-bias-grid');
    if (ui.mzOptionsGrid_diagnostics && ui.mzOptionsGrid_diagnostics.el)
        ui.mzOptionsGrid_diagnostics.el.classList.add('mz-ms-diagnostics-grid');
    if (ui.mzOptionsGrid_sensitivity && ui.mzOptionsGrid_sensitivity.el) {
        ui.mzOptionsGrid_sensitivity.el.classList.add('mz-ms-sensitivity-grid');
        ui.mzOptionsGrid_sensitivity.el.classList.toggle('mz-ms-ordering-variable',
            ui.cumulativeOrder.value() === 'variable');
    }
    ['mzPrecisionBias','mzMaiveBias','mzScatterAccordion','mzTostAccordion','mzStandardBias','mzTes','mzSelection','mzPuniform',
        'mzLabbe','mzTrimfill','mzEffectCorrections',
        'mzLoo','mzCumulative','mzGosh', 'mzRoadmapPredictions',
        'mzRoadmapPermutations','mzRoadmapAsymmetry','mzRoadmapSelectionProfile'].forEach(name => mzStyleAccordion.style(ui[name]));
    if(ui.mzLabbe && ui.mzLabbe.el)ui.mzLabbe.el.parentElement.classList.add('mz-ms-labbe-cell');
    if(ui.mzProfile && ui.mzProfile.el)ui.mzProfile.el.parentElement.classList.add('mz-ms-profile-cell');
    if(ui.mzEffectCorrections?.el)ui.mzEffectCorrections.el.classList.add('mz-ms-corrections-section');
    if(ui.mzEffectCorrectionsBody?.el)ui.mzEffectCorrectionsBody.el.classList.add('mz-ms-corrections-body');
    if(ui.mzRoadmapModelBottom?.el)ui.mzRoadmapModelBottom.el.classList.add('mz-ms-paired-grid');
    if(ui.mzRobPlotChecks?.el)ui.mzRobPlotChecks.el.classList.add('mz-ms-inline-checks');
    if(ui.mzSelectionProfileParameters?.el){
        ui.mzSelectionProfileParameters.el.classList.add('mz-ms-inline-parameters');
        ui.mzSelectionProfileParameters.el.parentElement.classList.add('mz-ms-inline-parameters-cell');
    }
    if(ui.selectionProfileParameter?.input)ui.selectionProfileParameter.input.classList.add('mz-ms-profile-parameter');
    ['dropDoubleZero','mhCorrection'].forEach(name => {
        if(ui[name]?.el)ui[name].el.parentElement.classList.add('mz-ms-correction-checkbox-cell');
    });
    if(ui.supplier_predictions?.el)ui.supplier_predictions.el.classList.add('mz-ms-prediction-supplier');
    if(ui.mzModeratorTermsBody?.el)ui.mzModeratorTermsBody.el.classList.add('mz-ms-moderator-terms-body');
    for(const n of ['supplier_predictions','supplier_contrasts'])if(ui[n]?.el)ui[n].el.classList.add('mz-ms-side-stack-supplier');
    for(const n of ['contrastModerator'])if(ui[n]?.el)ui[n].el.parentElement.parentElement.classList.add('mz-ms-side-stack');
    if(ui.mzPredictionPointsRow?.el)ui.mzPredictionPointsRow.el.classList.add('mz-ms-prediction-points-row');
    if(ui.mzPredictionShowRow?.el)ui.mzPredictionShowRow.el.classList.add('mz-ms-prediction-show-row');
    if(ui.predictionTableShow?.el)ui.predictionTableShow.el.classList.add('mz-ms-prediction-table');
    for(const n of ['mzPredictionShowRow','mzPredictionPointsRow'])if(ui[n]?.el)ui[n].el.classList.add('mz-ms-side-stack-row');
    if(ui.predictionPoints?.el)ui.predictionPoints.el.classList.add('mz-ms-prediction-points');
    if(ui.predictionPoints?.label)ui.predictionPoints.label.title=ui.predictionPoints.label.textContent;
    if(ui.supplier_cumulativeSortVariable && ui.supplier_cumulativeSortVariable.el)
        ui.supplier_cumulativeSortVariable.el.classList.add('mz-ms-ordering-supplier');
    ['mzLooBody','mzCumulativeBody'].forEach(name => {
        if (ui[name] && ui[name].el) ui[name].el.classList.add('mz-ms-sensitivity-body');
    });
    if(ui.goshPlotOut && ui.goshPlotOut.input) ui.goshPlotOut.input.classList.add('mz-ms-gosh-highlight');
    ['mzGoshTopRow','mzGoshBottomRow'].forEach(name => {
        if(ui[name] && ui[name].el) ui[name].el.classList.add(name==='mzGoshTopRow'?'mz-ms-gosh-top':'mz-ms-gosh-bottom');
    });
    if(ui.mzCumulativeBody && ui.mzCumulativeBody.el) ui.mzCumulativeBody.el.classList.add('mz-ms-cumulative-body');
    for (const [name,side] of [['mzSensitivityLeft','left'],['mzSensitivityRight','right'],['mzModeratorLeftColumn','left'],['mzModeratorRightColumn','right'],['mzBiasLeftColumn','left'],['mzBiasRightColumn','right']]) {
        if (!ui[name]?.el) continue;
        ui[name].el.classList.add('mz-ms-independent-column');
        if(name.startsWith('mzModerator'))ui[name].el.classList.add('mz-ms-moderator-column');
        ui[name].el.parentElement.classList.add('mz-ms-independent-'+side+'-cell');
        ui[name].el.parentElement.parentElement.classList.add('mz-ms-independent-grid');
    }
    if (ui.mzGoshBody && ui.mzGoshBody.el)
        ui.mzGoshBody.el.classList.add('mz-ms-gosh-body');
    if (ui.mzCumulativeOrderingRow && ui.mzCumulativeOrderingRow.el)
        ui.mzCumulativeOrderingRow.el.classList.add('mz-ms-cumulative-order-row');
    if (ui.cumulativeDirection && ui.cumulativeDirection.input)
        ui.cumulativeDirection.input.setAttribute('aria-label',ui.cumulativeDirection.translate('Direction'));
    ['leave1outOrder','cumulativeOrder','cumulativeDirection','goshPlotHet','baujatPlotSymbol'].forEach(name => {
        if (ui[name] && ui[name].input) ui[name].input.classList.add('mz-ms-compact-' + name);
    });
    ['mzScatterAccordionBody','mzTostAccordionBody'].forEach(name => {
        if (ui[name] && ui[name].el) ui[name].el.classList.add('mz-ms-accordion-body');
    });
    ['mzStandardBiasBody','mzTesBody'].forEach(name => {
        if (ui[name] && ui[name].el) ui[name].el.classList.add('mz-ms-bias-accordion-body');
    });
    if(ui.mzFsnMethods && ui.mzFsnMethods.el)ui.mzFsnMethods.el.classList.add('mz-ms-fsn-methods');
    ['mzDiagnosticsChecksRow'].forEach(name => {
        if (ui[name] && ui[name].el) ui[name].el.classList.add('mz-ms-diagnostics-inline');
    });
    ['mzLabbeBody'].forEach(name => {
        if (ui[name] && ui[name].el) ui[name].el.classList.add('mz-ms-accordion-body','mz-ms-labbe-body');
    });
    if (ui.labbeTransf && ui.labbeTransf.input)
        ui.labbeTransf.input.classList.add('mz-ms-compact-axis');
    if(ui.mzRadial && ui.mzRadial.el) ui.mzRadial.el.classList.add('mz-ms-radial-section');
    ['radialPlotTransf','radialPlotSteps'].forEach(name => {
        if(ui[name] && ui[name].input) ui[name].input.classList.add('mz-ms-compact-' + name);
    });
    if(ui.mzBaujat && ui.mzBaujat.el) {
        ui.mzBaujat.el.classList.add('mz-ms-baujat-section');
    }
    ['mzHenmiCopas','mzBaujat','mzRadial','mzProfile','mzEstimatorComparison','mzRoadmapChecks','mzEffectCorrections','mzRoadmapRob','mzRoadmapDiagnostics'].forEach(mzGroup => {
        const mzHeading = ui['mzHeading_' + mzGroup];
        if (mzHeading && mzHeading.el) mzHeading.el.classList.add('mz-ms-section-heading');
    });
    // I titoli restano fluidi nella terza colonna dopo la rotazione richiesta.
    ['mainTitle','xAxisTitle'].forEach(mzName => {
        if (ui[mzName] && ui[mzName].input)
            ui[mzName].input.classList.add('mz-ms-flex-title');
    });
    // Le coppie Scatter e L'Abbé mantengono colonne compatte e allineate.
    ['mzScatterLegendRow','mzScatterStudyRow','mzScatterIntervalsRow','mzLabbeLegendRow','mzLabbeGridRow',
        'mzLooOptionsRow','mzCumulativeOptionsRow'].forEach(mzName => {
        if (ui[mzName] && ui[mzName].el)
            ui[mzName].el.classList.add('mz-ms-scatter-group', 'mz-ms-checkbox-pairs');
    });
    // Larghezza coerente delle label proprie: mantiene allineati Lower e alpha.
    ['tostLower','tostUpper','tostAlpha'].forEach(mzName => {
        const mzLabel = ui[mzName] && ui[mzName].label;
        if (mzLabel) mzLabel.classList.add('mz-ms-tost-key-label');
    });
    // Sottotitolo dei limiti: stesso separatore, senza parentesi decorative.
    if (ui.mzHeading_tostBounds && ui.mzHeading_tostBounds.el)
        ui.mzHeading_tostBounds.el.classList.add('mz-ms-section-heading', 'mz-ms-section-heading-plain');
    // Distacco richiesto dopo i due checkbox, limitato alla loro riga.
    if (ui.mzStandardBiasChecks && ui.mzStandardBiasChecks.el)
        ui.mzStandardBiasChecks.el.classList.add('mz-ms-standard-checks');
    ['correlations','reliability','dichotomous','means','singleMean','proportions','generic'].forEach(mzFamily =>
        mzToggle(ui['backTransform_' + mzFamily]));
    if (!mzRoot.querySelector('style[data-mz-ms-style]')) {
        const mzStyle = mzRoot.ownerDocument.createElement('style');
        mzStyle.setAttribute('data-mz-ms-style', 'true');
        mzStyle.textContent = mzCss;
        mzRoot.appendChild(mzStyle);
    }
    // Gli unici selettori nativi sono cercati dentro il supplier del modulo.
    mzRoot.querySelectorAll('jmv-selectgrid.silky-variable-supplier').forEach(mzSource =>
        mzSource.classList.add('mz-ms-source'));
    mzRoot.querySelectorAll('button.jmv-variable-transfer, button.jmv-variable-interaction-transfer').forEach(mzButton =>
        mzButton.classList.add('mz-ms-transfer'));
    if (ui.mzTermSupplier?.el) {
        ui.mzTermSupplier.el.classList.add('mz-ms-interactions-supplier');
        const button=ui.mzTermSupplier.el.querySelector('.jmv-variable-interaction-transfer');
        if (button) {
            const label=ui.moderatorInteractions.translate('Add interactions');
            button.setAttribute('aria-label',label);
            button.setAttribute('title',label);
        }
        if (button && !mzInteractionMenus.has(button)) {
            mzInteractionMenus.add(button);
            // Alla prima apertura il menu nativo viene collegato al corpo di questo iframe.
            const mark=()=>queueMicrotask(()=>{
                const menu=button.ownerDocument.getElementById(button.getAttribute('aria-controls'));
                if(menu)menu.classList.add('mz-ms-interactions-menu');
            });
            button.addEventListener('mousedown',mark);
            button.addEventListener('keydown',mark);
        }
    }
    ['mzSummaryInputGrid'].forEach(n=>{if(ui[n]?.el)ui[n].el.classList.add('mz-ms-paired-grid');});
    if(ui.mzSingleSummarySourceRow?.el){
        ui.mzSingleSummarySourceRow.el.classList.add('mz-ms-single-summary-source-row');
        ui.summarySkewTest.el.title=ui.summarySkewTest.translate('Check skewness before conversion');
    }
    ['mzModeratorTerms','mzModeratorTests','mzGlmmOptions','mzSummaryInputs'].forEach(n=>mzStyleAccordion.style(ui[n]));
    for(const name of ['mzTermSupplier','supplier_quadratic','supplier_contrasts']){
        if(ui[name]?.el)ui[name].el.classList.add('mz-ms-compact-model-supplier');
    }
    if(ui.mzTermSupplier?.el){
        ui.mzTermSupplier.el.querySelectorAll('jmv-selectgrid.silky-variable-supplier').forEach(e=>e.classList.add('mz-ms-source'));
    }
    if(ui.mzRoadmapModelBottom?.el)ui.mzRoadmapModelBottom.el.classList.add('mz-ms-advanced-model-grid');
    if(ui.mzModeratorSummarySpacer?.el){ui.mzModeratorSummarySpacer.el.style.visibility='hidden';ui.mzModeratorSummarySpacer.el.setAttribute('aria-hidden','true');}
    for(const n of ['mzModeratorTerms','mzModeratorTests','mzGlmmOptions'])if(ui[n]?.el)ui[n].el.parentElement.classList.add('mz-ms-advanced-group-cell');
    const mzSpanCells=[['mzRoadmapRob','mz-ms-forest-rob-cell'],['mzTrimfill','mz-ms-funnel-trimfill-cell'],['mzHenmiCopas','mz-ms-hc-cell']];
    for(const [name,style] of mzSpanCells)if(ui[name]?.el)ui[name].el.parentElement.classList.add(style);
    if(ui.mzOptionsGrid_funnel?.el)ui.mzOptionsGrid_funnel.el.classList.add('mz-ms-funnel-grid');
    for(const name of ['mzGosh','mzRoadmapPermutations'])if(ui[name]?.el)ui[name].el.parentElement.classList.add('mz-ms-sensitivity-pair-cell');
    for(const name of ['mzGoshBody','mzPermutationBody'])if(ui[name]?.el)ui[name].el.classList.add('mz-ms-sensitivity-pair-body');
    for(const name of ['mzGoshTopRow','mzGoshBottomRow','mzPermutationChecks','mzPermutationSettings'])if(ui[name]?.el)ui[name].el.classList.add('mz-ms-sensitivity-pair-row');
    if(ui.permutationSeed?.input)ui.permutationSeed.input.classList.add('mz-ms-permutation-seed');
    if(ui.trimfillSide?.el)ui.trimfillSide.el.parentElement.classList.add('mz-ms-trimfill-side-cell');
    if(ui.mzContrastTargetStack?.el)ui.mzContrastTargetStack.el.classList.add('mz-ms-contrast-stack');
    // Il gruppo di sensibilità su una riga usa un’etichetta senza contenitore collassabile.
    if(ui.mzHenmiCopas?.el)ui.mzHenmiCopas.el.classList.add('mz-ms-one-line-group');
    mzTargets.forEach(mzName => {
        const mzControl = ui[mzName];
        if (!mzControl || !mzControl.el) return;
        if (mzName.startsWith('study_')) mzControl.el.classList.add('mz-ms-study-target');
        if (mzName === 'robDomains') mzControl.el.classList.add('mz-ms-rob-domains');
        const mzValue = mzControl.value();
        const mzFilled = Array.isArray(mzValue) ? mzValue.length > 0 : mzValue != null && mzValue !== '';
        mzControl.el.classList.add('mz-ms-target');
        const mzRequired=['means','singleMean'].includes(ui.modelType.value())?
            mzRequiredSupplier.requiredTargets(ui).includes(mzName):!mzOptional.has(mzName);
        mzControl.el.classList.toggle('mz-ms-required',mzRequired);
        mzControl.el.classList.toggle('mz-ms-optional',!mzRequired);
        mzControl.el.classList.toggle('mz-ms-filled', mzFilled);
        mzControl.el.classList.toggle('mz-ms-empty', !mzFilled);
    });
    mzModeratorTypeHints(ui);
}

function mzTermsUpdated(ui){
    const variables=ui.moderator.value()||[];
    mzRequiredSupplier.updateModeratorSources(ui);
    mzKeepInteractions(ui);
    const quadratics=ui.quadraticModerators.value()||[],keptQuadratics=quadratics.filter(v=>variables.includes(v));
    if(JSON.stringify(keptQuadratics)!==JSON.stringify(quadratics))ui.quadraticModerators.setValue(keptQuadratics);
}
const mzBaseStyleSupplier=mzStyleSupplier;
const mzOnDispose=require('./lifecycle'), mzUpdates=new WeakMap();
function mzStyleAndSize(ui){
    const owner=ui.mzPanel, win=owner?.el?.ownerDocument?.defaultView;
    if(!win)return;
    let state=mzUpdates.get(owner);
    if(!state){
        state={pending:false,disposed:false,frame:null};mzUpdates.set(owner,state);
        mzOnDispose(owner,()=>{
            state.disposed=true;
            if(state.frame!==null)win.cancelAnimationFrame(state.frame);
            mzUpdates.delete(owner);
        });
    }
    if(state.disposed)return;
    mzUpdateNativeOptions(ui);
    if(state.pending)return;
    state.pending=true;
    state.frame=win.requestAnimationFrame(()=>{
        state.pending=false;state.frame=null;
        if(state.disposed)return;
        mzBaseStyleSupplier(ui);
        queueMicrotask(()=>{if(!state.disposed)mzSizeCombos(ui);});
    });
}

module.exports = {
    mzModeratorSourcesUpdated: mzRequiredSupplier.updateModeratorSources,
    mzTermsUpdated,
    mzLoaded: mzStyleAndSize,
    mzUpdate: mzStyleAndSize
};
