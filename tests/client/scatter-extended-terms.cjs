'use strict';
const test=require('node:test'),assert=require('node:assert/strict');
const apply=require('../../jamovi/js/extended');
function control(initial){
    let value=initial;const properties={enable:false};
    return {el:{},value:()=>value,setValue:v=>{value=v;},
        getPropertyValue:n=>properties[n],setPropertyValue:(n,v)=>{properties[n]=v;}};
}
function fixture(family){
    return {modelType:control(family),pooling:control('inverse'),method:control('REML'),test:control('z'),
        moderator:control(['mean_age']),moderatorInteractions:control([]),quadraticModerators:control([]),
        scatterPlotShow:control(false)};
}
async function update(ui){apply(ui);await new Promise(resolve=>queueMicrotask(resolve));}
for(const family of ['correlations','reliability','dichotomous','means','proportions','generic','singleMean']){
    test(family+': bubble remains selectable with quadratic and interaction terms',async()=>{
        const ui=fixture(family);
        await update(ui);assert.equal(ui.scatterPlotShow.getPropertyValue('enable'),true);
        ui.scatterPlotShow.setValue(true);
        ui.quadraticModerators.setValue(['mean_age']);
        await update(ui);assert.equal(ui.scatterPlotShow.getPropertyValue('enable'),true,'quadratic');
        ui.moderator.setValue(['mean_age','setting']);
        ui.moderatorInteractions.setValue([['mean_age','setting']]);
        await update(ui);assert.equal(ui.scatterPlotShow.getPropertyValue('enable'),true,'quadratic + interaction');
        ui.quadraticModerators.setValue([]);
        await update(ui);assert.equal(ui.scatterPlotShow.getPropertyValue('enable'),true,'factor interaction');
        ui.moderator.setValue(['mean_age','year']);
        ui.moderatorInteractions.setValue([['mean_age','year']]);
        await update(ui);assert.equal(ui.scatterPlotShow.getPropertyValue('enable'),true,'continuous interaction');
        assert.equal(ui.scatterPlotShow.value(),true,'native selection is preserved');
        ui.moderator.setValue([]);ui.moderatorInteractions.setValue([]);
        await update(ui);assert.equal(ui.scatterPlotShow.getPropertyValue('enable'),false,'no moderators');
        ui.moderator.setValue(['mean_age']);
        for(const pool of ['mh','peto','glmm']){
            ui.pooling.setValue(pool);await update(ui);
            assert.equal(ui.scatterPlotShow.getPropertyValue('enable'),false,pool);
        }
        ui.pooling.setValue('inverse');ui.method.setValue('REML');
        await update(ui);assert.equal(ui.scatterPlotShow.getPropertyValue('enable'),true,'inverse restored');
        assert.equal(ui.scatterPlotShow.value(),true);
    });
}
