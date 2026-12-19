'use strict';
const test=require('node:test'),assert=require('node:assert/strict');
const apply=require('../../jamovi/js/extended');
const control=(value)=>{let enabled=true;return {el:{},value:()=>value,setValue(v){value=v;},getPropertyValue:n=>n==='enable'?enabled:[],setPropertyValue(n,v){if(n==='enable')enabled=v;}};};
test('MAIVE gates follow assigned N, study ID, moderators and supported AR weights',async()=>{
    const ui={};for(const [n,v] of Object.entries({modelType:'generic',pooling:'inverse',moderator:[],method:'REML',test:'z',genericMeasure:'GEN',
        maiveN:null,biasStudyId:null,biasDependence:'independent',maiveWeight:'equal',maiveAR:false,
        maiveTableShow:false,maivePlotShow:false,maiveStudyDetailsShow:false,precisionTableShow:false,precisionPlotShow:false,
        maiveMethod:'petpeese',maiveFirstStage:'log',biasSE:'cr2'}))ui[n]=control(v);
    const refresh=async()=>{apply(ui);await new Promise(r=>setImmediate(r));};
    const on=n=>ui[n].getPropertyValue('enable');
    await refresh();assert.equal(on('precisionTableShow'),true);assert.equal(on('maiveTableShow'),false);
    ui.maiveN.setValue('N');await refresh();assert.equal(on('maiveTableShow'),true);
    ui.biasDependence.setValue('cluster');await refresh();assert.equal(on('maiveTableShow'),false);
    ui.biasStudyId.setValue('StudyID');await refresh();assert.equal(on('maiveTableShow'),true);
    ui.maiveAR.setValue(true);ui.maiveWeight.setValue('variance');await refresh();assert.equal(on('maiveAR'),false);assert.equal(ui.maiveAR.value(),false);
    ui.maiveWeight.setValue('equal');await refresh();assert.equal(on('maiveAR'),true);
    ui.moderator.setValue(['Age']);await refresh();assert.equal(on('precisionTableShow'),false);assert.equal(on('maivePlotShow'),false);
    ui.moderator.setValue([]);await refresh();assert.equal(on('precisionTableShow'),true);assert.equal(on('maivePlotShow'),true);
    assert.equal(ui.method.value(),'REML');assert.equal(ui.test.value(),'z');
});
