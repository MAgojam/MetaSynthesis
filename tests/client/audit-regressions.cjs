// Run from the repository with: node --test tests/client/*.cjs
'use strict';
const test=require('node:test'),assert=require('node:assert/strict');
const fs=require('node:fs'),path=require('node:path'),vm=require('node:vm');
const root=path.resolve(__dirname,'../..');
test('The module cannot force a dark island inside a light jamovi client',()=>{
    const css=require(path.join(root,'jamovi/js/css.js'));
    assert.doesNotMatch(css,/prefers-color-scheme|color-scheme\s*:/);
    assert.doesNotMatch(css,/background-color:\s*#23272d/);
});

test('All native JavaScript translations are present in the source catalog',()=>{
    const {nativeMessages,catalogMessages}=require('./catalog-helper.js');
    const catalog=catalogMessages(fs.readFileSync(path.join(root,'jamovi/i18n/catalog.pot'),'utf8'));
    const messages=nativeMessages();assert.ok(messages.size>=22);
    for(const [msg] of messages)assert.ok(catalog.has(msg),'Missing: '+msg);
    const main=fs.readFileSync(path.join(root,'jamovi/js/main.js'),'utf8');
    assert.match(main,/title:direction\.translate\('No Order'\)/);
    assert.doesNotMatch(main,/\b_\(/);
});

test('GOSH QE is a valid, stable choice for both fixed and random effects',()=>{
    const main=fs.readFileSync(path.join(root,'jamovi/js/main.js'),'utf8');
    const body=main.slice(main.indexOf('function mzApplicableLists('),main.indexOf('function mzCumulativeOrdering('));
    const apply=vm.runInNewContext(body+';mzApplicableLists');
    const schema=fs.readFileSync(path.join(root,'jamovi/mzDichotomous.a.yaml'),'utf8');
    const definition=schema.slice(schema.indexOf('- name: goshPlotHet'),schema.indexOf('- name: goshPlotSubsets'));
    assert.match(definition,/name: QE/);
    for(const method of ['FE','REML']) {
        let value='QE',choices=[];
        apply({method:{value:()=>method},goshPlotHet:{value:()=>value,setValue:v=>value=v,
            getPropertyValue:()=>choices,setPropertyValue:(name,v)=>choices=v}});
        assert.equal(value,'QE');
        assert.deepEqual(Array.from(choices,c=>c.name),method==='FE'?['I2','H2','QE']:['I2','H2','QE','tau2','tau']);
    }
});

test('SVG identifiers remain unique when saved plots already occupy the document',()=>{
    const occupied=new Set(['mz-static-1']);
    const context={document:{getElementById:id=>occupied.has(id)?{}:null}};
    vm.runInNewContext(fs.readFileSync(path.join(root,'inst/extdata/mz-svg.js'),'utf8'),context);
    const first=context.mzSynthesisSvg.uniqueId('mz-static');occupied.add(first);
    const second=context.mzSynthesisSvg.uniqueId('mz-static');assert.notEqual(first,second);
    assert.notEqual(first,'mz-static-1');
});


test('Independent native analyses use separate backend contracts',()=>{
    const names=['mzCorrelations','mzAlphas','mzDichotomous','mzMeanDifferences','mzProportions','mzEffectSizes','mzSingleMean'];
    const menu=fs.readFileSync(path.join(root,'jamovi/0000.yaml'),'utf8');
    assert.equal((menu.match(/menuSubgroup: Relationships/g)||[]).length,2);
    assert.equal((menu.match(/menuSubgroup: Comparative/g)||[]).length,2);
    assert.equal((menu.match(/menuSubgroup: Summary/g)||[]).length,3);
    const namespace=fs.readFileSync(path.join(root,'NAMESPACE'),'utf8');
    for(const name of names){
        assert.match(namespace,new RegExp('export\\('+name+'\\)'));
        for(const ext of ['a','r','u'])assert.ok(fs.existsSync(path.join(root,'jamovi',name+'.'+ext+'.yaml')));
        const ui=fs.readFileSync(path.join(root,'jamovi',name+'.u.yaml'),'utf8');
        assert.doesNotMatch(ui,/name: modelType/);
        assert.match(ui,/name: uiSection/);
        const backend=fs.readFileSync(path.join(root,'R',name+'.b.R'),'utf8');
        assert.ok(backend.includes('inherit='+name+'Base'));
        assert.ok(backend.includes('.cache=NULL'));
    }
    assert.equal(fs.existsSync(path.join(root,'jamovi/mzSynthesis.a.yaml')),false);
    assert.equal(fs.existsSync(path.join(root,'jamovi/js/modelstate.js')),false);
    assert.equal(fs.existsSync(path.join(root,'jamovi/js/mzSynthesis.js')),false);
});

test('Dependent engine lists update before values, and hidden options are not treated as controls',async()=>{
    const apply=require(path.join(root,'jamovi/js/extended.js'));
    const control=(value,options=[])=>({el:{},value:()=>value,setValue(v){
        if(options.length)assert.ok(options.some(o=>o.name===v),'Value must exist in the current native list');
        value=v;
    },translate:x=>x,getPropertyValue:n=>n==='options'?options:true,setPropertyValue(n,v){if(n==='options')options=v;}});
    const ui={modelType:control('dichotomous'),pooling:control('mh'),measureDich:control('OR',[
        {name:'OR',title:'OR'},{name:'RR',title:'RR'}]),method:control('REML'),test:control('z'),
        moderator:control([]),selModelType:control('stepfun'),selectionProfileParameter:control('1')};
    ui.robSummaryShow={getPropertyValue(){throw Error('Hidden option has no enable property');}};
    const refresh=async()=>{apply(ui);await new Promise(resolve=>setImmediate(resolve));};
    await refresh();assert.deepEqual(ui.measureDich.getPropertyValue('options').map(v=>v.name),['RR','OR','RD']);
    assert.equal(ui.method.value(),'FE');assert.equal(ui.selectionProfileParameter.value(),'2');
    ui.pooling.setValue('peto');await refresh();assert.equal(ui.measureDich.value(),'PETO');
    ui.pooling.setValue('inverse');ui.selModelType.setValue('logistic');await refresh();
    assert.equal(ui.measureDich.getPropertyValue('options').length,5);
    assert.equal(ui.selectionProfileParameter.value(),'1');
});


test('Moderator diagnostics reserves one column even without its model-specific neighbour',()=>{
    const css=require(path.join(root,'jamovi/js/css.js'));
    assert.match(css,/\.mz-ms-paired-grid\s*>\s*\.mz-ms-moderator-diagnostics-cell\s*\{[^}]*grid-column:\s*1\s*\/\s*span\s+2/);
    const main=fs.readFileSync(path.join(root,'jamovi/js/main.js'),'utf8');
    assert.match(main,/mzRoadmapChecks\?\.el\)ui\.mzRoadmapChecks\.el\.parentElement\.classList\.add\('mz-ms-moderator-diagnostics-cell'\)/);
    for(const name of ['mzDichotomous','mzMeanDifferences','mzCorrelations','mzAlphas','mzProportions','mzEffectSizes','mzSingleMean']){
        const source=fs.readFileSync(path.join(root,'jamovi',name+'.u.yaml'),'utf8');
        assert.match(source,/name: mzRoadmapModelBottom/);
        assert.match(source,/name: mzRoadmapChecks/);
    }
});
