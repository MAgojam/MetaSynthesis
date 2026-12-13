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


test('Model groups follow the approved order with diagnostics in the right header',()=>{
    const css=require(path.join(root,'jamovi/js/css.js'));
    assert.match(css,/\.mz-ms-independent-grid\s*>\s*\.mz-ms-independent-left-cell\s*\{[^}]*grid-column:\s*1\s*\/\s*span\s+2/);
    for(const name of ['mzDichotomous','mzMeanDifferences','mzCorrelations','mzAlphas','mzProportions','mzEffectSizes','mzSingleMean']){
        const source=fs.readFileSync(path.join(root,'jamovi',name+'.u.yaml'),'utf8');
        const header=source.indexOf('name: mzOptionsGrid_model'),summary=source.indexOf('name: mzModelSummaryRow'),checks=source.indexOf('name: mzRoadmapChecks'),bottom=source.indexOf('name: mzRoadmapModelBottom');
        assert.ok(header<summary&&summary<checks&&checks<bottom,name);
        const left=source.slice(source.indexOf('name: mzModeratorLeftColumn'),source.indexOf('name: mzModeratorRightColumn'));
        assert.ok(source.indexOf('name: mzModeratorTerms')<bottom);
        assert.ok(source.indexOf('name: mzTermSupplier')<source.indexOf('name: supplier_quadratic'));
        assert.ok(left.indexOf('name: supplier_predictions')<left.indexOf('name: mzPredictionTargetStack'));
        assert.ok(left.indexOf('name: predictionBy')<left.indexOf('name: predictionPoints'));
        assert.ok(left.indexOf('name: predictionPoints')<left.indexOf('name: predictionPlotShow'));
        assert.match(left,/name: predictionPoints\r?\n\s+label: 'Eval\. points:'/);
        assert.match(left,/name: predictionPlotShow\r?\n\s+label: Plot/);
        assert.match(left,/name: predictionTableShow\r?\n\s+label: Table/);
        assert.doesNotMatch(left,/label: Moderators/);
        assert.match(left,/name: supplier_predictions\r?\n\s+populate: manual\r?\n\s+events:/);
        assert.ok(left.indexOf('name: mzRoadmapPredictions')<left.indexOf('name: mzScatterAccordion'));
        const right=source.slice(source.indexOf('name: mzModeratorRightColumn'),source.indexOf('name: forest\n'));
        assert.ok(right.indexOf('name: mzModeratorTests')<right.indexOf('name: mzTostAccordion'));
        assert.ok(right.indexOf('name: contrastAdjust')<right.indexOf('name: moderatorTestsShow'));
        assert.ok(right.indexOf('name: moderatorTestsShow')<right.indexOf('name: contrastTableShow'));
        assert.doesNotMatch(right,/label: Moderators/);
        assert.doesNotMatch(source,/name: mzModelPredictionSpacer/);
    }
});

test('The interactions target excludes main effects and invalid terms without changing valid combinations',()=>{
    const source=fs.readFileSync(path.join(root,'jamovi/js/main.js'),'utf8');
    const body=source.slice(source.indexOf('function mzKeepInteractions('),source.indexOf('function mzStyleSupplier('));
    const apply=vm.runInNewContext(body+';mzKeepInteractions');
    let terms=[['A'],['A','B'],['A','C'],['B','B'],['A','Z']];let updates=0;
    const ui={moderator:{value:()=>['A','B','C']},moderatorInteractions:{value:()=>terms,setValue:v=>{terms=v;updates++;}}};
    apply(ui);assert.deepEqual(JSON.parse(JSON.stringify(terms)),[['A','B'],['A','C']]);
    apply(ui);assert.equal(updates,1);
});


test('Quadratic candidates follow continuous numeric moderators and clear invalid squared terms',()=>{
    const update=require(path.join(root,'jamovi/js/supplier.js')).updateModeratorSources;
    const columns=[['Age','continuous','decimal'],['Year','continuous','integer'],['Group','nominal','text'],['Code','nominal','integer'],['Other','continuous','decimal']]
        .map(([value,measureType,dataType])=>({value,properties:{measureType,dataType}}));
    let mods=['Age','Group','Code'], candidates=[], terms=['Age'];
    const ui={supplier_common:{value:()=>columns},supplier_quadratic:{value:()=>candidates,setValue:v=>{candidates=v;}},moderator:{value:()=>mods},quadraticModerators:{value:()=>terms,setValue:v=>{terms=v;}}};
    update(ui);assert.deepEqual(candidates.map(v=>v.value),['Age']);assert.deepEqual(terms,['Age']);
    mods=['Year','Group'];update(ui);assert.deepEqual(candidates.map(v=>v.value),['Year']);assert.deepEqual(terms,[]);
    terms=['Year'];columns[1].properties.measureType='ordinal';update(ui);assert.deepEqual(candidates,[]);assert.deepEqual(terms,[]);
    mods=[];update(ui);assert.deepEqual(candidates,[]);
});


test('Contrast candidates are only assigned categorical moderators and stale contrasts are cleared',()=>{
    const update=require(path.join(root,'jamovi/js/supplier.js')).updateModeratorSources;
    const columns=[['Age','continuous','decimal'],['Group','nominal','text'],['Code','ordinal','integer'],['Other','nominal','text']]
        .map(([value,measureType,dataType])=>({value,properties:{measureType,dataType}}));
    let mods=['Age','Group','Code'], candidates=[], contrast='Group';
    const ui={supplier_common:{value:()=>columns},supplier_contrasts:{value:()=>candidates,setValue:v=>{candidates=v;}},moderator:{value:()=>mods},contrastModerator:{value:()=>contrast,setValue:v=>{contrast=v;}}};
    update(ui);assert.deepEqual(candidates.map(v=>v.value),['Group','Code']);assert.equal(contrast,'Group');
    mods=['Age','Code'];update(ui);assert.deepEqual(candidates.map(v=>v.value),['Code']);assert.equal(contrast,null);
    contrast='Code';columns[2].properties.measureType='continuous';update(ui);assert.deepEqual(candidates,[]);assert.equal(contrast,null);
});


test('Prediction selectors use only assigned moderators, allow continuous grouping and require distinct roles',()=>{
    const update=require(path.join(root,'jamovi/js/supplier.js')).updateModeratorSources;
    const columns=[['Age','continuous'],['Year','continuous'],['Group','nominal'],['Other','continuous']]
        .map(([value,measureType])=>({value,properties:{measureType,dataType:measureType==='continuous'?'decimal':'text'}}));
    let mods=['Age','Year','Group'], candidates=[], focal='Age', by='Year';
    const ui={supplier_common:{value:()=>columns},supplier_predictions:{value:()=>candidates,setValue:v=>{candidates=v;}},moderator:{value:()=>mods},predictionModerator:{value:()=>focal,setValue:v=>{focal=v;}},predictionBy:{value:()=>by,setValue:v=>{by=v;}}};
    update(ui);assert.deepEqual(candidates.map(v=>v.value),mods);assert.equal(by,'Year');
    by='Age';update(ui);assert.equal(by,null);
    focal='Group';by='Year';mods=['Age','Group'];update(ui);assert.equal(focal,'Group');assert.equal(by,null);
    mods=['Age'];update(ui);assert.equal(focal,null);
});


test('Moderator terms retains native variable metadata for source-row icons across type changes',()=>{
    const update=require(path.join(root,'jamovi/js/supplier.js')).updateModeratorSources;
    const columns=[['Age','continuous','decimal'],['Group','nominal','text'],['Code','ordinal','integer'],['Other','continuous','decimal']]
        .map(([value,measureType,dataType])=>({value,properties:{measureType,dataType}}));
    let rows=[];
    const ui={supplier_common:{value:()=>columns},moderator:{value:()=>['Age','Group','Code']},mzTermSupplier:{value:()=>rows,setValue:v=>{rows=v;}}};
    update(ui);assert.deepEqual(rows.map(v=>[v.value,v.properties.measureType,v.properties.dataType]),[['Age','continuous','decimal'],['Group','nominal','text'],['Code','ordinal','integer']]);
    assert.notEqual(rows[0].properties,columns[0].properties);
    columns[0].properties.measureType='nominal';update(ui);assert.equal(rows[0].properties.measureType,'nominal');
});


test('Inference uses the native pooling condition in all seven panels, including fixed effects',()=>{
    const names=['mzDichotomous','mzMeanDifferences','mzSingleMean','mzCorrelations','mzAlphas','mzProportions','mzEffectSizes'];
    for(const name of names){
        const source=fs.readFileSync(path.join(root,'jamovi',name+'.u.yaml'),'utf8');
        assert.match(source,/name: method\r?\n\s+enable: \(pooling:inverse\)\r?\n\s+label: 'Estimator:'/);
        assert.match(source,/name: test\r?\n\s+enable: \(pooling:inverse\)\r?\n\s+label: 'Inference:'/);
    }
});

test('Fixed-effect inference remains editable while count-based engines enforce z inference',async()=>{
    const apply=require(path.join(root,'jamovi/js/extended.js'));
    const control=value=>{
        const properties={enable:true,options:[]};
        return {el:{},value:()=>value,setValue:v=>value=v,translate:x=>x,
            getPropertyValue:n=>properties[n],setPropertyValue:(n,v)=>properties[n]=v};
    };
    for(const family of ['dichotomous','means','singleMean','correlations','reliability','proportions','generic']){
        const ui={modelType:control(family),pooling:control('inverse'),method:control('FE'),test:control('z'),moderator:control([])};
        const refresh=async()=>{apply(ui);await new Promise(resolve=>setImmediate(resolve));};
        for(const inference of ['t','z','knha','adhoc']){
            ui.test.setValue(inference);await refresh();
            assert.equal(ui.test.getPropertyValue('enable'),true,family);
            assert.equal(ui.test.value(),inference,family);
            assert.equal(ui.method.value(),'FE',family);
        }
        const pools=family==='dichotomous'?['mh','peto','glmm']:family==='proportions'?['glmm']:[];
        for(const pool of pools){
            ui.pooling.setValue(pool);await refresh();
            assert.equal(ui.test.getPropertyValue('enable'),false);
            assert.equal(ui.method.getPropertyValue('enable'),false);
            assert.equal(ui.test.value(),'z');
            assert.equal(ui.method.value(),pool==='glmm'?'ML':'FE');
            ui.pooling.setValue('inverse');await refresh();
            ui.method.setValue('FE');ui.test.setValue('t');await refresh();
            assert.equal(ui.test.getPropertyValue('enable'),true);
            assert.equal(ui.test.value(),'t');
        }
    }
});


test('Text report uses the native TAB-header sibling and exclusions replace its summary cell in seven models',()=>{
    for(const name of ['mzDichotomous','mzMeanDifferences','mzCorrelations','mzAlphas','mzProportions','mzEffectSizes','mzSingleMean']) {
        const ui=fs.readFileSync(path.join(root,'jamovi',name+'.u.yaml'),'utf8').replace(/\r\n/g,'\n');
        const options=fs.readFileSync(path.join(root,'jamovi',name+'.a.yaml'),'utf8').replace(/\r\n/g,'\n');
        const results=fs.readFileSync(path.join(root,'jamovi',name+'.r.yaml'),'utf8').replace(/\r\n/g,'\n');
        assert.match(ui,/name: mzTabbedOptions/);
        assert.equal((ui.match(/name: showTextRepo\n/g)||[]).length,1);
        assert.equal((ui.match(/name: excludedStudiesShow\n/g)||[]).length,1);
        assert.match(ui,/name: excludedStudiesShow[\s\S]*?row: 1\n[ ]+column: 1/);
        assert.match(options,/- name: excludedStudiesShow\n  title: Excluded studies\n  type: Bool\n  default: false/);
        assert.ok(results.indexOf('- name: excludedStudies\n')<results.indexOf('- name: model\n'));
    }
});
