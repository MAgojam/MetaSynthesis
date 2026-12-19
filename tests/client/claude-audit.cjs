'use strict';
const test=require('node:test'),assert=require('node:assert/strict');
const fs=require('node:fs'),path=require('node:path'),vm=require('node:vm');
const root=path.resolve(__dirname,'../..');

test('Panel disposal releases every registered resource and preserves the native callback',()=>{
    const dispose=require(path.join(root,'jamovi/js/lifecycle'));
    let native=0,first=0,second=0,late=0;
    const owner={onDisposed(){native++;}};
    dispose(owner,()=>first++);dispose(owner,()=>second++);
    owner.onDisposed();owner.onDisposed();dispose(owner,()=>late++);
    assert.deepEqual([native,first,second,late],[1,1,1,1]);
});

test('Repeated option updates share one animation frame and pending work is cancelled on disposal',()=>{
    let styles=0,sizes=0,cancelled=0,logicalUpdates=0;const frames=[],microtasks=[];
    const owner={el:{ownerDocument:{defaultView:{requestAnimationFrame(fn){frames.push(fn);return frames.length;},cancelAnimationFrame(){cancelled++;}}}}};
    const text=fs.readFileSync(path.join(root,'jamovi/js/main.js'),'utf8');
    const code=text.slice(text.indexOf('const mzBaseStyleSupplier='),text.indexOf('module.exports ='));
    const update=vm.runInNewContext(code+';mzStyleAndSize',{
        require:()=>require(path.join(root,'jamovi/js/lifecycle')),WeakMap,
        mzUpdateNativeOptions:()=>logicalUpdates++,mzStyleSupplier:()=>styles++,mzSizeCombos:()=>sizes++,queueMicrotask:fn=>microtasks.push(fn)
    });
    const ui={mzPanel:owner};update(ui);update(ui);update(ui);
    assert.equal(logicalUpdates,3);assert.equal(frames.length,1);frames[0]();microtasks.shift()();
    assert.deepEqual([styles,sizes],[1,1]);
    update(ui);owner.onDisposed();frames[1]();
    assert.equal(cancelled,1);assert.deepEqual([styles,sizes],[1,1]);
});

test('The native alignment observer disconnects when its panel is disposed',()=>{
    const size=require(path.join(root,'jamovi/js/sizing'));let observed=0,disconnected=0;
    const variables=new Map(),cell={style:{getPropertyValue:n=>variables.get(n)||'',setProperty:(n,v)=>variables.set(n,v)},getBoundingClientRect:()=>({left:0})};
    const input={getBoundingClientRect:()=>({left:0,width:18})};
    const group={querySelector:()=>input};
    const rootEl={querySelectorAll:()=>[],ownerDocument:{createElement:()=>({getContext:()=>({})}),defaultView:{ResizeObserver:class {observe(){observed++;}disconnect(){disconnected++;}}}}};
    const ui={mzPanel:{el:rootEl},mzEstimatorChecks:{el:group},mzRoadmapChecks:{el:{}},vifTableShow:{el:{querySelector:()=>input,parentElement:cell}}};
    size(ui);size(ui);assert.equal(observed,1);ui.mzPanel.onDisposed();assert.equal(disconnected,1);
});

test('Shared SVG renderers are standalone JavaScript assets with callable entry points',()=>{
    for(const [file,name] of [['mz-sunset.js','mzSynthesisRenderSunset'],['mz-static.js','mzSynthesisRenderStatic'],['mz-estimators.js','mzSynthesisRenderEstimators']]) {
        const context={};vm.runInNewContext(fs.readFileSync(path.join(root,'inst/extdata',file),'utf8'),context);
        assert.equal(typeof context[name],'function');
    }
});

test('Authored production comments follow the Italian project convention',()=>{
    const files=[...fs.readdirSync(path.join(root,'R')).filter(n=>n.endsWith('.R')&&!n.endsWith('.h.R')&&n!=='00jmv.R').map(n=>path.join(root,'R',n)),
        ...fs.readdirSync(path.join(root,'jamovi/js')).filter(n=>n.endsWith('.js')).map(n=>path.join(root,'jamovi/js',n)),
        ...fs.readdirSync(path.join(root,'tests/testthat')).filter(n=>n.endsWith('.R')).map(n=>path.join(root,'tests/testthat',n)),
        ...fs.readdirSync(path.join(root,'tests/client')).filter(n=>/\.(?:js|cjs)$/.test(n)).map(n=>path.join(root,'tests/client',n)),
        ...['mz-svg.js','mz-sunset.js','mz-static.js','mz-estimators.js'].map(n=>path.join(root,'inst/extdata',n))];
    const english=new Set('the is are this that with for and of to when not it be by from used which will should must only native'.split(' '));
    const italian=new Set('il la le lo gli che per con non una del della dei delle è sono come se quando viene vengono ma anche solo nel nella'.split(' '));
    for(const file of files)for(const [i,line] of fs.readFileSync(file,'utf8').split(/\r?\n/).entries()) {
        if(!/^\s*(#|\/\/|\/\*)/.test(line))continue;
        const words=line.toLowerCase().match(/[a-zÀ-ÿ]+/g)||[];
        const en=words.filter(w=>english.has(w)).length,it=words.filter(w=>italian.has(w)).length;
        assert.ok(en<2||en<=it,path.relative(root,file)+':'+(i+1)+' '+line);
    }
});

// La lista estesa segue l’ultimo ricevitore e rilascia il proprio osservatore.
test('Extended optional supplier follows the final receiver and releases its observer',()=>{
    const size=require(path.join(root,'jamovi/js/sizing'));const values=new Map();
    let bottom=400,width=200,observed=0,disconnected=0,notify;
    const source={getBoundingClientRect:()=>({top:10}),style:{getPropertyValue:n=>values.get(n)||'',setProperty:(n,v)=>values.set(n,v)}};
    const group={querySelector:()=>source},last={getBoundingClientRect:()=>({bottom,width})};
    const panel={el:{querySelectorAll:()=>[],ownerDocument:{createElement:()=>({getContext:()=>({})}),defaultView:{ResizeObserver:class {
        constructor(fn){notify=fn;}observe(){observed++;}disconnect(){disconnected++;}
    }}}}};
    const ui={mzPanel:panel,supplier_common:{el:group},maiveN:{el:{}},biasStudyId:{el:last}};
    size(ui);size(ui);assert.equal(observed,2);assert.equal(values.get('--mz-ms-optional-source-height'),'390px');
    bottom=500;notify();assert.equal(values.get('--mz-ms-optional-source-height'),'490px');
    width=0;bottom=0;notify();assert.equal(values.get('--mz-ms-optional-source-height'),'490px');
    panel.onDisposed();panel.onDisposed();assert.equal(disconnected,1);
});
