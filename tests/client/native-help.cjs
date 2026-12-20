'use strict';
const test=require('node:test'),assert=require('node:assert/strict');
const fs=require('node:fs'),path=require('node:path');
const root=path.resolve(__dirname,'../..'),docs=path.join(root,'jamovi/docs');

test('Native Help resolves all seven analysis names and every relative documentation link',()=>{
    const analyses=fs.readdirSync(path.join(root,'jamovi')).filter(n=>/^mz.*\.a\.yaml$/.test(n));
    assert.equal(analyses.length,7);
    for(const file of analyses){
        const yaml=fs.readFileSync(path.join(root,'jamovi',file),'utf8');
        const name=yaml.match(/^name: (.+)$/m)[1],title=yaml.match(/^title: (.+)$/m)[1];
        const page=fs.readFileSync(path.join(docs,name.toLowerCase()+'.md'),'utf8');
        assert.equal(page.split(/\r?\n/)[0],'# '+title,name);
    }
    const walk=dir=>fs.readdirSync(dir,{withFileTypes:true}).flatMap(e=>e.isDirectory()?walk(path.join(dir,e.name)):[path.join(dir,e.name)]);
    const pages=walk(docs).filter(f=>f.endsWith('.md'));
    assert.ok(pages.length>8);
    assert.ok(fs.existsSync(path.join(docs,'index.md')));
    for(const file of pages){
        const text=fs.readFileSync(file,'utf8');
        assert.equal((text.match(/^# /gm)||[]).length,1,file);
        assert.doesNotMatch(text,/<script\b|<iframe\b|javascript:|!\[/i,file);
        assert.doesNotMatch(text,/Info\s*&\s*Notes|Help\s*\(\?\)|style\s*=/i,file);
        for(const m of text.matchAll(/\[[^\]]+\]\(([^)]+)\)/g)){
            const href=m[1];
            if(/^https:\/\//.test(href))continue;
            assert.ok(href.endsWith('.md')&&!href.includes('#'),file+': '+href);
            const target=path.resolve(path.dirname(file),href);
            assert.ok(target.startsWith(docs+path.sep),target);
            assert.ok(fs.existsSync(target),file+': '+href);
        }
    }
});

test('Comparative Help keeps effect direction, input conventions and model-specific applicability explicit',()=>{
    const dich=fs.readFileSync(path.join(docs,'mzdichotomous.md'),'utf8');
    const means=fs.readFileSync(path.join(docs,'mzmeandifferences.md'),'utf8');
    assert.match(dich,/Non-events are not the total group size/);
    for(const name of ['Exp_events','Exp_nonevents','Ctrl_events','Ctrl_nonevents'])assert.ok(dich.includes('`'+name+'`'));
    assert.match(means,/SD, not SE/);
    assert.match(means,/SMD \(Group 2 SD\)/);
    for(const name of ['N_1','Mean_1','SD_1','N_2','Mean_2','SD_2'])assert.ok(means.includes('`'+name+'`'));
    const bias=fs.readFileSync(path.join(docs,'topics/bias.md'),'utf8');
    assert.match(bias,/available only in Summary \(Effect sizes\)/);
});
