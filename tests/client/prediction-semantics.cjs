'use strict';
const test=require('node:test'),assert=require('node:assert/strict');
const fs=require('node:fs'),path=require('node:path');
const {catalogMessages}=require('./catalog-helper');
test('Prediction semantics use catalogued templates with stable placeholders',()=>{
    const root=path.resolve(__dirname,'../..');
    const messages=catalogMessages(fs.readFileSync(path.join(root,'jamovi/i18n/catalog.pot'),'utf8'));
    for(const text of ['Moderator\nvalue','Predicted\neffect','Predicted effect','Prediction moderator: {moderator}.','Grouping moderator: {moderator}.',
        'Effect scale: {scale}.','Predicted effect ({scale})',
        'Solid lines: predicted effects; dashed lines: {level}% confidence intervals. Prediction intervals are not shown in this plot.',
        'Points: predicted effects; vertical bars: {level}% confidence intervals. Prediction intervals are not shown in this plot.'])
        assert.ok(messages.has(text),'Missing template: '+text);
    const source=fs.readFileSync(path.join(root,'R/mzSynthesisRoadmap.R'),'utf8');
    assert.match(source,/mzSynthesisPredictionDescription/);
    assert.match(source,/if\(!length\(by\)\)rows <- lapply/);
});

test('Seven prediction panels give each receiver its own native transfer container',()=>{
    const root=path.resolve(__dirname,'../..');
    for(const name of ['mzAlphas','mzCorrelations','mzDichotomous','mzEffectSizes','mzMeanDifferences','mzProportions','mzSingleMean']) {
        const source=fs.readFileSync(path.join(root,'jamovi',name+'.u.yaml'),'utf8');
        const block=source.slice(source.indexOf('name: supplier_predictions'),source.indexOf('name: mzScatterAccordion'));
        assert.equal((block.match(/type: TargetLayoutBox/g)||[]).length,2,name);
        assert.match(block,/type: TargetLayoutBox\r?\n\s+name: mzPredictionTargetStack\r?\n\s+label: Grouping moderator\r?\n\s+children:\r?\n\s+- type: VariablesListBox\r?\n\s+name: predictionBy/);
        const results=fs.readFileSync(path.join(root,'jamovi',name+'.r.yaml'),'utf8');
        const table=results.slice(results.indexOf('- name: predictionTable'));
        assert.match(table,/columns:\r?\n\s+- name: group\r?\n\s+title: Combination\r?\n\s+type: text\r?\n\s+combineBelow: true/);
    }
});
