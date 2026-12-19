'use strict';
// L’applicabilità segue il motore scelto; i valori restano opzioni native.
const busy=new WeakSet(), forestChoices=new WeakMap();
function enable(ui,names,value){
    for(const name of names){const c=ui[name];if(c&&c.el&&typeof c.setPropertyValue==='function'&&c.getPropertyValue('enable')!==value)c.setPropertyValue('enable',value);}
}
function choices(c,values){
    if(!c)return;
    if(JSON.stringify(c.getPropertyValue('options'))!==JSON.stringify(values))c.setPropertyValue('options',values);
    if(!values.some(v=>v.name===c.value()))c.setValue(values[0].name);
}
module.exports=function mzExtendedOptions(ui){
    if(!ui.modelType||busy.has(ui))return;
    busy.add(ui);
    queueMicrotask(()=>{
        try{
            const family=ui.modelType.value(),pool=ui.pooling?.value()||'inverse',inverse=pool==='inverse';
            const mods=(ui.moderator?.value()||[]).length;
            if(family==='dichotomous'&&ui.measureDich){
                const c=ui.measureDich;
                const all=[{name:'RR',title:c.translate('Log Risk Ratio')},{name:'OR',title:c.translate('Log Odds Ratio')},
                    {name:'PETO',title:c.translate('Peto Log Odds Ratio')},{name:'RD',title:c.translate('Risk Difference')},
                    {name:'AS',title:c.translate('Arcsine Difference')}];
                choices(c,pool==='peto'?all.filter(v=>v.name==='PETO'):pool==='mh'?all.filter(v=>['RR','OR','RD'].includes(v.name)):pool==='glmm'?all.filter(v=>v.name==='OR'):all);
            }
            if(family==='proportions'&&ui.measureProp){
                const c=ui.measureProp;
                const all=[{name:'PR',title:c.translate('Raw proportion')},{name:'PLN',title:c.translate('Log transformed')},
                    {name:'PLO',title:c.translate('Logit transformed')},{name:'PAS',title:c.translate('Arcsine transformed')},
                    {name:'PFT',title:c.translate('Freeman–Tukey transformed')},{name:'PRZ',title:c.translate('Probit transformed')}];
                choices(c,pool==='glmm'?all.filter(v=>v.name==='PLO'):all);
            }
            if(!inverse){
                const method=pool==='glmm'?'ML':'FE';
                if(ui.method.value()!==method)ui.method.setValue(method);
                if(ui.test.value()!=='z')ui.test.setValue('z');
            }
            enable(ui,['method','test'],inverse);
            enable(ui,['moderatorInteractions','quadraticModerators','moderatorTestsShow','contrastTableShow','contrastModerator','contrastAdjust'],inverse&&mods>0);
            enable(ui,['hcTableShow'],inverse&&!mods);
            enable(ui,['glmmModel'],pool==='glmm');
            enable(ui,['glmmPoints'],pool==='glmm'&&ui.glmmModel?.value()!=='UM.RS');
            if(pool==='glmm'&&ui.glmmModel?.value()==='UM.RS'&&ui.glmmPoints.value()!==1)ui.glmmPoints.setValue(1);
            if(ui.mzGlmmOptions?.el)ui.mzGlmmOptions.el.parentElement.style.display=pool==='glmm'?'':'none';
            if(ui.forestOrder){
                const c=ui.forestOrder;
                if(!forestChoices.has(c))forestChoices.set(c,c.getPropertyValue('options'));
                choices(c,inverse?forestChoices.get(c):forestChoices.get(c).filter(v=>!['rstandard','abs.rstandard'].includes(v.name)));
            }
            const measure=({dichotomous:ui.measureDich,means:ui.measureMeans,singleMean:ui.measureSingleMean,correlations:ui.measureCor,
                reliability:ui.measureAlpha,proportions:ui.measureProp,generic:ui.genericMeasure}[family])?.value()||'GEN';
            enable(ui,['backTransform_generic'],['OR','RR','ZCOR','PLO'].includes(measure));
            enable(ui,['continuityAdd','continuityTo'],pool!=='glmm'&&measure!=='PETO');
            enable(ui,['dropDoubleZero'],family==='dichotomous'&&['OR','RR'].includes(measure));
            enable(ui,['mhCorrection'],pool==='mh');
            enable(ui,['showweights'],pool!=='glmm');
            enable(ui,['funnel','yaxis','yaxisInv','enhanceFunnel'],pool!=='glmm'||!mods);
            enable(ui,['addpred'],inverse&&ui.method.value()!=='FE'&&!mods);
            enable(ui,['vifTableShow'],mods>0&&(inverse||pool==='glmm'));
            enable(ui,['permutationPlotShow','permutationTableShow','permutationIterations','permutationSeed'],inverse&&ui.method.value()!=='SJ2');
            enable(ui,['residualPlotShow'],inverse);
            enable(ui,['blupPlotShow'],inverse&&ui.method.value()!=='FE');
            enable(ui,['predictionPlotShow','predictionTableShow','predictionPoints','predictionModerator','predictionBy'],inverse&&mods>0);
            enable(ui,['infDiagPlotShow','infQQPlotShow','lhPlotShow','baujatPlotShow','labbePlotShow','showHEC','estimatorPlotShow'],inverse);
            enable(ui,['radialPlotShow','goshPlotShow','leave1outPlotShow','leave1outTableShow',
                'cumulativePlotShow','cumulativeTableShow','pcurvePlotShow','showPuniform'],inverse&&!mods);
            enable(ui,['scatterPlotShow'],inverse&&mods>0&&!(ui.moderatorInteractions?.value()||[]).length&&!(ui.quadraticModerators?.value()||[]).length);
            enable(ui,['tostPlotShow','showTost','trimfillPlotShow'],inverse&&!mods);
            enable(ui,['heterogeneityCiShow'],inverse&&ui.method.value()!=='FE');
            enable(ui,['profilePlotShow'],inverse&&['ML','REML'].includes(ui.method.value()));
            enable(ui,['showTes','distabPBA','showSelmodel','selectionPlotShow','selectionProfileShow',
                'selModelType','selectionAlternative','selectionProfileParameter','selectionProfileSteps'],inverse);
            enable(ui,['trimfillMethod','trimfillSide'],inverse&&!mods);
            enable(ui,['radialPlotCenter','radialPlotTransf','radialPlotSteps'],inverse&&!mods);
            enable(ui,['profileSteps'],inverse&&['ML','REML'].includes(ui.method.value()));
            enable(ui,['showTextRepo'],inverse&&!mods&&['z','knha'].includes(ui.test.value()));
            enable(ui,['asymmetryTableShow','asymmetryMethod'],inverse);
            enable(ui,['asymmetryPlotShow'],inverse&&!mods);
            enable(ui,['robSummaryShow','robTrafficShow'],['dichotomous','means','singleMean','generic'].includes(family)&&(ui.robDomains?.value()||[]).length>0);
            for(const i of [1,2]){
                if(!ui['meanSource'+i])continue;
                const mode=ui['meanSource'+i].value(), reported=mode==='reported';
                const names=family==='singleMean'?['mean','sd']:['m'+i+'i','sd'+i+'i'];
                enable(ui,names,reported);
                for(const field of ['Median','Q1','Q3','Min','Max']){
                    const active=!reported&&(field==='Median'||((mode==='five'||mode==='quartiles')&&['Q1','Q3'].includes(field))||((mode==='five'||mode==='range')&&['Min','Max'].includes(field)));
                    enable(ui,['summary'+field+i],active);
                }
                const source=ui['supplier_summary'+i];
                if(source?.el)source.el.classList.add('mz-ms-summary-supplier');
            }
            if(family==='generic'){
                const base=inverse&&!mods, hasN=!!ui.maiveN?.value();
                const ready=base&&hasN&&(ui.biasDependence?.value()!=='cluster'||!!ui.biasStudyId?.value());
                enable(ui,['precisionTableShow','precisionPlotShow','biasSE','biasDependence'],base);
                enable(ui,['maiveTableShow','maivePlotShow','maiveStudyDetailsShow'],ready);
                enable(ui,['maiveMethod','maiveWeight','maiveFirstStage'],base);
                const ar=base&&hasN&&ui.maiveWeight?.value()!=='variance';
                enable(ui,['maiveAR'],ar);
                if(ui.maiveWeight?.value()==='variance'&&ui.maiveAR?.value())ui.maiveAR.setValue(false);
            }
            if(ui.asymmetryMethod){
                const c=ui.asymmetryMethod;
                const values=[{name:'egger',title:c.translate('Egger (SE)')},{name:'variance',title:c.translate('Sampling variance')}];
                const hasN=family!=='generic'||!!ui.genericN?.value();
                if(hasN&&measure==='OR')values.push({name:'ninv',title:c.translate('Inverse N (LM)')});
                if(hasN&&['SMD','SMDH','SMD1','SMD1H'].includes(measure))values.push({name:'sampleSE',title:c.translate('1/sqrt N (LM)')});
                choices(c,values);
            }
            if(ui.selectionProfileParameter){
                const c=ui.selectionProfileParameter;
                choices(c,ui.selModelType.value()==='stepfun'?[{name:'2',title:'δ2'},{name:'3',title:'δ3'},{name:'4',title:'δ4'}]:
                    ui.selModelType.value()==='beta'?[{name:'1',title:'δ1'},{name:'2',title:'δ2'}]:[{name:'1',title:'δ1'}]);
            }
        }finally{busy.delete(ui);}
    });
};
