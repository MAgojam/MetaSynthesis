'use strict';
// Estrazione aggiuntiva delle chiamate native control.translate(); il compilatore
// ufficiale continua a estrarre R/YAML, senza un secondo meccanismo di traduzione.
const fs=require('node:fs'),path=require('node:path'),vm=require('node:vm');
const root=path.resolve(__dirname,'../..');
function nativeMessages() {
    const messages=new Map();
    for(const file of fs.readdirSync(path.join(root,'jamovi/js')).filter(f=>f.endsWith('.js'))) {
        const source=fs.readFileSync(path.join(root,'jamovi/js',file),'utf8');
        const calls=/\.translate\(\s*((?:'(?:[^'\\]|\\.)*')|(?:"(?:[^"\\]|\\.)*"))\s*\)/g;
        for(const m of source.matchAll(calls)) {
            const value=vm.runInNewContext(m[1],Object.create(null),{timeout:100});
            const references=messages.get(value)||[];
            references.push('jamovi/js/'+file+':'+(1+(source.slice(0,m.index).match(/\n/g)||[]).length));
            messages.set(value,references);
        }
    }
    return messages;
}
function catalogMessages(text) {
    const messages=new Set();
    for(const m of text.matchAll(/^msgid ("[^\n]*")\r?\n((?:"[^\n]*"\r?\n)*)/gm))
        messages.add([m[1],...m[2].split(/\r?\n/).filter(Boolean)].map(s=>JSON.parse(s)).join(''));
    return messages;
}
if(require.main===module) {
    const file=path.join(root,'jamovi/i18n/catalog.pot');
    const source=fs.readFileSync(file,'utf8'),known=catalogMessages(source);
    const missing=[...nativeMessages()].filter(([msg])=>!known.has(msg));
    if(process.argv.includes('--update')) {
        fs.appendFileSync(file,missing.map(([msg,refs])=>'\n'+refs.map(r=>'#: '+r).join('\n')+'\nmsgid '+JSON.stringify(msg)+'\nmsgstr ""\n').join(''));
        console.log('Added '+missing.length+' native JavaScript messages to the catalog.');
    } else if(missing.length)throw Error('Missing native JavaScript messages: '+missing.map(([s])=>s).join('; '));
}
module.exports={nativeMessages,catalogMessages};
