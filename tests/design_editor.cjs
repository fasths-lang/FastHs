// Exercise the registered command against a real fhs, stubbing only the VS Code API.
const fs = require('node:fs');
const path = require('node:path');
const Module = require('node:module');
const assert = require('node:assert/strict');
const root = path.resolve(__dirname, '..');
const pkg = require('../editors/vscode/package.json');
const pages = [], commands = new Map();
const doc = {uri:{scheme:'file'}, fileName:path.join(root,'examples/design/Render.fhi'),
  getText:()=> 'toneMap', isDirty:false};
const editor = {document:doc,selection:{isEmpty:false}};
const stub = {
  workspace:{getConfiguration:()=>({get:k=>k==='fastHsDir'?root:''}),createFileSystemWatcher:()=>{}},
  commands:{registerCommand:(name,fn)=>commands.set(name,fn)},
  debug:{registerDebugAdapterDescriptorFactory:()=>{}},
  window:{activeTextEditor:editor},
  env:{openExternal:uri=>pages.push(uri)},
  Uri:{file:s=>s}
};
const original = Module._load;
Module._load = function (name,...rest) {
  if (name==='vscode') return stub;
  if (name==='vscode-languageclient/node') return {LanguageClient:class {start(){}},TransportKind:{stdio:0}};
  return original.call(this,name,...rest);
};
const extension = require('../editors/vscode/extension.js');
Module._load=original;
(async()=>{
  assert(pkg.contributes.languages.find(l=>l.id==='fasths').extensions.includes('.fhi'));
  assert(pkg.contributes.commands.some(c=>c.command==='fasths.showDesign'));
  await extension.activate({subscriptions:[]});
  const run = commands.get('fasths.showDesign');
  await run();
  assert.equal(pages.length,1);
  const dir = path.dirname(pages[0]);
  assert.equal(JSON.parse(fs.readFileSync(path.join(dir,'design.json'))).entry,'Render.toneMap');
  assert(fs.readFileSync(pages[0],'utf8').includes('fasths.design/1'));
  fs.unlinkSync(path.join(dir,'design.json'));
  fs.unlinkSync(pages[0]);
  fs.rmdirSync(dir);
  doc.isDirty=true;
  await assert.rejects(run,/saved/);
  assert.equal(pages.length,1);
  console.log('VS Code design command + native compiler passed');
})().catch(e=>{console.error(e);process.exitCode=1});
