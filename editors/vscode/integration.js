// VS Code Extension Development Host test. Run only in a fresh, empty workspace.
const assert = require('assert/strict');
const fs = require('fs');
const path = require('path');
const vscode = require('vscode');

exports.run = async () => {
  const workspace = vscode.workspace.workspaceFolders[0].uri.fsPath;
  const log = text => fs.appendFileSync(path.join(workspace, 'integration.log'), text + '\n');
  const write = (file, text) => {
    const p = path.join(workspace, file);
    fs.writeFileSync(p, text, {flag: 'wx'});
    return vscode.Uri.file(p);
  };
  const math = write('MathUtil.hs', 'module MathUtil where\ncompute :: Int -> Int\ncompute x = x + 2\n');
  const app = write('App.hs', 'module App where\nimport qualified MathUtil as M\nrun x = M.compute x\n');
  const hot = write('Main.hs', [
    'module Main where', 'spin :: Int -> Int -> Int',
    'spin n acc = if n <= 0 then acc else spin (n - 1) (acc + n)',
    'main :: IO ()', 'main = do', '  n <- readInt', '  printInt (spin n 0)', ''
  ].join('\n'));
  const execute = vscode.commands.executeCommand;
  log('VS Code '+vscode.version);
  try {
    const extension = vscode.extensions.getExtension('fasths.fasths-vscode');
    await extension.activate();
    await vscode.window.showTextDocument(math);
    await vscode.window.showTextDocument(app);
    const position = new vscode.Position(2, 12);
    const defs = await execute('vscode.executeDefinitionProvider', app, position);
    assert(defs.some(d => (d.uri || d.targetUri).fsPath === math.fsPath), 'missing definition');
    const edits = await execute('vscode.executeDocumentRenameProvider', app, position, 'plusTwo');
    assert(edits.get(math).length >= 2 && edits.get(app).length === 1);
    assert(await vscode.workspace.applyEdit(edits));
    for (const uri of [math, app]) {
      const doc = await vscode.workspace.openTextDocument(uri);
      assert(doc.getText().includes('plusTwo') && !doc.getText().includes('compute'));
      await doc.save();
    }
    log('Cross-file definition and applied rename passed');
    await vscode.window.showTextDocument(hot);
    const dump = await execute('fasths.showMir');
    const uri = vscode.Uri.file(dump);
    const line = fs.readFileSync(dump, 'utf8').split(/\r?\n/).findIndex(s => s.includes('prim[+]'));
    assert(line > 0);
    const bp = new vscode.SourceBreakpoint(new vscode.Location(uri, new vscode.Position(line, 0)));
    vscode.debug.addBreakpoints([bp]);
    let stopped = false, output = '', timer;
    const done = new Promise((resolve, reject) => {
      timer = setTimeout(() => reject(new Error('debug session timed out')), 30000);
      vscode.debug.registerDebugAdapterTrackerFactory('fasths-mir', {
        createDebugAdapterTracker: session => ({
          async onDidSendMessage(msg) {
            try {
              if (msg.event === 'stopped' && !stopped) {
                assert.equal(msg.body.reason, 'breakpoint');
                const frames = await session.customRequest('stackTrace', {threadId: 1});
                assert.equal(frames.stackFrames[0].line, line+1);
                stopped = true;
                log('Breakpoint stopped at '+frames.stackFrames[0].name+' line '+(line+1));
                vscode.debug.removeBreakpoints([bp]);
                await session.customRequest('setBreakpoints', {source: {path:dump}, breakpoints: []});
                await session.customRequest('continue', {threadId:1});
              }
              if (msg.event === 'output' && msg.body.category === 'stdout') output += msg.body.output;
              if (msg.event === 'terminated') resolve();
            } catch (e) { reject(e); }
          }
        })
      });
    });
    const launch = vscode.debug.startDebugging(vscode.workspace.workspaceFolders[0], {
      name:'FastHs live test', type:'fasths-mir', request:'launch', program:dump, inputs:[3]
    }).then(started => assert(started, 'debug launch failed'));
    await Promise.all([launch, done]).finally(() => clearTimeout(timer));
    assert(stopped && output.trim() === '6');
    await vscode.window.showTextDocument(uri);
    const report = await execute('fasths.profileMir', [40000]);
    assert(report.functions[0][0].endsWith('Main_spin'));
    assert(report.functions[0][1] > report.samples.length*.8);
    write('hot.json', JSON.stringify(report));
    write('hot.mir', fs.readFileSync(dump));
    log('PASS '+JSON.stringify(report.functions));
  } catch (e) {
    log(e.stack || String(e));
    throw e;
  }
};
