const fs = require('fs');
const path = require('path');
const { promisify } = require('util');
const execFile = promisify(require('child_process').execFile);
const vscode = require('vscode');
const { LanguageClient, TransportKind } = require('vscode-languageclient/node');

let client;

function resolveServerPath(config) {
  const configured = (config.get('serverPath') || '').trim();
  if (configured) return configured;

  const exeName = process.platform === 'win32' ? 'fhsls.exe' : 'fhsls';
  const folders = vscode.workspace.workspaceFolders || [];
  for (const folder of folders) {
    const candidate = path.join(folder.uri.fsPath, 'bin', exeName);
    if (fs.existsSync(candidate)) return candidate;
  }
  return exeName;
}

function registerTools(context, config, fastHsDir, command) {
  const root = fastHsDir || (path.isAbsolute(command) && path.dirname(path.dirname(command)));
  const python = config.get('python') || (process.platform === 'win32' ? 'python' : 'python3');
  function tool(file) {
    if (!root || !path.isAbsolute(root) || !fs.existsSync(path.join(root, file))) {
      throw new Error('Set fasths.fastHsDir to a built FastHs checkout.');
    }
    return path.join(root, file);
  }
  const adapter = () => ['-B', tool('tools/fhs_debug.py')];
  const options = { timeout: 120000, maxBuffer: 32 * 1024 * 1024, windowsHide: true };
  function saved(suffix) {
    const doc = vscode.window.activeTextEditor?.document;
    if (!doc || doc.isDirty || doc.uri.scheme !== 'file' || !doc.fileName.endsWith(suffix)) {
      throw new Error('Open a saved ' + suffix + ' file first.');
    }
    return doc.fileName;
  }
  context.subscriptions.push(
    vscode.commands.registerCommand('fasths.showDesign', async () => {
      const doc = vscode.window.activeTextEditor?.document;
      const file = saved(doc?.fileName.endsWith('.fhi') ? '.fhi' : '.hs');
      const compiler = tool(process.platform === 'win32' ? 'bin/fhs.exe' : 'bin/fhs');
      const dir = await fs.promises.mkdtemp(path.join(require('os').tmpdir(), 'fasths-design-'));
      const page = path.join(dir, 'review.html');
      const args = ['design', 'graph', file, '--html', page, '--out', path.join(dir, 'design.json')];
      const selection = vscode.window.activeTextEditor.selection;
      if (!selection.isEmpty) args.push('--entry', doc.getText(selection).trim());
      await execFile(compiler, args, { ...options, cwd: path.dirname(file),
        env: { ...process.env, FASTHS_DIR: root } });
      await vscode.env.openExternal(vscode.Uri.file(page));
    }),
    vscode.debug.registerDebugAdapterDescriptorFactory('fasths-mir', {
      createDebugAdapterDescriptor: () => new vscode.DebugAdapterExecutable(python, adapter())
    }),
    vscode.commands.registerCommand('fasths.showMir', async () => {
      const file = saved('.hs');
      const compiler = tool(process.platform === 'win32' ? 'bin/fhs.exe' : 'bin/fhs');
      const dir = await fs.promises.mkdtemp(path.join(require('os').tmpdir(), 'fasths-mir-'));
      const dump = path.join(dir, path.basename(file, '.hs') + '.mir');
      const { stdout } = await execFile(compiler, ['-O0', '-S', '--dump-mir', file, '-o',
        path.join(dir, 'program.ll')], { ...options, cwd: path.dirname(file),
        env: { ...process.env, FASTHS_DIR: root } });
      await fs.promises.writeFile(dump, stdout, {flag: 'wx'});
      await vscode.window.showTextDocument(vscode.Uri.file(dump));
      return dump;
    }),
    vscode.commands.registerCommand('fasths.profileMir', async (inputs) => {
      const file = saved('.mir');
      if (!Array.isArray(inputs)) {
        const text = await vscode.window.showInputBox({prompt: 'Integer inputs separated by spaces'});
        if (text === undefined) return;
        inputs = text.trim() ? text.trim().split(/\s+/) : [];
      }
      if (inputs.some(x => !/^-?\d+$/.test(String(x)))) throw new Error('Expected integer inputs.');
      let output;
      try {
        output = await execFile(python, [...adapter(), '--profile', file, ...inputs.map(String)], options);
      } catch (err) {
        if (err.code !== 2 || !err.stdout) throw err;
        output = err;
      }
      const profile = JSON.parse(output.stdout);
      const content = ['FastHs MIR wall-clock samples  ' + profile.samples.length,
        ...profile.functions.map(([name, n]) => n + '  ' + name),
        ...(profile.samples.length ? [] : ['No samples. Use a longer workload.']),
        '', 'Raw measurements', JSON.stringify(profile)].join('\n');
      await vscode.window.showTextDocument(await vscode.workspace.openTextDocument({content}));
      return profile;
    })
  );
}

async function activate(context) {
  const config = vscode.workspace.getConfiguration('fasths');
  const command = resolveServerPath(config);
  const env = Object.assign({}, process.env);
  const fastHsDir = (config.get('fastHsDir') || '').trim();
  if (fastHsDir) env.FASTHS_DIR = fastHsDir;

  const serverOptions = {
    command,
    args: ['--stdio'],
    options: { env },
    transport: TransportKind.stdio,
  };

  const clientOptions = {
    documentSelector: [
      { scheme: 'file', language: 'fasths' },
      { scheme: 'file', language: 'haskell' },
    ],
    synchronize: {
      fileEvents: vscode.workspace.createFileSystemWatcher('**/*.hs'),
    },
    outputChannelName: 'FastHs Language Server (fhsls)',
  };

  client = new LanguageClient(
    'fasths',
    'FastHs Language Server',
    serverOptions,
    clientOptions
  );

  registerTools(context, config, fastHsDir, command);
  await client.start();
}

function deactivate() {
  if (!client) return undefined;
  return client.stop();
}

module.exports = { activate, deactivate };
