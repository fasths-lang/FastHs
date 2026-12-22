'use strict';

(() => {
  const byId = id => document.getElementById(id);
  const example = byId('example');
  const profile = byId('profile');
  const input = byId('input');
  const tabs = [...document.querySelectorAll('#tabs button')];
  const fmt = n => n.toLocaleString('en-US');
  const current = () => PLAYGROUND.cases[example.value];
  const artifact = () => current().builds[profile.value];
  const names = {
    optimized: ['-O2', '-O2 · Optimized'],
    plain: ['-O0', '-O0 · Default'],
    bounded: ['-O0 · 64', '-O0 · Limit 64'],
    guard: ['-O0 · 4', '-O0 · Limit 4']
  };
  const local = () => example.value === 'local';
  const lessons = {
    fib: {
      optimized: ['Where did the recursion go?',
        'FastHs recognizes this recurrence. At -O2 it computes the result by scanning the bits of n. Look for loop_head in the IR, then switch to -O0.',
        'plain', 'Try the unbounded version'],
      plain: ['Why did the compiler stop?',
        'The linked code still calls fib recursively. A small input in this page does not establish a bound for every possible caller.',
        'bounded', 'Add a limit of 64 calls'],
      bounded: ['A checked recursion budget',
        'Each recursive path has a budget of 64 calls. The native checker includes this budget in its stack bound. Try a smaller limit with the same input.',
        'guard', 'Reduce the limit to 4'],
      guard: ['A safe stop can still be a failed run',
        'The stack check passed. With a limit of four calls, input 4 completes and input 5 trips the guard. The program stops before making the next call.',
        'optimized', 'Return to the optimized build']
    },
    effects: ['How does a function add an effect?',
      'square has an empty effect row. report accepts any row e and adds Console to print the result. The compiler checks the combined row before it generates code.'],
    loop: ['Tail calls and arithmetic',
      'Each step adds i × (i rem 7) to the accumulator. Compare the two builds to see how FastHs treats a loop whose weights repeat every seven steps.'],
    adt: ['A state machine with two fields',
      'Step carries a value and a counter. The higher-order loop stops when the value reaches one. Inspect the LLVM IR to see how the compiler represents this pair.']
  };

  let view = 'source';
  let activeText = '';
  let noticeTimer;
  function notify(message) {
    byId('notice').textContent = message;
    clearTimeout(noticeTimer);
    noticeTimer = setTimeout(() => { byId('notice').textContent = ''; }, 2400);
  }
  async function copy(text, message) {
    try {
      await navigator.clipboard.writeText(text);
      notify(message);
    } catch {
      window.prompt('Copy this text', text);
    }
  }

  // Only compiler-generated examples are bundled. Treat all program text as data.
  const syntax = /--.*|[A-Za-z_]\w*|[0-9]+|::|->|<-|[=+*<>$%\-]/g;
  function paint(line, text) {
    let pos = 0;
    for (const match of text.matchAll(syntax)) {
      const token = match[0];
      const kind = token.startsWith('--') ? 'comment'
        : /^(module|where|data|case|of|if|then|else|let|in|do)$/.test(token) ? 'keyword'
        : /^[A-Z]/.test(token) ? 'type'
        : /^[0-9]/.test(token) ? 'number'
        : /^[^a-z_]/.test(token) ? 'operator'
        : match.index === 0 || /^(readInt|printInt)$/.test(token) ? 'name' : '';
      if (!kind) continue;
      const span = document.createElement('span');
      span.className = kind;
      span.textContent = token;
      line.append(text.slice(pos, match.index), span);
      pos = match.index + token.length;
    }
    line.append(text.slice(pos));
  }

  function showView(next) {
    const data = artifact();
    view = next === 'assembly' && !data.assembly ? 'report' : next;
    for (const tab of tabs) {
      tab.disabled = tab.dataset.view === 'assembly' && !data.assembly;
      tab.setAttribute('aria-pressed', tab.dataset.view === view);
    }
    const file = data.report.source;
    const base = file.replace(/\.hs$/, '');
    const entries = {
      source: [file, current().source],
      ir: [base + '.ll', data.ir],
      assembly: [base + '.asm', data.assembly],
      report: [base + '.json', JSON.stringify(data.report, null, 2)]
    };
    const [filename, text] = entries[view];
    byId('filename').textContent = filename;
    activeText = text;
    const code = byId('code');
    code.replaceChildren();
    for (const textLine of text.trimEnd().split('\n')) {
      const line = document.createElement('span');
      line.className = 'line';
      if (view === 'source') paint(line, textLine);
      else line.textContent = textLine;
      code.append(line);
    }
    const listing = byId('listing');
    // Hide nothing. Start below the shared runtime declarations when exploring IR.
    const offset = view === 'ir' ? text.split('\n').findIndex(l => l.startsWith('define internal fastcc')) : 0;
    listing.scrollTop = offset > 0 ? code.children[offset].offsetTop - code.children[0].offsetTop : 0;
    listing.scrollLeft = 0;
  }

  function lesson() {
    if (local()) {
      byId('topic').textContent = 'Built on this computer';
      byId('lesson').textContent = 'Save Example.hs in the repository root to reproduce this build. Changing the input reuses the WebAssembly module.';
      byId('suggest').textContent = 'Edit again →';
      byId('suggest').onclick = openEditor;
      return;
    }
    const key = profile.value;
    const text = lessons[example.value];
    const [title, body, next, hint] = example.value === 'fib' ? text[key] : text;
    const target = next || (key === 'optimized' ? 'plain' : 'optimized');
    byId('topic').textContent = title;
    byId('lesson').textContent = body;
    const suggest = byId('suggest');
    suggest.textContent = (hint || 'Compare with ' + names[target][0]) + ' →';
    suggest.onclick = () => selectBuild(target);
  }

  function proof() {
    const report = artifact().report;
    const stack = report.native_stack;
    const main = stack.entries.fast_main;
    const decision = byId('decision');
    decision.textContent = main ? 'Proven' : 'Refused';
    decision.classList.toggle('warn', !main);
    byId('z3').textContent = 'Z3 ' + report.z3;
    byId('reason').textContent = main
      ? fmt(main.required_stack_bytes) + ' bytes required at entry · up to ' + main.call_depth + ' live frames'
      : report.reason;
    const builds = Object.entries(current().builds);
    const size = build => build.report.native_stack.entries.fast_main?.bytes;
    const largest = Math.max(...builds.map(([, build]) => size(build) ?? 0));
    const bounds = byId('bounds');
    bounds.replaceChildren();
    for (const [key, build] of builds) {
      const bytes = size(build);
      const row = document.createElement('button');
      row.className = 'bound';
      row.setAttribute('aria-pressed', profile.value === key);
      row.setAttribute('aria-label', names[key][1] + (bytes == null ? ', refused' : ', ' + bytes + ' bytes'));
      const title = document.createElement('span');
      title.textContent = names[key][0];
      const track = document.createElement('span');
      track.className = 'track';
      const bar = document.createElement('span');
      bar.className = 'bar';
      bar.style.width = (largest ? (bytes ?? 0) / largest * 100 : 0) + '%';
      track.append(bar);
      const value = document.createElement('span');
      value.textContent = bytes == null ? 'Refused' : fmt(bytes) + ' B';
      if (bytes == null) value.className = 'warn';
      row.append(title, track, value);
      row.onclick = () => {
        selectBuild(key);
        bounds.querySelector('[aria-pressed=true]').focus({preventScroll: true});
      };
      bounds.append(row);
    }
    byId('reserve').textContent = 'Bars show the recorded native stack bound. Entry requirements include another '
      + fmt(stack.host_reserve_bytes) + ' bytes for the host. These bounds do not apply to WebAssembly.';
  }

  function display(status, answer, meaning, warning) {
    byId('runtime').textContent = status;
    byId('answer').textContent = answer;
    byId('meaning').textContent = meaning;
    for (const id of ['runtime', 'answer']) byId(id).classList.toggle('warn', warning);
  }

  function run() {
    stopWorker();
    const build = artifact();
    const n = input.valueAsNumber;
    if (!input.validity.valid || !Number.isSafeInteger(n)) return;
    byId('command').textContent = 'bin/fhs --json ' + build.flags.join(' ') + ' ' + current().path
      + ' -o build/playground-' + example.value
      + (build.wasm && !local() ? ' && echo ' + n + ' | build/playground-' + example.value : '');
    byId('copy-command').disabled = false;
    if (!build.wasm) {
      display('No executable', 'Build refused', 'The native stack check stopped publication. Try a recursion limit.', true);
      return;
    }
    try {
      if (local()) return runEdited(build.wasm, n);
      const value = runModule(build.wasm, n);
      const descriptions = {
        fib: 'Fibonacci number at index ' + n,
        effects: fmt(n) + ' × ' + fmt(n) + ' printed by report',
        loop: 'Weighted sum from 1 to ' + fmt(n),
        adt: 'Most Collatz steps for any starting value up to ' + fmt(n)
      };
      display('WebAssembly', value.toString(), descriptions[example.value], false);
    } catch (error) {
      display('Stopped', error.message, 'Input ' + n + ' · no result returned', true);
    }
  }

  // The only permitted imports correspond to a single readInt / printInt,
  // startup, shutdown and the runtime's recursion-limit panic.
  function runModule(encoded, n) {
    const bytes = Uint8Array.from(atob(encoded), ch => ch.charCodeAt(0));
    let instance, answer, read = false;
    const env = {
      fast_rt_init() {},
      fast_rt_flush() {},
      fast_rt_read_int() {
        if (read) throw new Error('Only one readInt is supported');
        read = true;
        return BigInt(n);
      },
      fast_rt_print_int(value) {
        if (answer !== undefined) throw new Error('Only one printInt is supported');
        answer = value;
      },
      fast_rt_panic(ptr) {
        const mem = new Uint8Array(instance.exports.memory.buffer, ptr, 128);
        const end = mem.indexOf(0);
        throw new Error(new TextDecoder().decode(end < 0 ? mem : mem.subarray(0, end)));
      }
    };
    instance = new WebAssembly.Instance(new WebAssembly.Module(bytes), {env});
    if (instance.exports.fast_main(0, 0) !== 0 || answer === undefined) throw new Error('No output');
    return answer;
  }

  // Locally edited loops can diverge even after stack verification. Give
  // each invocation a disposable worker and cancel it on every input change.
  let worker, deadline;
  function stopWorker() {
    clearTimeout(deadline);
    worker?.terminate();
    worker = null;
  }
  function runEdited(wasm, n) {
    const workerCode = runModule.toString() + '\nonmessage = ({data}) => {' +
      'try { postMessage({answer: runModule(data.wasm, data.n).toString()}); }' +
      'catch (error) { postMessage({error: error.message}); }}';
    const url = URL.createObjectURL(new Blob([workerCode], {type: 'text/javascript'}));
    try {
      worker = new Worker(url);
    } finally {
      URL.revokeObjectURL(url);
    }
    const active = worker;
    function done({answer, error}) {
      if (worker !== active) return;
      stopWorker();
      display(error ? 'Stopped' : 'WebAssembly', error || answer, 'Local edit · input ' + n, !!error);
    }
    display('WebAssembly', 'Running…', 'Local edit · input ' + n, false);
    active.onmessage = event => done(event.data);
    active.onerror = () => done({error: 'Worker failed'});
    deadline = setTimeout(() => done({error: 'Run exceeded 2 seconds'}), 2000);
    active.postMessage({wasm, n});
  }

  function openEditor() {
    byId('draft').value = current().source;
    byId('options').value = profile.value;
    byId('problem').textContent = '';
    byId('studio').showModal();
    byId('draft').focus();
  }

  if (typeof window.compileLocalExample === 'function') {
    byId('edit').hidden = false;
    byId('edit').onclick = openEditor;
    byId('discard').onclick = () => byId('studio').close();
    for (const [key, labels] of Object.entries(names)) byId('options').add(new Option(labels[1], key));
    byId('compile').onsubmit = async event => {
      event.preventDefault();
      const source = byId('draft').value;
      const key = byId('options').value;
      const dialog = byId('studio');
      const button = byId('build');
      button.disabled = true;
      button.textContent = 'Compiling…';
      byId('problem').textContent = '';
      try {
        const result = await window.compileLocalExample(source, key);
        if (!dialog.open || source !== byId('draft').value || key !== byId('options').value) return;
        if (result.error) throw new Error(result.error);
        if (!PLAYGROUND.cases.local) example.add(new Option('Local edit', 'local'));
        PLAYGROUND.cases.local = {source, path: 'Example.hs', initial: 20, maximum: 100000,
                                  builds: {[key]: result.build}};
        dialog.close();
        selectExample('local', key, input.valueAsNumber);
      } catch (error) {
        byId('problem').textContent = error.message;
      } finally {
        button.disabled = false;
        button.textContent = 'Compile and run';
      }
    };
  }

  function selectBuild(key) {
    profile.value = key;
    byId('run').disabled = !artifact().wasm;
    showView(view);
    lesson();
    proof();
    if (input.validity.valid) run();
    else pending();
  }

  function selectExample(key, build, n) {
    example.value = key;
    byId('share').disabled = local();
    const item = current();
    // A recorded diagnostic only applies to its bundled source, never to a local edit.
    byId('effect-check').hidden = !item.missingConsole;
    byId('effect-check').querySelector('details').open = false;
    byId('diagnostic').textContent = item.missingConsole || '';
    profile.replaceChildren();
    for (const name of Object.keys(item.builds)) profile.add(new Option(names[name][1], name));
    input.max = item.maximum;
    input.title = 'Whole number from 0 to ' + item.maximum;
    input.value = Number.isInteger(n) && n >= 0 && n <= item.maximum ? n : item.initial;
    view = 'source';
    selectBuild(Object.hasOwn(item.builds, build) ? build : 'optimized');
  }

  function pending() {
    stopWorker();
    byId('copy-command').disabled = true;
    byId('command').textContent = 'Run the example to update the command.';
    const valid = input.validity.valid;
    if (!artifact().wasm && valid) return run();
    display('Input', valid ? 'Ready to run' : 'Outside input range',
      valid ? 'Press Run or Ctrl + Enter.' : input.title, !valid);
  }

  function openLink() {
    const args = new URLSearchParams(location.hash.slice(1));
    const id = args.get('example');
    selectExample(Object.hasOwn(PLAYGROUND.cases, id) ? id : 'fib', args.get('build'),
                  args.has('n') ? Number(args.get('n')) : undefined);
  }

  for (const [id, item] of Object.entries(PLAYGROUND.cases)) example.add(new Option(item.title, id));
  for (const tab of tabs) tab.onclick = () => showView(tab.dataset.view);
  byId('view-report').onclick = () => {
    showView('report');
    byId('listing').focus();
  };
  byId('copy-code').onclick = () => copy(activeText, 'Copied ' + byId('filename').textContent);
  byId('copy-command').onclick = () => copy(byId('command').textContent, 'Command copied');
  byId('download-code').onclick = () => {
    const a = document.createElement('a');
    a.download = byId('filename').textContent;
    a.href = URL.createObjectURL(new Blob([activeText], {type: 'text/plain;charset=utf-8'}));
    a.click();
    setTimeout(() => URL.revokeObjectURL(a.href), 1000);
  };
  byId('share').onclick = () => {
    if (!input.reportValidity()) return;
    const hash = new URLSearchParams({example: example.value, build: profile.value, n: input.valueAsNumber});
    if (location.protocol === 'file:') {
      copy('#' + hash, 'Offline settings copied. Append to a playground URL.');
    } else {
      const url = new URL(location.pathname, location.origin);
      url.hash = hash;
      copy(url.href, 'Link copied');
    }
  };
  if (location.protocol === 'file:') {
    const share = byId('share');
    share.lastChild.textContent = share.title = 'Copy settings';
    share.setAttribute('aria-label', share.title);
  }
  example.onchange = () => selectExample(example.value);
  profile.onchange = () => selectBuild(profile.value);
  input.oninput = pending;
  byId('restore').onclick = () => selectExample(example.value);
  byId('controls').onsubmit = e => { e.preventDefault(); run(); };
  document.addEventListener('keydown', e => {
    if (!byId('studio').open && (e.ctrlKey || e.metaKey) && e.key === 'Enter') {
      e.preventDefault();
      byId('controls').requestSubmit();
    }
  });
  window.addEventListener('hashchange', openLink);
  openLink();
})();
