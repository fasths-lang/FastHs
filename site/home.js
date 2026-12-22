'use strict';

(() => {
  const controls = all('[data-motion]');
  const preference = matchMedia('(prefers-reduced-motion: reduce)');
  let enabled = true;
  try { enabled = localStorage.getItem('fasths-motion') !== 'off'; } catch {}

  function syncMotion() {
    const on = enabled && !preference.matches;
    document.body.classList.toggle('moving', on);
    for (const control of controls) {
      control.setAttribute('aria-pressed', String(on));
      control.disabled = preference.matches;
      control.title = preference.matches ? 'Your system has reduced motion enabled'
        : (on ? 'Pause logo animation' : 'Resume logo animation');
    }
  }

  function toggleMotion() {
    enabled = !enabled;
    syncMotion();
    try { localStorage.setItem('fasths-motion', enabled ? 'on' : 'off'); } catch {}
  }
  for (const control of controls) control.addEventListener('click', toggleMotion);
  preference.addEventListener('change', syncMotion);
  syncMotion();

  function select(group, id) {
    for (const button of all('button', group)) {
      const panel = document.getElementById(button.getAttribute('aria-controls'));
      const selected = panel.id === id;
      button.setAttribute('aria-pressed', String(selected));
      panel.hidden = !selected;
    }
  }

  function showExample(id) {
    select($('.examples'), id);
    for (const el of all('[data-about]')) el.hidden = el.dataset.about !== id;
    for (const el of all('[data-shell]')) el.hidden = el.dataset.shell !== id;
    const data = document.getElementById(id).dataset;
    $('#file span').textContent = data.file;
    $('#result').textContent = data.result;
    $('#label').textContent = data.label;
  }

  for (const btn of all('.examples button')) {
    btn.addEventListener('click', () => showExample(btn.getAttribute('aria-controls')));
  }
  for (const link of all('[data-show]')) {
    link.addEventListener('click', () => showExample(link.dataset.show));
  }
  for (const btn of all('.platforms button')) {
    btn.addEventListener('click', () => {
      const id = btn.getAttribute('aria-controls');
      select($('.platforms'), id);
      $('#windows-note').hidden = id !== 'win';
      $('#unix-note').hidden = id !== 'unix';
    });
  }

  // Whole-process medians from race-a, then paired resident / transfer KUDA times.
  // See the immutable CSV linked under both charts. All values in milliseconds.
  const cpu = {
    collatz: [36.33551,43.025326,36.720802],
    gcd: [27.390152,27.579204,27.88995],
    sieve: [12.372153,11.972728,11.986076],
    dot: [2.497103,11.640001,10.564866],
    histogram: [8.270085,8.831132,7.842669],
    levenshtein: [18.438582,22.357302,13.422738],
    matrix: [4.431458,5.926359,8.036774],
    sort: [5.441537,8.70467,8.816292],
    integral: [6.218284,6.87345,11.131388],
    pipeline: [0.346702,2.167493,2.360814],
    lower_bound: [39.419069,40.484199,40.584002]
  };
  const gpu = {
    32: [[0.00175,0.018887],[0.001803,0.08391]],
    128: [[0.06548,0.020299],[0.076033,0.086258]],
    512: [[0.586449,0.040629],[0.948116,0.308764]],
    1024: [[4.000094,0.09431],[4.800608,0.843085]]
  };

  function chart(element, labels, times, decimals) {
    const largest = Math.max(...times);
    element.replaceChildren(...labels.map((label, i) => {
      const bar = document.createElement('div');
      bar.className = 'bar';
      const name = document.createElement('span');
      name.textContent = label;
      const track = document.createElement('div');
      const fill = document.createElement('i');
      fill.style.width = 100 * times[i] / largest + '%';
      track.append(fill);
      const value = document.createElement('span');
      value.textContent = times[i].toFixed(decimals) + ' ms';
      bar.append(name, track, value);
      return bar;
    }));
  }
  function program() {
    chart($('#cpu-chart'), ['FastHs', 'Rattle', 'Rust'], cpu[$('#workload').value], 3);
  }
  function matrix() {
    const copies = $('#copies').checked;
    const times = gpu[$('#size').value][Number(copies)];
    chart($('#gpu-chart'), ['CPU', 'GPU'], times, 5);
    const ratio = times[0] / times[1];
    const faster = ratio > 1 ? 'GPU' : 'CPU';
    $('#verdict').textContent = faster + ' was ' + Math.max(ratio, 1 / ratio).toFixed(2)
      + '× faster ' + (copies ? 'including transfers.' : 'with resident data.');
  }
  $('#workload').addEventListener('change', program);
  $('#size').addEventListener('change', matrix);
  $('#copies').addEventListener('change', matrix);
  program();
  matrix();
})();
