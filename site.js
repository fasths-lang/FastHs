'use strict';

const $ = (selector, root = document) => root.querySelector(selector);
const all = (selector, root = document) => [...root.querySelectorAll(selector)];
const sprite = $('.symbols') ? '#' : 'icons.svg#';
const theme = $('.theme');
function setTheme(light) {
  document.documentElement.classList.toggle('light', light);
  $('use', theme).setAttribute('href', sprite + (light ? 'moon' : 'sun'));
  theme.setAttribute('aria-label', light ? 'Use dark theme' : 'Use light theme');
}
try { setTheme(localStorage.getItem('fasths-theme') === 'light'); } catch { setTheme(false); }
theme.addEventListener('click', () => {
  const light = !document.documentElement.classList.contains('light');
  setTheme(light);
  try { localStorage.setItem('fasths-theme', light ? 'light' : 'dark'); } catch {}
});

const menu = $('.menu');
function showMenu(open) {
  $('.links').classList.toggle('open', open);
  menu.setAttribute('aria-expanded', open);
  $('use', menu).setAttribute('href', sprite + (open ? 'close' : 'menu'));
}
document.addEventListener('click', e => {
  showMenu(menu.contains(e.target) && menu.getAttribute('aria-expanded') !== 'true');
});
document.addEventListener('keydown', e => {
  if (e.key === 'Escape' && menu.getAttribute('aria-expanded') === 'true') {
    showMenu(false);
    menu.focus();
  }
});
const guide = document.body.classList.contains('guide');
const page = guide ? location.pathname.split('/').pop() : 'index.html';
const nav = all('.links a');
function highlightNav(href) {
  for (const link of nav) {
    if (link.getAttribute('href') === href) link.setAttribute('aria-current', href.includes('#') ? 'location' : 'page');
    else link.removeAttribute('aria-current');
  }
}
if (guide) highlightNav(page);

for (const btn of all('[data-copy]')) {
  btn.innerHTML = `<svg aria-hidden="true"><use href="${sprite}copy"/></svg><span aria-live="polite">Copy</span>`;
  let timeout;
  btn.addEventListener('click', async () => {
    const code = $('pre:not([hidden]) code', btn.closest('.code-block'));
    const label = $('span', btn);
    try {
      await navigator.clipboard.writeText(code.textContent);
      label.textContent = 'Copied';
    } catch {
      const range = new Range();
      range.selectNodeContents(code);
      const selection = window.getSelection();
      selection.removeAllRanges();
      selection.addRange(range);
      label.textContent = 'Select and copy';
    }
    clearTimeout(timeout);
    timeout = setTimeout(() => { label.textContent = 'Copy'; }, 1900);
  });
}

function watchGuide() {
  const toc = $('.contents details');
  const wide = matchMedia('(min-width:861px)');
  toc.open = wide.matches;
  wide.addEventListener('change', () => { toc.open = wide.matches; });
  const links = all('nav a', toc);
  const sections = links.map(link => $(link.hash));
  const progress = $('.progress');
  let active = -1;
  function track() {
    const end = document.documentElement.scrollHeight - innerHeight;
    progress.style.transform = 'scaleX(' + Math.min(1, scrollY / end) + ')';
    let current = -1;
    sections.forEach((section, i) => {
      if (section.getBoundingClientRect().top < 150 || scrollY >= end - 1) current = i;
    });
    if (current === active) return;
    if (active >= 0) links[active].removeAttribute('aria-current');
    if (current >= 0) {
      links[current].setAttribute('aria-current', 'location');
      const box = $('.contents');
      const pos = links[current].getBoundingClientRect();
      if (wide.matches && (pos.bottom > innerHeight - 15 || pos.top < box.getBoundingClientRect().top)) {
        box.scrollTop += pos.top - box.getBoundingClientRect().top - box.clientHeight / 2;
      }
    }
    active = current;
  }
  addEventListener('scroll', track, { passive: true });
  addEventListener('resize', track);
  track();
}

if (guide) watchGuide();
