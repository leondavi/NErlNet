/* ==========================================================================
   site.js — shared behaviour of every page:
   vertical rail navigation (current page, generated table of contents with a
   moving thumb, section stepper), mobile drawer, theme toggle, version
   labels, vertical switchers, copy buttons, screenshot lightbox,
   reveal-on-scroll and syntax highlighting.
   ========================================================================== */

import { NERLNET_VERSION, NERLNET_RELEASED, NERLNET_LATEST, NERLNET_CODENAME } from './version.js';
import { highlightAll } from './highlight.js';

const $ = (sel, root = document) => root.querySelector(sel);
const $$ = (sel, root = document) => [...root.querySelectorAll(sel)];
export const reduceMotion = window.matchMedia('(prefers-reduced-motion: reduce)');

/* ------------------------------------------------------------ toast */
let toastTimer = 0;
export function toast(msg) {
  let el = $('#toast');
  if (!el) {
    el = document.createElement('div');
    el.id = 'toast'; el.className = 'toast'; el.setAttribute('role', 'status'); el.setAttribute('aria-live', 'polite');
    document.body.appendChild(el);
  }
  el.textContent = msg;
  el.classList.add('is-on');
  clearTimeout(toastTimer);
  toastTimer = setTimeout(() => el.classList.remove('is-on'), 1800);
}

/* ------------------------------------------------------------ version labels */
function initVersion() {
  const dev = NERLNET_VERSION !== NERLNET_LATEST;
  $$('[data-version]').forEach((el) => { el.textContent = NERLNET_VERSION; });
  $$('[data-latest]').forEach((el) => { el.textContent = NERLNET_LATEST; });
  $$('[data-codename]').forEach((el) => { el.textContent = NERLNET_CODENAME; });
  $$('[data-released]').forEach((el) => { el.textContent = NERLNET_RELEASED; });
  $$('[data-version-status]').forEach((el) => { el.textContent = dev ? 'in development' : 'latest release'; });
  $$('[data-if-dev]').forEach((el) => { el.hidden = !dev; });
}

/* ------------------------------------------------------------ theme */
function initTheme() {
  const root = document.documentElement;
  const meta = $('meta[name="theme-color"]');
  const sync = () => {
    const light = root.dataset.theme === 'light';
    $$('.theme-btn').forEach((b) => {
      b.setAttribute('aria-pressed', String(light));
      b.setAttribute('aria-label', light ? 'Switch to dark theme' : 'Switch to light theme');
      b.title = light ? 'Dark theme' : 'Light theme';
    });
    if (meta) meta.content = light ? '#f5f5f8' : '#07070a';
  };
  $$('.theme-btn').forEach((b) => b.addEventListener('click', () => {
    root.dataset.theme = root.dataset.theme === 'light' ? 'dark' : 'light';
    try { localStorage.setItem('nerlnet-theme', root.dataset.theme); } catch { /* storage disabled */ }
    sync();
  }));
  sync();
}

/* ------------------------------------------------------------ rail: pages, table of contents, stepper */
function initRail() {
  const shell = $('.shell');
  const rail = $('#rail');
  if (!rail) return;
  const page = document.body.dataset.page || 'index';
  const current = $(`.page[data-page="${page}"]`, rail);
  if (current) {
    current.classList.add('is-current');
    $('.page__link', current)?.setAttribute('aria-current', 'page');
  }

  // Table of contents from the sections of this page
  const sections = $$('main [data-toc]').filter((s) => s.id);
  let links = [];
  let toc = null;
  let thumb = null;
  if (current && sections.length) {
    toc = document.createElement('ol');
    toc.className = 'toc';
    toc.setAttribute('aria-label', 'On this page');
    thumb = document.createElement('span');
    thumb.className = 'toc__thumb';
    thumb.setAttribute('aria-hidden', 'true');
    toc.appendChild(thumb);
    sections.forEach((s, i) => {
      const li = document.createElement('li');
      const a = document.createElement('a');
      a.href = `#${s.id}`;
      const n = document.createElement('span');
      n.className = 'n';
      n.textContent = s.dataset.tocN || String(i + 1).padStart(2, '0');
      const t = document.createElement('span');
      t.textContent = s.dataset.toc;
      a.append(n, t);
      li.appendChild(a);
      toc.appendChild(li);
      links.push(a);
    });
    current.appendChild(toc);
  }

  // Mobile drawer (drops down vertically)
  const menuBtn = $('.menu-btn');
  const setOpen = (open) => {
    shell.classList.toggle('menu-open', open);
    menuBtn?.setAttribute('aria-expanded', String(open));
    menuBtn?.setAttribute('aria-label', open ? 'Close navigation' : 'Open navigation');
    if (open) $('a, button', rail)?.focus({ preventScroll: true });
  };
  menuBtn?.addEventListener('click', () => setOpen(!shell.classList.contains('menu-open')));
  rail.addEventListener('click', (e) => { if (e.target.closest('a')) setOpen(false); });
  document.addEventListener('keydown', (e) => {
    if (e.key === 'Escape' && shell.classList.contains('menu-open')) { setOpen(false); menuBtn?.focus(); }
  });
  document.addEventListener('click', (e) => {
    if (shell.classList.contains('menu-open') && !rail.contains(e.target) && !menuBtn.contains(e.target)) setOpen(false);
  });

  // Scroll-spy + moving thumb + stepper
  const prevBtn = $('[data-step="prev"]', rail);
  const nextBtn = $('[data-step="next"]', rail);
  const stepLabel = $('[data-step-label]', rail);
  let active = -1;
  const setActive = (i) => {
    if (i === active) return;
    active = i;
    links.forEach((a, j) => (j === i ? a.setAttribute('aria-current', 'true') : a.removeAttribute('aria-current')));
    if (toc && thumb && links[i]) {
      toc.classList.add('has-active');
      const a = links[i];
      toc.style.setProperty('--thumb-y', `${a.offsetTop}px`);
      toc.style.setProperty('--thumb-h', `${a.offsetHeight}px`);
    } else if (toc) toc.classList.remove('has-active');
    if (stepLabel) stepLabel.textContent = sections[i]?.dataset.toc || (sections.length ? 'Top of page' : '—');
    if (prevBtn) prevBtn.disabled = i <= 0 && window.scrollY < 40;
    if (nextBtn) nextBtn.disabled = i >= sections.length - 1;
  };
  const spy = () => {
    const line = window.innerHeight * 0.32;
    let idx = -1;
    sections.forEach((s, i) => { if (s.getBoundingClientRect().top - line <= 0) idx = i; });
    setActive(idx);
  };
  let ticking = false;
  window.addEventListener('scroll', () => {
    if (ticking) return;
    ticking = true;
    requestAnimationFrame(() => { spy(); ticking = false; });
  }, { passive: true });
  window.addEventListener('resize', () => { active = -2; spy(); });
  spy();

  const go = (i) => {
    if (i < 0) { window.scrollTo({ top: 0, behavior: reduceMotion.matches ? 'auto' : 'smooth' }); return; }
    const s = sections[Math.min(i, sections.length - 1)];
    s?.scrollIntoView({ behavior: reduceMotion.matches ? 'auto' : 'smooth', block: 'start' });
  };
  prevBtn?.addEventListener('click', () => go(active - 1));
  nextBtn?.addEventListener('click', () => go(active + 1));
  if (!sections.length) { if (prevBtn) prevBtn.disabled = true; if (nextBtn) nextBtn.disabled = true; }
}

/* ------------------------------------------------------------ vertical switchers (ARIA tabs, vertical) */
export function initVSwitch(root) {
  const tabs = $$('[role="tab"]', root).filter((t) => t.closest('[data-vswitch]') === root);
  const label = $('[data-vswitch-label]', root);
  let current = Math.max(0, tabs.findIndex((t) => t.getAttribute('aria-selected') === 'true'));
  const activate = (i, focus = false) => {
    if (i === current && !focus) return;
    const from = current;
    current = i;
    tabs.forEach((t, j) => {
      const on = j === i;
      t.setAttribute('aria-selected', String(on));
      t.tabIndex = on ? 0 : -1;
      const panel = document.getElementById(t.getAttribute('aria-controls'));
      if (!panel) return;
      panel.hidden = !on;
      if (on) {
        panel.classList.remove('is-entering', 'from-above');
        void panel.offsetWidth; // restart the animation
        panel.classList.add('is-entering');
        if (i < from) panel.classList.add('from-above');
        if (label && panel.dataset.label) label.textContent = panel.dataset.label;
      }
    });
    if (focus) tabs[i].focus();
  };
  tabs.forEach((tab, i) => {
    tab.addEventListener('click', () => activate(i));
    tab.addEventListener('keydown', (e) => {
      let j = null;
      if (e.key === 'ArrowDown' || e.key === 'ArrowRight') j = (i + 1) % tabs.length;
      else if (e.key === 'ArrowUp' || e.key === 'ArrowLeft') j = (i - 1 + tabs.length) % tabs.length;
      else if (e.key === 'Home') j = 0;
      else if (e.key === 'End') j = tabs.length - 1;
      if (j !== null) { e.preventDefault(); activate(j, true); }
    });
  });
}

/* ------------------------------------------------------------ copy buttons */
async function copyText(text) {
  try {
    await navigator.clipboard.writeText(text);
    return true;
  } catch {
    const ta = document.createElement('textarea');
    ta.value = text;
    ta.setAttribute('readonly', '');
    ta.style.position = 'fixed';
    ta.style.opacity = '0';
    document.body.appendChild(ta);
    ta.select();
    let ok = false;
    try { ok = document.execCommand('copy'); } catch { ok = false; }
    ta.remove();
    return ok;
  }
}
function initCopy() {
  $$('.copy-btn').forEach((btn) => {
    btn.addEventListener('click', async () => {
      let text = btn.dataset.copy;
      if (text == null) {
        const box = btn.closest('.code, [data-copy-root]');
        let pre;
        if (btn.dataset.copyTarget === 'active') pre = $$('[role="tabpanel"]', box).find((p) => !p.hidden)?.querySelector('pre');
        else pre = box?.querySelector('pre');
        if (!pre) return;
        text = pre.dataset.raw ?? pre.textContent;
      }
      const ok = await copyText(text);
      const label = btn.querySelector('span');
      const original = label ? label.textContent : '';
      btn.classList.toggle('is-done', ok);
      if (label) label.textContent = ok ? 'Copied' : 'Press ⌘/Ctrl+C';
      toast(ok ? 'Copied to clipboard' : 'Copy failed — select the text manually');
      setTimeout(() => { if (label) label.textContent = original; btn.classList.remove('is-done'); }, 1600);
    });
  });
}

/* ------------------------------------------------------------ screenshot lightbox */
function initLightbox() {
  const frames = $$('.shot__frame');
  if (!frames.length || typeof HTMLDialogElement === 'undefined') return;
  const dlg = document.createElement('dialog');
  dlg.className = 'lightbox';
  dlg.innerHTML = '<button class="lightbox__close" type="button" aria-label="Close">×</button><img alt=""><p></p>';
  document.body.appendChild(dlg);
  const img = $('img', dlg);
  const cap = $('p', dlg);
  $('.lightbox__close', dlg).addEventListener('click', () => dlg.close());
  dlg.addEventListener('click', (e) => { if (e.target === dlg) dlg.close(); });
  frames.forEach((f) => {
    f.addEventListener('click', () => {
      const src = [...f.querySelectorAll('img')].find((i) => i.getClientRects().length) || f.querySelector('img');
      img.src = src.currentSrc || src.src;
      img.alt = src.alt;
      cap.textContent = f.closest('figure')?.querySelector('figcaption')?.textContent || '';
      dlg.showModal();
    });
  });
}

/* ------------------------------------------------------------ reveal on scroll */
function initReveal() {
  if (reduceMotion.matches || !('IntersectionObserver' in window)) return;
  document.documentElement.classList.add('js-reveal');
  const io = new IntersectionObserver((entries) => {
    entries.forEach((en) => {
      if (en.isIntersecting) { en.target.classList.add('is-in'); io.unobserve(en.target); }
    });
  }, { rootMargin: '0px 0px -6% 0px', threshold: 0.04 });
  $$('[data-reveal]').forEach((el) => io.observe(el));
}

/* ------------------------------------------------------------ boot (once) */
function boot() {
  if (window.__nerlSite) return;
  window.__nerlSite = true;
  initVersion();
  initTheme();
  initRail();
  highlightAll();
  $$('[data-vswitch]').forEach(initVSwitch);
  initCopy();
  initLightbox();
  initReveal();
}
if (document.readyState === 'loading') document.addEventListener('DOMContentLoaded', boot);
else boot();
