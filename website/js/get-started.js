/* ==========================================================================
   get-started.js — Get started page only.
   Pre-selects the operating-system panel (macOS / Ubuntu / Debian) of the
   vertical switcher from what the browser reports, and says so in a short
   note. Loaded before site.js (module scripts run in document order), so the
   switcher initialises with the right panel and nothing animates on load.
   Browsers cannot tell Debian from Ubuntu: Linux defaults to Ubuntu.
   ========================================================================== */

function detectOS() {
  // The user-agent string keeps its OS token even in reduced form ("Macintosh; Intel Mac OS X",
  // "X11; Linux x86_64", "Windows NT 10.0"); the platform hints are the fallback.
  const ua = navigator.userAgent || '';
  const platform = (navigator.userAgentData && navigator.userAgentData.platform) || navigator.platform || '';
  if (/iPhone|iPad|iPod|Android/i.test(ua)) return 'mobile';
  if (/CrOS/.test(ua)) return 'other';
  if (/Windows/.test(ua)) return 'windows';
  if (/Macintosh|Mac OS X/.test(ua)) return 'macos';
  if (/Ubuntu/i.test(ua)) return 'ubuntu-ua';
  if (/Debian/i.test(ua)) return 'debian';
  if (/Linux|X11/.test(ua)) return 'linux';
  if (/android/i.test(platform)) return 'mobile';
  if (/mac/i.test(platform)) return 'macos';
  if (/linux/i.test(platform)) return 'linux';
  if (/win/i.test(platform)) return 'windows';
  return 'other';
}

const NOTES = {
  macos: ['macos', 'Your browser reports <b>macOS</b> — its notes are selected below.'],
  'ubuntu-ua': ['ubuntu', 'Your browser reports <b>Ubuntu</b> — its notes are selected below.'],
  debian: ['debian', 'Your browser reports <b>Debian</b> — its notes are selected below.'],
  linux: ['ubuntu', 'Your browser reports <b>Linux</b>. It cannot tell Ubuntu from Debian, so Ubuntu is selected below — pick Debian if that is your system.'],
  windows: [null, 'Your browser reports <b>Windows</b>. The one-line installer supports macOS, Ubuntu and Debian: run it on one of those machines. For other systems see the <a href="https://github.com/leondavi/NErlNet/blob/master/docs/Install.md" rel="noopener">Install guide</a>.'],
  mobile: [null, 'Run the installer in a terminal on the macOS, Ubuntu or Debian computer where Nerlnet should run.'],
};

function preselect() {
  const root = document.querySelector('[data-os-switch]');
  if (!root) return;
  const found = NOTES[detectOS()];
  if (!found) return;
  const [os, note] = found;
  if (os) {
    const tabs = [...root.querySelectorAll('[role="tab"][data-os]')];
    const target = tabs.find((t) => t.dataset.os === os);
    if (target) {
      tabs.forEach((t) => {
        const on = t === target;
        t.setAttribute('aria-selected', String(on));
        t.tabIndex = on ? 0 : -1;
        const panel = document.getElementById(t.getAttribute('aria-controls'));
        if (panel) panel.hidden = !on;
      });
    }
  }
  const el = document.querySelector('[data-os-note]');
  if (el) {
    el.innerHTML = `<span>${note}</span>`;
    el.hidden = false;
  }
}

if (document.readyState === 'loading') document.addEventListener('DOMContentLoaded', preselect);
else preselect();
