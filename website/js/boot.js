/* ==========================================================================
   boot.js — loaded blocking in <head> on every page (tiny, no modules).
   1. Applies the saved / preferred colour theme before first paint.
   2. Gives cross-document view transitions a vertical direction: moving to a
      page lower in the site's page list slides content up; moving back
      slides it down.
   ========================================================================== */
(function () {
  var root = document.documentElement;

  /* ---------------------------------------------------------- theme */
  var stored = null;
  try { stored = localStorage.getItem('nerlnet-theme'); } catch (e) { /* storage disabled */ }
  var prefersLight = window.matchMedia && window.matchMedia('(prefers-color-scheme: light)').matches;
  root.dataset.theme = stored === 'light' || stored === 'dark' ? stored : (prefersLight ? 'light' : 'dark');
  root.classList.add('js');

  /* ---------------------------------------------------------- vertical page transitions */
  var ORDER = ['index', 'get-started', 'examples', 'nerldesigner', 'nerlworld', 'state-machines'];
  function pageIndex(url) {
    try {
      var path = new URL(url, location.href).pathname;
      var file = path.split('/').pop().replace(/\.html?$/, '') || 'index';
      var i = ORDER.indexOf(file);
      return i < 0 ? 0 : i;
    } catch (e) { return 0; }
  }
  function direction(fromUrl, toUrl) {
    return pageIndex(toUrl) >= pageIndex(fromUrl) ? 'forward' : 'back';
  }

  if ('onpagereveal' in window) {
    root.classList.add('vt');
    window.addEventListener('pageswap', function (e) {
      if (!e.viewTransition || !e.activation || !e.activation.entry) return;
      e.viewTransition.types.add(direction(location.href, e.activation.entry.url));
    });
    window.addEventListener('pagereveal', function (e) {
      if (!e.viewTransition || !window.navigation || !navigation.activation || !navigation.activation.from) return;
      e.viewTransition.types.add(direction(navigation.activation.from.url, location.href));
    });
  }
})();
