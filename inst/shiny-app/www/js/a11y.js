// Accessibility helpers (app-wide, no module changes needed):
//  1. <html lang> follows the interface language (screen readers pick the right voice/pronunciation).
//  2. Icon-only buttons and links get an accessible name (aria-label) from their tooltip/title, so screen
//     readers do not announce them as just "button".
//  3. Shiny notifications are announced (role="status"/"alert"), and a "Skip to content" link is added.
(function () {
  function setLang(code) {
    if (!code) return;
    document.documentElement.setAttribute('lang', String(code).slice(0, 2));
  }

  function nameFor(el) {
    var t = el.getAttribute('aria-label') || el.getAttribute('title') || el.getAttribute('data-original-title') ||
            el.getAttribute('data-title-key');
    if (!t && el.parentElement) {                     // with_tooltip() puts the title on a wrapper div
      var p = el.parentElement;
      t = p.getAttribute('title') || p.getAttribute('data-title-key');
    }
    return t ? String(t).trim() : '';
  }

  function labelIconOnly(root) {
    var nodes = (root.querySelectorAll ? root : document).querySelectorAll('button, a.btn, a.action-button, .input-help-icon');
    for (var i = 0; i < nodes.length; i++) {
      var el = nodes[i];
      if (el.hasAttribute('aria-label')) continue;
      var txt = (el.textContent || '').replace(/\s+/g, '');
      if (txt.length > 0 && !el.classList.contains('input-help-icon')) continue;   // has visible text
      var nm = nameFor(el);
      if (!nm && el.classList.contains('input-help-icon')) nm = 'Help';
      if (nm) el.setAttribute('aria-label', nm);
    }
  }

  function markNotification(n) {
    if (!n || n.getAttribute('role')) return;
    n.setAttribute('role', /error|warning/.test(n.className) ? 'alert' : 'status');
    n.setAttribute('aria-live', /error|warning/.test(n.className) ? 'assertive' : 'polite');
  }

  function addSkipLink() {
    if (document.getElementById('sc-skip-link')) return;
    var target = document.querySelector('.content-wrapper, .content');
    if (!target) return;
    if (!target.id) target.id = 'sc-main-content';
    target.setAttribute('tabindex', '-1');
    var a = document.createElement('a');
    a.id = 'sc-skip-link'; a.className = 'sc-skip-link'; a.href = '#' + target.id;
    a.textContent = 'Skip to content';
    a.addEventListener('click', function (e) { e.preventDefault(); target.focus(); });
    document.body.insertBefore(a, document.body.firstChild);
  }

  document.addEventListener('DOMContentLoaded', function () {
    addSkipLink();
    labelIconOnly(document);
    var mo = new MutationObserver(function (muts) {
      muts.forEach(function (m) {
        m.addedNodes.forEach(function (n) {
          if (n.nodeType !== 1) return;
          if (n.classList && n.classList.contains('shiny-notification')) markNotification(n);
          labelIconOnly(n);
        });
      });
    });
    mo.observe(document.body, { childList: true, subtree: true });
  });

  // Interface language: the picker's value, and shiny.i18n's change event
  $(document).on('change', '#selected_language', function () { setLang($(this).val()); });
  $(document).on('shiny:inputchanged', function (e) { if (e.name === 'selected_language') setLang(e.value); });
})();
