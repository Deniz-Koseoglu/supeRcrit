/*
 * help_i18n.js — live translation for inline help-icon modals.
 *
 * shiny.i18n (JS mode) translates the page by swapping the TEXT of
 * <span class="i18n"> nodes when the language changes. The help text produced
 * by input_help() lives in data-modal-content / data-modal-title /
 * data-modal-label ATTRIBUTES of a `.input-help-icon` span, which the built-in
 * translator never touches — so those modals used to stay in English.
 *
 * input_help() now stores the English source string (the i18n data-key) in
 * those attributes. This script looks each one up in shiny.i18n's translation
 * table (the global `i18n_translations`, the same table shiny-i18n.js uses) and
 * rewrites the attributes to the active language, both when the language
 * changes and when help icons are inserted dynamically. The English source is
 * snapshotted once into data-i18n-* so repeated language switches keep working.
 *
 * It also carries the app-wide SAFETY NET for i18n spans leaked into attributes
 * (title, placeholder, aria-label, ...): see repairLeakedAttrs() below.
 */
(function () {
  var PARTS = ["content", "title", "label"];

  // Mirror of shiny-i18n.js translate(): look up an English key for `lang`.
  function translateKey(key, lang) {
    if (!key) return key;
    if (!lang || typeof i18n_translations === "undefined") return key;
    var hit = i18n_translations
      .filter(function (cell) { return cell._row === key; })
      .map(function (row) { return row[lang]; })[0];
    return (hit === undefined || hit === null || hit === "") ? key : hit;
  }

  function currentLang() {
    var st = document.getElementById("i18n-state");
    if (!st || typeof $ === "undefined") return null;
    return $(st).data("lang") || null;
  }

  function translateIcon(el, lang) {
    PARTS.forEach(function (part) {
      var liveAttr = "data-modal-" + part;
      if (!el.hasAttribute(liveAttr)) return;
      var srcAttr = "data-i18n-" + part;
      // Snapshot the original English source the first time we see this icon.
      if (!el.hasAttribute(srcAttr)) {
        el.setAttribute(srcAttr, el.getAttribute(liveAttr) || "");
      }
      var src = el.getAttribute(srcAttr);
      if (src === "") return;
      // Inline content may be several <br>-joined segments; translate each.
      var translated = src.split("<br>").map(function (seg) {
        return translateKey(seg, lang);
      }).join("<br>");
      el.setAttribute(liveAttr, translated);
    });
  }

  function translateAll(lang) {
    var icons = document.querySelectorAll(".input-help-icon");
    for (var i = 0; i < icons.length; i++) translateIcon(icons[i], lang);
  }

  // ---------------------------------------------------------------------------
  // SAFETY NET: shiny.i18n spans leaked into ATTRIBUTES.
  //
  // In JS mode i18n$t("X") returns the TAG <span class="i18n" data-key="X">X</span>, which is only valid as tag
  // content. Wherever a plain string is expected instead (title=, placeholder=, aria-label=, alt=, shinyFiles'
  // data-title, ...) htmltools serialises the whole span into the attribute and the user sees the raw markup as
  // a tooltip/placeholder. That leak has been fixed module-by-module many times and keeps coming back with new
  // code. The correct fix AT THE SOURCE is still with_tooltip(tag, "English key") for hover tooltips and
  // i18n_r()$t("X") for strings built in server code; this pass is only the app-wide backstop so the markup can
  // never reach the user. Each leaked span is replaced by its translation (surrounding text kept), the original
  // value is kept in data-i18n-attr-<name> as a template so it re-translates on every language switch, and the
  // pass runs on load, on language change, on DOM insertion and when a script sets one of these attributes later.
  // ---------------------------------------------------------------------------
  var LEAK_ATTRS = ["title", "placeholder", "aria-label", "alt", "data-title",
                    "data-original-title", "data-content"];
  // Every leaked span carries this exact substring (htmltools always double-quotes attribute values), so it is
  // both the cheap per-attribute check and the CSS attribute-substring selector.
  var LEAK_MARK = 'class="i18n"';
  var TPL_PREFIX = "data-i18n-attr-";
  var LEAK_SEL = LEAK_ATTRS.map(function (a) { return "[" + a + "*='" + LEAK_MARK + "']"; }).join(",");
  var TPL_SEL = LEAK_ATTRS.map(function (a) { return "[" + TPL_PREFIX + a + "]"; }).join(",");
  // A serialised span: its opening-tag attributes and its inner text. `>` inside data-key arrives as &gt;, and
  // the inner text is escaped too, so neither group can swallow a real tag boundary.
  var SPAN_RE = /<span\b([^>]*)>([\s\S]*?)<\/span>/g;
  var KEY_RE = /\bdata-key="([^"]*)"/;
  var NAMED_ENT = { quot: "\"", amp: "&", apos: "'", lt: "<", gt: ">", nbsp: String.fromCharCode(160) };

  // htmltools escapes the data-key value (&quot; &amp; &#39; &lt; &gt; &#10; ...); one decoding pass recovers
  // the real English key (a single pass is right: &amp;quot; must stay the literal text &quot;).
  function decodeEntities(s) {
    return s.replace(/&(#[xX][0-9a-fA-F]+|#[0-9]+|[a-zA-Z]+);/g, function (m, e) {
      if (e.charAt(0) !== "#") return NAMED_ENT.hasOwnProperty(e) ? NAMED_ENT[e] : m;
      var hex = e.charAt(1) === "x" || e.charAt(1) === "X";
      var code = hex ? parseInt(e.slice(2), 16) : parseInt(e.slice(1), 10);
      if (isNaN(code) || code > 0x10FFFF) return m;
      if (code <= 0xFFFF) return String.fromCharCode(code);
      code -= 0x10000; // astral plane: ES5 has no fromCodePoint, build the surrogate pair
      return String.fromCharCode(0xD800 + (code >> 10), 0xDC00 + (code & 0x3FF));
    });
  }

  // Replace every leaked span in `src` with its translation for `lang`, keeping any surrounding text.
  function renderLeaked(src, lang) {
    var out = src.replace(SPAN_RE, function (m, attrs, inner) {
      if (attrs.indexOf(LEAK_MARK) === -1) return m; // some other span: not ours to touch
      var km = KEY_RE.exec(attrs);
      return translateKey(decodeEntities(km ? km[1] : inner), lang);
    });
    // A truncated/unclosed span survives the pass above: drop its opening tag so no markup is ever shown.
    if (out.indexOf(LEAK_MARK) !== -1) out = out.replace(/<span\b[^>]*class="i18n"[^>]*>/g, "");
    return out;
  }

  // Write a repaired value and remember it, so later passes can tell our own write from the app's.
  function writeLeakedAttr(el, attr, text) {
    if (!el._i18nAttrLast) el._i18nAttrLast = {};
    el._i18nAttrLast[attr] = text;
    // Skipping identical writes also means the attribute observer gets no event to react to.
    if (el.getAttribute(attr) !== text) el.setAttribute(attr, text);
    // jQuery caches data-* values on the first .data() read (shinyFiles reads its modal title that way), so an
    // attribute rewrite after that would never reach it: keep an existing cache in step.
    if (attr.indexOf("data-") === 0 && typeof $ !== "undefined" && $.hasData && $.hasData(el)) {
      $(el).data(attr.slice(5), text);
    }
  }

  function repairLeakedAttr(el, attr, lang) {
    var val = el.getAttribute(attr);
    // Only act while the value still holds the span marker: after a repair it is plain text, which is what
    // keeps the attribute observer (fired by our own write) from looping.
    if (val === null || val.indexOf(LEAK_MARK) === -1) return;
    if (el._i18nAttrLast && el._i18nAttrLast[attr] === val) return; // our own output, already handled
    el.setAttribute(TPL_PREFIX + attr, val);
    writeLeakedAttr(el, attr, renderLeaked(val, lang));
  }

  function repairLeakedEl(el, lang) {
    for (var i = 0; i < LEAK_ATTRS.length; i++) repairLeakedAttr(el, LEAK_ATTRS[i], lang);
  }

  // Repair `root` itself (if an element) and every descendant whose listed attributes carry a leaked span.
  function repairLeakedAttrs(root, lang) {
    if (!root) return;
    if (root.nodeType === 1) repairLeakedEl(root, lang);
    if (!root.querySelectorAll) return;
    var els = root.querySelectorAll(LEAK_SEL);
    for (var i = 0; i < els.length; i++) repairLeakedEl(els[i], lang);
  }

  // Language switch: re-render every stored template in the new language.
  function retranslateLeaked(lang) {
    var els = document.querySelectorAll(TPL_SEL);
    for (var i = 0; i < els.length; i++) {
      var el = els[i];
      for (var j = 0; j < LEAK_ATTRS.length; j++) {
        var attr = LEAK_ATTRS[j];
        var src = el.getAttribute(TPL_PREFIX + attr);
        if (src === null) continue;
        var last = el._i18nAttrLast ? el._i18nAttrLast[attr] : undefined;
        if (el.getAttribute(attr) !== last) {
          // Something else rewrote (or removed) the attribute since our repair: it owns the value now, so
          // drop the template instead of clobbering the app's text with a stale one.
          el.removeAttribute(TPL_PREFIX + attr);
          continue;
        }
        writeLeakedAttr(el, attr, renderLeaked(src, lang));
      }
    }
  }

  // Native hover tooltips: an element with class "i18n-tooltip" carries its English source string in a
  // data-title-key attribute. The browser `title` attribute is never touched by shiny.i18n's text-node
  // translator, so we rewrite it here to the active language (same lookup table), both on language change and
  // when such elements are inserted — the browser tooltip then shows the translated text live.
  function translateTooltip(el, lang) {
    var key = el.getAttribute("data-title-key");
    if (!key) return;
    // with_tooltip(tag, i18n$t("X")) misuse puts the span markup in the key itself: reduce it to the English
    // key(s) once (lang = null renders the key language), then translate as normal.
    if (key.indexOf(LEAK_MARK) !== -1) {
      key = renderLeaked(key, null);
      el.setAttribute("data-title-key", key);
    }
    el.setAttribute("title", translateKey(key, lang));
  }
  function translateAllTooltips(lang) {
    var els = document.querySelectorAll(".i18n-tooltip");
    for (var i = 0; i < els.length; i++) translateTooltip(els[i], lang);
  }

  // The blue box-header help buttons (create_help_modal -> shinyhelper) load a
  // language-suffixed markdown file (e.g. com_analysis_help_en). The filename is
  // baked at render time and is NOT an .i18n text node, so swap its _en/_ru/_tr
  // suffix to the active language here, both on language change and on insertion.
  function translateHelpFiles(lang) {
    if (lang !== "en" && lang !== "ru" && lang !== "tr") return;
    var els = document.querySelectorAll('.shinyhelper-icon[data-modal-type="markdown"]');
    for (var i = 0; i < els.length; i++) {
      var c = els[i].getAttribute("data-modal-content");
      if (c) els[i].setAttribute("data-modal-content", c.replace(/_(en|ru|tr)$/, "_" + lang));
    }
  }

  function onLanguageChange(lang) {
    lang = lang || null;
    // Repair any not-yet-seen leak first so the template pass below covers it too.
    repairLeakedAttrs(document, lang);
    retranslateLeaked(lang);
    translateAll(lang);
    translateAllTooltips(lang);
    translateHelpFiles(lang);
  }

  // WHY THIS EXISTS: shiny.i18n switches language by setting #i18n-state's data-lang and triggering 'change'
  // on it. Its input binding subscribes with $(el).on('change', callback), so jQuery hands Shiny the EVENT
  // OBJECT as the "value mode", and Shiny >= 1.10 throws ("Unexpected input value mode: '[object Object]'").
  // The throw aborts the event before it bubbles to document, so every document-level listener (help icons,
  // with_tooltip() tooltips, selectize placeholders) silently never ran on a live language switch: text spans
  // changed language (shiny.i18n translates them just before the throw) but tooltips stayed in the old one.
  // So wrap the binding's receiveMessage (Shiny calls it for every update_lang()) and announce the new language
  // with our own event, which nothing can abort; also make the binding's own callback well-formed.
  var LANG_EVENT = "supercrit:i18n-lang";
  function patchI18nBinding() {
    if (typeof Shiny === "undefined" || !Shiny.inputBindings || !Shiny.inputBindings.getBindings) return false;
    var list = Shiny.inputBindings.getBindings();
    for (var i = 0; i < list.length; i++) {
      var b = list[i].binding;
      // Shiny 1.11's registry entries are {binding, priority}; the registered name lives on the binding itself.
      var name = list[i].name || (b && b.name);
      if (name !== "shiny.shinyi18n" || !b) continue;
      if (b.__supercritPatched) return true;
      var origReceive = b.receiveMessage;
      b.receiveMessage = function (el, data) {
        try { origReceive.call(this, el, data); } catch (e) { /* see WHY above; the spans are already translated */ }
        var lang = (data && data.lang) || $(el).data("lang") || null;
        $(el).data("lang", lang);
        $(document).trigger(LANG_EVENT, [lang]);
      };
      // Effective for any #i18n-state Shiny binds after this point (callback(false) = a valid value mode).
      b.subscribe = function (el, callback) { $(el).on("change.shinyi18n", function () { callback(false); }); };
      b.__supercritPatched = true;
      return true;
    }
    return false;
  }
  patchI18nBinding();   // as early as possible (works if shiny-i18n.js is already loaded)

  function init() {
    patchI18nBinding();
    $(document).on("shiny:connected", patchI18nBinding);
    // Re-translate every help icon and tooltip whenever the language changes.
    $(document).on(LANG_EVENT, function (e, lang) { onLanguageChange(lang); });
    // Fallback if a future Shiny stops throwing and the plain 'change' reaches document again (the passes are
    // idempotent, so running both is harmless).
    $(document).on("change", "#i18n-state", function () { onLanguageChange($(this).data("lang")); });

    // Translate dynamically inserted help icons as soon as they appear, and repair leaked attribute spans both
    // on insertion and when a script sets one of the watched attributes later (attributeFilter below).
    if (typeof MutationObserver !== "undefined") {
      var mo = new MutationObserver(function (mutations) {
        var lang = currentLang();
        var added = false;
        mutations.forEach(function (m) {
          if (m.type === "attributes") {
            repairLeakedAttr(m.target, m.attributeName, lang);
            return;
          }
          for (var i = 0; i < m.addedNodes.length; i++) {
            var node = m.addedNodes[i];
            if (node.nodeType !== 1) continue;
            added = true;
            // Runs even for the key language: English still needs the markup stripped.
            repairLeakedAttrs(node, lang);
            if (!lang) continue; // English (key language) needs no rewrite
            if (node.classList && node.classList.contains("input-help-icon")) {
              translateIcon(node, lang);
            }
            if (node.classList && node.classList.contains("i18n-tooltip")) {
              translateTooltip(node, lang);
            }
            if (node.querySelectorAll) {
              var inner = node.querySelectorAll(".input-help-icon");
              for (var k = 0; k < inner.length; k++) translateIcon(inner[k], lang);
              var tips = node.querySelectorAll(".i18n-tooltip");
              for (var t = 0; t < tips.length; t++) translateTooltip(tips[t], lang);
            }
          }
        });
        // Help-file icons only ever arrive by insertion, so attribute-only batches skip this document scan.
        if (added && lang) translateHelpFiles(lang);
      });
      mo.observe(document.body, { childList: true, subtree: true,
                                  attributes: true, attributeFilter: LEAK_ATTRS });
    }

    // Catch any icons already present and an initial non-English language.
    repairLeakedAttrs(document, currentLang());
    translateAll(currentLang());
    translateAllTooltips(currentLang());
    translateHelpFiles(currentLang());
  }

  if (typeof $ !== "undefined") {
    $(document).ready(init);
  } else {
    document.addEventListener("DOMContentLoaded", init);
  }
})();
