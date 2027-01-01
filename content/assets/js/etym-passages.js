(function () {
  var catCache = {};

  function loadCatalog(src) {
    if (!catCache[src]) {
      catCache[src] = fetch(src).then(function (r) {
        if (!r.ok) throw new Error('HTTP ' + r.status);
        return r.json();
      });
    }
    return catCache[src];
  }

  function esc(s) {
    return String(s || '')
      .replace(/&/g, '&amp;')
      .replace(/</g, '&lt;')
      .replace(/>/g, '&gt;')
      .replace(/"/g, '&quot;');
  }

  function bindToggleListener() {
    if (window.__macroetymWidgetBound) return;
    window.__macroetymWidgetBound = true;

    document.addEventListener(
      'toggle',
      function (e) {
        var el = e.target;
        if (!el || !el.open || !el.classList || !el.classList.contains('etym-details')) return;
        if (el.dataset.hydrated) return;
        var root = el.closest('.etym-widget');
        var src = root && root.getAttribute('data-catalog-src');
        if (!src) return;
        el.dataset.hydrated = 'loading';
        var eid = Number(el.dataset.eid);
        var w = el.dataset.w || '';
        var div = document.createElement('div');
        div.className = 'etym-body';
        div.textContent = 'Loading etymology…';
        el.appendChild(div);

        loadCatalog(src)
          .then(function (cat) {
            var d = cat[eid];
            if (!d) {
              div.textContent = 'Etymology entry not found.';
              return;
            }
            if (d.u) {
              div.innerHTML =
                '<div class="etym-body-row"><span class="etym-body-label">Word:</span> ' +
                esc(w) +
                ' (lemma: <code>' +
                esc(d.l) +
                '</code>, POS: <code>' +
                esc(d.p) +
                '</code>)</div>' +
                '<div class="etym-body-row"><span class="etym-body-label">Status:</span> Proper noun or unclassified (no etymological chain found in database)</div>';
            } else {
              div.innerHTML =
                '<div class="etym-body-row"><span class="etym-body-label">Word:</span> ' +
                esc(w) +
                ' (lemma: <code>' +
                esc(d.l) +
                '</code>, POS: <code>' +
                esc(d.p) +
                '</code>)</div>' +
                '<div class="etym-body-row"><span class="etym-body-label">Macro Subfamily:</span> ' +
                esc(d.sf) +
                ' &nbsp;|&nbsp; <span class="etym-body-label">Top Family:</span> ' +
                esc(d.tf) +
                '</div>' +
                '<div class="etym-body-row"><span class="etym-body-label">Origin Language:</span> ' +
                esc(d.oy) +
                ' (<code>' +
                esc(d.ul) +
                '</code>)</div>' +
                '<div class="etym-body-row"><span class="etym-body-label">Derivation Chain:</span> ' +
                esc(d.ch) +
                '</div>' +
                '<div class="etym-body-lineage"><span class="etym-body-label">Wiktionary Etymology:</span><br><em>' +
                esc(d.et).replace(/\n/g, '<br>') +
                '</em></div>';
            }
            el.dataset.hydrated = '1';
          })
          .catch(function (err) {
            div.textContent = 'Could not load etymology details: ' + err.message;
            delete el.dataset.hydrated;
          });
      },
      true
    );
  }

  if (document.readyState === 'loading') {
    document.addEventListener('DOMContentLoaded', bindToggleListener);
  } else {
    bindToggleListener();
  }
})();
