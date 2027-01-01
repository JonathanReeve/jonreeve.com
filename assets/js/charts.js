(function () {
  var PLOTLY_SRC = 'https://cdn.plot.ly/plotly-2.35.2.min.js';

  function parseRgb(str) {
    if (!str) return null;
    var m = str.match(/rgba?\(\s*(\d+)\s*,\s*(\d+)\s*,\s*(\d+)(?:\s*,\s*([\d.]+))?\s*\)/i);
    if (!m) return null;
    return {
      r: Number(m[1]),
      g: Number(m[2]),
      b: Number(m[3]),
      a: m[4] === undefined ? 1 : Number(m[4])
    };
  }

  function isDarkColor(rgb) {
    if (!rgb || rgb.a < 0.2) return false;
    var lum = (0.2126 * rgb.r + 0.7152 * rgb.g + 0.0722 * rgb.b) / 255;
    return lum < 0.45;
  }

  function isDarkMode() {
    if (window.matchMedia && window.matchMedia('(prefers-color-scheme: dark)').matches) {
      return true;
    }
    try {
      var bodyBg = parseRgb(window.getComputedStyle(document.body).backgroundColor);
      if (isDarkColor(bodyBg)) return true;
      var htmlBg = parseRgb(window.getComputedStyle(document.documentElement).backgroundColor);
      if (isDarkColor(htmlBg)) return true;
    } catch (e) {}
    return false;
  }

  function ensureChartThemeStyles() {
    if (document.getElementById('plotly-theme-overrides')) return;
    var st = document.createElement('style');
    st.id = 'plotly-theme-overrides';
    st.textContent = [
      'figure.interactive-chart.plotly-dark {',
      '  background-color: #0f172a;',
      '  border-color: #334155;',
      '}',
      'figure.interactive-chart.plotly-dark figcaption {',
      '  color: #cbd5e1;',
      '}',
      '.plotly-dark .plotly-chart .legend .bg {',
      '  fill: rgba(15, 23, 42, 0.88) !important;',
      '  stroke: rgba(148, 163, 184, 0.35) !important;',
      '}',
      '.plotly-dark .plotly-chart .legend text {',
      '  fill: #e2e8f0 !important;',
      '}',
      '.plotly-dark .plotly-chart .updatemenu-header-rect,',
      '.plotly-dark .plotly-chart .updatemenu-item-rect {',
      '  fill: #1e293b !important;',
      '  stroke: #475569 !important;',
      '}',
      '.plotly-dark .plotly-chart .updatemenu-header-group:hover .updatemenu-header-rect,',
      '.plotly-dark .plotly-chart .updatemenu-item-rect:hover {',
      '  fill: #334155 !important;',
      '}',
      '.plotly-dark .plotly-chart .updatemenu-header-text,',
      '.plotly-dark .plotly-chart .updatemenu-item-text,',
      '.plotly-dark .plotly-chart .updatemenu-header-arrow {',
      '  fill: #e2e8f0 !important;',
      '}',
      '.plotly-dark .plotly-chart .modebar {',
      '  background: transparent !important;',
      '}',
      '.plotly-dark .plotly-chart .modebar-btn path {',
      '  fill: #94a3b8 !important;',
      '}',
      '.plotly-dark .plotly-chart .modebar-btn:hover path,',
      '.plotly-dark .plotly-chart .modebar-btn.active path {',
      '  fill: #f8fafc !important;',
      '}',
      '@media (prefers-color-scheme: dark) {',
      '  figure.interactive-chart {',
      '    background-color: #0f172a;',
      '    border-color: #334155;',
      '  }',
      '  figure.interactive-chart figcaption {',
      '    color: #cbd5e1;',
      '  }',
      '  .plotly-chart .legend .bg {',
      '    fill: rgba(15, 23, 42, 0.88) !important;',
      '    stroke: rgba(148, 163, 184, 0.35) !important;',
      '  }',
      '  .plotly-chart .legend text {',
      '    fill: #e2e8f0 !important;',
      '  }',
      '  .plotly-chart .updatemenu-header-rect,',
      '  .plotly-chart .updatemenu-item-rect {',
      '    fill: #1e293b !important;',
      '    stroke: #475569 !important;',
      '  }',
      '  .plotly-chart .updatemenu-header-group:hover .updatemenu-header-rect,',
      '  .plotly-chart .updatemenu-item-rect:hover {',
      '    fill: #334155 !important;',
      '  }',
      '  .plotly-chart .updatemenu-header-text,',
      '  .plotly-chart .updatemenu-item-text,',
      '  .plotly-chart .updatemenu-header-arrow {',
      '    fill: #e2e8f0 !important;',
      '  }',
      '  .plotly-chart .modebar {',
      '    background: transparent !important;',
      '  }',
      '  .plotly-chart .modebar-btn path {',
      '    fill: #94a3b8 !important;',
      '  }',
      '  .plotly-chart .modebar-btn:hover path,',
      '  .plotly-chart .modebar-btn.active path {',
      '    fill: #f8fafc !important;',
      '  }',
      '}'
    ].join('\n');
    document.head.appendChild(st);
  }

  function isVeryDarkHex(c) {
    if (typeof c !== 'string') return false;
    var s = c.trim().toLowerCase();
    return s === '#111827' || s === '#0f172a' || s === '#1e293b' || s === '#000' || s === '#000000' || s === 'black';
  }

  function deepClone(obj) {
    return JSON.parse(JSON.stringify(obj));
  }

  function applyTheme(spec, dark) {
    var data = deepClone(spec.data || []);
    var layout = deepClone(spec.layout || {});
    layout.autosize = true;

    if (!dark) {
      layout.paper_bgcolor = 'rgba(0,0,0,0)';
      layout.plot_bgcolor = 'rgba(0,0,0,0)';
      return { data: data, layout: layout };
    }

    // Dark theme palette
    var fg = '#e2e8f0';
    var muted = '#cbd5e1';
    var grid = 'rgba(148, 163, 184, 0.2)';
    var axisLine = 'rgba(148, 163, 184, 0.35)';
    var surface = '#1e293b';
    var border = '#475569';

    layout.paper_bgcolor = 'rgba(0,0,0,0)';
    layout.plot_bgcolor = 'rgba(0,0,0,0)';
    layout.font = Object.assign({}, layout.font || {}, { color: fg });

    if (layout.title) {
      if (typeof layout.title === 'string') {
        layout.title = { text: layout.title, font: { color: fg } };
      } else {
        layout.title.font = Object.assign({}, layout.title.font || {}, { color: fg });
      }
    }

    if (layout.template && layout.template.layout) {
      layout.template.layout.paper_bgcolor = 'rgba(0,0,0,0)';
      layout.template.layout.plot_bgcolor = 'rgba(0,0,0,0)';
      layout.template.layout.font = Object.assign({}, layout.template.layout.font || {}, { color: fg });
      if (layout.template.layout.xaxis) {
        layout.template.layout.xaxis.gridcolor = grid;
        layout.template.layout.xaxis.linecolor = axisLine;
        layout.template.layout.xaxis.zerolinecolor = axisLine;
      }
      if (layout.template.layout.yaxis) {
        layout.template.layout.yaxis.gridcolor = grid;
        layout.template.layout.yaxis.linecolor = axisLine;
        layout.template.layout.yaxis.zerolinecolor = axisLine;
      }
    }

    Object.keys(layout).forEach(function (k) {
      if (/^[xy]axis\d*$/.test(k) && layout[k] && typeof layout[k] === 'object') {
        layout[k].gridcolor = grid;
        layout[k].linecolor = axisLine;
        layout[k].zerolinecolor = axisLine;
        layout[k].tickfont = Object.assign({}, layout[k].tickfont || {}, { color: muted });
        if (layout[k].title) {
          if (typeof layout[k].title === 'string') {
            layout[k].title = { text: layout[k].title, font: { color: fg } };
          } else {
            layout[k].title.font = Object.assign({}, layout[k].title.font || {}, { color: fg });
          }
        }
      }
    });

    layout.legend = Object.assign({}, layout.legend || {}, {
      bgcolor: 'rgba(15, 23, 42, 0.88)',
      bordercolor: 'rgba(148, 163, 184, 0.35)',
      font: Object.assign({}, (layout.legend && layout.legend.font) || {}, { color: fg })
    });

    layout.hoverlabel = Object.assign({}, layout.hoverlabel || {}, {
      bgcolor: surface,
      bordercolor: border,
      font: Object.assign({}, (layout.hoverlabel && layout.hoverlabel.font) || {}, { color: '#f8fafc' })
    });

    if (Array.isArray(layout.updatemenus)) {
      layout.updatemenus = layout.updatemenus.map(function (menu) {
        var m = Object.assign({}, menu, {
          bgcolor: surface,
          bordercolor: border,
          font: Object.assign({}, menu.font || {}, { color: fg })
        });
        return m;
      });
    }

    if (Array.isArray(layout.annotations)) {
      layout.annotations = layout.annotations.map(function (ann) {
        var a = Object.assign({}, ann);
        a.font = Object.assign({}, a.font || {});
        if (!a.font.color || isVeryDarkHex(a.font.color) || a.font.color === '#475569' || a.font.color === '#334155') {
          a.font.color = muted;
        }
        if (a.bgcolor && (a.bgcolor === '#ffffff' || a.bgcolor === 'white' || a.bgcolor === '#f8fafc')) {
          a.bgcolor = 'rgba(30, 41, 59, 0.9)';
        }
        return a;
      });
    }

    if (Array.isArray(layout.shapes)) {
      layout.shapes = layout.shapes.map(function (sh) {
        var s = Object.assign({}, sh);
        if (s.line && isVeryDarkHex(s.line.color)) {
          s.line = Object.assign({}, s.line, { color: '#94a3b8' });
        }
        return s;
      });
    }

    data.forEach(function (tr) {
      if (tr.line && isVeryDarkHex(tr.line.color)) {
        tr.line.color = '#f1f5f9';
      }
      if (tr.marker && isVeryDarkHex(tr.marker.color)) {
        tr.marker.color = '#f1f5f9';
      }
      if (tr.textfont && isVeryDarkHex(tr.textfont.color)) {
        tr.textfont.color = fg;
      }
    });

    return { data: data, layout: layout };
  }

  function capturePlotlyGlobalStyles() {
    var st = document.getElementById('plotly.js-style-global');
    if (st && st.textContent) {
      window.__plotlyGlobalCss = st.textContent;
    }
  }

  function ensurePlotlyGlobalStyles() {
    if (!document.getElementById('plotly.js-style-global') && window.__plotlyGlobalCss) {
      var st = document.createElement('style');
      st.id = 'plotly.js-style-global';
      st.textContent = window.__plotlyGlobalCss;
      document.head.appendChild(st);
    }
  }

  function ensurePlotly() {
    if (typeof window.Plotly !== 'undefined') {
      capturePlotlyGlobalStyles();
      ensurePlotlyGlobalStyles();
      return Promise.resolve(window.Plotly);
    }
    if (window.__plotlyLoadPromise) {
      return window.__plotlyLoadPromise;
    }
    window.__plotlyLoadPromise = new Promise(function (resolve, reject) {
      var existing = document.querySelector('script[data-plotly-loader="1"]');
      if (existing) {
        existing.addEventListener('load', function () {
          capturePlotlyGlobalStyles();
          ensurePlotlyGlobalStyles();
          resolve(window.Plotly);
        });
        existing.addEventListener('error', function () {
          reject(new Error('Failed to load Plotly.js from CDN'));
        });
        return;
      }
      var s = document.createElement('script');
      s.src = PLOTLY_SRC;
      s.async = true;
      s.setAttribute('data-plotly-loader', '1');
      s.onload = function () {
        s.remove();
        if (typeof window.Plotly !== 'undefined') {
          capturePlotlyGlobalStyles();
          ensurePlotlyGlobalStyles();
          resolve(window.Plotly);
        } else {
          reject(new Error('Plotly.js loaded but window.Plotly is undefined'));
        }
      };
      s.onerror = function () {
        window.__plotlyLoadPromise = null;
        reject(new Error('Failed to load Plotly.js from ' + PLOTLY_SRC));
      };
      document.head.appendChild(s);
    });
    return window.__plotlyLoadPromise;
  }

  function fetchSpec(src) {
    window.__chartSpecCache = window.__chartSpecCache || {};
    if (window.__chartSpecCache[src]) {
      return Promise.resolve(window.__chartSpecCache[src]);
    }
    return fetch(src)
      .then(function (resp) {
        if (!resp.ok) throw new Error('HTTP ' + resp.status);
        return resp.json();
      })
      .then(function (spec) {
        window.__chartSpecCache[src] = spec;
        return spec;
      });
  }

  function renderContainer(el, forceRerender) {
    var src = el.getAttribute('data-chart-src');
    if (!src) return;
    if (!forceRerender && (el.getAttribute('data-chart-state') === 'loading' || el.getAttribute('data-chart-state') === 'done')) {
      return;
    }
    var dark = isDarkMode();
    var fig = el.closest('figure.interactive-chart');
    if (fig) {
      fig.classList.toggle('plotly-dark', dark);
    }
    el.setAttribute('data-chart-state', 'loading');

    Promise.all([ensurePlotly(), fetchSpec(src)])
      .then(function (results) {
        var PlotlyLib = results[0];
        var spec = results[1];
        ensurePlotlyGlobalStyles();
        ensureChartThemeStyles();
        var themed = applyTheme(spec, dark);
        var config = Object.assign(
          { responsive: true, displaylogo: false },
          spec.config || {}
        );
        if (forceRerender && el.data) {
          return PlotlyLib.react(el, themed.data, themed.layout, config).then(function () {
            el.setAttribute('data-chart-state', 'done');
          });
        }
        el.innerHTML = '';
        return PlotlyLib.newPlot(el, themed.data, themed.layout, config).then(function () {
          el.setAttribute('data-chart-state', 'done');
        });
      })
      .catch(function (err) {
        el.setAttribute('data-chart-state', 'error');
        el.innerHTML =
          '<p class="chart-loading">Could not load interactive chart (' +
          src +
          '): ' +
          err.message +
          '</p>';
      });
  }

  function initCharts(forceRerender) {
    capturePlotlyGlobalStyles();
    ensurePlotlyGlobalStyles();
    ensureChartThemeStyles();
    var containers = document.querySelectorAll('.plotly-chart[data-chart-src]');
    containers.forEach(function (el) {
      renderContainer(el, !!forceRerender);
    });
  }

  window.initInteractiveCharts = initCharts;

  if (window.matchMedia) {
    var mq = window.matchMedia('(prefers-color-scheme: dark)');
    var onSchemeChange = function () {
      initCharts(true);
    };
    if (mq.addEventListener) {
      mq.addEventListener('change', onSchemeChange);
    } else if (mq.addListener) {
      mq.addListener(onSchemeChange);
    }
  }

  if (document.readyState === 'loading') {
    document.addEventListener('DOMContentLoaded', function () {
      initCharts(false);
    });
  } else {
    initCharts(false);
  }
})();
