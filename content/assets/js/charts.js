(function () {
  var PLOTLY_SRC = 'https://cdn.plot.ly/plotly-2.35.2.min.js';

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

  function renderContainer(el) {
    var src = el.getAttribute('data-chart-src');
    if (!src) return;
    if (el.getAttribute('data-chart-state') === 'loading' || el.getAttribute('data-chart-state') === 'done') {
      return;
    }
    el.setAttribute('data-chart-state', 'loading');

    Promise.all([ensurePlotly(), fetchSpec(src)])
      .then(function (results) {
        var PlotlyLib = results[0];
        var spec = results[1];
        ensurePlotlyGlobalStyles();
        el.innerHTML = '';
        var layout = Object.assign({ autosize: true }, spec.layout || {});
        var config = Object.assign(
          { responsive: true, displaylogo: false },
          spec.config || {}
        );
        return PlotlyLib.newPlot(el, spec.data || [], layout, config).then(function () {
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

  function initCharts() {
    capturePlotlyGlobalStyles();
    ensurePlotlyGlobalStyles();
    var containers = document.querySelectorAll('.plotly-chart[data-chart-src]');
    containers.forEach(renderContainer);
  }

  window.initInteractiveCharts = initCharts;

  if (document.readyState === 'loading') {
    document.addEventListener('DOMContentLoaded', initCharts);
  } else {
    initCharts();
  }
})();
