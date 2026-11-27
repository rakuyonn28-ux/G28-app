/* ---------------------------------------------------------------------------
 * P26 (v0.28.1) - first-paint polish for the Shiny app.
 *
 * Two jobs:
 *
 * 1. Placeholder state. A Shiny plot is an empty box until the websocket
 *    connects and the server sends its value. This script marks those boxes
 *    with `is-chart-pending` before they have content, and removes the class
 *    when the real image or Plotly figure has painted. CSS draws the shimmer,
 *    so the page keeps its final layout instead of showing holes that later
 *    pop in.
 *
 * 2. Plotly resize on tab re-entry. A hidden Bootstrap tab pane has
 *    display:none, so its Plotly graph measures zero. Plotly's own responsive
 *    handler only watches window resize; if the graph was laid out while
 *    hidden, or the window changed while it was hidden, it can keep a stale
 *    width and draw no visible points. A ResizeObserver plus a tab-shown
 *    handler resizes it as soon as the pane has a real box.
 *
 * Everything here is progressive enhancement: with JavaScript disabled the
 * plots still render, just without the placeholder or the resize.
 * ------------------------------------------------------------------------- */

(function () {
  "use strict";

  var PENDING = "is-chart-pending";
  var HOSTS = [
    ".shiny-plot-output",
    ".shiny-image-output",
    ".plotly.html-widget",
    ".dashboard-class-chart-wrap",
    "[data-chart-pending]"
  ].join(",");

  function all(selector, root) {
    return Array.prototype.slice.call((root || document).querySelectorAll(selector));
  }

  function mark(el) {
    if (el && el.nodeType === 1) el.classList.add(PENDING);
  }

  function clear(el) {
    if (el && el.nodeType === 1) el.classList.remove(PENDING);
  }

  // Only an empty first-paint box gets a placeholder. A chart that already has
  // content (a cached output, a table) is left alone.
  function markIfEmpty(el) {
    if (!el || el.nodeType !== 1 || !el.matches || !el.matches(HOSTS)) return;
    // A hidden page's outputs are not painted yet; marking them would leave a
    // placeholder running behind a display:none pane. They are marked when
    // their tab is shown.
    if (el.offsetParent === null && el.getClientRects().length === 0) return;
    if (el.querySelector("img, svg, canvas, .js-plotly-plot, table")) return;
    mark(el);
  }

  function markEmptyHosts(root) {
    all(HOSTS, root).forEach(markIfEmpty);
  }

  function hostOf(node) {
    return node && node.closest ? node.closest(HOSTS) : null;
  }

  // Images: a plotOutput or imageOutput has really painted only when the
  // bitmap decoded, not when the <img> was inserted.
  document.addEventListener(
    "load",
    function (event) {
      var target = event.target;
      if (!target || target.tagName !== "IMG") return;
      var host = hostOf(target);
      if (host) clear(host);
      // A standalone <img> with data-chart-pending is its own host.
      if (target.hasAttribute && target.hasAttribute("data-chart-pending")) clear(target);
    },
    true
  );

  document.addEventListener(
    "plotly_afterplot",
    function (event) {
      var gd = event.target;
      if (!gd || !gd.classList || !gd.classList.contains("js-plotly-plot")) return;
      var host = hostOf(gd);
      if (host) clear(host);
      observePlotly(gd);
    },
    true
  );

  if (window.jQuery) {
    jQuery(document).on("shiny:value", function (event) {
      var id = event.target && event.target.id;
      var el = id ? document.getElementById(id) : null;
      if (!el) return;
      // A Plotly value is JSON, not a bitmap. plotly.js does not emit a native
      // `plotly_afterplot` DOM event, so poll for the built layout once and
      // then watch the container; a 4 s fallback covers a binding failure.
      // `plotly` is the output class; the graph div can already be present when
      // Shiny sends the value, so check both.
      var graph = el.classList.contains("js-plotly-plot")
        ? el
        : el.querySelector(".js-plotly-plot");
      if (el.classList.contains("plotly") || graph) {
        var tries = 0;
        var timer = window.setInterval(function () {
          var gd = el.classList.contains("js-plotly-plot")
            ? el
            : el.querySelector(".js-plotly-plot");
          if (gd && gd._fullLayout) {
            window.clearInterval(timer);
            clear(el);
            clear(gd);
            observePlotly(gd);
          } else if (++tries > 40) {
            window.clearInterval(timer);
            clear(el);
          }
        }, 100);
        return;
      }
      var img = el.tagName === "IMG" ? el : el.querySelector("img");
      if (img) {
        // Wait for the image load event unless it is already decoded.
        if (img.complete && img.naturalWidth > 0) clear(el);
      } else if (!el.querySelector(".js-plotly-plot")) {
        // Tables, text outputs and validation messages have no bitmap.
        clear(el);
      }
    });
    jQuery(document).on("shiny:error", function (event) {
      var id = event.target && event.target.id;
      if (id) clear(document.getElementById(id));
    });
    jQuery(document).on("shiny:connected", function () {
      markEmptyHosts(document);
      observeAll();
      resizeVisible();
    });
  }

  document.addEventListener("DOMContentLoaded", function () {
    markEmptyHosts(document);
    observeAll();
  });

  // Outputs added after load (prediction results, DT pages) get the same
  // placeholder treatment. Only the added node itself is checked: walking
  // every new SVG child of a Plotly figure would cost more than it saves.
  if (window.jQuery) {
    jQuery(document).on("shiny:bound", function (event) {
      markIfEmpty(event.target);
    });
  }
  if (window.MutationObserver) {
    new MutationObserver(function (records) {
      records.forEach(function (record) {
        Array.prototype.forEach.call(record.addedNodes, function (node) {
          markIfEmpty(node);
        });
      });
    }).observe(document.documentElement, { childList: true, subtree: true });
  }

  // Never cover a broken widget with a shimmer forever.
  window.setTimeout(function () {
    all("." + PENDING).forEach(clear);
  }, 15000);

  /* ---- Plotly resize --------------------------------------------------- */

  var raf = window.requestAnimationFrame || function (fn) { return window.setTimeout(fn, 16); };

  function plotlyBox(gd) {
    if (!gd || !gd._fullLayout) return null;
    return { width: gd.clientWidth, height: gd.clientHeight };
  }

  function sync(gd) {
    if (!window.Plotly || !window.Plotly.Plots || !window.Plotly.Plots.resize) return;
    var box = plotlyBox(gd);
    if (!box || box.width <= 0 || box.height <= 0) return;
    var layout = gd._fullLayout;
    if (Math.abs(layout.width - box.width) <= 1 && Math.abs(layout.height - box.height) <= 1) {
      return;
    }
    window.Plotly.Plots.resize(gd);
  }

  function resizeVisible() {
    all(".js-plotly-plot").forEach(function (gd) {
      if (gd.offsetParent === null) return;
      raf(function () { sync(gd); });
    });
  }

  function observePlotly(gd) {
    if (!gd || !window.ResizeObserver || gd.getAttribute("data-p26-resize")) return;
    gd.setAttribute("data-p26-resize", "1");
    var scheduled = false;
    var observer = new ResizeObserver(function () {
      if (scheduled) return;
      scheduled = true;
      raf(function () {
        scheduled = false;
        sync(gd);
      });
    });
    observer.observe(gd);
  }

  function observeAll() {
    all(".js-plotly-plot").forEach(observePlotly);
  }

  // Bootstrap 5 dispatches shown.bs.tab as a native event; bind the native
  // listener here and a jQuery one only if the bundle also emits it there.
  document.addEventListener("shown.bs.tab", function () {
    window.setTimeout(function () { markEmptyHosts(document); }, 0);
    resizeVisible();
  });
  if (window.jQuery) {
    jQuery(document).on("shown.bs.tab", function () { resizeVisible(); });
    jQuery(document).on("shiny:value", function (event) {
      var id = event.target && event.target.id;
      if (id && id.indexOf("pca_plot") !== -1) {
        window.setTimeout(resizeVisible, 0);
        window.setTimeout(resizeVisible, 250);
      }
    });
  }

  // A nav click switches panes after the event finishes; resize on the next
  // few frames so the graph never keeps the hidden pane's zero size.
  document.addEventListener(
    "click",
    function (event) {
      var link = event.target && event.target.closest ? event.target.closest("a.nav-link") : null;
      if (!link) return;
      window.setTimeout(resizeVisible, 0);
      window.setTimeout(resizeVisible, 120);
      window.setTimeout(resizeVisible, 400);
    },
    true
  );
})();
