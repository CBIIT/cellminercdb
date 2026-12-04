// GPF GA4 tracking for CellMinerCDB-family Shiny apps (sent to the gtag property configured in ui.R).
// Shiny is a single-page app, so tab changes, analyses and downloads never load a new page;
// this script reports them as GA4 events. Analytics must never break the app: every call is guarded.
//
// Events (register the parameters as event-scoped custom dimensions in GA4):
//   page_view      virtual page per tab: <app path>/tab/<parent>/<child>
//   analysis_view  a result output rendered; analysis, x_dataset, x_type, x_id, y_dataset, y_type, y_id, algorithm,
//                  default_inputs (yes = inputs still at the app's preset values, no = user changed one)
//                  (multivariate: x_* = predictors, y_* = response)
//   file_download  link_id, section
//   app_error      error_type (disconnected | output_error | validation), section
(function () {
  "use strict";

  var MAX_PARAM = 100; // GA4 limit for event parameter values

  // output id -> analysis name and the inputs that describe it
  var UNIVARIATE = { x_dataset: "xDataset", x_type: "xPrefix", x_id: "xId", y_dataset: "yDataset", y_type: "yPrefix", y_id: "yId" };
  var MULTIVARIATE = {
    x_dataset: "rm-Pdataset", x_type: "rm-predDataTypes", x_id: "rm-predIds",
    y_dataset: "rm-dataset", y_type: "rm-responseDataType", y_id: "rm-responseId", algorithm: "rm-algorithm"
  };
  var ANALYSES = {
    "rChartsAlternative": { analysis: "univariate_plot", params: UNIVARIATE },
    "table": { analysis: "univariate_view_data", params: UNIVARIATE },
    "patternComparison": { analysis: "compare_patterns", params: { x_dataset: "xDataset", x_type: "patternComparisonType", x_id: "xId" } },
    "cortable": { analysis: "tissue_correlation", params: UNIVARIATE },
    "rm-data": { analysis: "multivariate_data", params: MULTIVARIATE },
    "rm-heatmap": { analysis: "multivariate_heatmap", params: MULTIVARIATE },
    "rm-techDetails": { analysis: "multivariate_technical_details", params: MULTIVARIATE },
    "rm-diffExpResults": { analysis: "multivariate_differential_expression", params: MULTIVARIATE },
    "rm-enrichmentResults": { analysis: "multivariate_gene_set_enrichment", params: MULTIVARIATE },
    "ids2": { analysis: "search_ids", params: { x_dataset: "dataSrc", x_type: "dataType" } },
    "ids_s": { analysis: "search_ids", params: { x_dataset: "dataSrc", x_type: "dataType" } }
  };

  function send(name, params) {
    if (typeof window.gtag !== "function") return;
    try { window.gtag("event", name, params); } catch (err) { /* ignore */ }
  }

  function clip(v) {
    if (v === null || v === undefined) return undefined;
    var s = Array.isArray(v) ? v.join(" ") : String(v);
    s = s.trim();
    return s ? s.substring(0, MAX_PARAM) : undefined;
  }

  function slug(text) {
    return String(text || "").trim().toLowerCase().replace(/[^a-z0-9]+/g, "-").replace(/^-+|-+$/g, "");
  }

  function basePath() {
    var p = window.location.pathname || "/";
    return p.charAt(p.length - 1) === "/" ? p : p + "/";
  }

  // Current Shiny input value; Shiny may key inputs as "name:type".
  function inputValue(name) {
    var values = window.Shiny && window.Shiny.shinyapp && window.Shiny.shinyapp.$inputValues;
    if (!values) return undefined;
    if (Object.prototype.hasOwnProperty.call(values, name)) return values[name];
    for (var key in values) {
      if (key.split(":")[0] === name) return values[key];
    }
    return undefined;
  }

  function tabLink(paneId, $) {
    if (!paneId) return $();
    var sel = '[href="#' + paneId + '"], [data-bs-target="#' + paneId + '"], [data-target="#' + paneId + '"]';
    return $(sel).first();
  }

  // Labels of the tabs enclosing an element, outermost first.
  function enclosingTabLabels(el, $) {
    var labels = [];
    $(el).parents(".tab-pane").each(function () {
      var label = tabLink(this.id, $).text().trim();
      if (label) labels.unshift(label);
    });
    return labels;
  }

  function init($) {
    var lastPage = null;
    $(document).on("shown.bs.tab", function (e) {
      try {
        // Shiny triggers a bare "shown" on conditionalPanels, which jQuery also delivers here.
        if (e.namespace !== "bs.tab") return;
        var labels = enclosingTabLabels(e.target, $);
        var own = $(e.target).text().trim();
        if (own) labels.push(own);
        if (!labels.length) return;
        var location = window.location.origin + basePath() + "tab/" + labels.map(slug).join("/");
        // Some tabsets fire shown.bs.tab twice for one click (Bootstrap 3 compatibility layer).
        if (location === lastPage) return;
        lastPage = location;
        send("page_view", {
          page_location: location,
          page_title: document.title + " - " + labels.join(" > ")
        });
      } catch (err) { /* ignore */ }
    });

    // Inputs as they were when each analysis first rendered are the app's presets (the app may
    // adjust an input while starting up, so its very first value is not reliable). Analyses still
    // on presets are flagged so reports can separate them from what users actually chose.
    var presets = {};

    // Shiny only renders visible outputs, so this counts results a user actually saw.
    // Re-renders with identical inputs (e.g. window resize) are not counted twice.
    var lastSent = {};
    $(document).on("shiny:value", function (e) {
      try {
        var spec = ANALYSES[e.name];
        if (!spec) return;
        var params = { analysis: spec.analysis };
        var onPresets = true;
        for (var key in spec.params) {
          var name = spec.params[key];
          var v = clip(inputValue(name));
          var norm = v === undefined ? "" : v.toLowerCase();
          if (!Object.prototype.hasOwnProperty.call(presets, name)) presets[name] = norm;
          if (presets[name] !== norm) onPresets = false;
          if (v !== undefined) params[key] = v;
        }
        params.default_inputs = onPresets ? "yes" : "no";
        var signature = JSON.stringify(params);
        if (lastSent[e.name] === signature) return;
        lastSent[e.name] = signature;
        send("analysis_view", params);
      } catch (err) { /* ignore */ }
    });

    $(document).on("click", "a.shiny-download-link", function () {
      try {
        send("file_download", {
          link_id: this.id || "",
          link_text: clip($(this).text()),
          link_url: window.location.origin + basePath() + "download/" + (this.id || ""),
          section: clip(enclosingTabLabels(this, $).join(" > "))
        });
      } catch (err) { /* ignore */ }
    });

    // Outputs often fail validation for a moment while inputs initialise; an error is only
    // reported if the output has not rendered successfully within ERROR_DELAY_MS.
    var ERROR_DELAY_MS = 3000;
    var pendingErrors = {};
    $(document).on("shiny:value", function (e) {
      if (pendingErrors[e.name]) { clearTimeout(pendingErrors[e.name]); delete pendingErrors[e.name]; }
    });
    $(document).on("shiny:error", function (e) {
      try {
        var err = e.error || {};
        if (!err.message) return; // req()/silent errors
        var types = [].concat(err.type || []);
        var validation = types.some(function (t) { return /validation/.test(t); });
        var name = e.name;
        clearTimeout(pendingErrors[name]);
        pendingErrors[name] = setTimeout(function () {
          delete pendingErrors[name];
          send("app_error", { error_type: validation ? "validation" : "output_error", section: name });
        }, ERROR_DELAY_MS);
      } catch (x) { /* ignore */ }
    });

    $(document).on("shiny:disconnected", function () {
      send("app_error", { error_type: "disconnected", section: "session" });
    });
  }

  if (window.jQuery) {
    window.jQuery(function () { init(window.jQuery); });
  } else {
    document.addEventListener("DOMContentLoaded", function () {
      if (window.jQuery) init(window.jQuery);
    });
  }
})();
