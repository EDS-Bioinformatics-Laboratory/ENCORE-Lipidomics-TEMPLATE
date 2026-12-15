/* ============================================================================
   dashboard.js - interactive plots of the ENCORE lipidomics dashboard

   Plotly plots of the total ion currents (TICs), the retention time correction
   and the EICs of the internal standards, with all controls in dropdowns above
   the plot. Ported from the dashboard of the v3 template (Processing/Summary/Code:
   plot-utils.js, rts-*.js, shared-controls.js, is-controls.js), in the page
   layout of v2. Works from file:// : the data are JavaScript files that set
   globals (written by dashboard_export() in lipidsencore/R/dashboard.R):

     sampledata.js : window.groups, window.samples, window.project
     rtseries.js   : window.rtseries[mode][i] = {File, "Sample name", "Group name",
                       runorder, ..., rt, tic, rtcorr, rtdev}, window.signals
     eics.js       : window.eics[mode][i] = {File, ..., lipids: {name: {rt, rtcorr, y}}},
                     window.lipids[mode][name] = {mz, rt}, window.eicsignals

   Page usage:  Dashboard.createPlot("parentId", config)
     config = {id, title, dataset: "rtseries"|"eics", signalinfo: "signals"|"eicsignals",
               lipidinfo: "lipids" (EIC plots), controls: ["mode","groups","colorby",
               "rt","signals"|"iss"], signaloptions: ["tic","rtdev"], signals: [...],
               rts: ["rt"], colorby: "grouped"}
============================================================================ */

(function () {

  const Dashboard = window.Dashboard = {};

  /* --------------------------------------------------------------------------
     Colours (plot-utils.js of v3)
  -------------------------------------------------------------------------- */
  const CATEGORICAL = ["#1f77b4", "#ff7f0e", "#2ca02c", "#d62728", "#9467bd",
                       "#8c564b", "#e377c2", "#7f7f7f", "#bcbd22", "#17becf"];

  const COLORMAPS = {
    "Oslo":     [[0, "rgb(0,114,189)"], [0.15, "rgb(0,255,255)"], [0.3, "rgb(0,176,80)"],
                 [0.6, "rgb(255,192,0)"], [1, "rgb(144,0,0)"]],
    "Portland": [[0, "rgb(12,51,131)"], [0.5, "rgb(10,136,186)"], [1, "rgb(242,211,56)"]],
    "Jet":      [[0, "rgb(0,0,128)"], [0.25, "rgb(0,0,255)"], [0.5, "rgb(0,255,255)"],
                 [0.75, "rgb(255,255,0)"], [1, "rgb(128,0,0)"]],
    "Bluered":  [[0, "rgb(33,102,172)"], [0.5, "rgb(50,50,50)"], [1, "rgb(178,10,28)"]],
    "Red10":    [[0, "rgb(0,20,23)"], [1, "rgb(183,28,28)"]],
    "Blue10":   [[0, "rgb(0,20,23)"], [1, "rgb(13,71,161)"]]
  };

  function categoricalColor(index) {
    return CATEGORICAL[((index % CATEGORICAL.length) + CATEGORICAL.length) % CATEGORICAL.length];
  }

  function colormapColor(value, name, minVal, maxVal) {
    const scale = COLORMAPS[name] || COLORMAPS["Oslo"];
    let t = (maxVal > minVal) ? (value - minVal) / (maxVal - minVal) : 0;
    if (!isFinite(t)) t = 0;
    t = Math.max(0, Math.min(1, t));
    for (let i = 1; i < scale.length; i++) {
      const [p0, c0] = scale[i - 1];
      const [p1, c1] = scale[i];
      if (t <= p1 || i === scale.length - 1) {
        const r = (t - p0) / ((p1 - p0) || 1);
        const a = c0.match(/\d+/g).map(Number);
        const b = c1.match(/\d+/g).map(Number);
        return "rgb(" + a.map((v, j) => Math.round(v + r * (b[j] - v))).join(",") + ")";
      }
    }
    return scale[scale.length - 1][1];
  }

  /* --------------------------------------------------------------------------
     Small helpers
  -------------------------------------------------------------------------- */
  function intersect(a, b) {
    const s = new Set(b);
    return (a || []).filter(x => s.has(x));
  }

  function escapeHtml(s) {
    return String(s).replace(/[&<>"']/g, c =>
      ({"&": "&amp;", "<": "&lt;", ">": "&gt;", "\"": "&quot;", "'": "&#39;"}[c]));
  }

  const RTLABEL = {rt: "RT raw", rtcorr: "RT corrected"};

  /* --------------------------------------------------------------------------
     Dropdown builder: a nav-item dropdown in the plot navbar.
       items   : [{key, label}] ; multi: several active ; actions: [{label, fn}]
       sections: optional extra [{header, items, multi, get, set}] (colormap)
  -------------------------------------------------------------------------- */
  function dropdown(container, title) {
    const li = document.createElement("li");
    li.className = "nav-item dropdown";
    li.innerHTML =
      "<a class='nav-link dropdown-toggle' href='#' role='button' data-bs-toggle='dropdown' " +
      "data-bs-auto-close='outside' aria-expanded='false'></a>" +
      "<ul class='dropdown-menu dropdown-menu-end'></ul>";
    li.querySelector("a").textContent = title;
    container.appendChild(li);
    return {li: li, toggle: li.querySelector("a"), menu: li.querySelector("ul")};
  }

  function fillMenu(menu, spec) {
    // spec: {actions: [{label, fn}], items: [{key,label}], isActive(key), onClick(key)}
    menu.innerHTML = "";
    (spec.actions || []).forEach(act => {
      const li = document.createElement("li");
      li.innerHTML = "<a class='dropdown-item action' href='#'></a>";
      li.firstChild.textContent = act.label;
      li.firstChild.addEventListener("click", e => { e.preventDefault(); act.fn(); });
      menu.appendChild(li);
    });
    if ((spec.actions || []).length) {
      menu.insertAdjacentHTML("beforeend", "<li><hr class='dropdown-divider'></li>");
    }
    (spec.items || []).forEach(it => {
      if (it.header) {
        menu.insertAdjacentHTML("beforeend",
          (it.divider ? "<li><hr class='dropdown-divider'></li>" : "") +
          "<li><h6 class='dropdown-header'>" + escapeHtml(it.header) + "</h6></li>");
        return;
      }
      const li = document.createElement("li");
      li.innerHTML = "<a class='dropdown-item' href='#'></a>";
      const a = li.firstChild;
      a.textContent = it.label;
      a.dataset.key = it.key;
      if (it.title) a.title = it.title;
      a.addEventListener("click", e => { e.preventDefault(); (it.onClick || spec.onClick)(it.key); });
      menu.appendChild(li);
    });
    syncMenu(menu, spec);
  }

  function syncMenu(menu, spec) {
    menu.querySelectorAll(".dropdown-item:not(.action)").forEach(a => {
      const it = (spec.items || []).find(x => x.key === a.dataset.key && !x.header);
      const active = it && it.isActive ? it.isActive(a.dataset.key) : spec.isActive(a.dataset.key);
      a.classList.toggle("active", !!active);
    });
  }

  function toggleIn(list, key) {
    return list.includes(key) ? list.filter(x => x !== key) : list.concat([key]);
  }

  /* --------------------------------------------------------------------------
     createPlot
  -------------------------------------------------------------------------- */
  Dashboard.createPlot = function (parentId, cfg) {

    const parent = document.getElementById(parentId);
    if (!parent) return;

    const dataset = window[cfg.dataset];
    const signalinfo = window[cfg.signalinfo] || {};
    const lipidinfo = cfg.lipidinfo ? (window[cfg.lipidinfo] || {}) : null;
    const groups = window.groups || {};
    const samples = window.samples || {};
    const isEIC = !!lipidinfo;

    if (!dataset || !Object.keys(dataset).length) {
      parent.innerHTML = "<div class='alert alert-warning'>No data for this plot. " +
        "Run the html step after the preprocessing to export them.</div>";
      return;
    }
    const modes = Object.keys(dataset);
    const controls = cfg.controls || [];

    /* ---- state ---- */
    const rtoptions = intersect(["rt", "rtcorr"], Object.keys(signalinfo));
    const signaloptions = intersect(cfg.signaloptions || [], Object.keys(signalinfo));
    const state = {
      mode: modes[0],
      groups: Object.keys(groups),
      colorby: cfg.colorby || "grouped",
      colormap: "Oslo",
      rts: intersect(cfg.rts || ["rt"], rtoptions),
      signals: isEIC ? [] : intersect(cfg.signals || ["tic"], signaloptions),
      highlight: null
    };
    if (!state.rts.length) state.rts = rtoptions.slice(0, 1);

    function issOfMode(mode) {
      const info = (lipidinfo && lipidinfo[mode]) || {};
      return Object.keys(info).sort((a, b) => (info[a].rt || 0) - (info[b].rt || 0));
    }
    if (isEIC) state.signals = issOfMode(state.mode).slice(0, 1);

    /* ---- DOM: plot navbar + plot ---- */
    const root = document.createElement("div");
    root.className = "mb-4";
    root.innerHTML =
      "<nav class='navbar navbar-expand bg-body-tertiary border rounded-top plot-navbar px-2'>" +
      "<span class='navbar-brand fw-bold'></span>" +
      "<ul class='navbar-nav ms-auto flex-wrap'></ul></nav>" +
      "<div class='plotly-chart border border-top-0 rounded-bottom bg-white'></div>";
    parent.appendChild(root);
    root.querySelector(".navbar-brand").textContent = cfg.title || "";
    const navlist = root.querySelector(".navbar-nav");
    const plotDiv = root.querySelector(".plotly-chart");
    plotDiv.id = cfg.id || (parentId + "_plot");

    const menus = {};

    /* Mode (single) */
    function modeLabel(m) { return "Mode: " + m; }
    if (controls.includes("mode")) {
      menus.mode = dropdown(navlist, modeLabel(state.mode));
      menus.mode.spec = {
        items: modes.map(m => ({key: m, label: m})),
        isActive: k => k === state.mode,
        onClick: k => {
          if (k === state.mode) return;
          state.mode = k;
          state.highlight = null;
          menus.mode.toggle.textContent = modeLabel(k);
          if (isEIC) {
            // keep the selected internal standards that the new mode also has
            const iss = issOfMode(k);
            const keep = intersect(state.signals, iss);
            state.signals = keep.length ? keep : iss.slice(0, 1);
            if (menus.iss) buildIssMenu();
          }
          syncMenu(menus.mode.menu, menus.mode.spec);
          update();
        }
      };
      fillMenu(menus.mode.menu, menus.mode.spec);
    }

    /* Groups (multi) */
    if (controls.includes("groups")) {
      menus.groups = dropdown(navlist, "Groups");
      const allGroups = Object.keys(groups);
      menus.groups.spec = {
        actions: [
          {label: "All groups", fn: () => setGroups(allGroups.slice())},
          {label: "Study groups", fn: () => setGroups(allGroups.filter(g =>
            String(groups[g]["Sample type"] || "").toLowerCase() === "study"))},
          {label: "Clear groups", fn: () => setGroups([])}
        ],
        items: allGroups.map(g => ({key: g, label: g})),
        isActive: k => state.groups.includes(k),
        onClick: k => setGroups(toggleIn(state.groups, k))
      };
      fillMenu(menus.groups.menu, menus.groups.spec);
    }
    function setGroups(list) {
      state.groups = list;
      syncMenu(menus.groups.menu, menus.groups.spec);
      update();
    }

    /* Colour by (single) + colormap for run order */
    if (controls.includes("colorby")) {
      menus.colorby = dropdown(navlist, "Color by");
      const opts = [
        {key: "grouped", label: "Group (legend per group)"},
        {key: "group", label: "Group (legend per sample)"},
        {key: "sample", label: "Sample"},
        {key: "runorder", label: "Run order"},
        {key: "signal", label: isEIC ? "Internal standard" : "Signal"}
      ];
      const items = opts.map(o => ({key: o.key, label: o.label,
                                     isActive: k => state.colorby === k,
                                     onClick: k => { state.colorby = k; syncColor(); update(); }}));
      items.push({header: "Run order colormap", divider: true});
      Object.keys(COLORMAPS).forEach(name => items.push({
        key: "cmap:" + name, label: name,
        isActive: k => state.colormap === k.slice(5),
        onClick: k => { state.colormap = k.slice(5); state.colorby = "runorder"; syncColor(); update(); }
      }));
      menus.colorby.spec = {items: items, isActive: () => false};
      fillMenu(menus.colorby.menu, menus.colorby.spec);
    }
    function syncColor() { syncMenu(menus.colorby.menu, menus.colorby.spec); }

    /* Retention time: raw and/or corrected (multi) */
    if (controls.includes("rt") && rtoptions.length > 1) {
      menus.rt = dropdown(navlist, "Retention time");
      menus.rt.spec = {
        items: rtoptions.map(k => ({key: k, label: (signalinfo[k] && signalinfo[k].label) || k})),
        isActive: k => state.rts.includes(k),
        onClick: k => {
          state.rts = toggleIn(state.rts, k);
          syncMenu(menus.rt.menu, menus.rt.spec);
          update();
        }
      };
      fillMenu(menus.rt.menu, menus.rt.spec);
    }

    /* Signals (multi): TIC, RT deviation */
    if (controls.includes("signals") && signaloptions.length > 1) {
      menus.signals = dropdown(navlist, "Signals");
      menus.signals.spec = {
        items: signaloptions.map(k => ({key: k, label: signalinfo[k].label || k})),
        isActive: k => state.signals.includes(k),
        onClick: k => {
          state.signals = toggleIn(state.signals, k);
          syncMenu(menus.signals.menu, menus.signals.spec);
          update();
        }
      };
      fillMenu(menus.signals.menu, menus.signals.spec);
    }

    /* Internal standards (multi), per mode, sorted on retention time */
    function buildIssMenu() {
      const info = (lipidinfo && lipidinfo[state.mode]) || {};
      const iss = issOfMode(state.mode);
      menus.iss.spec = {
        actions: [
          {label: "All internal standards", fn: () => setIss(iss.slice())},
          {label: "Clear", fn: () => setIss([])}
        ],
        items: iss.map(k => ({key: k, label: k,
                              title: "m/z " + Number(info[k].mz).toFixed(4) +
                                     ", RT " + Number(info[k].rt).toFixed(0) + " s"})),
        isActive: k => state.signals.includes(k),
        onClick: k => setIss(toggleIn(state.signals, k))
      };
      fillMenu(menus.iss.menu, menus.iss.spec);
    }
    function setIss(list) {
      // keep the retention time order of the menu
      const order = issOfMode(state.mode);
      state.signals = order.filter(k => list.includes(k));
      syncMenu(menus.iss.menu, menus.iss.spec);
      update();
    }
    if (controls.includes("iss") && isEIC) {
      menus.iss = dropdown(navlist, "Internal standards");
      buildIssMenu();
    }

    /* ---- traces ---- */
    function xy(item, signal, rt) {
      if (isEIC) {
        const s = item.lipids && item.lipids[signal];
        if (!s || !s.y || !s[rt]) return null;
        return {x: s[rt], y: s.y};
      }
      const x = (signal === "rtdev") ? item.rt : item[rt];
      if (!x || !item[signal]) return null;
      return {x: x, y: item[signal]};
    }

    function buildTraces() {
      const data = dataset[state.mode] || [];
      // one stacked y axis per (signal, retention time); the deviation only against raw RT
      const combos = [];
      state.signals.forEach(sig => {
        const rts = (sig === "rtdev") ? intersect(["rt"], rtoptions) : state.rts;
        rts.forEach(rt => combos.push({signal: sig, rt: rt}));
      });

      const runorders = data.map(d => d.runorder).filter(v => isFinite(v));
      const minRun = runorders.length ? Math.min(...runorders) : 0;
      const maxRun = runorders.length ? Math.max(...runorders) : 1;
      const groupKeys = Object.keys(groups);
      const sampleKeys = Object.keys(samples);

      const traces = [];
      const seen = new Set();
      data.forEach(item => {
        const gname = item["Group name"];
        if (!state.groups.includes(gname)) return;
        const sname = item["Sample name"];

        combos.forEach((c, ci) => {
          const d = xy(item, c.signal, c.rt);
          if (!d) return;
          let color;
          switch (state.colorby) {
            case "grouped":
            case "group":    color = categoricalColor(groupKeys.indexOf(gname)); break;
            case "sample":   color = categoricalColor(sampleKeys.indexOf(sname)); break;
            case "runorder": color = colormapColor(item.runorder, state.colormap, minRun, maxRun); break;
            case "signal":   color = categoricalColor(ci); break;
            default:         color = "#000000";
          }
          const legendgroup = (state.colorby === "grouped") ? gname :
                              (state.colorby === "signal") ? c.signal + c.rt : sname;
          const name = (state.colorby === "grouped") ? gname :
                       (state.colorby === "signal") ?
                         (isEIC ? c.signal : signalinfo[c.signal].label) +
                         (state.rts.length > 1 && c.signal !== "rtdev" ? " (" + RTLABEL[c.rt] + ")" : "") :
                       sname;
          // legend in the order of the groups / samples (sampledata.js), not of the data
          const rank = (state.colorby === "grouped") ? groupKeys.indexOf(gname) :
                       (state.colorby === "signal") ? ci :
                       (state.colorby === "runorder") ? item.runorder :
                       groupKeys.indexOf(gname) * 10000 + sampleKeys.indexOf(sname);
          traces.push({
            x: d.x, y: d.y, type: "scatter", mode: "lines",
            name: name, legendgroup: legendgroup, legendrank: 1000 + rank,
            showlegend: !seen.has(legendgroup),
            line: {color: color, width: 1.5},
            xaxis: xaxisName(combos, ci),
            yaxis: ci === 0 ? "y" : "y" + (ci + 1),
            customdata: [sname],
            meta: {sample: sname},
            hovertemplate:
              "<b>" + escapeHtml(sname) + "</b><br>" +
              "Group: " + escapeHtml(gname) + "<br>" +
              "File: " + escapeHtml(item.File) + "<br>" +
              "Run order: " + item.runorder +
              (item.timestamp ? " (" + item.timestamp + ")" : "") + "<br>" +
              (isEIC ? escapeHtml(c.signal) : signalinfo[c.signal].label) + "<br>" +
              RTLABEL[c.signal === "rtdev" ? "rt" : c.rt] + ": %{x:.1f} s<br>" +
              (c.signal === "rtdev" ? "Deviation: %{y:.2f} s" : "Intensity: %{y:.4s}") +
              "<extra></extra>"
          });
          seen.add(legendgroup);
        });
      });

      // colour bar for the run order
      if (state.colorby === "runorder" && traces.length) {
        const scale = COLORMAPS[state.colormap] || COLORMAPS["Oslo"];
        traces.push({
          x: [null], y: [null], type: "scatter", mode: "markers", showlegend: false,
          hoverinfo: "skip",
          marker: {colorscale: scale, cmin: minRun, cmax: maxRun, color: [minRun], showscale: true,
                   colorbar: {title: {text: "Run order", side: "right"}, orientation: "h",
                              thickness: 10, len: 0.35, x: 1, xanchor: "right",
                              y: 1.01, yanchor: "bottom"}}
        });
      }
      return {traces: traces, combos: combos};
    }

    // x axis of combination i: shared by all for TICs; one per internal standard for EICs
    // (raw and corrected retention time of one standard share it)
    function xaxisName(combos, i) {
      if (!isEIC) return "x";
      const j = combos.findIndex(c => c.signal === combos[i].signal);
      return j === 0 ? "x" : "x" + (j + 1);
    }

    function buildLayout(combos, height) {
      const N = combos.length;
      const margin = {l: 70, r: 20, t: state.colorby === "runorder" ? 50 : 20, b: 50};
      // gap between the plots in pixels (room for the tick labels of each x axis of the EICs),
      // as a fraction of the plot area; a fixed fraction became negative heights with many plots
      const gapPx = isEIC ? 45 : 20;
      const gap = N > 1 ? gapPx / Math.max(height - margin.t - margin.b, 1) : 0;
      const layout = {
        uirevision: plotDiv.id + "|" + state.mode + "|" +
                    combos.map(c => c.signal + c.rt).join(","),
        hovermode: "closest",
        margin: margin,
        shapes: [],
        legend: {
          title: {text: state.colorby === "grouped" ? "Group" :
                        state.colorby === "signal" ? (isEIC ? "Internal standard" : "Signal") : "Sample"},
          itemdoubleclick: "toggleothers"
        },
        annotations: []
      };
      const rtsUsed = Array.from(new Set(combos.map(c => c.signal === "rtdev" ? "rt" : c.rt)));
      const xtitle = rtsUsed.length === 1 ?
        ((signalinfo[rtsUsed[0]] && signalinfo[rtsUsed[0]].label) || "Retention time [s]") :
        "Retention time [s]";
      combos.forEach((c, i) => {
        const xa = xaxisName(combos, i);
        // anchored to the lowest plot that uses this x axis
        let last = i;
        combos.forEach((d, k) => { if (xaxisName(combos, k) === xa) last = k; });
        layout["xaxis" + xa.slice(1)] = {
          anchor: last === 0 ? "y" : "y" + (last + 1), domain: [0, 1],
          title: {text: last === N - 1 ? xtitle : ""}
        };
      });
      combos.forEach((c, i) => {
        const axis = i === 0 ? "yaxis" : "yaxis" + (i + 1);
        // equal heights, a gap between the plots
        const h = Math.max((1 - gap * (N - 1)) / N, 0.001);
        const top = 1 - i * (h + gap);
        const bottom = Math.max(0, top - h);
        layout[axis] = {domain: [bottom, top], anchor: xaxisName(combos, i),
                        exponentformat: "e", showexponent: "all", zeroline: false};
        let label = isEIC ? c.signal : signalinfo[c.signal].label;
        if (state.rts.length > 1 && c.signal !== "rtdev") label += " (" + RTLABEL[c.rt] + ")";
        if (isEIC && lipidinfo[state.mode] && lipidinfo[state.mode][c.signal]) {
          label += "  m/z " + Number(lipidinfo[state.mode][c.signal].mz).toFixed(4);
        }
        layout.annotations.push({
          xref: "paper", yref: "paper", x: 0.005, y: top, xanchor: "left", yanchor: "top",
          text: escapeHtml(label), showarrow: false, bgcolor: "rgba(255,255,255,0.7)"
        });
        if (isEIC && lipidinfo[state.mode] && lipidinfo[state.mode][c.signal]) {
          const rtdb = lipidinfo[state.mode][c.signal].rt;
          if (isFinite(rtdb)) {
            const yref = (i === 0 ? "y" : "y" + (i + 1)) + " domain";
            layout.shapes.push({
              type: "line", xref: xaxisName(combos, i), yref: yref, x0: rtdb, x1: rtdb, y0: 0, y1: 1,
              line: {color: "#6c757d", width: 1, dash: "dot"}
            });
            layout.annotations.push({
              xref: xaxisName(combos, i), yref: yref, x: rtdb, y: 0, xanchor: "left", yanchor: "bottom",
              text: " RT database", showarrow: false, font: {size: 10, color: "#6c757d"}
            });
          }
        }
      });
      return layout;
    }

    /* ---- highlight a sample by clicking one of its lines ---- */
    function applyHighlight() {
      if (!plotDiv.data) return;
      const n = plotDiv.data.length;
      const idx = Array.from({length: n}, (_, i) => i);
      const width = [], opacity = [];
      plotDiv.data.forEach(tr => {
        const s = tr.meta && tr.meta.sample;
        const hi = state.highlight === null || s === state.highlight;
        width.push(state.highlight !== null && hi && s ? 4 : 1.5);
        opacity.push(hi ? 1 : 0.2);
      });
      Plotly.restyle(plotDiv, {"line.width": width, "opacity": opacity}, idx);
    }

    function message(text) {
      let w = root.querySelector(".dashboard-warning");
      if (!text) {
        if (w) w.remove();
        plotDiv.style.display = "";
        return;
      }
      if (!w) {
        w = document.createElement("div");
        w.className = "alert alert-warning m-2 dashboard-warning";
        root.insertBefore(w, plotDiv);
      }
      w.textContent = text;
      plotDiv.style.display = "none";
    }

    let initialised = false;
    let busy = false;      // a Plotly.react is running: a new one waits until it is done
    let pending = false;
    function update() {
      if (busy) { pending = true; return; }
      if (!state.groups.length) return message("Select at least one group.");
      if (!state.signals.length) return message(isEIC ? "Select at least one internal standard." :
                                                        "Select at least one signal.");
      if (!state.rts.length) return message("Select at least one retention time.");
      const built = buildTraces();
      if (!built.traces.length) return message("No data for these settings.");
      message(null);

      const N = built.combos.length;
      const height = Math.max(window.innerHeight - 230, 450, N * 170);
      plotDiv.style.height = height + "px";
      const layout = buildLayout(built.combos, height);
      const config = {responsive: true, displaylogo: false,
                      toImageButtonOptions: {filename: (cfg.id || "plot") + "_" + state.mode}};

      busy = true;
      Plotly.react(plotDiv, built.traces, layout, config).then(() => {
        busy = false;
        if (pending) { pending = false; update(); return; }
        if (state.highlight !== null) applyHighlight();
        if (!initialised) {
          initialised = true;
          plotDiv.on("plotly_click", ev => {
            const tr = ev && ev.points && ev.points[0] && ev.points[0].data;
            const s = tr && tr.meta && tr.meta.sample;
            state.highlight = (!s || state.highlight === s) ? null : s;
            applyHighlight();
          });
          plotDiv.on("plotly_doubleclick", () => {
            if (state.highlight !== null) { state.highlight = null; applyHighlight(); }
          });
        }
      }).catch(e => {
        busy = false;
        console.error("Dashboard: plotting failed", e);
        message("Plotting failed: " + e);
      });
    }

    update();
    window.addEventListener("resize", () => { try { Plotly.Plots.resize(plotDiv); } catch (e) {} });
  };

})();
