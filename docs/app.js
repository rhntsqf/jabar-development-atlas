/* Atlas Pembangunan Jawa Barat — app.js
   Data: window.ATLAS (data/atlas.js, dibuat oleh R/06_export_web.R) */
(() => {
"use strict";
const A = window.ATLAS;
if (!A) { document.body.insertAdjacentHTML("afterbegin", "<p style='padding:2em'>data/atlas.js tidak ditemukan. Jalankan R/06_export_web.R.</p>"); return; }

// ---------------------------------------------------------------- helpers
const loc = d3.formatLocale({ decimal: ",", thousands: ".", grouping: [3], currency: ["Rp", ""] });
const nf = d => loc.format(`,.${d}f`);
const REDUCED = window.matchMedia("(prefers-reduced-motion: reduce)").matches;
const C = { paper: "#F1F3EE", paper2: "#E6E9E1", ink: "#1B2230", ink2: "#4A5363", ink3: "#7C8493", rule: "#CDD2C7",
  indigo: "#26357A", chili: "#B83A2A", paddy: "#4F7D45", turmeric: "#E0A21C" };
const SEQ = {
  bad: d3.interpolateRgbBasis(["#ECEEE6", "#E8B9A4", "#C9573F", "#8E2A1F", "#4F1610"]),
  good: d3.interpolateRgbBasis(["#ECEEE6", "#B5CFCB", "#5F93A0", "#33528A", "#1C2766"]),
  neutral: d3.interpolateRgbBasis(["#ECEEE6", "#B9BEC6", "#6D7585", "#1B2230"])
};
const GROUP_COL = {
  tipologi: { K2: C.indigo, K1a: "#9C6B2F", K1b: C.paddy, K1c: "#6FA3A0" },
  lintasan: { T1: "#9BA2AE", T2: "#3F7CAC", T3: C.paddy },
  skater: { R1: "#C3C9BC", R2: C.indigo, R3: "#6FA3A0" }
};
const LISA_COL = { HH: C.chili, LL: C.indigo, HL: "#E6A898", LH: "#9DA8D4", ns: "#E1E4DB" };
const LISA_LBL = { HH: "Hot spot (tinggi–tinggi)", LL: "Cold spot (rendah–rendah)", HL: "Tinggi di antara rendah", LH: "Rendah di antara tinggi", ns: "Tidak signifikan" };
const VAR_SHORT = { uhh: "UHH", hls: "HLS", rls: "RLS", pengeluaran: "Pengeluaran", pdrb_kapita: "PDRB/kap", p0: "Kemiskinan",
  gini: "Gini", tpt: "TPT", tpak: "TPAK", kepadatan: "Kepadatan" };

const regions = A.regions;
const R = Object.fromEntries(regions.map(r => [r.kode, r]));
const IND = Object.fromEntries(A.indicators.map(i => [i.var, i]));
const val = (k, v, y) => { const s = A.panel[k] && A.panel[k][v]; return s && s[y] != null ? s[y] : null; };
const yearsOf = v => [...new Set(regions.flatMap(r => Object.keys((A.panel[r.kode] || {})[v] || {})))].map(Number).sort((a, b) => a - b);
const fmtV = (x, v) => x == null ? "–" : nf(IND[v].digits)(x);
const unitV = v => IND[v].unit ? ` ${IND[v].unit}` : "";
const ym = s => d3.timeParse("%Y-%m")(s);
const short = n => n.replace(/^Kota /, "Kt. ");

// tooltip
const tip = document.getElementById("tip");
function showTip(ev, html) {
  tip.innerHTML = html; tip.hidden = false;
  const w = tip.offsetWidth, h = tip.offsetHeight;
  let x = ev.clientX + 14, y = ev.clientY + 14;
  if (x + w > innerWidth - 8) x = ev.clientX - w - 14;
  if (y + h > innerHeight - 8) y = ev.clientY - h - 14;
  tip.style.left = x + "px"; tip.style.top = y + "px";
}
const hideTip = () => { tip.hidden = true; };
// geser label akhir garis agar tidak bertumpuk (jarak minimum dalam px)
function dodge(items, gap = 13) {
  items.sort((a, b) => a.y - b.y);
  for (let i = 1; i < items.length; i++) if (items[i].y - items[i - 1].y < gap) items[i].y = items[i - 1].y + gap;
  return items;
}

// ---------------------------------------------------------------- geometry
// d3 butuh cincin luar searah jarum jam; GeoJSON umumnya berlawanan -> rewind
function rewind(fc) {
  const area = ring => d3.sum(d3.pairs(ring), ([a, b]) => a[0] * b[1] - b[0] * a[1]);
  fc.features = fc.features.filter(f => f.geometry);
  fc.features.forEach(f => {
    // normalisasi: Polygon / MultiPolygon / GeometryCollection -> MultiPolygon
    const toPolys = g => g.type === "Polygon" ? [g.coordinates] : g.type === "MultiPolygon" ? g.coordinates
      : g.type === "GeometryCollection" ? g.geometries.flatMap(toPolys) : [];
    const polys = toPolys(f.geometry);
    f.geometry = { type: "MultiPolygon", coordinates: polys };
    polys.forEach(poly => poly.forEach((ring, i) => {
      const ccw = area(ring) > 0;
      if ((i === 0 && ccw) || (i > 0 && !ccw)) ring.reverse();
    }));
  });
  return fc;
}
const GEO = rewind(A.geo);
const LAND = GEO.features.filter(f => f.properties.kode !== "air");
const WATER = GEO.features.filter(f => f.properties.kode === "air");

// Reusable choropleth
function makeMap(el, opts = {}) {
  const node = typeof el === "string" ? document.getElementById(el) : el;
  const svg = d3.select(node).append("svg");
  const gLand = svg.append("g"), gWater = svg.append("g"), gLbl = svg.append("g");
  let fill = () => C.paper2, tipHtml = null, onClick = null, sel = null, dimFn = () => false, labels = [];
  const proj = d3.geoMercator(), path = d3.geoPath(proj);
  const land = gLand.selectAll("path").data(LAND).join("path").attr("class", "region")
    .attr("tabindex", opts.focusable ? 0 : null)
    .attr("aria-label", d => d.properties.nama)
    .on("mousemove", (ev, d) => tipHtml && showTip(ev, tipHtml(d.properties.kode)))
    .on("mouseleave", hideTip)
    .on("click", (ev, d) => onClick && onClick(d.properties.kode))
    .on("keydown", (ev, d) => { if (onClick && (ev.key === "Enter" || ev.key === " ")) { ev.preventDefault(); onClick(d.properties.kode); } });
  gWater.selectAll("path").data(WATER).join("path").attr("class", "water");
  function size() {
    const w = node.clientWidth, h = node.clientHeight || 480;
    svg.attr("viewBox", `0 0 ${w} ${h}`);
    proj.fitExtent([[6, 6], [w - 6, h - 6]], { type: "FeatureCollection", features: LAND });
    land.attr("d", path); gWater.selectAll("path").attr("d", path);
    drawLabels();
  }
  function drawLabels() {
    gLbl.selectAll("text").data(labels, d => d).join("text").attr("class", "lbl")
      .attr("text-anchor", "middle")
      .attr("transform", k => { const f = LAND.find(x => x.properties.kode === k); const c = path.centroid(f); return `translate(${c})`; })
      .text(k => short(R[k].nama));
  }
  const api = {
    fill(fn, animate = true) { fill = fn; (animate && !REDUCED ? land.transition().duration(450) : land).attr("fill", d => fill(d.properties.kode)); return api; },
    tip(fn) { tipHtml = fn; return api; },
    click(fn) { onClick = fn; return api; },
    select(k) { sel = k; land.classed("sel", d => d.properties.kode === sel); if (sel) land.filter(d => d.properties.kode === sel).raise(); return api; },
    dim(fn) { dimFn = fn; land.classed("dim", d => dimFn(d.properties.kode)); return api; },
    labels(ks) { labels = ks; drawLabels(); return api; },
    resize: size
  };
  size();
  land.attr("fill", d => fill(d.properties.kode));
  new ResizeObserver(() => size()).observe(node);
  return api;
}

const tickDigits = range => range >= 20 ? 0 : range >= 2 ? 1 : range >= 0.2 ? 2 : 3;
// Continuous legend
function legendRamp(el, scale, interp, v, title) {
  const node = document.getElementById(el); node.innerHTML = "";
  const w = Math.min(node.clientWidth || 300, 340), h = 10;
  const svg = d3.select(node).append("svg").attr("width", w).attr("height", 40);
  const id = "g" + Math.random().toString(36).slice(2);
  const grad = svg.append("defs").append("linearGradient").attr("id", id);
  d3.range(0, 1.01, 0.1).forEach(t => grad.append("stop").attr("offset", t).attr("stop-color", interp(t)));
  svg.append("rect").attr("y", 14).attr("width", w).attr("height", h).attr("fill", `url(#${id})`);
  const [a, b] = scale.domain();
  const x = d3.scaleLinear().domain([a, b]).range([0, w]);
  const isLog = IND[v] && IND[v].log;
  const ticks = isLog ? x.ticks(4) : x.ticks(5);
  svg.append("g").attr("transform", `translate(0,${14 + h})`).attr("class", "axis")
    .call(d3.axisBottom(x).tickValues(ticks).tickSize(4).tickFormat(t => isLog ? nf(0)(Math.pow(10, t)) : nf(tickDigits(b - a))(t)))
    .call(g => g.select(".domain").remove());
  svg.append("text").attr("y", 9).attr("class", "anno").text(title);
}
function legendCat(el, entries) {
  document.getElementById(el).innerHTML = entries.map(([c, l]) => `<span><i style="background:${c}"></i>${l}</span>`).join("");
}

function colorFor(v) {
  const info = IND[v], tr = info.log ? Math.log10 : (x => x);
  const all = regions.flatMap(r => Object.values((A.panel[r.kode] || {})[v] || {})).map(tr);
  const dom = d3.extent(all);
  const interp = info.good === null ? SEQ.neutral : info.good ? SEQ.good : SEQ.bad;
  const sc = d3.scaleSequential(interp).domain(dom);
  return { fn: x => x == null ? "#ddd" : sc(tr(x)), scale: sc, interp, tr };
}

// ---------------------------------------------------------------- HERO
(function hero() {
  const years = yearsOf("p0");
  const m = makeMap("hero-map");
  const col = colorFor("p0");
  legendRamp("hero-legend", col.scale, col.interp, "p0", "Penduduk miskin (%)");
  const moran = A.moran.filter(d => d.var === "p0").sort((a, b) => a.tahun - b.tahun);
  const mi = Object.fromEntries(moran.map(d => [d.tahun, d.I]));
  document.getElementById("mi-start").textContent = nf(2)(mi[years[0]]);
  document.getElementById("mi-end").textContent = nf(2)(mi[years[years.length - 1]]);

  // sparkline Moran's I
  const sv = d3.select("#hero-spark"), W = 220, H = 56;
  sv.attr("viewBox", `0 0 ${W} ${H}`);
  const x = d3.scaleLinear().domain(d3.extent(moran, d => d.tahun)).range([4, W - 40]);
  const y = d3.scaleLinear().domain([0.35, 0.55]).range([H - 14, 6]);
  sv.append("path").datum(moran).attr("fill", "none").attr("stroke", C.ink3).attr("stroke-width", 1.4)
    .attr("d", d3.line().x(d => x(d.tahun)).y(d => y(d.I)));
  const dot = sv.append("circle").attr("r", 4).attr("fill", C.chili);
  const lab = sv.append("text").attr("class", "anno").attr("dy", 4);
  sv.append("text").attr("class", "anno").attr("x", 4).attr("y", H - 1).text("Moran's I");

  const yearEl = document.getElementById("hero-year");
  m.tip(k => `<b>${R[k].nama}</b><br>Penduduk miskin ${yearEl.textContent}: ${fmtV(val(k, "p0", yearEl.textContent), "p0")}%`);
  function show(yr) {
    yearEl.textContent = yr;
    m.fill(k => col.fn(val(k, "p0", yr)));
    dot.attr("cx", x(yr)).attr("cy", y(mi[yr]));
    lab.attr("x", x(yr) + 8).attr("y", y(mi[yr])).text(nf(2)(mi[yr]));
  }
  let timer = null;
  function play() {
    if (timer) timer.stop();
    if (REDUCED) { show(years[years.length - 1]); return; }
    let i = 0; show(years[0]);
    timer = d3.interval(() => { i++; if (i >= years.length) { timer.stop(); return; } show(years[i]); }, 650);
  }
  document.getElementById("hero-replay").addEventListener("click", play);
  show(years[0]);
  setTimeout(play, 700);
})();

// ---------------------------------------------------------------- STORY
(function story() {
  const m = makeMap("story-map");
  const persist = Object.fromEntries(A.persist.map(d => [d.kode, d]));
  const typCol = GROUP_COL.tipologi;
  const states = {
    belt() {
      const red = d3.scaleSequential(SEQ.bad).domain([0, 15]);
      m.dim(() => false).fill(k => { const p = persist[k]; if (!p) return "#E1E4DB"; return p.hh ? red(p.hh) : d3.interpolateRgb("#E1E4DB", C.indigo)(p.ll / 12); })
        .tip(k => { const p = persist[k]; return `<b>${R[k].nama}</b><br>${p ? `Hot spot ${p.hh} tahun · cold spot ${p.ll} tahun` : "Tidak pernah hot atau cold spot"}`; })
        .labels(["3209", "3210", "3212", "3211", "3201", "3275"]);
      legendCat("story-legend", [[red(12), "Hot spot 12 tahun"], [red(5), "Hot spot 5 tahun"], [red(2), "Hot spot 2 tahun"], [C.indigo, "Cold spot 12 tahun"]]);
      document.getElementById("story-legend").classList.add("legend-cat");
    },
    industry() {
      m.fill(k => typCol[R[k].tipologi]).dim(k => !["K1a", "K2"].includes(R[k].tipologi))
        .tip(k => `<b>${R[k].nama}</b><br>${R[k].tipologi_nama}<br>PDRB per kapita 2025: Rp${fmtV(val(k, "pdrb_kapita", "2025") / 1000, "ipm")} juta<br>Penduduk miskin 2025: ${fmtV(val(k, "p0", "2025"), "p0")}%`)
        .labels(["3201", "3214", "3215", "3216", "3278", "3279"]);
      legendCat("story-legend", Object.entries(typCol).map(([g, c]) => [c, regions.find(r => r.tipologi === g).tipologi_nama]));
    },
    jobs() {
      const L = A.lisa["tpt|2025"] || {};
      m.dim(() => false).fill(k => LISA_COL[(L[k] || ["ns"])[0]])
        .tip(k => `<b>${R[k].nama}</b><br>TPT 2025: ${fmtV(val(k, "tpt", "2025"), "tpt")}%<br>${LISA_LBL[(L[k] || ["ns"])[0]]}`)
        .labels(["3201", "3215", "3216", "3206", "3207", "3218"]);
      legendCat("story-legend", ["HH", "LL", "HL", "LH", "ns"].map(c => [LISA_COL[c], LISA_LBL[c]]));
    }
  };
  states.belt();
  const steps = [...document.querySelectorAll(".step")];
  const io = new IntersectionObserver(es => {
    es.forEach(e => {
      if (!e.isIntersecting) return;
      steps.forEach(s => s.classList.toggle("active", s === e.target));
      states[e.target.dataset.step]();
    });
  }, { rootMargin: "-45% 0px -45% 0px" });
  steps.forEach(s => io.observe(s));
  steps[0].classList.add("active");
})();

// ---------------------------------------------------------------- TABS
const tabs = [...document.querySelectorAll(".tabs button")];
const panels = [...document.querySelectorAll(".panel")];
const inited = {};
function openTab(id) {
  tabs.forEach(t => t.setAttribute("aria-selected", t.dataset.tab === id));
  panels.forEach(p => { p.hidden = p.dataset.panel !== id; });
  if (!inited[id]) { inited[id] = true; INIT[id](); }
}
tabs.forEach((t, i) => {
  t.addEventListener("click", () => openTab(t.dataset.tab));
  t.addEventListener("keydown", ev => {
    if (ev.key !== "ArrowRight" && ev.key !== "ArrowLeft") return;
    const n = tabs[(i + (ev.key === "ArrowRight" ? 1 : tabs.length - 1)) % tabs.length]; n.focus(); openTab(n.dataset.tab);
  });
});
function segGroup(id, attr, cb) {
  const btns = [...document.querySelectorAll(`#${id} button`)];
  btns.forEach(b => b.addEventListener("click", () => {
    btns.forEach(x => x.setAttribute("aria-checked", x === b)); cb(b.dataset[attr]);
  }));
}
// chart scaffold
function frame(id, m = { t: 14, r: 16, b: 30, l: 44 }) {
  const node = document.getElementById(id); node.innerHTML = "";
  const W = node.clientWidth || 500, H = node.clientHeight || 260;
  const svg = d3.select(node).attr("viewBox", `0 0 ${W} ${H}`);
  return { svg, g: svg.append("g").attr("transform", `translate(${m.l},${m.t})`), w: W - m.l - m.r, h: H - m.t - m.b };
}
const fmtYear = d3.format("d");

// ---------------------------------------------------------------- INIT per tab
const INIT = {};
let selKode = "3209"; // Cirebon: anggota sabuk kemiskinan

// ----- Indikator
INIT.ind = function () {
  const selVar = document.getElementById("ind-var"), slider = document.getElementById("ind-yr"), out = document.getElementById("ind-yr-out");
  selVar.innerHTML = A.indicators.map(i => `<option value="${i.var}">${i.label}</option>`).join("");
  selVar.value = "p0";
  const m = makeMap("ind-map", { focusable: true });
  let v = "p0", yr = 2025, col;
  const pick = k => { selKode = k; m.select(k); detail(); strip(); };
  m.click(pick);
  m.tip(k => `<b>${R[k].nama}</b><br>${IND[v].label} ${yr}: ${fmtV(val(k, v, yr), v)}${unitV(v)}`);

  function setVar(nv) {
    v = nv; col = colorFor(v);
    const ys = yearsOf(v); slider.min = ys[0]; slider.max = ys[ys.length - 1];
    if (yr < ys[0] || yr > ys[ys.length - 1]) yr = Math.min(ys[ys.length - 1], 2025);
    slider.value = yr;
    legendRamp("ind-legend", col.scale, col.interp, v, `${IND[v].label}${IND[v].unit ? " (" + IND[v].unit + ")" : ""}`);
    draw(); detail();
  }
  function draw() {
    out.textContent = yr;
    m.fill(k => col.fn(val(k, v, yr))).select(selKode);
    strip();
  }
  function strip() {
    const { g, w, h } = frame("ind-strip", { t: 16, r: 12, b: 22, l: 12 });
    const data = regions.map(r => ({ k: r.kode, x: val(r.kode, v, yr) })).filter(d => d.x != null);
    const x = (IND[v].log ? d3.scaleLog() : d3.scaleLinear()).domain(d3.extent(data, d => d.x)).nice().range([0, w]);
    g.append("g").attr("class", "axis").attr("transform", `translate(0,${h})`).call(d3.axisBottom(x).ticks(6, IND[v].log ? "~s" : undefined).tickSize(3).tickFormat(t => nf(IND[v].digits > 2 ? 2 : (Math.abs(t) >= 100 ? 0 : 1))(t)));
    const prov = val("3200", v, yr);
    if (prov != null) {
      g.append("line").attr("x1", x(prov)).attr("x2", x(prov)).attr("y1", 0).attr("y2", h).attr("stroke", C.ink3).attr("stroke-dasharray", "3 3");
      g.append("text").attr("class", "anno").attr("x", x(prov) + 4).attr("y", -4).text("Jawa Barat");
    }
    g.selectAll("circle").data(data).join("circle")
      .attr("cx", d => x(d.x)).attr("cy", (d, i) => h / 2 + ((i % 3) - 1) * 9).attr("r", d => d.k === selKode ? 7 : 5)
      .attr("fill", d => col.fn(d.x)).attr("stroke", d => d.k === selKode ? C.ink : C.paper).attr("stroke-width", d => d.k === selKode ? 2 : 1)
      .style("cursor", "pointer")
      .on("mousemove", (ev, d) => showTip(ev, `<b>${R[d.k].nama}</b><br>${fmtV(d.x, v)}${unitV(v)}`)).on("mouseleave", hideTip)
      .on("click", (ev, d) => pick(d.k));
  }
  function detail() {
    const r = R[selKode];
    document.getElementById("ind-name").textContent = r.nama;
    document.getElementById("ind-chips").innerHTML =
      `<span class="chip"><i style="background:${GROUP_COL.tipologi[r.tipologi]}"></i>${r.tipologi_nama}</span>` +
      `<span class="chip"><i style="background:${GROUP_COL.lintasan[r.lintasan]}"></i>Lintasan: ${r.lintasan_nama}</span>`;
    // trend
    const { g, w, h } = frame("ind-trend", { t: 16, r: 92, b: 26, l: 46 });
    const ys = yearsOf(v);
    const band = ys.map(y => { const xs = regions.map(q => val(q.kode, v, y)).filter(z => z != null); return { y, lo: d3.min(xs), hi: d3.max(xs) }; });
    const own = ys.map(y => ({ y, v: val(selKode, v, y) })).filter(d => d.v != null);
    const prov = ys.map(y => ({ y, v: val("3200", v, y) })).filter(d => d.v != null);
    const x = d3.scaleLinear().domain(d3.extent(ys)).range([0, w]);
    const yS = (IND[v].log ? d3.scaleLog() : d3.scaleLinear()).domain([d3.min(band, d => d.lo), d3.max(band, d => d.hi)]).nice().range([h, 0]);
    g.append("g").attr("class", "axis grid").call(d3.axisLeft(yS).ticks(4, IND[v].log ? "~s" : undefined).tickSize(-w).tickFormat(t => nf(IND[v].digits > 2 ? 2 : (Math.abs(t) >= 100 ? 0 : 1))(t)));
    g.append("g").attr("class", "axis").attr("transform", `translate(0,${h})`).call(d3.axisBottom(x).ticks(Math.min(ys.length, 6)).tickFormat(fmtYear).tickSize(3));
    g.append("path").datum(band).attr("fill", C.paper2).attr("d", d3.area().x(d => x(d.y)).y0(d => yS(d.lo)).y1(d => yS(d.hi)));
    const line = d3.line().x(d => x(d.y)).y(d => yS(d.v));
    g.append("path").datum(prov).attr("fill", "none").attr("stroke", C.ink3).attr("stroke-width", 1.5).attr("stroke-dasharray", "4 3").attr("d", line);
    g.append("path").datum(own).attr("fill", "none").attr("stroke", C.ink).attr("stroke-width", 2.2).attr("d", line);
    g.selectAll("circle.o").data(own).join("circle").attr("class", "o").attr("cx", d => x(d.y)).attr("cy", d => yS(d.v)).attr("r", d => d.y == yr ? 4.5 : 2.5).attr("fill", C.ink);
    const endLbl = (d, t, c) => d && g.append("text").attr("class", "anno").attr("x", x(d.y) + 6).attr("y", yS(d.v) + 4).attr("fill", c).text(t);
    endLbl(own[own.length - 1], short(r.nama), C.ink);
    endLbl(prov[prov.length - 1], "Jawa Barat", C.ink3);
    g.append("text").attr("class", "anno").attr("x", 0).attr("y", -4).text(`${IND[v].label}${IND[v].unit ? " (" + IND[v].unit + ")" : ""}; area abu-abu = rentang 27 daerah`);
    // table
    const rows = A.indicators.map(i => {
      const ysI = yearsOf(i.var), y = ysI[ysI.length - 1];
      const xs = regions.map(q => ({ k: q.kode, x: val(q.kode, i.var, y) })).filter(d => d.x != null);
      const me = val(selKode, i.var, y);
      let rk = "–";
      if (i.good !== null && me != null) rk = 1 + xs.filter(d => i.good ? d.x > me : d.x < me).length + " / 27";
      return `<tr class="${i.var === v ? "hl" : ""}"><td>${i.label}</td><td class="num">${y}</td><td class="num">${fmtV(me, i.var)}${i.unit === "%" ? "%" : ""}</td><td class="num">${rk}</td></tr>`;
    }).join("");
    document.getElementById("ind-table").innerHTML = `<thead><tr><th>Indikator terbaru</th><th class="num">Tahun</th><th class="num">Nilai</th><th class="num">Peringkat</th></tr></thead><tbody>${rows}</tbody>`;
  }
  selVar.addEventListener("change", () => setVar(selVar.value));
  slider.addEventListener("input", () => { yr = +slider.value; draw(); detail(); });
  let t = null; const btn = document.getElementById("ind-play");
  btn.addEventListener("click", () => {
    if (t) { t.stop(); t = null; btn.textContent = "Putar"; return; }
    const ys = yearsOf(v); let i = 0; btn.textContent = "Berhenti";
    t = d3.interval(() => { yr = ys[i++]; slider.value = yr; draw(); detail(); if (i >= ys.length) { t.stop(); t = null; btn.textContent = "Putar"; } }, REDUCED ? 50 : 800);
  });
  setVar("p0");
};

// ----- Tipologi
INIT.typ = function () {
  const m = makeMap("typ-map", { focusable: true });
  let grp = "tipologi";
  const DESC = {
    tipologi: `<p><strong>Tipologi kondisi</strong> mengelompokkan daerah berdasarkan sepuluh indikator rata-rata 2023–2025.
      Tingkat pertama memisahkan inti metropolitan dari daerah lain dengan sangat jelas (silhouette 0,51; stabil saat di-bootstrap).
      Tingkat kedua membagi 19 daerah sisanya menjadi tiga.</p>
      <p>Inti metropolitan unggul di pendidikan dan pengeluaran tetapi paling timpang dan paling banyak menganggur.
      Perdesaan agraris paling miskin meski partisipasi kerjanya tertinggi. Transisi semi-urban punya pengangguran terendah.</p>`,
    lintasan: `<p><strong>Lintasan 2020–2025</strong> mengelompokkan daerah menurut perubahannya sejak 2020, bukan kondisinya.
      IPM naik sekitar 3 poin di semua kelompok; perbedaannya ada pada kecepatan kemiskinan turun dan pengangguran pulih dari pandemi.</p>
      <p>Strukturnya lemah (silhouette 0,29), jadi baca sebagai kecenderungan. Daerah yang mirip pada 2023–2025 tidak selalu menempuh jalan yang sama.</p>`,
    skater: `<p><strong>Regionalisasi SKATER</strong> memaksa setiap kelompok terdiri dari daerah yang bersebelahan.
      Hanya dua aglomerasi yang berdiri sendiri: Bekasi–Depok dan Bandung Raya. Sisanya membentuk satu hinterland.</p>
      <p>Syarat bersebelahan menurunkan kecocokan (R² dari 0,59 menjadi 0,39): kemiripan pembangunan di Jawa Barat tidak selalu mengikuti kedekatan geografis.</p>`
  };
  const nameOf = (g, r) => g === "tipologi" ? `${r.tipologi_nama} (${r.tipologi})` : g === "lintasan" ? `${r.lintasan_nama} (${r.lintasan})` : `${r.skater_nama} (${r.skater})`;
  function draw() {
    const cols = GROUP_COL[grp];
    m.fill(k => cols[R[k][grp]]).tip(k => `<b>${R[k].nama}</b><br>${nameOf(grp, R[k])}`);
    const groups = [...new Set(regions.map(r => r[grp]))].sort();
    legendCat("typ-legend", groups.map(gk => [cols[gk], nameOf(grp, regions.find(r => r[grp] === gk)) + ` · ${regions.filter(r => r[grp] === gk).length}`]));
    document.getElementById("typ-desc").innerHTML = DESC[grp];
    if (grp === "lintasan") trajectories(); else heat();
    table();
  }
  function heat() {
    const vars = ["uhh", "hls", "rls", "pengeluaran", "pdrb_kapita", "p0", "gini", "tpt", "tpak", "kepadatan"];
    const z = A.zprof[grp];
    const groups = [...new Set(z.map(d => d.grp))].sort();
    const { g, w, h } = frame("typ-chart", { t: 30, r: 8, b: 70, l: 132 });
    const gname = gk => { const r = regions.find(q => q[grp] === gk); return grp === "tipologi" ? r.tipologi_nama : grp === "skater" ? r.skater_nama : r.lintasan_nama; };
    const x = d3.scaleBand().domain(vars).range([0, w]).padding(0.06), y = d3.scaleBand().domain(groups).range([0, h]).padding(0.06);
    const c = d3.scaleDiverging(t => d3.interpolateRgbBasis([C.chili, "#F6F1EC", C.indigo])(t)).domain([-1.4, 0, 1.4]).clamp(true);
    g.selectAll("rect").data(z).join("rect").attr("x", d => x(d.var)).attr("y", d => y(d.grp)).attr("width", x.bandwidth()).attr("height", y.bandwidth()).attr("fill", d => c(d.z))
      .on("mousemove", (ev, d) => showTip(ev, `<b>${gname(d.grp)}</b><br>${VAR_SHORT[d.var]}: rata-rata z = ${nf(2)(d.z)}`)).on("mouseleave", hideTip);
    g.selectAll("text.v").data(z).join("text").attr("class", "anno").attr("text-anchor", "middle")
      .attr("x", d => x(d.var) + x.bandwidth() / 2).attr("y", d => y(d.grp) + y.bandwidth() / 2 + 4)
      .attr("fill", d => Math.abs(d.z) > 0.8 ? "#fff" : C.ink).text(d => nf(1)(d.z));
    g.append("g").attr("class", "axis").attr("transform", `translate(0,${h})`).call(d3.axisBottom(x).tickSize(0).tickFormat(d => VAR_SHORT[d]))
      .call(s => s.select(".domain").remove()).selectAll("text").attr("transform", "rotate(-35)").attr("text-anchor", "end").attr("dx", "-.4em").attr("dy", ".6em");
    g.append("g").attr("class", "axis").call(d3.axisLeft(y).tickSize(0).tickFormat(gname)).call(s => s.select(".domain").remove()).selectAll("text").style("font-weight", 600).style("fill", C.ink).style("font-size", "12.5px");
    g.append("text").attr("class", "anno").attr("y", -12).text("Rata-rata skor z per kelompok: biru di atas rata-rata provinsi, merah di bawah");
  }
  function trajectories() {
    const { g, w, h } = frame("typ-chart", { t: 24, r: 10, b: 24, l: 40 });
    const vars = [["ipm", "Perubahan IPM (poin)"], ["p0", "Perubahan kemiskinan (poin %)"], ["tpt", "Perubahan pengangguran (poin %)"]];
    const ys = [2020, 2021, 2022, 2023, 2024, 2025];
    const ph = (h - 2 * 22) / 3;
    vars.forEach(([v, lab], i) => {
      const gg = g.append("g").attr("transform", `translate(0,${i * (ph + 22)})`);
      const series = regions.map(r => ({ r, pts: ys.map(y => ({ y, d: val(r.kode, v, y) - val(r.kode, v, 2020) })) }));
      const x = d3.scaleLinear().domain([2020, 2025]).range([0, w]);
      const y = d3.scaleLinear().domain(d3.extent(series.flatMap(s => s.pts), d => d.d)).nice().range([ph, 0]);
      gg.append("g").attr("class", "axis grid").call(d3.axisLeft(y).ticks(3).tickSize(-w).tickFormat(nf(1)));
      if (i === 2) gg.append("g").attr("class", "axis").attr("transform", `translate(0,${ph})`).call(d3.axisBottom(x).ticks(6).tickFormat(fmtYear).tickSize(3));
      const line = d3.line().x(d => x(d.y)).y(d => y(d.d));
      gg.selectAll("path.s").data(series).join("path").attr("class", "s").attr("fill", "none")
        .attr("stroke", d => GROUP_COL.lintasan[d.r.lintasan]).attr("stroke-opacity", .35).attr("d", d => line(d.pts));
      d3.groups(series, s => s.r.lintasan).forEach(([gk, ss]) => {
        const mean = ys.map(yy => ({ y: yy, d: d3.mean(ss, s => s.pts.find(p => p.y === yy).d) }));
        gg.append("path").datum(mean).attr("fill", "none").attr("stroke", GROUP_COL.lintasan[gk]).attr("stroke-width", 3).attr("d", line);
      });
      gg.append("text").attr("class", "anno").attr("y", -6).text(lab);
    });
  }
  function table() {
    const vars = ["p0", "ipm", "rls", "pengeluaran", "pdrb_kapita", "gini", "tpt", "tpak"];
    const head = `<tr><th>Kabupaten/kota</th><th>Kelompok</th>${vars.map(v => `<th class="num">${VAR_SHORT[v] || IND[v].label}</th>`).join("")}</tr>`;
    const mean3 = (k, v) => d3.mean([2023, 2024, 2025], y => val(k, v, y));
    const rows = regions.slice().sort((a, b) => d3.ascending(a[grp], b[grp]) || d3.ascending(a.nama, b.nama)).map(r =>
      `<tr class="${r.kode === selKode ? "is-sel" : ""}"><td>${r.nama}</td><td><span class="chip"><i style="background:${GROUP_COL[grp][r[grp]]}"></i>${nameOf(grp, r)}</span></td>${vars.map(v => `<td class="num">${fmtV(mean3(r.kode, v), v)}</td>`).join("")}</tr>`).join("");
    document.getElementById("typ-table").innerHTML = `<caption class="hint" style="caption-side:top;text-align:left">Rata-rata 2023–2025. IPM pada kolom kedua tidak dipakai dalam klaster karena merupakan gabungan UHH, HLS, RLS, dan pengeluaran.</caption><thead>${head}</thead><tbody>${rows}</tbody>`;
  }
  VAR_SHORT.ipm = "IPM";
  m.click(k => { selKode = k; m.select(k); table(); });
  m.select(selKode);
  segGroup("typ-seg", "g", gk => { grp = gk; draw(); });
  draw();
};

// ----- Hot spot
INIT.hot = function () {
  const VARS = [["p0", "Kemiskinan"], ["ipm", "IPM"], ["tpt", "Pengangguran terbuka"], ["gini", "Rasio Gini"], ["pdrb_kapita", "PDRB per kapita"],
    ["d_p0", "Perubahan kemiskinan"], ["d_ipm", "Perubahan IPM"], ["d_tpt", "Perubahan pengangguran"]];
  const sv = document.getElementById("hot-var"), sp = document.getElementById("hot-per"), fdr = document.getElementById("hot-fdr");
  sv.innerHTML = VARS.map(([v, l]) => `<option value="${v}">${l}</option>`).join("");
  const m = makeMap("hot-map", { focusable: true });
  legendCat("hot-legend", ["HH", "LL", "HL", "LH", "ns"].map(c => [LISA_COL[c], LISA_LBL[c]]));
  const keys = Object.keys(A.lisa);
  function periods(v) { return keys.filter(k => k.split("|")[0] === v).map(k => k.split("|")[1]).sort(); }
  function setVar() {
    const ps = periods(sv.value);
    sp.innerHTML = ps.map(p => `<option>${p}</option>`).join("");
    sp.value = ps.includes("2025") ? "2025" : ps[ps.length - 1];
    draw(); moranChart();
  }
  function draw() {
    const L = A.lisa[`${sv.value}|${sp.value}`] || {};
    const cls = k => { const r = L[k]; if (!r) return "ns"; return fdr.checked && r[3] >= 0.05 ? "ns" : r[0]; };
    m.fill(k => LISA_COL[cls(k)]).tip(k => {
      const r = L[k]; if (!r) return `<b>${R[k].nama}</b>`;
      return `<b>${R[k].nama}</b><br>${LISA_LBL[cls(k)]}<br>I<sub>i</sub> = ${nf(2)(r[1])} · p = ${nf(3)(r[2])} · p FDR = ${nf(3)(r[3])}${r[4] != null ? `<br>Perubahan: ${nf(2)(r[4])}` : ""}`;
    });
  }
  function moranChart() {
    const base = sv.value.replace(/^d_/, "");
    const { g, w, h } = frame("hot-moran", { t: 12, r: 120, b: 26, l: 40 });
    const data = d3.groups(A.moran, d => d.var);
    const x = d3.scaleLinear().domain([2015, 2026]).range([0, w]);
    const y = d3.scaleLinear().domain([-0.1, 0.7]).range([h, 0]);
    g.append("g").attr("class", "axis grid").call(d3.axisLeft(y).ticks(5).tickSize(-w).tickFormat(nf(1)));
    g.append("g").attr("class", "axis").attr("transform", `translate(0,${h})`).call(d3.axisBottom(x).ticks(6).tickFormat(fmtYear).tickSize(3));
    g.append("line").attr("x1", 0).attr("x2", w).attr("y1", y(-1 / 26)).attr("y2", y(-1 / 26)).attr("stroke", C.ink3).attr("stroke-dasharray", "2 3");
    const line = d3.line().x(d => x(d.tahun)).y(d => y(d.I));
    const ends = [];
    data.sort((a, b) => (a[0] === base) - (b[0] === base)).forEach(([v, ds]) => {
      ds.sort((a, b) => a.tahun - b.tahun);
      const on = v === base, c = on ? C.chili : "#B4BAC2";
      g.append("path").datum(ds).attr("fill", "none").attr("stroke", c).attr("stroke-width", on ? 2.6 : 1.2).attr("d", line);
      g.selectAll(null).data(ds).join("circle").attr("cx", d => x(d.tahun)).attr("cy", d => y(d.I)).attr("r", on ? 3.6 : 2.2)
        .attr("fill", d => d.p < 0.05 ? c : C.paper).attr("stroke", c)
        .on("mousemove", (ev, d) => showTip(ev, `<b>${d.label}</b> ${d.tahun}<br>Moran's I = ${nf(3)(d.I)} · p = ${nf(4)(d.p)}`)).on("mouseleave", hideTip);
      const last = ds[ds.length - 1];
      ends.push({ x: x(last.tahun) + 6, y: y(last.I) + 4, c: on ? C.chili : C.ink3, on, t: last.label.replace(/ \(.*\)$/, "") });
    });
    dodge(ends).forEach(e => g.append("text").attr("class", "anno").attr("x", e.x).attr("y", e.y).attr("fill", e.c).style("font-weight", e.on ? 600 : 400).text(e.t));
    g.append("text").attr("class", "anno").attr("x", 4).attr("y", y(-1 / 26) - 5).text("tanpa autokorelasi");
    g.append("text").attr("class", "anno").attr("x", w).attr("y", h - 6).attr("text-anchor", "end").text("titik penuh: p < 0,05");
  }
  document.getElementById("hot-persist").innerHTML = `<thead><tr><th>Kabupaten/kota</th><th class="num">Hot spot</th><th class="num">Cold spot</th></tr></thead><tbody>${A.persist.map(d => `<tr><td>${d.nama}</td><td class="num">${d.hh}</td><td class="num">${d.ll}</td></tr>`).join("")}</tbody>`;
  sv.addEventListener("change", setVar); sp.addEventListener("change", draw); fdr.addEventListener("change", draw);
  setVar();
};

// ----- Konvergensi
INIT.conv = function () {
  let ind = "p0";
  function draw() {
    const pts = A.conv.filter(d => d.indikator === ind).map(d => ({ ...d, r: R[d.kode] }));
    const { g, w, h } = frame("conv-scatter", { t: 20, r: 20, b: 44, l: 58 });
    const xo = d3.scaleLog().domain(d3.extent(pts, d => Math.exp(d.l0))).range([0, w]);
    const x = v => xo(Math.exp(v)); x.domain = () => d3.extent(pts, d => d.l0);
    const y = d3.scaleLinear().domain(d3.extent(pts, d => d.g)).nice().range([h, 0]);
    g.append("g").attr("class", "axis grid").call(d3.axisLeft(y).ticks(5).tickSize(-w).tickFormat(t => nf(1)(t * 100) + "%"));
    const tv = ind === "p0" ? [2, 3, 4, 6, 8, 10, 12, 15] : [64, 66, 68, 70, 72, 74, 76, 78, 80, 82];
    g.append("g").attr("class", "axis").attr("transform", `translate(0,${h})`).call(d3.axisBottom(xo).tickValues(tv.filter(t => t >= xo.domain()[0] && t <= xo.domain()[1])).tickSize(3).tickFormat(nf(0)));
    g.append("text").attr("class", "anno").attr("x", w).attr("y", h + 36).attr("text-anchor", "end").text(ind === "p0" ? "Penduduk miskin 2015 (%, skala log)" : "IPM 2020 (skala log)");
    g.append("text").attr("class", "anno").attr("y", -8).text(ind === "p0" ? "Perubahan kemiskinan per tahun, 2015–2025 (log)" : "Pertumbuhan IPM per tahun, 2020–2025 (log)");
    // OLS line
    const mx = d3.mean(pts, d => d.l0), my = d3.mean(pts, d => d.g);
    const b = d3.sum(pts, d => (d.l0 - mx) * (d.g - my)) / d3.sum(pts, d => (d.l0 - mx) ** 2), a = my - b * mx;
    const [x0, x1] = x.domain();
    g.append("line").attr("x1", x(x0)).attr("x2", x(x1)).attr("y1", y(a + b * x0)).attr("y2", y(a + b * x1)).attr("stroke", C.ink).attr("stroke-width", 1.5);
    g.selectAll("circle").data(pts).join("circle").attr("cx", d => x(d.l0)).attr("cy", d => y(d.g)).attr("r", 6)
      .attr("fill", d => GROUP_COL.tipologi[d.r.tipologi]).attr("stroke", C.paper).attr("stroke-width", 1.2)
      .on("mousemove", (ev, d) => showTip(ev, `<b>${d.r.nama}</b><br>${d.r.tipologi_nama}<br>Nilai awal ${nf(2)(Math.exp(d.l0))} · ${nf(2)(d.g * 100)}% per tahun`)).on("mouseleave", hideTip);
    const byRes = pts.slice().sort((p, q) => Math.abs(q.g - (a + b * q.l0)) - Math.abs(p.g - (a + b * p.l0)));
    const ext = [...new Set([...byRes.slice(0, 5), d3.least(pts, d => d.l0), d3.greatest(pts, d => d.l0)])];
    g.selectAll("text.l").data(ext).join("text").attr("class", "anno")
      .attr("text-anchor", d => x(d.l0) > w - 75 ? "end" : "start")
      .attr("x", d => x(d.l0) + (x(d.l0) > w - 75 ? -9 : 9)).attr("y", d => y(d.g) + (d.r.nama === "Kota Cimahi" ? 14 : 4)).text(d => short(d.r.nama));
    // table
    const rows = A.beta.filter(d => d.indikator === ind).map(d => `<tr><td>${d.model}</td><td class="num">${nf(4)(d.beta)}</td><td class="num">${d.p < 0.001 ? "&lt; 0,001" : nf(3)(d.p)}</td><td class="num">${d.spasial == null ? "–" : nf(2)(d.spasial)}</td><td class="num">${nf(1)(d.AIC)}</td><td class="num">${d.half_life == null ? "–" : nf(0)(d.half_life)}</td></tr>`).join("");
    document.getElementById("conv-table").innerHTML = `<thead><tr><th>Model</th><th class="num">β</th><th class="num">p</th><th class="num">ρ atau λ</th><th class="num">AIC</th><th class="num">Half-life (tahun)</th></tr></thead><tbody>${rows}</tbody>`;
  }
  function sigma() {
    const { g, w, h } = frame("conv-sigma", { t: 14, r: 90, b: 26, l: 40 });
    const groups = d3.groups(A.sigma, d => d.ind);
    const x = d3.scaleLinear().domain([2015, 2026]).range([0, w]);
    const y = d3.scaleLinear().domain([0, d3.max(A.sigma, d => d.cv)]).nice().range([h, 0]);
    g.append("g").attr("class", "axis grid").call(d3.axisLeft(y).ticks(4).tickSize(-w).tickFormat(nf(2)));
    g.append("g").attr("class", "axis").attr("transform", `translate(0,${h})`).call(d3.axisBottom(x).ticks(6).tickFormat(fmtYear).tickSize(3));
    const col = { "P0": C.chili, "IPM (SP2020)": C.indigo, "TPT": "#9C6B2F" };
    const lab = { "P0": "Kemiskinan", "IPM (SP2020)": "IPM", "TPT": "Pengangguran" };
    const ends = [];
    groups.forEach(([k, ds]) => {
      ds.sort((a, b) => a.tahun - b.tahun);
      g.append("path").datum(ds).attr("fill", "none").attr("stroke", col[k] || C.ink).attr("stroke-width", 2).attr("d", d3.line().x(d => x(d.tahun)).y(d => y(d.cv)));
      const l = ds[ds.length - 1];
      ends.push({ x: x(l.tahun) + 6, y: y(l.cv) + 4, c: col[k], t: lab[k] || k });
    });
    dodge(ends).forEach(e => g.append("text").attr("class", "anno").attr("x", e.x).attr("y", e.y).attr("fill", e.c).text(e.t));
  }
  segGroup("conv-seg", "i", i => { ind = i; draw(); });
  draw(); sigma();
};

// ----- NTP
INIT.ntp = function () {
  const N = A.ntp, sSer = document.getElementById("ntp-ser"), sMdl = document.getElementById("ntp-mdl");
  sSer.innerHTML = N.series.map(s => `<option value="${s.id}">${s.label}</option>`).join("");
  const MODELS = ["COMBO", "ETS", "ARIMA", "THETA", "RW_drift", "SNAIVE"];
  const MLAB = { COMBO: "Kombinasi ETS+ARIMA+Theta", ETS: "ETS", ARIMA: "ARIMA", THETA: "Theta", RW_drift: "Random walk dengan drift", SNAIVE: "Naive musiman" };
  let piMode = "conf";
  function setModels() {
    const best = N.best[sSer.value];
    sMdl.innerHTML = `<option value="best">Terbaik menurut validasi (${MLAB[best]})</option>` + MODELS.map(mm => `<option value="${mm}">${MLAB[mm]}</option>`).join("");
  }
  function draw() {
    const sid = sSer.value, mdl = sMdl.value === "best" ? N.best[sid] : sMdl.value, lab = N.series.find(s => s.id === sid).label;
    document.getElementById("ntp-title").textContent = `${lab}: riwayat dan ramalan sampai Desember 2027`;
    const hist = N.hist[sid].map(([d, v]) => ({ d: ym(d), v })).filter(d => d.d >= new Date(2020, 0, 1));
    const fc = (N.fc[sid][mdl] || []).map(r => ({ d: ym(r[0]), m: r[1], lo80: piMode === "conf" ? r[6] : r[2], hi80: piMode === "conf" ? r[7] : r[3], lo95: piMode === "conf" ? r[8] : r[4], hi95: piMode === "conf" ? r[9] : r[5] }));
    const { g, w, h } = frame("ntp-chart", { t: 16, r: 64, b: 30, l: 46 });
    const x = d3.scaleTime().domain([hist[0].d, fc[fc.length - 1].d]).range([0, w]);
    const y = d3.scaleLinear().domain([Math.min(d3.min(hist, d => d.v), d3.min(fc, d => d.lo95), 100), Math.max(d3.max(hist, d => d.v), d3.max(fc, d => d.hi95))]).nice().range([h, 0]);
    g.append("g").attr("class", "axis grid").call(d3.axisLeft(y).ticks(6).tickSize(-w).tickFormat(nf(0)));
    g.append("g").attr("class", "axis").attr("transform", `translate(0,${h})`).call(d3.axisBottom(x).ticks(d3.timeYear.every(1)).tickFormat(d3.timeFormat("%Y")).tickSize(3));
    g.append("rect").attr("x", x(fc[0].d)).attr("width", w - x(fc[0].d)).attr("height", h).attr("fill", "#F6F1E2");
    g.append("line").attr("x1", 0).attr("x2", w).attr("y1", y(100)).attr("y2", y(100)).attr("stroke", C.ink).attr("stroke-dasharray", "4 3");
    g.append("text").attr("class", "anno").attr("x", 4).attr("y", y(100) - 6).text("100: harga diterima = harga dibayar");
    const area = (lo, hi) => d3.area().x(d => x(d.d)).y0(d => y(d[lo])).y1(d => y(d[hi]));
    const join = [{ d: hist[hist.length - 1].d, m: hist[hist.length - 1].v, lo80: hist[hist.length - 1].v, hi80: hist[hist.length - 1].v, lo95: hist[hist.length - 1].v, hi95: hist[hist.length - 1].v }, ...fc];
    g.append("path").datum(join).attr("fill", C.turmeric).attr("fill-opacity", .22).attr("d", area("lo95", "hi95"));
    g.append("path").datum(join).attr("fill", C.turmeric).attr("fill-opacity", .45).attr("d", area("lo80", "hi80"));
    g.append("path").datum(hist).attr("fill", "none").attr("stroke", C.ink).attr("stroke-width", 1.8).attr("d", d3.line().x(d => x(d.d)).y(d => y(d.v)));
    g.append("path").datum(join).attr("fill", "none").attr("stroke", C.chili).attr("stroke-width", 2.2).attr("d", d3.line().x(d => x(d.d)).y(d => y(d.m)));
    const last = fc[fc.length - 1];
    g.append("text").attr("class", "anno").attr("x", w + 6).attr("y", y(last.m) + 4).attr("fill", C.chili).style("font-weight", 600).text(nf(1)(last.m));
    g.append("text").attr("class", "anno").attr("x", x(fc[0].d) + 6).attr("y", 12).text("Ramalan");
    // hover
    const all = [...hist.map(d => ({ d: d.d, t: `${d3.timeFormat("%b %Y")(d.d)}<br>NTP ${nf(2)(d.v)}` })), ...fc.map(d => ({ d: d.d, t: `${d3.timeFormat("%b %Y")(d.d)} (ramalan)<br>${nf(1)(d.m)} · 80%: ${nf(1)(d.lo80)}–${nf(1)(d.hi80)} · 95%: ${nf(1)(d.lo95)}–${nf(1)(d.hi95)}` }))];
    const bis = d3.bisector(d => d.d).center;
    g.append("rect").attr("width", w).attr("height", h).attr("fill", "transparent")
      .on("mousemove", ev => { const [mx] = d3.pointer(ev); const d = all[bis(all, x.invert(mx))]; showTip(ev, d.t); }).on("mouseleave", hideTip);
    // note
    const f = N.feat[sid];
    document.getElementById("ntp-note").textContent = f ? `Pola musiman: tertinggi sekitar ${bulan(f.puncak)}, terendah sekitar ${bulan(f.lembah)} (kekuatan musiman ${nf(2)(f.musim)}).` +
      (N.skill[sid] > 0 ? ` Model terbaik ${nf(0)(N.skill[sid] * 100)}% lebih akurat daripada naive musiman.` : "") : "";
    // accuracy table
    const acc = N.acc[sid];
    document.getElementById("ntp-acc").innerHTML = `<thead><tr><th>Model</th><th class="num">MASE</th><th class="num">MAPE</th></tr></thead><tbody>${Object.entries(acc).sort((a, b) => a[1].MASE - b[1].MASE).map(([k, v]) => `<tr class="${k === N.best[sid] ? "hl" : ""}${k === mdl ? " is-sel" : ""}"><td>${MLAB[k]}</td><td class="num">${nf(3)(v.MASE)}</td><td class="num">${nf(2)(v.MAPE)}%</td></tr>`).join("")}</tbody>`;
  }
  const BLN = { Jan: "Januari", Feb: "Februari", Mar: "Maret", Apr: "April", May: "Mei", Jun: "Juni", Jul: "Juli", Aug: "Agustus", Sep: "September", Oct: "Oktober", Nov: "November", Dec: "Desember" };
  const bulan = b => BLN[b] || b;
  document.getElementById("ntp-cov").innerHTML = `<thead><tr><th>Model</th><th class="num">80% model</th><th class="num">80% konformal</th><th class="num">95% model</th><th class="num">95% konformal</th></tr></thead><tbody>${N.cov.map(d => `<tr><td>${MLAB[d.model] || d.model}</td><td class="num">${nf(2)(d.param80)}</td><td class="num">${nf(2)(d.konformal80)}</td><td class="num">${nf(2)(d.param95)}</td><td class="num">${nf(2)(d.konformal95)}</td></tr>`).join("")}</tbody>`;
  (function dec() {
    const data = N.tp.map(([d, n, it, ib]) => ({ d: ym(d), n, it, ib }));
    const { g, w, h } = frame("ntp-dec", { t: 12, r: 8, b: 26, l: 36 });
    const x = d3.scaleBand().domain(data.map(d => d.d)).range([0, w]).padding(0.15);
    const y = d3.scaleLinear().domain([d3.min(data, d => Math.min(d.n, d.ib, d.it + Math.min(0, d.ib), 0)), d3.max(data, d => Math.max(d.n, d.it, 0))]).nice().range([h, 0]);
    g.append("g").attr("class", "axis grid").call(d3.axisLeft(y).ticks(5).tickSize(-w).tickFormat(nf(0)));
    g.append("g").attr("class", "axis").attr("transform", `translate(0,${h})`).call(d3.axisBottom(x).tickValues(data.filter(d => d.d.getMonth() === 0).map(d => d.d)).tickFormat(d3.timeFormat("%Y")).tickSize(3));
    const bar = (key, c) => g.selectAll(null).data(data).join("rect").attr("x", d => x(d.d)).attr("width", x.bandwidth())
      .attr("y", d => y(Math.max(0, d[key]))).attr("height", d => Math.abs(y(d[key]) - y(0))).attr("fill", c);
    bar("it", C.paddy); bar("ib", C.chili);
    g.append("path").datum(data).attr("fill", "none").attr("stroke", C.ink).attr("stroke-width", 1.6).attr("d", d3.line().x(d => x(d.d) + x.bandwidth() / 2).y(d => y(d.n)));
    g.append("line").attr("x1", 0).attr("x2", w).attr("y1", y(0)).attr("y2", y(0)).attr("stroke", C.ink);
  })();
  sSer.addEventListener("change", () => { setModels(); draw(); });
  sMdl.addEventListener("change", draw);
  segGroup("ntp-pi", "p", p => { piMode = p; draw(); });
  setModels(); draw();
};

openTab("ind");
document.getElementById("foot-date").textContent = `Data dikemas ${A.meta.dibuat}${A.meta.preview ? " (pratinjau)" : ""}. Sumber data: BPS Provinsi Jawa Barat.`;
})();
