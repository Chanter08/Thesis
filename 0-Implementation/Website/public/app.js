"use strict";
const LEAGUES = [["BPL", "Premier League"], ["La Liga", "La Liga"], ["Serie A", "Serie A"], ["Bundesliga", "Bundesliga"], ["Ligue 1", "Ligue 1"]];
const NAME = Object.fromEntries(LEAGUES);
const RESULT = { H: "home win", D: "draw", A: "away win" };
const STALE_HOURS = 36;
const $ = id => document.getElementById(id);
let data, league = "";

// Text always goes in through textContent, so nothing in the data can become markup.
function el(tag, cls, ...kids) {
  const e = document.createElement(tag);
  if (cls) e.className = cls;
  e.append(...kids);
  return e;
}
function svg(tag, attrs, ...kids) {
  const e = document.createElementNS("http://www.w3.org/2000/svg", tag);
  for (const k in attrs) e.setAttribute(k, attrs[k]);
  e.append(...kids);
  return e;
}
const pct = x => x == null ? "–" : (100 * x).toFixed(1) + "%";
const day = d => d.toLocaleDateString("en-GB", { weekday: "long", day: "numeric", month: "long" });
const time = d => d.toLocaleTimeString("en-GB", { hour: "2-digit", minute: "2-digit" });
const played = m => new Date(m.date + "T12:00:00");
const likeliest = m => m.h >= m.d && m.h >= m.a ? "H" : m.d >= m.a ? "D" : "A";

// Whole percentages that still add up to 100.
function rounded(m) {
  const v = [m.h, m.d, m.a].map(x => 100 * x), r = v.map(Math.floor);
  const order = [0, 1, 2].sort((i, j) => (v[j] - r[j]) - (v[i] - r[i]));
  for (let k = 100 - r[0] - r[1] - r[2], i = 0; i < k; i++) r[order[i]]++;
  return r;
}

// A 40 x 40 shirt in the club's colours.
function shirt(team) {
  const [body, trim, striped] = Object.hasOwn(KITS, team) ? KITS[team] : ["#fff", "#59685f"];
  const g = svg("g", {},
    svg("path", { d: "M13 4 2 10l4 10 5-2v18h18V18l5 2 4-10-11-6c-2 4-12 4-14 0z", fill: body }));
  if (striped) for (const x of [13.5, 20.5]) g.append(svg("path", { d: `M${x} 8.2h3.5V36H${x}z`, fill: trim }));
  else g.append(svg("path", { d: "M2 10l4 10 2.6-1L4.700 8.500zM38 10l-4 10-2.600-1 3.900-10.500z", fill: trim }));
  g.append(svg("path", { d: "M13 4c2 4 12 4 14 0l2 1.100c-3 6-15 6-18 0z", fill: trim }),
    svg("path", { d: "M25 18h4v18h-7c3-5 3-12 3-18z", fill: "#000", opacity: .14 }),
    svg("path", { d: "M13 4 2 10l4 10 5-2v18h18V18l5 2 4-10-11-6c-2 4-12 4-14 0z", fill: "none", stroke: "#10221a", "stroke-opacity": .55, "stroke-width": 1.2, "stroke-linejoin": "round" }));
  return g;
}
const icon = team => svg("svg", { viewBox: "0 0 40 40", "aria-hidden": "true" }, shirt(team));

function bar(m) {
  const p = rounded(m), b = el("div", "bar");
  b.setAttribute("role", "img");
  b.setAttribute("aria-label", `Home win ${p[0]}%, draw ${p[1]}%, away win ${p[2]}%`);
  ["h", "d", "a"].forEach((k, i) => {
    const s = el("span", k, p[i] + "%");
    s.style.flex = `${m[k]} 1 0`;
    b.append(s);
  });
  return b;
}
function key() {
  return el("ul", "key", el("li", "h", "Home win"), el("li", "d", "Draw"), el("li", "a", "Away win"));
}

// The match at the top: a pitch split by the chance of each result.
const LINEUP = [[60, 340], [190, 110], [170, 262], [170, 418], [190, 570], [330, 190], [300, 340], [330, 490], [455, 130], [470, 340], [455, 550]];
function drawPitch(m) {
  const P = $("pitch"), W = 1050, H = 680, a = W * m.h, b = W * (m.h + m.d);
  const line = { fill: "none", stroke: "#fff", "stroke-width": 5 };
  const kids = [svg("rect", { width: W, height: H, fill: "#1f8a4c" })];
  for (let i = 0; i < 10; i += 2) kids.push(svg("rect", { x: i * 105, width: 105, height: H, fill: "#279a57" }));
  kids.push(svg("rect", { width: a, height: H, fill: "#1f54d6", opacity: .62 }), svg("rect", { x: b, width: W - b, height: H, fill: "#c9331c", opacity: .68 }));
  kids.push(svg("g", line, svg("rect", { x: 22, y: 22, width: W - 44, height: H - 44 }), svg("path", { d: `M525 22V658` }), svg("circle", { cx: 525, cy: 340, r: 91 }),
    svg("path", { d: "M22 138h165v404H22M22 248h55v184H22M1028 138H863v404h165M1028 248h-55v184h55M187 267a91 91 0 0 1 0 146M863 267a91 91 0 0 0 0 146" })),
    svg("path", { d: `M${a} 0V${H}M${b} 0V${H}`, stroke: "#ffd60a", "stroke-width": 7, "stroke-dasharray": "22 16" }));
  LINEUP.forEach(([x, y]) => [[x, m.home], [W - x, m.away]].forEach(([cx, team]) => {
    const g = shirt(team);
    g.setAttribute("transform", `translate(${cx - 34} ${y - 34}) scale(1.700)`);
    kids.push(svg("ellipse", { cx: cx + 9, cy: y + 31, rx: 27, ry: 8, fill: "#000", opacity: .22 }), g);
  }));
  P.replaceChildren(...kids);
}
function showFeature(next, last) {
  const m = next || last;
  $("feature").hidden = !m;
  if (!m) return;
  drawPitch(m);
  const p = rounded(m), top = "HDA".indexOf(likeliest(m));
  const when = next ? new Date(m.kickoff) : played(m);
  $("f-when").textContent = next ? `Next up: ${day(when)}, ${time(when)}` : `Latest result: ${day(when)}`;
  $("f-teams").replaceChildren(...[[m.home, m.home_goals], [m.away, m.away_goals]].map(([t, g]) => {
    const s = el("span", "", t);
    if (!next) s.append(el("b", "", String(g)));
    return s;
  }));
  $("f-odds").replaceChildren(...["Home win", "Draw", "Away win"].map((t, i) => el("div", i === top ? "top" : "", el("dt", "", t), el("dd", "", p[i] + "%"))));
  $("f-note").textContent = `${NAME[m.league]}. The pitch is split by the chance of each result.`;
}

function card(m, meta, goals, foot) {
  const side = (team, g) => { const s = el("div", "side", icon(team), el("span", "", team)); if (goals) s.append(el("b", "", String(g))); return s; };
  const c = el("article", "match", el("div", "meta", ...meta.map(t => el("span", "", t))), side(m.home, m.home_goals), side(m.away, m.away_goals), bar(m));
  if (foot) c.append(foot);
  return c;
}
function byDay(list, date, row) {
  const out = [];
  let last;
  for (const m of list) {
    const d = day(date(m));
    if (d !== last) { out.push(el("h3", "", d), el("div", "grid")); last = d; }
    out.at(-1).append(row(m));
  }
  return out;
}

function showMatches() {
  const mine = m => !league || m.league === league;
  const next = data.upcoming.filter(m => mine(m) && new Date(m.kickoff) > new Date());
  const past = data.recent.filter(mine).slice(0, 18);
  showFeature(next[0], past[0]);
  $("upcoming").replaceChildren(...next.length
    ? [key(), ...byDay(next, m => new Date(m.kickoff), m => card(m, [NAME[m.league], time(new Date(m.kickoff))], false))]
    : [el("p", "empty", "No matches to predict yet. Fixtures and odds usually appear a few days before each round.")]);
  $("recent").replaceChildren(key(), ...byDay(past, played, m => {
    const p = likeliest(m), hit = p === m.result;
    return card(m, [NAME[m.league], m.kind === "live" ? "Live prediction" : "Backtest"], true,
      el("p", "verdict" + (hit ? " hit" : ""), hit ? `✓ Called the ${RESULT[p]}` : `✗ Called ${p === "A" ? "an" : "a"} ${RESULT[p]}`));
  }));
}

const SERIES = [["model", "Model", "--l-model"], ["favourite", "Favourite", "--l-fav"], ["home", "Always home", "--l-home"]];
function showRecord() {
  const b = data.backtest, l = data.live;
  $("r-n").textContent = b.matches.toLocaleString("en-GB");
  $("r-bars").replaceChildren(...SERIES.map(([k, name, colour]) => {
    const i = el("i");
    i.style.width = 100 * b[k] + "%";
    i.style.background = `var(${colour})`;
    return el("div", "stat", el("div", "", el("span", "", name), el("b", "", pct(b[k]))), i);
  }));
  $("r-live").replaceChildren(el("p", "", el("b", "", l.matches ? `Live: ${l.matches.toLocaleString("en-GB")} matches. ` : "Live: no matches finished yet. "),
    (l.matches ? `Model ${pct(l.model)}, favourite ${pct(l.favourite)}, always home ${pct(l.home)}. ` : "") + "Live predictions are stored before kick-off and never changed."));
  const row = (cells, tag) => el("tr", "", ...cells.map(c => el(tag, "", c)));
  $("seasons").replaceChildren(el("table", "", el("thead", "", row(["Season", "Matches", ...SERIES.map(s => s[1])], "th")),
    el("tbody", "", ...[...b.seasons].reverse().map(s => row([s.season.replace("-", "/"), s.matches.toLocaleString("en-GB"), ...SERIES.map(([k]) => pct(s[k]))], "td")))));
  drawChart();
}
function drawChart() {
  const C = $("chart"), W = C.clientWidth, H = C.clientHeight;
  if (!data || !W) return;
  const s = data.backtest.seasons, x0 = 40, x1 = W - 10, y0 = 34, y1 = H - 26, lo = .38, hi = .6;
  const x = i => x0 + (x1 - x0) * i / Math.max(1, s.length - 1), y = v => y1 - (y1 - y0) * (v - lo) / (hi - lo);
  const kids = [];
  for (const v of [.4, .45, .5, .55, .6]) kids.push(svg("path", { d: `M${x0} ${y(v)}H${x1}`, stroke: "var(--line)" }), svg("text", { x: 0, y: y(v) + 5 }, Math.round(100 * v) + "%"));
  const step = Math.ceil(s.length / (W / 75));
  s.forEach((r, i) => { if ((s.length - 1 - i) % step === 0) kids.push(svg("text", { x: x(i), y: H - 4, "text-anchor": i === s.length - 1 ? "end" : "middle" }, r.season.replace("-", "/"))); });
  let lx = 4;
  // The model is drawn last and thinner, so the favourite stays visible beneath it.
  for (const [k, , colour] of [SERIES[2], SERIES[1], SERIES[0]])
    kids.push(svg("path", { d: s.map((r, i) => (i ? "L" : "M") + x(i).toFixed(1) + " " + y(r[k]).toFixed(1)).join(""), fill: "none", stroke: `var(${colour})`, "stroke-width": k === "favourite" ? 7 : 3, "stroke-linejoin": "round", "stroke-linecap": "round" }));
  for (const [k, name, colour] of SERIES) {
    kids.push(svg("path", { d: `M${lx} 10h18`, stroke: `var(${colour})`, "stroke-width": k === "favourite" ? 7 : 3, "stroke-linecap": "round" }), svg("text", { x: lx + 25, y: 15, class: "name" }, name));
    lx += name.length * 7.5 + 46;
  }
  C.replaceChildren(...kids);
}

function showFilters() {
  $("filters").replaceChildren(...[["", "All leagues"], ...LEAGUES].map(([k, label]) => {
    const b = el("button", "", label);
    b.type = "button";
    b.setAttribute("aria-pressed", String(k === league));
    b.onclick = () => {
      league = k;
      for (const x of $("filters").children) x.setAttribute("aria-pressed", String(x === b));
      showMatches();
    };
    return b;
  }));
}
function notice(text) { $("notice").textContent = text; $("notice").hidden = !text; }

async function load() {
  let r;
  try { r = await fetch("data.json", { cache: "no-cache" }); } catch { r = { ok: false }; }
  if (!r.ok) {
    if (!data) notice(r.status === 404 ? "Building the database. This takes a minute or two on first start; the page will fill in by itself." : "The data could not be loaded. Trying again shortly.");
    setTimeout(load, 10000);
    return;
  }
  const first = !data;
  data = await r.json();
  const updated = new Date(data.updated);
  notice((Date.now() - updated) / 36e5 > STALE_HOURS ? "The data has not been refreshed for a while, so matches may be missing."
    : data.fresh ? "" : "The last refresh could not download everything, so some data may be old.");
  $("updated").textContent = "Updated " + updated.toLocaleString("en-GB", { dateStyle: "medium", timeStyle: "short" }) + ".";
  if (first) showFilters();
  showMatches(); showRecord();
  setTimeout(load, 15 * 60 * 1000);
}
const chartSize = new ResizeObserver(drawChart);
chartSize.observe($("chart"));
load();
