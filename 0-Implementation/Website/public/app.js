"use strict";
const LEAGUES = [["BPL", "Premier League"], ["La Liga", "La Liga"], ["Serie A", "Serie A"], ["Bundesliga", "Bundesliga"], ["Ligue 1", "Ligue 1"]];
const NAME = Object.fromEntries(LEAGUES);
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
const pct = x => x == null ? "–" : (100 * x).toFixed(1) + "%";
const day = d => d.toLocaleDateString("en-GB", { weekday: "long", day: "numeric", month: "long" });

// Whole percentages that still add up to 100.
function rounded(m) {
  const v = [m.h, m.d, m.a].map(x => 100 * x), r = v.map(Math.floor);
  const order = [0, 1, 2].sort((i, j) => (v[j] - r[j]) - (v[i] - r[i]));
  for (let k = 0; k < 100 - r[0] - r[1] - r[2]; k++) r[order[k]]++;
  return r;
}
function bar(m) {
  const p = rounded(m), b = el("div", "bar");
  b.setAttribute("role", "img");
  b.setAttribute("aria-label", `Home win ${p[0]}%, draw ${p[1]}%, away win ${p[2]}%`);
  ["h", "d", "a"].forEach((k, i) => { const s = el("span", k, p[i] + "%"); s.style.flex = `${m[k]} 1 0`; b.append(s); });
  return b;
}
function likeliest(m) { return m.h >= m.d && m.h >= m.a ? "H" : m.d >= m.a ? "D" : "A"; }

function byDay(list, date, row) {
  const out = [];
  let last;
  for (const m of list) {
    const d = day(date(m));
    if (d !== last) { out.push(el("h3", "", d)); last = d; }
    out.push(row(m));
  }
  return out;
}

function showUpcoming() {
  const list = data.upcoming.filter(m => (!league || m.league === league) && new Date(m.kickoff) > new Date());
  if (!list.length) {
    $("upcoming").replaceChildren(el("p", "empty", "No matches to predict yet. Fixtures and odds usually appear a few days before each round."));
    return;
  }
  $("upcoming").replaceChildren(...byDay(list, m => new Date(m.kickoff), m => el("div", "match",
    el("div", "teams", el("span", "", m.home), el("span", "", m.away)), bar(m),
    el("div", "meta", el("span", "", NAME[m.league]),
      el("span", "", new Date(m.kickoff).toLocaleTimeString("en-GB", { hour: "2-digit", minute: "2-digit" }))))));
}

function showRecent() {
  const list = data.recent.filter(m => !league || m.league === league).slice(0, 15);
  const text = { H: "home win", D: "draw", A: "away win" };
  $("recent").replaceChildren(...byDay(list, m => new Date(m.date + "T12:00:00"), m => {
    const p = likeliest(m), hit = p === m.result;
    return el("div", "match",
      el("div", "teams", el("span", "", m.home), el("span", "", `${m.home_goals}–${m.away_goals}`), el("span", "", m.away)), bar(m),
      el("div", "meta", el("span", "", NAME[m.league] + (m.kind === "live" ? "" : " · backtest")),
        el("span", hit ? "hit" : "", hit ? `✓ Called the ${text[p]}` : `✗ Called a ${text[p]}`)));
  }));
}

function table(head, rows) {
  const row = (cells, tag) => el("tr", "", ...cells.map(c => el(tag, "", c)));
  return el("table", "", el("thead", "", row(head, "th")), el("tbody", "", ...rows.map(r => row(r, "td"))));
}
function showRecord() {
  const cells = r => [r.matches.toLocaleString("en-GB"), pct(r.model), pct(r.favourite), pct(r.home)];
  const head = ["", "Matches", "Model", "Favourite", "Always home"];
  const live = data.live.matches ? cells(data.live) : ["0", "–", "–", "–"];
  $("record").replaceChildren(table(head, [
    ["Live", ...live],
    ["Backtest", ...cells(data.backtest)]]));
  $("seasons").replaceChildren(table(["Season (backtest)", ...head.slice(1)],
    [...data.backtest.seasons].reverse().map(s => [s.season.replace("-", "/"), ...cells(s)])));
}

function showFilters() {
  $("filters").replaceChildren(...[["", "All leagues"], ...LEAGUES].map(([key, label]) => {
    const b = el("button", "", label);
    b.type = "button";
    b.setAttribute("aria-pressed", String(key === league));
    b.onclick = () => {
      league = key;
      for (const x of $("filters").children) x.setAttribute("aria-pressed", String(x === b));
      showUpcoming(); showRecent();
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
  showUpcoming(); showRecord(); showRecent();
  setTimeout(load, 15 * 60 * 1000);
}
load();
