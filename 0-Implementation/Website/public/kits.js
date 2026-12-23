"use strict";
// Usual home colours: [shirt, trim] or [shirt, trim, 1] for stripes. Clubs that are
// not listed (promoted ones, say) get a plain white shirt; add a line here.
const KITS = {
  "Arsenal": ["#e01f26", "#fff"], "Aston Villa": ["#7b1e3f", "#9cc8ea"], "Bournemouth": ["#d3202a", "#111", 1], "Brentford": ["#e2231a", "#fff", 1],
  "Brighton": ["#1257b5", "#fff", 1], "Chelsea": ["#0a47a9", "#fff"], "Coventry": ["#79bfe8", "#fff"], "Crystal Palace": ["#1b458f", "#c8102e", 1],
  "Everton": ["#143c99", "#fff"], "Fulham": ["#fff", "#111"], "Hull": ["#f5a11c", "#111", 1], "Ipswich": ["#1f4fbf", "#fff"], "Leeds": ["#fff", "#f2c500"],
  "Liverpool": ["#c4122b", "#f3d9a2"], "Man City": ["#7ab8e6", "#fff"], "Man United": ["#d81e28", "#111"], "Newcastle": ["#111", "#fff", 1],
  "Nott'm Forest": ["#d9141e", "#fff"], "Sunderland": ["#e3202c", "#fff", 1], "Tottenham": ["#fff", "#14204a"],
  "Augsburg": ["#fff", "#b5342c"], "Bayern Munich": ["#d9082d", "#fff"], "Dortmund": ["#fde100", "#111"], "Ein Frankfurt": ["#111", "#e1000f"],
  "Elversberg": ["#fff", "#111"], "FC Koln": ["#fff", "#e3000f"], "Freiburg": ["#cf1020", "#111"], "Hamburg": ["#fff", "#d3131b"], "Hoffenheim": ["#1961b5", "#fff"],
  "Leverkusen": ["#111", "#e32219", 1], "M'gladbach": ["#fff", "#111"], "Mainz": ["#d3122e", "#fff"], "Paderborn": ["#1052a0", "#111"], "RB Leipzig": ["#fff", "#dd0741"],
  "Schalke 04": ["#0a4ea2", "#fff"], "Stuttgart": ["#fff", "#e32219"], "Union Berlin": ["#dd1521", "#fff"], "Werder Bremen": ["#1d9053", "#fff"],
  "Alaves": ["#1156b0", "#fff", 1], "Ath Bilbao": ["#e0232e", "#fff", 1], "Ath Madrid": ["#d2232a", "#fff", 1], "Barcelona": ["#1d3f94", "#a50044", 1],
  "Betis": ["#12994c", "#fff", 1], "Celta": ["#8ac3ee", "#fff"], "Elche": ["#fff", "#157a3c"], "Espanol": ["#1a75c7", "#fff", 1], "Getafe": ["#0b57a8", "#fff"],
  "La Coruna": ["#2360b8", "#fff", 1], "Levante": ["#a8133d", "#1b4a9c", 1], "Malaga": ["#58aee0", "#fff", 1], "Osasuna": ["#c9122b", "#14234f"],
  "Real Madrid": ["#fff", "#c9a94b"], "Santander": ["#fff", "#138a4b"], "Sevilla": ["#fff", "#d5121e"], "Sociedad": ["#1a5bb5", "#fff", 1],
  "Valencia": ["#fff", "#111"], "Vallecano": ["#fff", "#e1251b"], "Villarreal": ["#ffe14a", "#17479e"],
  "Atalanta": ["#1c5fb4", "#111", 1], "Bologna": ["#a51c30", "#1a2f5a", 1], "Cagliari": ["#a8142f", "#152c55"], "Como": ["#1c56a8", "#fff"], "Fiorentina": ["#5a2d91", "#fff"],
  "Frosinone": ["#ffd91c", "#17509e"], "Genoa": ["#a8192e", "#14274d"], "Inter": ["#1355b8", "#111", 1], "Juventus": ["#fff", "#111", 1], "Lazio": ["#8fcbee", "#fff"],
  "Lecce": ["#ffdf1b", "#d3202a", 1], "Milan": ["#d0141f", "#111", 1], "Monza": ["#dc1a2c", "#fff"], "Napoli": ["#199fdc", "#fff"], "Parma": ["#fff", "#111"],
  "Roma": ["#8e1f2f", "#f0a81c"], "Sassuolo": ["#17a04f", "#111", 1], "Torino": ["#85213a", "#fff"], "Udinese": ["#fff", "#111", 1], "Venezia": ["#111", "#e87722"],
  "Angers": ["#fff", "#111", 1], "Auxerre": ["#fff", "#1557a5"], "Brest": ["#e2121f", "#fff"], "Le Havre": ["#7db8e2", "#14244c"], "Le Mans": ["#d8202b", "#f6c21a"],
  "Lens": ["#f5c400", "#d8101b", 1], "Lille": ["#dc1f2d", "#152c55"], "Lorient": ["#f36c21", "#111"], "Lyon": ["#fff", "#1c3f8f"], "Marseille": ["#fff", "#2faee0"],
  "Monaco": ["#e21b2b", "#fff"], "Nice": ["#d5111e", "#111", 1], "Paris FC": ["#14295c", "#8fc6ec"], "Paris SG": ["#14295c", "#dc1431"], "Rennes": ["#dc1420", "#111"],
  "Strasbourg": ["#1497da", "#fff"], "Toulouse": ["#5d3a8e", "#fff"], "Troyes": ["#1864b4", "#fff"]
};
