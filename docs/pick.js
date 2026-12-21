// Best squad for a budget, solved in the browser with javascript-lp-solver.
// One integer programme picks the squad, the starting five (in an allowed or
// chosen formation) and the captain together, as R/optimise.R does.
//
// opts: { budget, locked: Set(id), excluded: Set(id), current: Set(id), transfers,
//         mode: "safe" | "balanced" | "bold", formation: "auto" | "2-2-1" | ... }

const MODES = {
  // what the optimiser maximises for each player
  safe:     p => p.pos === "HC" ? p.xp : 0.5 * p.xp + 0.5 * (p.lo ?? p.xp),
  balanced: p => p.xp,
  bold:     p => (p.pos === "HC" ? p.xp : 0.5 * p.xp + 0.5 * (p.hi ?? p.xp)) * (1 - 0.5 * (p.popularity ?? 0))
};

function pickSquad(players, rules, opts, lp) {
  // "best formation": solve each allowed formation on its own (much faster than one
  // model with a formation choice inside) and keep the best
  const forms = opts.formation && opts.formation !== "auto" ? [opts.formation] : rules.formations.map(f => f.join("-"));
  const pool = prune(players, rules, opts);
  let best = null;
  for (const f of forms) {
    const r = solveFormation(pool, rules, opts, lp, f.split("-").map(Number));
    if (r && (!best || r.objective > best.objective + 1e-9)) best = r;
  }
  return best;
}

// A player can never be picked if enough others at his position are both cheaper
// (or equal) and better (or equal) on the score being maximised: drop him.
// The margin of 3 covers the club limit; locked and current players always stay.
function prune(players, rules, opts) {
  const score = MODES[opts.mode || "balanced"];
  const keep = [];
  for (const pos of Object.keys(rules.positions)) {
    const need = rules.positions[pos] + 3;
    const group = players.filter(p => p.pos === pos && !opts.excluded.has(p.id))
      .map(p => ({ p, sc: score(p) })).sort((a, b) => a.p.price - b.p.price || b.sc - a.sc);
    const best = [];  // the top `need` scores among cheaper-or-equal players seen so far
    for (const g of group) {
      const dominated = best.length >= need && best[need - 1] >= g.sc;
      if (!dominated || opts.locked.has(g.p.id) || (opts.current && opts.current.has(g.p.id))) keep.push(g.p);
      best.push(g.sc); best.sort((a, b) => b - a); if (best.length > need) best.length = need;
    }
  }
  return keep;
}

function solveFormation(players, rules, opts, lp, form) {
  const score = MODES[opts.mode || "balanced"];
  const benchW = rules.bench_weight ?? 0.2, capX = (rules.captain_multiplier ?? 2) - 1;
  const pool = players.filter(p => !opts.excluded.has(p.id));

  const model = { optimize: "obj", opType: "max", constraints: {}, variables: {}, ints: {} };
  const c = model.constraints, v = model.variables;
  c.count = { equal: rules.squad_size };
  c.price = { max: opts.budget + 1e-6 };
  for (const [pos, n] of Object.entries(rules.positions)) c["pos_" + pos] = { equal: n };
  for (const t of new Set(pool.map(p => p.team))) c["team_" + t] = { max: rules.max_per_team };
  c.cap = { equal: 1 };
  // starters per position = the formation
  c.st_G = { equal: form[0] }; c.st_F = { equal: form[1] }; c.st_C = { equal: form[2] };
  if (opts.current && opts.current.size) {
    const kept = pool.filter(p => opts.current.has(p.id)).length;
    c.keep = { min: Math.min(kept, rules.squad_size - opts.transfers) };
  }

  for (const p of pool) {
    const sc = score(p), id = p.id;
    // x: in the squad. The coach always counts; a player counts benchW from the bench.
    const x = { obj: p.pos === "HC" ? sc : benchW * sc, count: 1, price: p.price,
                ["pos_" + p.pos]: 1, ["team_" + p.team]: 1, ["one_" + id]: 1 };
    if (opts.current && opts.current.has(id)) x.keep = 1;
    c["one_" + id] = opts.locked.has(id) ? { equal: 1 } : { max: 1 };
    v["x_" + id] = x; model.ints["x_" + id] = 1;
    if (p.pos === "HC") continue;
    // s: starter (only if in the squad); k: captain (only if a starter)
    c["s_le_x_" + id] = { max: 0 };
    c["k_le_s_" + id] = { max: 0 };
    x["s_le_x_" + id] = -1;
    v["s_" + id] = { obj: (1 - benchW) * sc, ["st_" + p.pos]: 1, ["s_le_x_" + id]: 1, ["k_le_s_" + id]: -1 };
    v["k_" + id] = { obj: capX * sc, cap: 1, ["k_le_s_" + id]: 1 };
    model.ints["s_" + id] = 1; model.ints["k_" + id] = 1;
  }

  const sol = lp.Solve(model);
  if (!sol.feasible) return null;
  const on = key => (sol[key] || 0) > 0.5;
  const squad = pool.filter(p => on("x_" + p.id)).map(p => ({
    ...p,
    role: p.pos === "HC" ? "Coach" : on("s_" + p.id) ? "Starter" : "Bench",
    captain: on("k_" + p.id)
  }));
  return { ...summarise(squad, rules), objective: sol.result };
}

// Order, totals and formation of a picked squad
function summarise(squad, rules) {
  const order = { Starter: 0, Bench: 1, Coach: 2 };
  const out = [...squad].sort((a, b) => order[a.role] - order[b.role] || b.captain - a.captain || b.xp - a.xp);
  const st = out.filter(p => p.role === "Starter");
  const m = rules.captain_multiplier ?? 2;
  return {
    squad: out,
    cost: out.reduce((s, p) => s + p.price, 0),
    xp: out.reduce((s, p) => s + p.xp, 0),
    xpStarters: out.filter(p => p.role !== "Bench").reduce((s, p) => s + p.xp * (p.captain ? m : 1), 0),
    ceiling: out.filter(p => p.role !== "Bench").reduce((s, p) => s + (p.hi ?? p.xp) * (p.captain ? m : 1), 0),
    floor: out.filter(p => p.role !== "Bench").reduce((s, p) => s + (p.lo ?? p.xp) * (p.captain ? m : 1), 0),
    ownership: st.length ? st.reduce((s, p) => s + (p.popularity ?? 0), 0) / st.length : 0,
    formation: ["G", "F", "C"].map(pos => st.filter(p => p.pos === pos).length).join("-")
  };
}

if (typeof module !== "undefined") module.exports = { pickSquad, summarise, MODES };
