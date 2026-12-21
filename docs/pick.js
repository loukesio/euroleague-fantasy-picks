// Best squad for a budget: the same integer programme as R/optimise.R,
// solved in the browser with javascript-lp-solver.
// opts: { budget, locked: Set(id), excluded: Set(id), current: Set(id), transfers }

function pickSquad(players, rules, opts, lp) {
  const pool = players.filter(p => !opts.excluded.has(p.id));
  const model = { optimize: "xp", opType: "max", constraints: {}, variables: {}, ints: {} };
  const c = model.constraints;
  c.count = { equal: rules.squad_size };
  c.price = { max: opts.budget + 1e-6 };
  for (const [pos, n] of Object.entries(rules.positions)) c["pos_" + pos] = { equal: n };
  const teams = new Set(pool.map(p => p.team));
  for (const t of teams) c["team_" + t] = { max: rules.max_per_team };
  if (opts.current && opts.current.size) {
    const kept = pool.filter(p => opts.current.has(p.id)).length;
    c.keep = { min: Math.min(kept, rules.squad_size - opts.transfers) };
  }
  for (const p of pool) {
    const v = { xp: p.xp, count: 1, price: p.price, ["pos_" + p.pos]: 1, ["team_" + p.team]: 1, ["one_" + p.id]: 1 };
    c["one_" + p.id] = opts.locked.has(p.id) ? { equal: 1 } : { max: 1 };
    if (opts.current && opts.current.has(p.id)) v.keep = 1;
    model.variables[p.id] = v;
    model.ints[p.id] = 1;
  }
  const sol = lp.Solve(model);
  if (!sol.feasible) return null;
  const squad = pool.filter(p => (sol[p.id] || 0) > 0.5).sort((a, b) => b.xp - a.xp);
  return finishSquad(squad, rules);
}

// Starting five in an allowed formation (G-F-C), captain = best starter
function finishSquad(squad, rules) {
  let best = null, bestPts = -Infinity;
  for (const [g, f, cc] of rules.formations) {
    const pick = [
      ...squad.filter(p => p.pos === "G").slice(0, g),
      ...squad.filter(p => p.pos === "F").slice(0, f),
      ...squad.filter(p => p.pos === "C").slice(0, cc)];
    const pts = pick.reduce((s, p) => s + p.xp, 0);
    if (pick.length === g + f + cc && pts > bestPts) { best = pick; bestPts = pts; }
  }
  const starters = new Set((best || []).map(p => p.id));
  const role = p => p.pos === "HC" ? "Coach" : starters.has(p.id) ? "Starter" : "Bench";
  const order = { Starter: 0, Bench: 1, Coach: 2 };
  const out = squad.map(p => ({ ...p, role: role(p) }))
    .sort((a, b) => order[a.role] - order[b.role] || b.xp - a.xp);
  if (out.length) out[0].captain = true;
  return {
    squad: out,
    cost: out.reduce((s, p) => s + p.price, 0),
    xp: out.reduce((s, p) => s + p.xp, 0),
    // what the game counts: the five starters (+ coach), captain doubled
    xpStarters: out.filter(p => p.role !== "Bench").reduce((s, p) => s + p.xp * (p.captain ? rules.captain_multiplier : 1), 0),
    formation: best ? [best.filter(p => p.pos === "G").length, best.filter(p => p.pos === "F").length, best.filter(p => p.pos === "C").length].join("-") : "–"
  };
}

if (typeof module !== "undefined") module.exports = { pickSquad, finishSquad };
