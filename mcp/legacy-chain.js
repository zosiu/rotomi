// Test helper: writes the terse pre-generic chain vocabulary (draw / look / search / discards / moves / any_discards on an event,
// the zones total / moved / handSize / top / bottom / pending, the actions rest / shuffle / shuffle_hand / discardAny / prize) as the
// generic one draw_chain takes (piles, `stack`, `hidden`, reveal / put / move / shuffle_stack / shuffle_into_stack / remove_any).
// Arguments already in the generic vocabulary pass through unchanged, so tests can mix both.

const place = (p) => ({ deck: "stack", top: "stack_top", bottom: "stack_bottom", prize: "hidden", prizes: "hidden" })[p] ?? p;
const ZONES = { moved: "moved:board", total: ["hand", "moved:board"], handSize: "size:hand", top: "stack_top", bottom: "stack_bottom", pending: "offer_pending" };

function action(a) {
  const to = a.to === undefined ? {} : { to: place(a.to) };
  const from = a.from === undefined ? {} : { from: place(a.from) };
  switch (a.do) {
    case "reveal": return { ...a, ...(a.from === undefined ? {} : { from: a.from === "bottom" ? "stack_bottom" : a.from === "top" ? "stack_top" : a.from }) };
    case "prize": return { do: "reveal", from: "hidden", count: a.count };
    case "rest": return { ...a, do: "put", ...to };
    case "shuffle": return { ...a, do: "shuffle_stack" };
    case "shuffle_hand": return { ...a, do: "shuffle_into_stack", pile: "hand" };
    case "discardAny": return { ...a, do: "remove_any", pile: "hand" };
    case "hold": return { ...a, do: "offer_revealed" };
    case "release": return { ...a, do: "close_offer" };
    case "move": return { ...a, ...from, ...to };
    case "choose": return { ...a, options: a.options && a.options.map((o) => ({ ...o, when: o.when && o.when.map(cond), actions: o.actions.map(action) })), otherwise: a.otherwise && a.otherwise.map(action) };
    default: return a;
  }
}

function cond(c, goal = false) {
  const zone = c.zone === undefined ? (goal ? ZONES.total : undefined) : ZONES[c.zone] ?? c.zone;
  return zone === undefined ? c : { ...c, zone };
}

function event(e) {
  const { draw, look, search, discards, moves, any_discards, ...rest } = e;
  const actions = [];
  for (const f of discards || []) actions.push({ do: "move", card: f.card, count: f.count, from: "hand", to: "discard" });
  for (const f of moves || []) actions.push({ do: "move", card: f.card, count: f.count, from: "hand", to: "board" });
  if (any_discards) actions.push({ do: "remove_any", pile: "hand", count: any_discards });
  if (look) {
    actions.push({ do: "reveal", count: look.count });
    for (const f of look.take || []) actions.push({ do: "move", card: f.card, count: f.count, from: "revealed", to: "hand" });
    actions.push({ do: "put", to: look.rest === "bottom" ? "stack_bottom" : "stack" });
  }
  for (const f of search || []) actions.push({ do: "move", card: f.card, count: f.count, from: "stack", to: "hand" });
  if (draw) actions.push({ do: "reveal", count: draw }, { do: "put", to: "hand" });
  actions.push(...(rest.actions || []).map(action));
  const out = { ...rest, ...(rest.when ? { when: rest.when.map((c) => cond(c)) } : {}) };
  if (actions.length) out.actions = actions; else delete out.actions;
  return out;
}

function modern(args) {
  if (!args || typeof args !== "object") return args;
  const out = { ...args };
  if (out.events) out.events = out.events.map(event);
  if (out.alternatives) out.alternatives = out.alternatives.map((a) => ({ ...a, events: a.events.map(event) }));
  if (out.choose_order) out.choose_order = out.choose_order.map(event);
  if (out.goals) out.goals = out.goals.map((g) => cond(g, true));
  if (out.odds) out.odds = modern(out.odds);
  return out;
}

module.exports = { modern };
