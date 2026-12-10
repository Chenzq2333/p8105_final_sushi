(() => {
  const { names, menus } = JSON.parse(document.getElementById("catalog-data").textContent);
  const byId = (name) => document.getElementById("catalog-" + name);
  const size = byId("size");
  const strategy = byId("strategy");
  const remove = byId("remove");
  const add = byId("add");
  const count = (n) => n.toLocaleString("en-US");
  const expected = (n) => n.toLocaleString("en-US", { minimumFractionDigits: 1, maximumFractionDigits: 1 });
  const dishList = (ids) => ids.map((id) => names[id]).join(", ");

  function menu(name) {
    return menus.find((entry) => entry.size === Number(size.value) && entry.name === name);
  }

  function showBaselines() {
    const pair = Array.from(strategy.options, (option) => menu(option.value));
    const rows = [
      ["Dishes", (entry) => dishList(entry.ids)],
      ["Expected reach", (entry) => expected(entry.reach)],
      ["Recorded", (entry) => count(entry.recorded)],
      ["Expected additional", (entry) => expected(entry.reach - entry.recorded)],
      ["Range allowed by ratings", (entry) => count(entry.recorded) + " to " + count(entry.upper)],
      ["Expected to like this menu only", (entry) => expected(entry.exclusive)]
    ];
    const table = byId("baselines");
    table.replaceChildren();
    for (const [heading, value] of rows) {
      const row = table.insertRow();
      const label = document.createElement("th");
      label.scope = "row";
      label.textContent = heading;
      row.append(label);
      for (const entry of pair) row.insertCell().textContent = value(entry);
    }
  }

  function replacements() {
    return menu(strategy.value).swaps.find((group) => group.remove_id === Number(remove.value)).options;
  }

  function showSwap() {
    const start = menu(strategy.value);
    const [incoming, recorded, upper, reach, gained, lost] = replacements().find(([id]) => id === Number(add.value));
    const net = gained - lost;
    byId("order").textContent = dishList(start.ids.map((id) => id === Number(remove.value) ? incoming : id));
    byId("reach").textContent = expected(reach);
    byId("recorded").textContent = count(recorded);
    byId("predicted").textContent = expected(reach - recorded);
    byId("range").textContent = count(recorded) + " to " + count(upper);
    byId("gained").textContent = expected(gained);
    byId("lost").textContent = expected(lost);
    byId("net").textContent = Math.abs(net) < 0.05 ? "0.0" : (net > 0 ? "+" : "") + expected(net);
  }

  function loadReplacements() {
    const previous = add.value;
    add.replaceChildren(...replacements().map(([id]) => new Option(names[id], id)));
    if (previous && Array.from(add.options).some((option) => option.value === previous)) {
      add.value = previous;
    }
    showSwap();
  }

  function loadMenu() {
    const start = menu(strategy.value);
    remove.replaceChildren(...start.ids.map((id) => new Option(names[id], id)));
    loadReplacements();
  }

  function loadSize() {
    showBaselines();
    loadMenu();
  }

  size.addEventListener("change", loadSize);
  strategy.addEventListener("change", loadMenu);
  remove.addEventListener("change", loadReplacements);
  add.addEventListener("change", showSwap);
  loadSize();
})();
