(() => {
  const { names, menus } = JSON.parse(document.getElementById("catalog-data").textContent);
  const byId = (name) => document.getElementById("catalog-" + name);
  const size = byId("size");
  const strategy = byId("strategy");
  const remove = byId("remove");
  const add = byId("add");
  const count = (n) => n.toLocaleString("en-US");
  const dishList = (ids) => ids.map((id) => names[id]).join(", ");

  function menu(name) {
    return menus.find((entry) => entry.size === Number(size.value) && entry.name === name);
  }

  function showBaselines() {
    const pair = Array.from(strategy.options, (option) => menu(option.value));
    const rows = [
      ["Dishes", (entry) => dishList(entry.ids)],
      ["Estimated reach", (entry) => count(entry.reach)],
      ["Recorded", (entry) => count(entry.recorded)],
      ["Predicted only", (entry) => count(entry.reach - entry.recorded)],
      ["Reached by this menu only", (entry) => count(entry.exclusive)]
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
    const [incoming, recorded, gained, lost] = replacements().find(([id]) => id === Number(add.value));
    const net = gained - lost;
    const reach = start.reach + net;
    byId("order").textContent = dishList(start.ids.map((id) => id === Number(remove.value) ? incoming : id));
    byId("reach").textContent = count(reach);
    byId("recorded").textContent = count(recorded);
    byId("predicted").textContent = count(reach - recorded);
    byId("gained").textContent = count(gained);
    byId("lost").textContent = count(lost);
    byId("net").textContent = (net > 0 ? "+" : "") + count(net);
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
