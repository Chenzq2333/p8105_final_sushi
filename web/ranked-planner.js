(() => {
  "use strict";

  const data = JSON.parse(document.getElementById("ranked-data").textContent);
  const menuSize = document.getElementById("ranked-size");
  const startingMenu = document.getElementById("ranked-strategy");
  const dishes = Array.from(document.querySelectorAll('input[name="ranked-dish"]'), input => ({
    input,
    bit: Number(input.value),
    name: input.labels[0].textContent.trim()
  }));
  const counts = new Intl.NumberFormat("en-US");
  const percents = new Intl.NumberFormat("en-US", { style: "percent", maximumFractionDigits: 2 });

  function dishesIn(mask) {
    return dishes.filter(dish => (mask & dish.bit) !== 0).map(dish => dish.name);
  }

  function updateOrder() {
    const mask = dishes.reduce((order, dish) => dish.input.checked ? order | dish.bit : order, 0);
    const names = dishesIn(mask);
    const size = names.length;
    if (size > 0) menuSize.value = String(size);
    const sizeLabel = size === 1 ? "1 dish" : `${size} dishes`;
    const reached = data.reached[mask];
    document.getElementById("ranked-reach").textContent =
      `${counts.format(reached)} of ${counts.format(data.total)} diners (${percents.format(reached / data.total)}) get a top-three dish.`;
    document.getElementById("ranked-order").textContent = size
      ? `Your ${size}-dish order includes ${names.join(", ")}.`
      : "Your order is empty. Choose a dish to start a new order.";

    const comparison = document.getElementById("ranked-comparison");
    comparison.hidden = size === 0;
    if (size === 0) return;

    document.getElementById("ranked-comparison-title").textContent = `Compare menus with ${sizeLabel}`;
    for (const [strategy, column] of [["coverage", 1], ["popularity", 2]]) {
      const baseline = data[strategy];
      const baselineMask = baseline.start[size];
      const baselineReach = data.reached[baselineMask];
      document.getElementById("ranked-dishes").cells[column].textContent = dishesIn(baselineMask).join(", ");
      document.getElementById("ranked-baseline-reach").cells[column].textContent =
        `${counts.format(baselineReach)} (${percents.format(baselineReach / data.total)})`;
      document.getElementById("ranked-gained").cells[column].textContent = counts.format(baseline.gained[mask]);
      document.getElementById("ranked-lost").cells[column].textContent = counts.format(baseline.lost[mask]);
    }
  }

  function selectOrder(mask) {
    for (const dish of dishes) dish.input.checked = (mask & dish.bit) !== 0;
    updateOrder();
  }

  function restoreStart() {
    selectOrder(data[startingMenu.value].start[Number(menuSize.value)]);
  }

  menuSize.addEventListener("change", restoreStart);
  startingMenu.addEventListener("change", restoreStart);
  document.getElementById("ranked-restore").addEventListener("click", restoreStart);
  document.getElementById("ranked-clear").addEventListener("click", () => selectOrder(0));
  for (const dish of dishes) dish.input.addEventListener("change", updateOrder);
  restoreStart();
})();
