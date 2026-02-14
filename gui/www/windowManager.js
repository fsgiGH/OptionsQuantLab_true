document.addEventListener("DOMContentLoaded", function () {

  // Order of stacked panels (bottom to top)
  const stackedOrder = [
    "strategy_panel",
    "optionchains_panel",
    "greeks_panel",
    "timet_panel",
    "stress_panel"
  ];

  // ------------------------------------------------------------
  // Helpers
  // ------------------------------------------------------------
  function getCollapsedHeight() {
    return parseInt(
      getComputedStyle(document.documentElement)
        .getPropertyValue("--collapsed-height")
    );
  }

  function getPanelHeight(panel) {
    if (panel.classList.contains("maximized")) return 0;

    const content = panel.querySelector(".floating-content");
    const display = window.getComputedStyle(content).display;

    if (display === "none") return getCollapsedHeight();
    return panel.offsetHeight || getCollapsedHeight();
  }

  // ------------------------------------------------------------
  // Resize chart panel (only in normal state)
  // ------------------------------------------------------------
  function resizeChartPanel() {
    const chart = document.getElementById("chart_panel");
    if (!chart) return;

    // Do not touch geometry when maximized
    if (chart.classList.contains("maximized")) return;

    const collapsedHeight = getCollapsedHeight();
    const spacing = Math.round(collapsedHeight * 0.01); // your choice
    const numPanels = stackedOrder.length;
    const menuBarHeight = 20;

    const totalStackHeight =
      numPanels * collapsedHeight + (numPanels - 1) * spacing;

    const top = menuBarHeight + 2;
    const bottom = totalStackHeight + 4;

    chart.style.top = top + "px";
    chart.style.left = "25vw";
    chart.style.width = "55vw";
    chart.style.height = `calc(100vh - ${top + bottom}px)`;
  }

  // ------------------------------------------------------------
  // Recompute vertical positions of all stacked panels
  // ------------------------------------------------------------
  function recomputeStackPositions() {
    const collapsedHeight = getCollapsedHeight();
    const spacing = Math.round(collapsedHeight * 0.01);
    const numPanels = stackedOrder.length;
    const menuBarHeight = 20;

    const totalStackHeight =
      numPanels * collapsedHeight + (numPanels - 1) * spacing;

    let currentTop =
      window.innerHeight - totalStackHeight - menuBarHeight;

    let baseZ = 30000;

    stackedOrder.forEach((id, index) => {
      const panel = document.getElementById(id);
      if (!panel) return;

      if (panel.classList.contains("maximized")) return;
      if (panel.style.display === "none") return;

      panel.style.top = currentTop + "px";
      panel.style.left = "25vw";
      panel.style.width = "70vw";

      panel.style.zIndex = baseZ + index;

      const height = getPanelHeight(panel);
      currentTop += height + spacing;
    });

    resizeChartPanel();
  }

  // Expose to FloatingWindow.js
  window.windowManager_recomputeStack = recomputeStackPositions;

  // Initial layout
  setTimeout(recomputeStackPositions, 150);

  // On window resize, recompute layout
  window.addEventListener("resize", function () {
    setTimeout(() => {
      recomputeStackPositions();
      resizeChartPanel();
    }, 50);
  });

  // ------------------------------------------------------------
  // Reopen windows from menu
  // ------------------------------------------------------------
  document.querySelectorAll(".menu-entry").forEach(entry => {
    entry.addEventListener("click", function () {
      const target = this.dataset.target;
      const panel = document.getElementById(target);
      if (!panel) return;

      panel.style.display = "block";
      panel.classList.remove("maximized");

      let maxZ = 10000;
      document.querySelectorAll(".floating-panel").forEach(p => {
        const z = parseInt(window.getComputedStyle(p).zIndex || "0", 10);
        if (z > maxZ) maxZ = z;
      });
      panel.style.zIndex = maxZ + 1;

      setTimeout(() => recomputeStackPositions(), 20);
    });
  });

  // ------------------------------------------------------------
  // Chart maximize / restore via its own header button
  // ------------------------------------------------------------
  const chart = document.getElementById("chart_panel");
  const chartMaxBtn = chart ? chart.querySelector(".btn-chart-max") : null;

  if (chart && chartMaxBtn) {
    chartMaxBtn.addEventListener("click", function () {
      if (chart.classList.contains("maximized")) {
        chart.classList.remove("maximized");
        resizeChartPanel();
      } else {
        chart.classList.add("maximized");
        chart.style.top = "20px";
        chart.style.left = "0px";
        chart.style.width = "100%";
        chart.style.height = "calc(100vh - 20px)";
      }
    });
  }

});
