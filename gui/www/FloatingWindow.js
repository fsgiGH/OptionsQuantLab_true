document.addEventListener("DOMContentLoaded", function () {

  const panels = document.querySelectorAll(".floating-panel");
  const collapsedHeight = parseInt(
    getComputedStyle(document.documentElement).getPropertyValue("--collapsed-height")
  );

  const DEFAULT_EXPANDED_HEIGHT = "300px";

  panels.forEach(panel => {

    const header       = panel.querySelector(".floating-header");
    const btnMin       = panel.querySelector(".btn-min");
    const btnMax       = panel.querySelector(".btn-max");
    const btnClose     = panel.querySelector(".btn-close");
    const resizeHandle = panel.querySelector(".resize-handle");

    // Initialize expanded height
    panel.dataset.expandedHeight = DEFAULT_EXPANDED_HEIGHT;

    let isDragging = false;
    let offsetX = 0;
    let offsetY = 0;

    // ------------------------------------------------------------
    // Bring panel to front
    // ------------------------------------------------------------
    function bringToFront() {
      let maxZ = 10000;
      document.querySelectorAll(".floating-panel").forEach(p => {
        const z = parseInt(window.getComputedStyle(p).zIndex || "0", 10);
        if (z > maxZ) maxZ = z;
      });
      panel.style.zIndex = maxZ + 1;
    }

    // ------------------------------------------------------------
    // DRAGGING
    // ------------------------------------------------------------
    header.addEventListener("mousedown", function (e) {
      if (panel.classList.contains("maximized")) return;
      isDragging = true;
      offsetX = e.clientX - panel.offsetLeft;
      offsetY = e.clientY - panel.offsetTop;
      bringToFront();
    });

    document.addEventListener("mousemove", function (e) {
      if (isDragging) {
        panel.style.left = (e.clientX - offsetX) + "px";
        panel.style.top  = (e.clientY - offsetY) + "px";
      }
    });

    document.addEventListener("mouseup", function () {
      isDragging = false;
    });

    // ------------------------------------------------------------
    // RESIZING
    // ------------------------------------------------------------
    let isResizing = false;

    resizeHandle.addEventListener("mousedown", function (e) {
      if (panel.classList.contains("maximized")) return;
      isResizing = true;
      bringToFront();
      e.preventDefault();
    });

    document.addEventListener("mousemove", function (e) {
      if (isResizing) {
        panel.style.width  = (e.clientX - panel.offsetLeft) + "px";
        panel.style.height = (e.clientY - panel.offsetTop)  + "px";

        // Update expanded height when user resizes
        panel.dataset.expandedHeight = panel.offsetHeight + "px";
      }
    });

    document.addEventListener("mouseup", function () {
      isResizing = false;
    });

    // ------------------------------------------------------------
    // MINIMIZE / RESTORE (collapse / expand)
    // ------------------------------------------------------------
    btnMin.addEventListener("click", function () {

      // If maximized, restore first, then collapse
      if (panel.classList.contains("maximized")) {
        btnMax.click();
        setTimeout(() => {
          const content = panel.querySelector(".floating-content");
          content.style.display = "none";
          panel.style.height = collapsedHeight + "px";
          if (window.windowManager_recomputeStack) {
            setTimeout(() => window.windowManager_recomputeStack(), 20);
          }
        }, 120);
        return;
      }

      const content     = panel.querySelector(".floating-content");
      const isCollapsed = (window.getComputedStyle(content).display === "none");

      if (isCollapsed) {
        // EXPAND
        content.style.display = "block";
        panel.style.height = panel.dataset.expandedHeight;
        
        // Strategy panel: fix Tabulator after expand
        if (panel.id === "strategy_panel") {
          setTimeout(() => {
            const tab = Tabulator.findTable("#legs_table")[0];
            if (tab) {
              tab.setHeight(panel.dataset.expandedHeight || "350px");
              tab.redraw(true);
            }
          }, 80);
        }
      } else {
        // COLLAPSE
        content.style.display = "none";
        panel.style.height = collapsedHeight + "px";
      }

      if (window.windowManager_recomputeStack) {
        setTimeout(() => window.windowManager_recomputeStack(), 20);
      }
    });

    // ------------------------------------------------------------
    // MAXIMIZE / RESTORE
    // ------------------------------------------------------------
    btnMax.addEventListener("click", function () {
      bringToFront();

      if (panel.classList.contains("maximized")) {
        // RESTORE
        panel.classList.remove("maximized");

        panel.style.top    = panel.dataset.maxPrevTop    || "200px";
        panel.style.left   = panel.dataset.maxPrevLeft   || "200px";
        panel.style.width  = panel.dataset.maxPrevWidth  || "400px";

        const content = panel.querySelector(".floating-content");

        // Restore to collapsed or expanded depending on previous state
        if (panel.dataset.wasCollapsedBeforeMaximize === "true") {
          content.style.display = "none";
          panel.style.height = collapsedHeight + "px";
        } else {
          content.style.display = "block";
          panel.style.height = panel.dataset.expandedHeight;
        }

        setTimeout(() => {
          if (panel.id === "strategy_panel") {
            const tab = Tabulator.findTable("#legs_table")[0];
            if (tab) {
              tab.redraw(true);
            }
          }
        }, 80);

        if (window.windowManager_recomputeStack) {
          setTimeout(() => window.windowManager_recomputeStack(), 20);
        }

      } else {
        // MAXIMIZE

        // Store whether panel was collapsed or expanded
        const content = panel.querySelector(".floating-content");
        panel.dataset.wasCollapsedBeforeMaximize =
          (window.getComputedStyle(content).display === "none") ? "true" : "false";

        // Save geometry
        const rect = panel.getBoundingClientRect();
        panel.dataset.maxPrevTop    = rect.top    + "px";
        panel.dataset.maxPrevLeft   = rect.left   + "px";
        panel.dataset.maxPrevWidth  = rect.width  + "px";
        panel.dataset.maxPrevHeight = rect.height + "px";

        panel.classList.add("maximized");
        panel.style.top    = "20px";
        panel.style.left   = "0px";
        panel.style.width  = "100vw";
        panel.style.height = "calc(100vh - 20px)";

        setTimeout(() => {
          if (panel.id === "strategy_panel") {
            const tab = Tabulator.findTable("#legs_table")[0];
            if (tab) {
              const content = panel.querySelector(".floating-content");
              const h = content.clientHeight || (window.innerHeight - 60);
              tab.setHeight(h + "px");
              tab.redraw(true);
            }
          }
        }, 80);
      }
    });

    // ------------------------------------------------------------
    // CLOSE
    // ------------------------------------------------------------
    btnClose.addEventListener("click", function () {
      panel.style.display = "none";
      if (window.windowManager_recomputeStack) {
        setTimeout(() => window.windowManager_recomputeStack(), 20);
      }
    });

    header.addEventListener("mousedown", bringToFront);

  });

});
