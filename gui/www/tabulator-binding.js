// ------------------------------------------------------------
// Tabulator binding for Strategy Legs
// ------------------------------------------------------------

var legsTabulator = null;       // main table
var legsTabulatorFull = null;   // full modal table

// Compute DTE (days to expiration) from Exp (YYYY-MM-DD or similar)
function dteFormatter(cell) {
  const exp = cell.getRow().getData().exp;
  if (!exp) return "";

  const expDate = new Date(exp);
  if (isNaN(expDate.getTime())) return "";

  const today = new Date();
  today.setHours(0, 0, 0, 0);
  expDate.setHours(0, 0, 0, 0);

  const diffMs = expDate - today;
  return Math.round(diffMs / (1000 * 60 * 60 * 24));
}

// Template for an empty option row
function emptyRow() {
  return {
    show: true,
    spread: "",
    side: "",
    qty: null,
    symbol: "",
    exp: "",
    strike: null,
    type: "",
    price: null,
    dte: "",
    debit_credit: "",
    greek: ""
  };
}

// Build initial data: 1 stock row + 100 empty option rows
function buildInitialData() {
  const data = [
    {
      show: true,
      spread: "STK",
      side: "",
      qty: null,
      symbol: "",
      exp: "",
      strike: null,
      type: "Stock",
      price: null,
      dte: "",
      debit_credit: "",
      greek: ""
    }
  ];
  for (let i = 0; i < 100; i++) {
    data.push(emptyRow());
  }
  return data;
}

// Common column definition
function legsColumns() {
  return [
    // Show / hide checkbox
    {
      title: "",
      field: "show",
      width: 40,
      hozAlign: "center",
      formatter: "tickCross",
      formatterParams: { crossElement: false },
      editor: "tickCross"
    },

    // Spread
    {
      title: "Spread",
      field: "spread",
      width: 90,
      editor: "input"
    },

    // Side: Buy/Sell
    {
      title: "Side",
      field: "side",
      width: 80,
      editor: "list",
      editorParams: {
        values: [
          { label: "Buy", value: "Buy" },
          { label: "Sell", value: "Sell" }
        ]
      }
    },

    // Qty: positive integers
    {
      title: "Qty",
      field: "qty",
      width: 70,
      hozAlign: "right",
      editor: "number",
      editorParams: { min: 1, step: 1 }
    },

    // Symbol
    {
      title: "Symbol",
      field: "symbol",
      width: 120,
      editor: "input"
    },

    // Exp: free input, with format hint
    {
      title: "Exp",
      field: "exp",
      width: 110,
      editor: "input",
      headerTooltip: "Use format: YYYY-MM-DD"
    },

    // Strike: positive only
    {
      title: "Strike",
      field: "strike",
      width: 100,
      hozAlign: "right",
      editor: "number",
      editorParams: { min: 0, step: 0.5 }
    },

    // Type: C/P or Stock
    {
      title: "Type",
      field: "type",
      width: 80,
      editor: "list",
      editorParams: {
        values: [
          { label: "Call", value: "C" },
          { label: "Put",  value: "P" }
        ]
      }
    },

    // Price
    {
      title: "Price",
      field: "price",
      width: 90,
      hozAlign: "right",
      editor: "input"
    },

    // DTE: computed, not editable
    {
      title: "DTE",
      field: "dte",
      width: 70,
      hozAlign: "right",
      formatter: dteFormatter
    },

    // Debit/Credit placeholder
    {
      title: "Debit/Credit",
      field: "debit_credit",
      width: 110,
      hozAlign: "right",
      editor: false
    },

    // Greek placeholder
    {
      title: "Greek",
      field: "greek",
      width: 80,
      editor: false
    }
  ];
}

// ------------------------------------------------------------
// Helper: enforce stock row invariants for a table
// ------------------------------------------------------------
function enforceStockRow(table) {
  const rows = table.getRows();
  if (rows.length === 0) return;

  const firstRow = rows[0];
  const data = firstRow.getData();
  data.spread = "STK";
  data.type = "Stock";
  firstRow.update(data);
}

// ------------------------------------------------------------
// Shiny -> JS: initialize main Tabulator
// ------------------------------------------------------------
Shiny.addCustomMessageHandler("init_legs_tabulator", function(message) {

  if (!legsTabulator) {
    const initialData = buildInitialData();

    legsTabulator = new Tabulator("#legs_tabulator", {
      data: initialData,
      layout: "fitData",      // columns sized to content; remaining space is just background
      reactiveData: false,
      autoColumns: false,
      rowHeader: false,
      height: "100%",

      columns: legsColumns(),

      cellEdited: function(cell) {
        const row = cell.getRow();
        const field = cell.getField();

        // Keep stock row consistent if user edits its Spread/Type
        const rows = legsTabulator.getRows();
        const rowIndex = rows.indexOf(row);
        if (rowIndex === 0) {
          const data = row.getData();
          if (field === "spread") {
            data.spread = "STK";
          }
          if (field === "type") {
            data.type = "Stock";
          }
          row.update(data);
        }

        const updated = legsTabulator.getData();
        Shiny.setInputValue("legs_tabulator_data", updated, { priority: "event" });
      },

      dataLoaded: function() {
        enforceStockRow(legsTabulator);
      }
    });
  }
});

// ------------------------------------------------------------
// Shiny -> JS: initialize full Tabulator in modal
// ------------------------------------------------------------
Shiny.addCustomMessageHandler("init_legs_tabulator_full", function(message) {

  if (!legsTabulatorFull) {
    const initialData = buildInitialData();

    legsTabulatorFull = new Tabulator("#legs_tabulator_full", {
      data: initialData,
      layout: "fitData",
      reactiveData: false,
      autoColumns: false,
      rowHeader: false,
      height: "100%",

      columns: legsColumns(),

      cellEdited: function(cell) {
        const row = cell.getRow();
        const field = cell.getField();

        const rows = legsTabulatorFull.getRows();
        const rowIndex = rows.indexOf(row);
        if (rowIndex === 0) {
          const data = row.getData();
          if (field === "spread") {
            data.spread = "STK";
          }
          if (field === "type") {
            data.type = "Stock";
          }
          row.update(data);
        }

        const updated = legsTabulatorFull.getData();
        Shiny.setInputValue("legs_tabulator_full_data", updated, { priority: "event" });
      },

      dataLoaded: function() {
        enforceStockRow(legsTabulatorFull);
      }
    });
  }
});
