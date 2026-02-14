document.addEventListener("DOMContentLoaded", function () {

  function isValidDate(dateStr) {
    if (!/^\d{4}-\d{2}-\d{2}$/.test(dateStr)) return false;
    const d = new Date(dateStr);
    return !isNaN(d.getTime()) && dateStr === d.toISOString().slice(0, 10);
  }

  function isFutureDate(dateStr) {
    const today = new Date();
    today.setHours(0,0,0,0);
    const d = new Date(dateStr);
    return d >= today;
  }

  const initialData = [];
  for (let i = 1; i <= 60; i++) {
    initialData.push({
      leg: i,
      use: true,
      type: "",
      side: "",
      strike: "",
      expiry: "",
      qty: "",
      premium: "",
      dte: "",
      credit: "",
      delta: "",
      gamma: "",
      theta: "",
      vega: ""
    });
  }

  const table = new Tabulator("#legs_table", {
    height: "350px",  //default; will be overridden when maximized
    layout: "fitColumns",
    reactiveData: true,

    history: true,
    historyUndoActions: ["cellEdit", "rowAdd", "rowDelete"],
    historyRedoActions: ["cellEdit", "rowAdd", "rowDelete"],

    cellValidationFailed: function(cell, value){
      alert(
        "Invalid value: " + value +
        "\n\nCorrect format:\n" +
        "- Strike: positive number\n" +
        "- Expiry: YYYY-MM-DD, not in the past"
      );
    },

    columns: [

      { title: "Use?", field: "use", width: 60, hozAlign: "center",
        formatter: "tickCross", editor: true },

      { title: "Leg", field: "leg", width: 60, hozAlign: "center" },

      {
        title: "Type",
        field: "type",
        editor: "select",
        editorParams: { values: ["Call", "Put", "Underlying"] },
        cellEdited: function(cell){
          const row = cell.getRow();
          const type = row.getData().type;

          if (type === "Underlying") {
            row.update({
              strike: "-",
              expiry: "-",
              dte: "-"
            });
          }
        }
      },

      {
        title: "Side",
        field: "side",
        editor: "select",
        editorParams: { values: ["Buy", "Sell"] }
      },

      {
        title: "Strike",
        field: "strike",
        editor: "number",
        validator: ["min:0", "numeric"]
      },

      {
        title: "Expiry",
        field: "expiry",
        editor: "input",
        validator: function(cell, value){
          if (value === "-") return true;
          if (value === "") return false;
          if (!isValidDate(value)) return false;
          if (!isFutureDate(value)) return false;
          return true;
        },
        cellEdited: function(cell){
          const value = cell.getValue();
          if (value === "-") return;

          if (isValidDate(value)) {
            const today = new Date();
            const exp = new Date(value);
            const diff = Math.round((exp - today) / (1000 * 60 * 60 * 24));
            cell.getRow().update({ dte: diff });
          }
        }
      },

      {
        title: "Qty",
        field: "qty",
        editor: "number",
        validator: ["integer"]
      },

      {
        title: "Premium",
        field: "premium",
        editor: "number"
      },

      { title: "DTE", field: "dte", hozAlign: "center" },

      { title: "Credit/Debit", field: "credit", editor: "number" },

      {
        title: "Greek",
        field: "delta",
        hozAlign: "center",
        headerMenu: [
          { label: "Delta (Δ)", action: (e, col) => col.updateDefinition({ title: "Δ", field: "delta" }) },
          { label: "Gamma (Γ)", action: (e, col) => col.updateDefinition({ title: "Γ", field: "gamma" }) },
          { label: "Theta (Θ)", action: (e, col) => col.updateDefinition({ title: "Θ", field: "theta" }) },
          { label: "Vega",      action: (e, col) => col.updateDefinition({ title: "Vega", field: "vega" }) }
        ]
      },

      {
        title: "Del",
        width: 60,
        hozAlign: "center",
        formatter: () => "<button style='padding:2px 6px;'>✖</button>",
        cellClick: function(e, cell){
          const row = cell.getRow();
          const data = row.getData();
          if (confirm(`Delete leg ${data.leg}?`)) row.delete();
        }
      }
    ],

    data: initialData
  });

});
