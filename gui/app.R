library(shiny)

ui <- fluidPage(
  
  # ------------------------------------------------------------
  # Load external CSS + JS
  # ------------------------------------------------------------
  tags$head(
    tags$link(rel = "stylesheet", type = "text/css", href = "tabulator.min.css"),
    tags$link(rel = "stylesheet", type = "text/css", href = "style.css"),
    tags$script(src = "tabulator.min.js"),
    tags$script(src = "FloatingWindow.js"),
    tags$script(src = "windowManager.js"),
    tags$script(src = "legsTable.js")
  ),
  
  # ------------------------------------------------------------
  # MENU BAR
  # ------------------------------------------------------------
  div(
    id = "menu_bar",
    class = "menu-bar",
    
    div(
      class = "menu-item", "View",
      div(
        class = "menu-dropdown",
        div(class = "menu-entry", `data-target` = "strategy_panel", "Strategy Legs"),
        div(class = "menu-entry", `data-target` = "optionchains_panel", "Option Chains"),
        div(class = "menu-entry", `data-target` = "greeks_panel", "Greeks"),
        div(class = "menu-entry", `data-target` = "timet_panel", "Time‑t Valuation"),
        div(class = "menu-entry", `data-target` = "stress_panel", "Stress")
      )
    )
  ),
  
  # ------------------------------------------------------------
  # MAIN AREA
  # ------------------------------------------------------------
  div(
    id = "main_area",
    
    # ------------------------------------------------------------
    # CHART PANEL (background panel)
    # ------------------------------------------------------------
    div(
      id = "chart_panel",
      class = "chart-panel",
      
      div(
        class = "chart-header",
        span(class = "chart-title", "Chart"),
        span(class = "chart-btn btn-chart-max", "🗖")  # maximize / restore
      ),
      
      div(
        class = "chart-content",
        # empty for now; will be bound to R later
        p("Chart area placeholder...")
      )
    ),
    
    # ------------------------------------------------------------
    # FLOATING WINDOWS
    # ------------------------------------------------------------
    
    # Strategy Legs
    div(
      class = "floating-panel",
      id = "strategy_panel",
      `data-title` = "Strategy Legs",
      
      div(
        class = "floating-header",
        span("Strategy Legs"),
        div(
          span(class = "header-btn btn-min", "_"),
          span(class = "header-btn btn-max", "🗖"),
          span(class = "header-btn btn-close", "✖")
        )
      ),
      
      div(
        class = "floating-content",
        div(id = "legs_table", tabindex = "0")
      ),
      
      div(class = "resize-handle")
    ),
    
    # Option Chains
    div(
      class = "floating-panel",
      id = "optionchains_panel",
      `data-title` = "Option Chains",
      
      div(
        class = "floating-header",
        span("Option Chains"),
        div(
          span(class = "header-btn btn-min", "_"),
          span(class = "header-btn btn-max", "🗖"),
          span(class = "header-btn btn-close", "✖")
        )
      ),
      
      div(
        class = "floating-content",
        p("Option Chains content goes here...")
      ),
      
      div(class = "resize-handle")
    ),
    
    # Greeks
    div(
      class = "floating-panel",
      id = "greeks_panel",
      `data-title` = "Greeks",
      
      div(
        class = "floating-header",
        span("Greeks"),
        div(
          span(class = "header-btn btn-min", "_"),
          span(class = "header-btn btn-max", "🗖"),
          span(class = "header-btn btn-close", "✖")
        )
      ),
      
      div(
        class = "floating-content",
        p("Greeks content goes here...")
      ),
      
      div(class = "resize-handle")
    ),
    
    # Time‑t Valuation
    div(
      class = "floating-panel",
      id = "timet_panel",
      `data-title` = "Time‑t Valuation",
      
      div(
        class = "floating-header",
        span("Time‑t Valuation"),
        div(
          span(class = "header-btn btn-min", "_"),
          span(class = "header-btn btn-max", "🗖"),
          span(class = "header-btn btn-close", "✖")
        )
      ),
      
      div(
        class = "floating-content",
        p("Time‑t valuation content goes here...")
      ),
      
      div(class = "resize-handle")
    ),
    
    # Stress
    div(
      class = "floating-panel",
      id = "stress_panel",
      `data-title` = "Stress",
      
      div(
        class = "floating-header",
        span("Stress"),
        div(
          span(class = "header-btn btn-min", "_"),
          span(class = "header-btn btn-max", "🗖"),
          span(class = "header-btn btn-close", "✖")
        )
      ),
      
      div(
        class = "floating-content",
        p("Stress content goes here...")
      ),
      
      div(class = "resize-handle")
    )
  )
)

server <- function(input, output, session) {}

options(shiny.launch.browser = TRUE)
shinyApp(ui, server)
