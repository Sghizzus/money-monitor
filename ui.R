# Interfaccia: navbar con le quattro schede, ciascuna un modulo Shiny di R/.
page_navbar(
  title = "Money Monitor",
  theme = bs_theme(version = 5, preset = "shiny"),
  nav_panel("Dashboard", dashboard_ui("dashboard")),
  nav_panel("Budget", budget_ui("budget")),
  nav_panel("Viaggi", viaggi_ui("viaggi"), fillable = FALSE),
  nav_panel("Movimenti", movimenti_ui("movimenti")),
  nav_spacer(),
  nav_item(info_aggiornamento_ui("info"))
)
