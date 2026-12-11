# Server: crea la connessione al database e avvia i moduli Shiny di R/.
function(input, output, session) {
  thematic_shiny()

  con <- db_connect()
  onStop(function() poolClose(con))

  refresh <- reactiveVal(0)
  budgets_refresh <- reactiveVal(0)

  # Garantisce lo snapshot storico del mese corrente (anche a cambio mese)
  sincronizza_budgets_storico(con)

  info_aggiornamento_server("info", con)

  budget <- budgets_reattivi(con, refresh, budgets_refresh)
  dashboard <- dashboard_server("dashboard", con, refresh, budget$budgets_data)
  budget_server(
    "budget",
    con,
    refresh,
    budgets_refresh,
    budget$budgets_data,
    budget$budgets_config_data,
    dashboard$guadagni_rv
  )
  viaggi <- viaggi_server("viaggi", con, refresh)
  movimenti_server(
    "movimenti",
    con,
    refresh,
    budget$budgets_data,
    viaggi$viaggi_rv
  )
}
