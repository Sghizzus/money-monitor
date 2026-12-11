#' Reactive dei budget condivisi tra le schede
#'
#' Non e' un modulo (non ha UI): restituisce i reactive usati da Dashboard,
#' Budget e Movimenti.
#'
#' @param con Pool di connessioni al database ([db_connect()]).
#' @param refresh `reactiveVal` contatore: va incrementato dopo ogni modifica ai dati per ridisegnare le viste.
#' @param budgets_refresh `reactiveVal` contatore, incrementato dopo la modifica dei budget configurati.
#' @return Lista con i reactive `budgets_data` (budget attivi, usati nei calcoli
#'   e nei dropdown dei movimenti) e `budgets_config_data` (tabella di
#'   configurazione).
budgets_reattivi <- function(con, refresh, budgets_refresh) {
  # Budgets attivi, usati per calcoli e dropdown movimenti
  budgets_data <- reactive({
    refresh()
    tbl(con, "budgets") |>
      filter(attivo) |>
      arrange(ordine) |>
      collect()
  })

  # Tutti i budgets per la tabella di configurazione (inclusi inattivi)
  budgets_config_data <- reactive({
    budgets_refresh()
    refresh()
    tbl(con, "budgets") |>
      filter(attivo) |>
      arrange(ordine) |>
      collect()
  })

  list(budgets_data = budgets_data, budgets_config_data = budgets_config_data)
}
