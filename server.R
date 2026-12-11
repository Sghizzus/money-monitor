# Server: gestisce il ritorno del login Microsoft, identifica l'utente e, solo se
# attivo, crea la connessione al database e avvia i moduli Shiny di R/.
function(input, output, session) {
  thematic_shiny()

  base_url <- auth_app_url()
  vai <- function(errore = NULL) {
    url <- if (is.null(errore)) base_url else paste0(base_url, "?errore=", errore)
    session$sendCustomMessage("vai", url)
  }

  observeEvent(input$esci, vai())

  observeEvent(
    session$clientData$url_search,
    {
      query <- parseQueryString(session$clientData$url_search)
      if (is.null(query$code)) {
        return()
      }

      # Il code e' monouso: tolgo subito i parametri dall'URL
      session$sendCustomMessage("pulisci_url", base_url)

      if (!auth_state_valido(query$state)) {
        return(vai("accesso"))
      }

      con <- db_connect()
      onStop(function() poolClose(con))

      utente <- tryCatch(
        utente_da_claims(con, auth_claims(query$code)),
        error = function(e) {
          log4r::error(logger_db, paste("Login fallito:", conditionMessage(e)))
          "errore"
        }
      )
      if (identical(utente, "errore")) {
        return(vai("accesso"))
      }
      if (is.null(utente)) {
        return(vai("limite"))
      }
      if (utente$stato != "attivo") {
        showModal(modalDialog(
          title = "Account in attesa",
          "Il tuo account e' stato creato ma non e' ancora attivo.",
          footer = actionButton("esci_modale", "Esci"),
          easyClose = FALSE
        ))
        observeEvent(input$esci_modale, vai())
        return()
      }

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
    },
    once = TRUE
  )
}
