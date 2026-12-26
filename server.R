# Server: gestisce il ritorno del login Microsoft, identifica l'utente e, solo se
# attivo, crea la connessione al database e avvia i moduli Shiny di R/.
function(input, output, session) {
  thematic_shiny()

  base_url <- auth_app_url()
  # `esci` e `errore` portano alla pagina di accesso senza login automatico
  vai <- function(errore = NULL, esci = FALSE) {
    url <- if (!is.null(errore)) {
      paste0(base_url, "?errore=", errore)
    } else if (esci) {
      paste0(base_url, "?esci=1")
    } else {
      base_url
    }
    session$sendCustomMessage("vai", url)
  }

  observeEvent(input$esci, vai(esci = TRUE))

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

      claims <- NULL
      utente <- tryCatch(
        {
          claims <- auth_claims(query$code)
          utente_da_claims(con, claims)
        },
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
      if (utente$stato == "sospeso") {
        showModal(modalDialog(
          title = "Account sospeso",
          "Il tuo account e' sospeso.",
          footer = actionButton("esci_modale", "Esci"),
          easyClose = FALSE
        ))
        observeEvent(input$esci_modale, vai(esci = TRUE))
        return()
      }

      # Ricorda l'account per preselezionarlo al prossimo accesso
      hint <- auth_hint_da_claims(claims)
      if (!is.null(hint)) {
        session$sendCustomMessage("salva_account", hint)
      }

      u <- utente$id
      refresh <- reactiveVal(0)
      budgets_refresh <- reactiveVal(0)

      # Quando i dati cambiano si svuota la cache dei calcoli (priorita' alta:
      # prima che le viste si ricalcolino)
      observeEvent(
        refresh(),
        cache_svuota(u),
        ignoreInit = TRUE,
        priority = 1000
      )
      observeEvent(
        budgets_refresh(),
        cache_svuota(u),
        ignoreInit = TRUE,
        priority = 1000
      )

      # Garantisce lo snapshot storico del mese corrente (anche a cambio mese)
      sincronizza_budgets_storico(con, u)

      info_aggiornamento_server("info", con)

      if (
        nrow(dbGetQuery(
          con,
          "SELECT 1 FROM conti_utenti WHERE utente_id = $1 LIMIT 1",
          params = list(u)
        )) ==
          0
      ) {
        showNotification(
          "Nessun conto bancario collegato: le schede restano vuote finche' non colleghi un conto.",
          type = "message",
          duration = NULL
        )
      }

      budget <- budgets_reattivi(con, u, refresh, budgets_refresh)
      dashboard <- dashboard_server(
        "dashboard",
        con,
        u,
        refresh,
        budget$budgets_data
      )
      budget_server(
        "budget",
        con,
        u,
        refresh,
        budgets_refresh,
        budget$budgets_data,
        budget$budgets_config_data,
        dashboard$guadagni_rv
      )
      viaggi <- viaggi_server("viaggi", con, u, refresh)
      movimenti_server(
        "movimenti",
        con,
        u,
        refresh,
        budget$budgets_data,
        viaggi$viaggi_rv
      )
    },
    once = TRUE
  )
}
