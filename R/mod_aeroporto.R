# Modulo: voce Aeroporto del preventivo (costo per raggiungere l'aeroporto).

#' UI del pannello Aeroporto di partenza del preventivo
#'
#' Pannello dell'accordion (`accordion_panel`) con il modulo di inserimento;
#' il contenuto e' disegnato dal server perche' dipende dal viaggio selezionato.
#'
#' @param id Id del modulo (namespace).
#' @return Un [bslib::accordion_panel()].
aeroporto_pannello_ui <- function(id) {
  accordion_panel(
    "Aeroporto di partenza",
    icon = bs_icon("signpost-split"),
    uiOutput(NS(id, "form"))
  )
}

#' Server del costo per raggiungere l'aeroporto di partenza
#'
#' Voce `Aeroporto`: in auto (ViaMichelin, [costo_tratta_auto()]) o con mezzi
#' pubblici (costo a persona inserito a mano). Il costo e' il totale per tutto
#' il gruppo. Quando si sceglie un volo, l'aeroporto proposto e' quello del volo.
#'
#' @param id Id del modulo (namespace).
#' @param con Pool di connessioni al database ([db_connect()]).
#' @param utente Id dell'utente proprietario dei dati.
#' @param refresh `reactiveVal` contatore: va incrementato dopo ogni modifica ai dati per ridisegnare le viste.
#' @param viaggio_sel `reactive` con la riga del viaggio selezionato (vedi [viaggi_server()]).
#' @param scelta_andata Reactive con l'andata scelta ([volo_server()]).
#' @return Lista con il reactive `preventivo` (voce `Aeroporto` salvata).
aeroporto_server <- function(id, con, utente, refresh, viaggio_sel, scelta_andata) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    output$form <- renderUI({
      v <- viaggio_sel()
      req(v)
      tagList(
        selectInput(
          ns("aer_aeroporto"),
          "Aeroporto",
          choices = aeroporti_partenza,
          selected = isolate(input$aer_aeroporto) %||% "MXP"
        ),
        selectInput(
          ns("aer_modo"),
          "Come ci arrivi",
          choices = c("In auto" = "auto", "Mezzi pubblici" = "mezzi"),
          selected = isolate(input$aer_modo) %||% "auto"
        ),
        conditionalPanel(
          condition = "input.aer_modo == 'auto'",
          ns = ns,
          textInput(
            ns("aer_indirizzo"),
            "Indirizzo di partenza",
            value = indirizzo_partenza(con, utente),
            placeholder = "es. Via Roma 1, Brescia"
          ),
          numericInput(
            ns("aer_parcheggio"),
            "Parcheggio in aeroporto (\u20ac totali)",
            value = isolate(input$aer_parcheggio) %||% 0,
            min = 0,
            step = 0.5
          ),
          uiOutput(ns("aer_info_parcheggio"))
        ),
        conditionalPanel(
          condition = "input.aer_modo == 'mezzi'",
          ns = ns,
          numericInput(
            ns("aer_mezzi_costo"),
            "Costo dei mezzi per tratta (\u20ac)",
            value = isolate(input$aer_mezzi_costo) %||% 0,
            min = 0,
            step = 0.5
          )
        ),
        actionButton(
          ns("btn_calcola_aeroporto"),
          "Calcola e aggiungi",
          icon = icon("calculator"),
          class = "btn-primary w-100 mt-2"
        )
      )
    })

    output$aer_info_parcheggio <- renderUI({
      v <- viaggio_sel()
      req(v, input$aer_aeroporto)
      giorni <- if (!is.na(v$data_andata) && !is.na(v$data_ritorno)) {
        as.integer(v$data_ritorno - v$data_andata) + 1L
      }
      div(
        class = "small text-muted mb-2",
        if (!is.null(giorni)) paste0("Giorni di sosta: ", giorni, ". "),
        tags$a(
          href = link_parcheggi(input$aer_aeroporto),
          target = "_blank",
          rel = "noopener noreferrer",
          "Confronta i parcheggi"
        ),
        ". Inserisci il costo totale del parcheggio."
      )
    })

    preventivo_aeroporto <- reactive({
      refresh()
      v <- viaggio_sel()
      req(v)
      dbGetQuery(
        con,
        "SELECT importo::float8 AS importo, dettaglio
         FROM viaggi_preventivi WHERE viaggio_id = $1 AND voce = 'Aeroporto'",
        params = list(v$id)
      )
    })

    # Quando si sceglie un volo, l'aeroporto di partenza e' quello del volo
    observe({
      ris <- scelta_andata()
      req(ris, ris$origine %in% aeroporti_partenza)
      updateSelectInput(session, "aer_aeroporto", selected = ris$origine)
    })

    observeEvent(input$btn_calcola_aeroporto, {
      v <- viaggio_sel()
      req(v)
      aer <- input$aer_aeroporto
      req(aer)
      solo_andata <- !is.na(v$data_andata) && is.na(v$data_ritorno)
      tratte <- if (solo_andata) 1 else 2
      avviso <- \(msg) showNotification(msg, type = "warning")

      if (identical(input$aer_modo, "mezzi")) {
        costo <- input$aer_mezzi_costo
        if (is.na(costo) || costo < 0) {
          return(avviso("Indica il costo dei mezzi pubblici."))
        }
        importo <- costo * tratte * v$viaggiatori
        dettaglio <- paste0(
          "Mezzi pubblici verso ",
          aer,
          "\n",
          fmt_eur(costo),
          " a persona a tratta",
          if (tratte == 2) " \u00d7 2 (andata e ritorno)" else " (sola andata)",
          if (v$viaggiatori > 1) paste0(" \u00d7 ", v$viaggiatori, " persone")
        )
      } else {
        indirizzo <- trimws(input$aer_indirizzo %||% "")
        parcheggio <- if (solo_andata) 0 else input$aer_parcheggio
        if (nchar(indirizzo) == 0) {
          return(avviso("Indica l'indirizzo di partenza."))
        }
        if (is.na(parcheggio) || parcheggio < 0) {
          return(avviso("Indica il costo del parcheggio (anche 0)."))
        }
        res <- tryCatch(
          withProgress(message = "Calcolo il percorso (ViaMichelin)...", {
            punto <- geocodifica_indirizzo(indirizzo)
            if (is.null(punto)) {
              stop("Indirizzo non riconosciuto.", call. = FALSE)
            }
            list(
              punto = punto,
              tratta = costo_tratta_auto(
                c(lat = punto$lat, lng = punto$lng),
                aeroporti_coordinate[[aer]]
              )
            )
          }),
          error = function(e) {
            avviso(paste("Calcolo non riuscito:", conditionMessage(e)))
            NULL
          }
        )
        req(res)
        t <- res$tratta
        imposta_indirizzo_partenza(con, utente, indirizzo)
        carb_ped <- (t$carburante + t$pedaggi) * tratte
        importo <- carb_ped + parcheggio
        dettaglio <- paste(
          c(
            paste0("Auto da ", res$punto$nome, " a ", aer),
            paste0(
              round(t$km),
              " km \u00b7 carburante ",
              fmt_eur(t$carburante),
              " + pedaggi ",
              fmt_eur(t$pedaggi),
              " a tratta",
              if (tratte == 2) " \u00d7 2" else ""
            ),
            if (parcheggio > 0) paste0("Parcheggio ", fmt_eur(parcheggio))
          ),
          collapse = "\n"
        )
      }

      dbExecute(
        con,
        "INSERT INTO viaggi_preventivi (viaggio_id, voce, importo, dettaglio)
         VALUES ($1, 'Aeroporto', $2, $3)
         ON CONFLICT (viaggio_id, voce) DO UPDATE SET
           importo = EXCLUDED.importo,
           dettaglio = EXCLUDED.dettaglio,
           creato_il = now()",
        list(v$id, round(importo, 2), dettaglio)
      )
      refresh(refresh() + 1)
    })

    list(preventivo = preventivo_aeroporto)
  })
}
