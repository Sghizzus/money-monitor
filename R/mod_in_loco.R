# Modulo: voce Spese in loco del preventivo (stima con Claude, modificabile).

#' UI del pannello Spese in loco del preventivo
#'
#' Pannello dell'accordion (`accordion_panel`); il contenuto e' disegnato dal
#' server perche' dipende dal viaggio selezionato.
#'
#' @param id Id del modulo (namespace).
#' @return Un [bslib::accordion_panel()].
in_loco_pannello_ui <- function(id) {
  accordion_panel(
    "Spese in loco",
    icon = bs_icon("geo-alt-fill"),
    uiOutput(NS(id, "form"))
  )
}

#' Server del preventivo delle spese in loco
#'
#' Voce `In loco`: cibo, trasporti locali e attivita' (euro a persona al
#' giorno) piu' il carburante se c'e' un'auto a noleggio (totale del gruppo).
#' I valori si propongono con [stima_in_loco()] e si possono correggere prima
#' di salvare. Salvato il totale per tutto il gruppo.
#'
#' @param id Id del modulo (namespace).
#' @param con Pool di connessioni al database ([db_connect()]).
#' @param refresh `reactiveVal` contatore: va incrementato dopo ogni modifica ai dati per ridisegnare le viste.
#' @param viaggio_sel `reactive` con la riga del viaggio selezionato (vedi [viaggi_server()]).
#' @param noleggio `reactive` con la voce `Noleggio auto` salvata (righe vuote se assente).
#' @param alloggio `reactive` con la voce `Alloggio` salvata: se e' "Ospiti da amici" la casella omonima parte spuntata.
#' @return Lista con il reactive `preventivo` (voce `In loco` salvata).
in_loco_server <- function(id, con, refresh, viaggio_sel, noleggio, alloggio) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    ha_auto <- reactive(nrow(noleggio()) > 0)
    da_amici <- reactive({
      a <- alloggio()
      nrow(a) > 0 && grepl("^Ospiti da amici", a$dettaglio[1])
    })

    output$form <- renderUI({
      v <- viaggio_sel()
      req(v)
      giorni_default <- if (is.na(v$data_andata) || is.na(v$data_ritorno)) {
        3
      } else {
        as.integer(v$data_ritorno - v$data_andata) + 1L
      }
      campo <- function(id_campo, etichetta) {
        numericInput(
          ns(id_campo),
          etichetta,
          value = isolate(input[[id_campo]]) %||% 0,
          min = 0,
          step = 1
        )
      }
      tagList(
        numericInput(
          ns("loc_giorni"),
          "Giorni di permanenza",
          value = isolate(input$loc_giorni) %||% max(1L, giorni_default),
          min = 1,
          step = 1
        ),
        selectInput(
          ns("loc_stile"),
          "Stile di viaggio",
          choices = c(
            "Economico" = "economico",
            "Medio" = "medio",
            "Lussuoso" = "lussuoso"
          ),
          selected = isolate(input$loc_stile) %||% "medio"
        ),
        checkboxInput(
          ns("loc_amici"),
          "Ospiti da amici",
          value = isolate(input$loc_amici) %||% da_amici()
        ),
        actionButton(
          ns("btn_stima_loco"),
          "Stima con Claude",
          icon = icon("wand-magic-sparkles"),
          class = "btn-outline-primary w-100 mb-3"
        ),
        campo("loc_cibo", "Cibo (\u20ac a persona al giorno)"),
        campo("loc_trasporti", "Trasporti locali (\u20ac a persona al giorno)"),
        campo("loc_attivita", "Attivit\u00e0 (\u20ac a persona al giorno)"),
        if (ha_auto()) {
          campo("loc_carburante", "Carburante (\u20ac totali del gruppo)")
        },
        uiOutput(ns("loc_totale")),
        actionButton(
          ns("btn_aggiungi_loco"),
          "Aggiungi al preventivo",
          icon = icon("plus"),
          class = "btn-primary w-100 mt-2"
        )
      )
    })

    # Totale per tutto il gruppo con i valori correnti dei campi
    totale_loco <- reactive({
      v <- viaggio_sel()
      req(v)
      n <- \(x) if (is.null(x) || is.na(x)) 0 else x
      persona_giorno <- n(input$loc_cibo) +
        n(input$loc_trasporti) +
        n(input$loc_attivita)
      persona_giorno *
        n(input$loc_giorni) *
        v$viaggiatori +
        if (ha_auto()) n(input$loc_carburante) else 0
    })

    output$loc_totale <- renderUI({
      div(
        class = "small text-muted",
        "Totale per il gruppo: ",
        tags$strong(fmt_eur(totale_loco()))
      )
    })

    observeEvent(input$btn_stima_loco, {
      v <- viaggio_sel()
      req(v)
      destinazione <- if (is.na(v$destinazione)) "" else trimws(v$destinazione)
      if (nchar(destinazione) == 0) {
        return(showNotification(
          "Imposta la destinazione del viaggio per ottenere la stima.",
          type = "warning"
        ))
      }
      giorni <- input$loc_giorni
      if (is.null(giorni) || is.na(giorni) || giorni < 1) {
        return(showNotification(
          "Indica i giorni di permanenza.",
          type = "warning"
        ))
      }
      stima <- tryCatch(
        withProgress(
          message = "Chiedo la stima a Claude...",
          stima_in_loco(
            destinazione,
            giorni,
            v$viaggiatori,
            auto = ha_auto(),
            ospiti_amici = isTRUE(input$loc_amici),
            stile = input$loc_stile %||% "medio"
          )
        ),
        error = function(e) {
          showNotification(
            paste("Stima non riuscita:", cli::ansi_strip(conditionMessage(e))),
            type = "error"
          )
          NULL
        }
      )
      req(stima)
      updateNumericInput(session, "loc_cibo", value = stima$cibo)
      updateNumericInput(session, "loc_trasporti", value = stima$trasporti)
      updateNumericInput(session, "loc_attivita", value = stima$attivita)
      if (ha_auto()) {
        updateNumericInput(session, "loc_carburante", value = stima$carburante)
      }
      showNotification(
        "Stima inserita: controlla i valori e aggiungila al preventivo.",
        type = "message"
      )
    })

    preventivo_loco <- reactive({
      refresh()
      v <- viaggio_sel()
      req(v)
      dbGetQuery(
        con,
        "SELECT importo::float8 AS importo, dettaglio, link
           FROM viaggi_preventivi WHERE viaggio_id = $1 AND voce = 'In loco'",
        params = list(v$id)
      )
    })

    observeEvent(input$btn_aggiungi_loco, {
      v <- viaggio_sel()
      req(v)
      totale <- totale_loco()
      if (is.na(totale) || totale <= 0) {
        return(showNotification(
          "Inserisci o stima almeno una spesa in loco.",
          type = "warning"
        ))
      }
      n <- \(x) if (is.null(x) || is.na(x)) 0 else x
      giorni <- n(input$loc_giorni)
      riga <- \(nome, valore) {
        paste0(nome, ": ", fmt_eur(valore), " a persona al giorno")
      }
      dettaglio <- paste(
        c(
          paste0(
            giorni,
            if (giorni == 1) " giorno" else " giorni",
            " \u00b7 ",
            v$viaggiatori,
            if (v$viaggiatori == 1) " persona" else " persone"
          ),
          riga("Cibo", n(input$loc_cibo)),
          riga("Trasporti", n(input$loc_trasporti)),
          riga("Attivit\u00e0", n(input$loc_attivita)),
          if (ha_auto()) {
            paste0(
              "Carburante: ",
              fmt_eur(n(input$loc_carburante)),
              " (gruppo)"
            )
          },
          "Stima indicativa, totale per tutto il gruppo"
        ),
        collapse = "\n"
      )
      dbExecute(
        con,
        "INSERT INTO viaggi_preventivi (viaggio_id, voce, importo, dettaglio, link)
           VALUES ($1, 'In loco', $2, $3, NULL)
           ON CONFLICT (viaggio_id, voce) DO UPDATE SET
             importo = EXCLUDED.importo,
             dettaglio = EXCLUDED.dettaglio,
             link = EXCLUDED.link,
             creato_il = now()",
        list(v$id, round(totale, 2), dettaglio)
      )
      showNotification(
        "Spese in loco aggiunte al preventivo.",
        type = "message"
      )
      refresh(refresh() + 1)
    })

    list(preventivo = preventivo_loco)
  })
}
