# Modulo: voce Noleggio auto del preventivo (inserimento manuale).

#' UI del pannello Noleggio auto del preventivo
#'
#' Pannello dell'accordion (`accordion_panel`) con il modulo di inserimento;
#' il contenuto e' disegnato dal server perche' dipende dal viaggio selezionato.
#'
#' @param id Id del modulo (namespace).
#' @return Un [bslib::accordion_panel()].
noleggio_pannello_ui <- function(id) {
  accordion_panel(
    "Noleggio auto",
    icon = bs_icon("car-front-fill"),
    uiOutput(NS(id, "form"))
  )
}

#' Server del preventivo del noleggio auto (inserimento manuale)
#'
#' Voce `Noleggio auto`, opzionale. Mostra il link di confronto
#' ([link_noleggio()]); il costo totale per il gruppo si inserisce a mano.
#'
#' @param id Id del modulo (namespace).
#' @param con Pool di connessioni al database ([db_connect()]).
#' @param refresh `reactiveVal` contatore: va incrementato dopo ogni modifica ai dati per ridisegnare le viste.
#' @param viaggio_sel `reactive` con la riga del viaggio selezionato (vedi [viaggi_server()]).
#' @return Lista con il reactive `preventivo` (voce `Noleggio auto` salvata).
noleggio_server <- function(id, con, refresh, viaggio_sel) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    output$form <- renderUI({
      v <- viaggio_sel()
      req(v)
      tagList(
        textInput(
          ns("nol_localita"),
          "Localit\u00e0 di ritiro",
          value = isolate(input$nol_localita) %||%
            if (is.na(v$destinazione)) "" else v$destinazione,
          placeholder = "es. Londra"
        ),
        dateInput(
          ns("nol_ritiro"),
          "Ritiro",
          value = v$data_andata,
          language = "it",
          weekstart = 1
        ),
        dateInput(
          ns("nol_riconsegna"),
          "Riconsegna",
          value = v$data_ritorno,
          language = "it",
          weekstart = 1
        ),
        uiOutput(ns("nol_info")),
        numericInput(
          ns("nol_costo"),
          "Costo totale del noleggio (\u20ac, offerta pi\u00f9 economica)",
          value = isolate(input$nol_costo) %||% 0,
          min = 0,
          step = 1
        ),
        actionButton(
          ns("btn_aggiungi_noleggio"),
          "Aggiungi al preventivo",
          icon = icon("plus"),
          class = "btn-primary w-100 mt-2"
        )
      )
    })

    output$nol_info <- renderUI({
      link <- link_noleggio(
        input$nol_localita,
        as.Date(input$nol_ritiro %||% NA),
        as.Date(input$nol_riconsegna %||% NA)
      )
      div(
        class = "small text-muted mb-2",
        if (!is.na(link)) {
          tags$a(
            href = link,
            target = "_blank",
            rel = "noopener noreferrer",
            "Confronta i noleggi"
          )
        } else {
          "Indica localit\u00e0 e date per il link di confronto."
        },
        ". Scegli l'offerta pi\u00f9 economica (includi assicurazione e carburante) e inserisci il totale."
      )
    })

    preventivo_noleggio <- reactive({
      refresh()
      v <- viaggio_sel()
      req(v)
      dbGetQuery(
        con,
        "SELECT importo::float8 AS importo, dettaglio, link
           FROM viaggi_preventivi WHERE viaggio_id = $1 AND voce = 'Noleggio auto'",
        params = list(v$id)
      )
    })

    observeEvent(input$btn_aggiungi_noleggio, {
      v <- viaggio_sel()
      req(v)
      localita <- trimws(input$nol_localita %||% "")
      ritiro <- as.Date(input$nol_ritiro %||% NA)
      riconsegna <- as.Date(input$nol_riconsegna %||% NA)
      costo <- input$nol_costo
      avviso <- \(msg) showNotification(msg, type = "warning")
      if (nchar(localita) == 0) {
        return(avviso("Indica la localit\u00e0 di ritiro."))
      }
      if (is.na(ritiro) || is.na(riconsegna) || riconsegna < ritiro) {
        return(avviso("Controlla le date di ritiro e riconsegna."))
      }
      if (is.na(costo) || costo <= 0) {
        return(avviso("Inserisci il costo totale del noleggio."))
      }
      giorni <- max(1L, as.integer(riconsegna - ritiro))
      dettaglio <- paste(
        c(
          paste0("Noleggio a ", localita),
          paste0(
            format(ritiro, "%d/%m"),
            " \u2192 ",
            format(riconsegna, "%d/%m/%Y"),
            " \u00b7 ",
            giorni,
            if (giorni == 1) " giorno" else " giorni"
          ),
          "Totale per tutto il gruppo"
        ),
        collapse = "\n"
      )
      dbExecute(
        con,
        "INSERT INTO viaggi_preventivi (viaggio_id, voce, importo, dettaglio, link)
           VALUES ($1, 'Noleggio auto', $2, $3, $4)
           ON CONFLICT (viaggio_id, voce) DO UPDATE SET
             importo = EXCLUDED.importo,
             dettaglio = EXCLUDED.dettaglio,
             link = EXCLUDED.link,
             creato_il = now()",
        list(
          v$id,
          round(costo, 2),
          dettaglio,
          link_noleggio(localita, ritiro, riconsegna)
        )
      )
      showNotification("Noleggio auto aggiunto al preventivo.", type = "message")
      refresh(refresh() + 1)
    })

    list(preventivo = preventivo_noleggio)
  })
}
