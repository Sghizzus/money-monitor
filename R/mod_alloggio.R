# Modulo: voce Alloggio del preventivo (Google Hotels via SerpApi).

#' UI del pannello Alloggio del preventivo
#'
#' Pannello dell'accordion (`accordion_panel`) con il modulo di inserimento;
#' il contenuto e' disegnato dal server perche' dipende dal viaggio selezionato.
#'
#' @param id Id del modulo (namespace).
#' @return Un [bslib::accordion_panel()].
alloggio_pannello_ui <- function(id) {
  accordion_panel(
    "Alloggio",
    icon = bs_icon("house-door"),
    uiOutput(NS(id, "form"))
  )
}

#' UI delle strutture proposte
#'
#' Elenco delle strutture trovate, mostrato nel corpo del preventivo.
#'
#' @param id Id del modulo (namespace).
#' @return Un [shiny::uiOutput()].
alloggio_proposte_ui <- function(id) {
  uiOutput(NS(id, "proposte"))
}

#' Server del preventivo dell'alloggio (Google Hotels via SerpApi)
#'
#' Voce `Alloggio`: ricerca di strutture ([cerca_alloggi()]), scelta con link
#' di prenotazione ([link_alloggio()]) oppure "ospiti da amici" a costo zero.
#' Si salva il totale del soggiorno per tutto il gruppo.
#'
#' @param id Id del modulo (namespace).
#' @param con Pool di connessioni al database ([db_connect()]).
#' @param refresh `reactiveVal` contatore: va incrementato dopo ogni modifica ai dati per ridisegnare le viste.
#' @param viaggio_sel `reactive` con la riga del viaggio selezionato (vedi [viaggi_server()]).
#' @return Lista con il reactive `preventivo` (voce `Alloggio` salvata).
alloggio_server <- function(id, con, refresh, viaggio_sel) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    output$form <- renderUI({
      v <- viaggio_sel()
      req(v)
      tagList(
        textInput(
          ns("all_localita"),
          "Localit\u00e0",
          value = isolate(input$all_localita) %||%
            if (is.na(v$destinazione)) "" else v$destinazione,
          placeholder = "es. Londra"
        ),
        dateInput(
          ns("all_checkin"),
          "Check-in",
          value = v$data_andata,
          language = "it",
          weekstart = 1
        ),
        dateInput(
          ns("all_checkout"),
          "Check-out",
          value = v$data_ritorno,
          language = "it",
          weekstart = 1
        ),
        selectInput(
          ns("all_tipo"),
          "Tipo di struttura",
          choices = tipi_alloggio,
          selected = isolate(input$all_tipo),
          multiple = TRUE
        ),
        helpText(
          "Nessuna selezione = tutte le strutture. ",
          "Gli appartamenti non si combinano con le altre categorie."
        ),
        selectInput(
          ns("all_voto"),
          "Voto minimo",
          choices = c(
            "Qualsiasi" = "0",
            "3,5+" = "3.5",
            "4+" = "4",
            "4,5+" = "4.5"
          ),
          selected = isolate(input$all_voto) %||% "0"
        ),
        numericInput(
          ns("all_prezzo_max"),
          "Prezzo massimo del soggiorno (\u20ac, 0 = nessun limite)",
          value = isolate(input$all_prezzo_max) %||% 0,
          min = 0,
          step = 50
        ),
        actionButton(
          ns("btn_cerca_alloggi"),
          "Cerca alloggi",
          icon = icon("magnifying-glass"),
          class = "btn-primary w-100 mt-2"
        ),
        actionButton(
          ns("btn_alloggio_amici"),
          "Ospiti da amici (costo zero)",
          icon = icon("heart"),
          class = "btn-outline-secondary w-100 mt-2"
        )
      )
    })

    # risultati_alloggi: list(strutture, localita, check_in, check_out, ospiti)
    risultati_alloggi <- reactiveVal(NULL)
    observeEvent(viaggio_sel()$id, risultati_alloggi(NULL), ignoreInit = TRUE)

    # Cambiando i viaggiatori la ricerca precedente non vale piu'
    observeEvent(
      viaggio_sel()$viaggiatori,
      risultati_alloggi(NULL),
      ignoreInit = TRUE
    )

    preventivo_alloggio <- reactive({
      refresh()
      v <- viaggio_sel()
      req(v)
      dbGetQuery(
        con,
        "SELECT importo::float8 AS importo, dettaglio, link
         FROM viaggi_preventivi WHERE viaggio_id = $1 AND voce = 'Alloggio'",
        params = list(v$id)
      )
    })

    salva_alloggio <- function(v, importo, dettaglio, link = NA_character_) {
      dbExecute(
        con,
        "INSERT INTO viaggi_preventivi (viaggio_id, voce, importo, dettaglio, link)
         VALUES ($1, 'Alloggio', $2, $3, $4)
         ON CONFLICT (viaggio_id, voce) DO UPDATE SET
           importo = EXCLUDED.importo,
           dettaglio = EXCLUDED.dettaglio,
           link = EXCLUDED.link,
           creato_il = now()",
        list(v$id, round(importo, 2), dettaglio, link)
      )
      risultati_alloggi(NULL)
      refresh(refresh() + 1)
    }

    observeEvent(input$btn_alloggio_amici, {
      v <- viaggio_sel()
      req(v)
      salva_alloggio(v, 0, "Ospiti da amici")
      showNotification("Alloggio a costo zero aggiunto.", type = "message")
    })

    observeEvent(input$btn_cerca_alloggi, {
      v <- viaggio_sel()
      req(v)
      localita <- trimws(input$all_localita %||% "")
      check_in <- as.Date(input$all_checkin %||% NA)
      check_out <- as.Date(input$all_checkout %||% NA)
      ospiti <- v$viaggiatori
      avviso <- \(msg) showNotification(msg, type = "warning")
      if (nchar(localita) == 0) {
        return(avviso("Indica la localit\u00e0."))
      }
      if (is.na(check_in) || is.na(check_out)) {
        return(avviso("Indica check-in e check-out."))
      }
      if (check_in < today()) {
        return(avviso("Il check-in \u00e8 nel passato."))
      }
      if (check_out <= check_in) {
        return(avviso("Il check-out deve essere successivo al check-in."))
      }
      strutture <- tryCatch(
        withProgress(
          message = "Cerco gli alloggi...",
          cerca_alloggi(
            localita,
            check_in,
            check_out,
            ospiti,
            tipo = input$all_tipo,
            voto_min = as.numeric(input$all_voto %||% 0),
            prezzo_max = input$all_prezzo_max
          )
        ),
        error = function(e) {
          showNotification(
            paste("Ricerca non riuscita:", conditionMessage(e)),
            type = "error"
          )
          NULL
        }
      )
      req(strutture)
      log_quota_voli("Alloggi cercati")
      if (nrow(strutture) == 0) {
        avviso("Nessun alloggio trovato con questi filtri.")
      }
      risultati_alloggi(list(
        strutture = strutture,
        localita = localita,
        check_in = check_in,
        check_out = check_out,
        ospiti = ospiti
      ))
    })

    output$proposte <- renderUI({
      ris <- risultati_alloggi()
      req(ris)
      s <- ris$strutture
      notti <- as.integer(ris$check_out - ris$check_in)
      tagList(
        h6(
          class = "mt-3",
          sprintf(
            "Alloggi consigliati \u00b7 %d %s, %d %s",
            notti,
            if (notti == 1) "notte" else "notti",
            ris$ospiti,
            if (ris$ospiti == 1) "persona" else "persone"
          )
        ),
        if (nrow(s) == 0) {
          p(class = "text-muted", "Nessun alloggio trovato con questi filtri.")
        } else {
          lapply(seq_len(nrow(s)), \(i) {
            r <- s[i, ]
            div(
              class = paste(
                "border rounded p-3 mb-2 d-flex align-items-center gap-3",
                if (i == 1) "border-success"
              ),
              if (!is.na(r$foto)) {
                tags$img(
                  src = r$foto,
                  alt = r$nome,
                  width = 90,
                  height = 70,
                  style = "object-fit: cover; border-radius: 4px;"
                )
              },
              div(
                class = "flex-grow-1",
                div(
                  class = "fw-semibold",
                  r$nome,
                  span(class = "badge text-bg-light ms-2", r$tipo),
                  if (i == 1) {
                    span(
                      class = "badge text-bg-success ms-1",
                      "Miglior rapporto"
                    )
                  }
                ),
                div(
                  class = "small",
                  if (is.na(r$voto)) {
                    "Nessuna recensione"
                  } else {
                    sprintf(
                      "%s/5 \u00b7 %s recensioni",
                      format(r$voto, decimal.mark = ","),
                      format(r$recensioni, big.mark = ".", decimal.mark = ",")
                    )
                  }
                ),
                if (nzchar(r$info)) div(class = "small text-muted", r$info)
              ),
              div(
                class = "text-end",
                div(class = "fs-4 fw-bold lh-1", fmt_eur(r$prezzo)),
                div(
                  class = "small text-muted mb-2",
                  paste0(fmt_eur(r$prezzo_notte), " a notte")
                ),
                tags$button(
                  type = "button",
                  class = "btn btn-sm btn-primary",
                  onclick = sprintf(
                    "Shiny.setInputValue('%s', %d, {priority: 'event'})",
                    ns("alloggio_scelto"),
                    i
                  ),
                  "Aggiungi"
                )
              )
            )
          })
        }
      )
    })

    observeEvent(input$alloggio_scelto, {
      v <- viaggio_sel()
      ris <- risultati_alloggi()
      req(v, ris)
      r <- ris$strutture[input$alloggio_scelto, ]
      req(nrow(r) == 1)
      notti <- as.integer(ris$check_out - ris$check_in)
      offerta <- tryCatch(
        withProgress(
          message = "Cerco il link di prenotazione...",
          link_alloggio(
            r,
            ris$localita,
            ris$check_in,
            ris$check_out,
            ris$ospiti
          )
        ),
        error = function(e) {
          log4r::warn(
            logger_voli,
            paste("Link alloggio non ottenuto:", conditionMessage(e))
          )
          list(link = NA_character_, fonte = NA_character_)
        }
      )
      dettaglio <- paste(
        c(
          paste0(r$nome, " (", tolower(r$tipo), ")"),
          paste0(
            format(ris$check_in, "%d/%m"),
            " \u2192 ",
            format(ris$check_out, "%d/%m/%Y"),
            " \u00b7 ",
            notti,
            if (notti == 1) " notte" else " notti",
            " \u00b7 ",
            ris$ospiti,
            if (ris$ospiti == 1) " persona" else " persone"
          ),
          if (!is.na(r$voto)) {
            sprintf(
              "Voto %s/5 (%d recensioni)",
              format(r$voto, decimal.mark = ","),
              r$recensioni
            )
          },
          if (!is.na(offerta$fonte)) {
            paste0("Prezzo indicativo Google Hotels \u00b7 ", offerta$fonte)
          }
        ),
        collapse = "\n"
      )
      salva_alloggio(v, r$prezzo, dettaglio, offerta$link)
      showNotification("Alloggio aggiunto al preventivo.", type = "message")
      log_quota_voli("Alloggio aggiunto al preventivo")
    })

    list(preventivo = preventivo_alloggio)
  })
}
