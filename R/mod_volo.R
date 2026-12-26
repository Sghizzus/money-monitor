# Modulo: voce Volo del preventivo (Google Voli via SerpApi).

#' UI del pannello Volo del preventivo
#'
#' Pannello dell'accordion (`accordion_panel`) con il modulo di inserimento;
#' il contenuto e' disegnato dal server perche' dipende dal viaggio selezionato.
#'
#' @param id Id del modulo (namespace).
#' @return Un [bslib::accordion_panel()].
volo_pannello_ui <- function(id) {
  accordion_panel(
    "Volo",
    icon = bs_icon("airplane"),
    uiOutput(NS(id, "form"))
  )
}

#' UI delle proposte di volo
#'
#' Elenco dei voli di andata/ritorno proposti, mostrato nel corpo del preventivo.
#'
#' @param id Id del modulo (namespace).
#' @return Un [shiny::uiOutput()].
volo_proposte_ui <- function(id) {
  uiOutput(NS(id, "proposte"))
}

#' Server del preventivo del volo (Google Voli via SerpApi)
#'
#' Ricerca in tre passi: voli di andata (con date vicine), scelta dell'andata
#' e voli di ritorno, scelta del ritorno e salvataggio della voce `Volo` con
#' il link all'itinerario. Il prezzo e' il totale per tutti i viaggiatori.
#'
#' @param id Id del modulo (namespace).
#' @param con Pool di connessioni al database ([db_connect()]).
#' @param refresh `reactiveVal` contatore: va incrementato dopo ogni modifica ai dati per ridisegnare le viste.
#' @param viaggio_sel `reactive` con la riga del viaggio selezionato (vedi [viaggi_server()]).
#' @return Lista con i reactive `preventivo` (voce `Volo` salvata) e
#'   `scelta_andata` (andata scelta, usata per proporre l'aeroporto).
volo_server <- function(id, con, refresh, viaggio_sel) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    output$form <- renderUI({
      v <- viaggio_sel()
      req(v)
      tagList(
        textInput(
          ns("prev_destinazione"),
          "Destinazione",
          value = if (is.na(v$destinazione)) "" else v$destinazione,
          placeholder = "es. Londra"
        ),
        selectInput(
          ns("prev_tratta"),
          "Tipo di viaggio",
          choices = c(
            "Andata e ritorno" = "ar",
            "Solo andata" = "so"
          ),
          selected = isolate(input$prev_tratta) %||%
            if (!is.na(v$data_andata) && is.na(v$data_ritorno)) "so" else "ar"
        ),
        dateInput(
          ns("prev_andata"),
          "Andata",
          value = v$data_andata,
          language = "it",
          weekstart = 1
        ),
        conditionalPanel(
          condition = "input.prev_tratta == 'ar'",
          ns = ns,
          dateInput(
            ns("prev_ritorno"),
            "Ritorno",
            value = v$data_ritorno,
            language = "it",
            weekstart = 1
          )
        ),
        input_switch(
          ns("prev_flessibile"),
          "Verifica date vicine",
          value = isolate(input$prev_flessibile) %||% TRUE
        ),
        actionButton(
          ns("btn_cerca_voli"),
          "Cerca voli",
          icon = icon("magnifying-glass"),
          class = "btn-primary w-100 mt-2"
        )
      )
    })

    # Ricerca in corso, in tre passi:
    #  1. voli di andata (con date vicine): risultati_voli
    #  2. scelta dell'andata -> voli di ritorno per quell'andata: scelta_andata,
    #     ritorni_voli
    #  3. scelta del ritorno -> preventivo salvato con link all'itinerario completo
    # risultati_voli: list(offerte, ricerche, flessibile, dest_id, passeggeri)
    risultati_voli <- reactiveVal(NULL)
    scelta_andata <- reactiveVal(NULL) # riga (1 volo) dell'andata scelta
    ritorni_voli <- reactiveVal(NULL) # tibble dei voli di ritorno proposti

    azzera_ricerca_voli <- function() {
      risultati_voli(NULL)
      scelta_andata(NULL)
      ritorni_voli(NULL)
    }

    # Cambiando viaggio o numero di viaggiatori la ricerca precedente non vale
    # piu'. viaggio_sel() e' un reactive e invalida a ogni refresh anche se il
    # viaggio e' lo stesso (compreso quello che la ricerca stessa incrementa):
    # si azzera solo se id o viaggiatori cambiano davvero.
    visto <- NULL
    observeEvent(viaggio_sel(), {
      v <- viaggio_sel()
      if (is.null(v)) {
        return()
      }
      ora <- c(as.character(v$id), as.character(v$viaggiatori))
      if (!is.null(visto) && !identical(visto, ora)) {
        azzera_ricerca_voli()
      }
      visto <<- ora
    })

    preventivo_volo <- reactive({
      refresh()
      v <- viaggio_sel()
      req(v)
      dbGetQuery(
        con,
        "SELECT importo::float8 AS importo, dettaglio, link
         FROM viaggi_preventivi WHERE viaggio_id = $1 AND voce = 'Volo'",
        params = list(v$id)
      )
    })

    output$proposte <- renderUI({
      ris <- risultati_voli()
      req(ris)

      # Passo 2: andata scelta, si propongono i voli di ritorno
      andata <- scelta_andata()
      if (!is.null(andata)) {
        ritorni <- ritorni_voli()
        return(tagList(
          h6(class = "mt-3", "Volo di andata scelto"),
          div(
            class = "border border-success rounded p-3 mb-3 d-flex align-items-center gap-3",
            if (!is.na(andata$logo)) {
              tags$img(
                src = andata$logo,
                alt = andata$compagnie,
                width = 36,
                height = 36,
                style = "object-fit: contain;"
              )
            },
            div(
              class = "flex-grow-1",
              div(class = "fw-semibold", andata$compagnie),
              div(testo_tratta(andata, andata$data_andata))
            ),
            actionButton(
              ns("btn_cambia_andata"),
              "Cambia",
              class = "btn-sm btn-outline-secondary"
            )
          ),
          h6("Scegli il volo di ritorno"),
          if (is.null(ritorni) || nrow(ritorni) == 0) {
            p(class = "text-muted", "Nessun volo di ritorno trovato.")
          } else {
            lapply(seq_len(nrow(ritorni)), \(i) {
              scheda_volo(
                ritorni[i, ],
                ritorni$k[i],
                azione = ns("scegli_ritorno"),
                bottone = "Aggiungi al preventivo",
                data_txt = paste(
                  "Ritorno",
                  format(andata$data_ritorno, "%d/%m/%Y")
                ),
                prezzo_txt = "totale andata e ritorno",
                badge = if (i == 1) "Il pi\u00f9 economico",
                evidenzia = i == 1
              )
            })
          }
        ))
      }

      # Passo 1: voli di andata
      offerte <- ris$offerte
      migliori <- offerte |> filter(base) |> slice_head(n = 4)
      min_base <- if (nrow(migliori) > 0) min(migliori$prezzo) else Inf
      solo_andata <- all(is.na(offerte$data_ritorno))
      prezzo_txt <- if (solo_andata) "sola andata" else "andata e ritorno da"
      bottone <- if (solo_andata) "Aggiungi al preventivo" else "Scegli"

      # Per ogni combinazione di date alternativa, il volo piu' economico;
      # si propongono solo quelle che costano meno delle date richieste
      alternative <- offerte |>
        filter(!base) |>
        slice_min(
          prezzo,
          n = 1,
          by = c(data_andata, data_ritorno),
          with_ties = FALSE
        ) |>
        filter(prezzo < min_base - 0.005) |>
        arrange(prezzo) |>
        slice_head(n = 3)

      tagList(
        h6(class = "mt-3", "I voli migliori per le date richieste"),
        if (nrow(migliori) == 0) {
          p(class = "text-muted", "Nessun volo trovato per queste date.")
        } else {
          lapply(seq_len(nrow(migliori)), \(i) {
            scheda_volo(
              migliori[i, ],
              migliori$k[i],
              azione = ns("scegli_volo"),
              bottone = bottone,
              data_txt = testo_date(
                migliori$data_andata[i],
                migliori$data_ritorno[i]
              ),
              prezzo_txt = prezzo_txt,
              badge = if (i == 1) "Il pi\u00f9 economico",
              evidenzia = i == 1
            )
          })
        },
        if (ris$flessibile) {
          if (nrow(alternative) > 0) {
            risparmio <- if (is.finite(min_base)) {
              min_base - alternative$prezzo[1]
            } else {
              NA_real_
            }
            tagList(
              div(
                class = "alert alert-success mt-3",
                bs_icon("lightbulb"),
                if (is.na(risparmio)) {
                  " Spostando le date trovi dei voli."
                } else {
                  paste0(
                    " Spostando di poco le date puoi risparmiare fino a ",
                    fmt_eur(risparmio),
                    ". Scegliendo uno di questi voli le date del viaggio si aggiornano."
                  )
                }
              ),
              lapply(seq_len(nrow(alternative)), \(i) {
                scheda_volo(
                  alternative[i, ],
                  alternative$k[i],
                  azione = ns("scegli_volo"),
                  bottone = bottone,
                  data_txt = testo_date(
                    alternative$data_andata[i],
                    alternative$data_ritorno[i]
                  ),
                  prezzo_txt = prezzo_txt,
                  badge = if (is.finite(min_base)) {
                    paste0("\u2212 ", fmt_eur(min_base - alternative$prezzo[i]))
                  }
                )
              })
            )
          } else if (nrow(migliori) > 0) {
            p(
              class = "small text-muted mt-2",
              "Spostando le date di \u00b12 giorni non ci sono voli pi\u00f9 economici."
            )
          }
        },
        p(
          class = "small text-muted",
          "I prezzi sono il totale per tutti i passeggeri. Per l'andata e ritorno, il prezzo del volo di andata \u00e8 il minimo con i ritorni disponibili: il prezzo finale dipende dal ritorno scelto al passo successivo."
        )
      )
    })

    observeEvent(input$btn_cerca_voli, {
      v <- viaggio_sel()
      req(v)
      testo <- trimws(input$prev_destinazione %||% "")
      andata <- as.Date(input$prev_andata %||% NA)
      solo_andata_ric <- identical(input$prev_tratta, "so")
      ritorno <- if (solo_andata_ric) {
        as.Date(NA)
      } else {
        as.Date(input$prev_ritorno %||% NA)
      }
      avviso <- function(msg) {
        showNotification(msg, type = "warning")
      }
      if (nchar(testo) == 0) {
        return(avviso("Indica la destinazione."))
      }
      if (is.na(andata)) {
        return(avviso("Indica la data di andata."))
      }
      if (andata < today()) {
        return(avviso("La data di andata \u00e8 nel passato."))
      }
      if (!solo_andata_ric && is.na(ritorno)) {
        return(avviso("Indica la data di ritorno o scegli solo andata."))
      }
      if (!is.na(ritorno) && ritorno <= andata) {
        return(avviso("Il ritorno deve essere successivo all'andata."))
      }

      # Destinazione: se invariata si riusa l'id gia' riconosciuto (0 ricerche)
      if (
        !is.na(v$destinazione) &&
          !is.na(v$destinazione_id) &&
          identical(toupper(testo), toupper(v$destinazione))
      ) {
        dest <- v$destinazione
        dest_id <- v$destinazione_id
      } else {
        ris_dest <- tryCatch(
          withProgress(
            message = "Riconosco la destinazione...",
            risolvi_destinazione(testo)
          ),
          error = function(e) {
            showNotification(
              paste("Destinazione non verificabile:", conditionMessage(e)),
              type = "error"
            )
            NULL
          }
        )
        if (is.null(ris_dest)) {
          return(avviso(
            "Destinazione non riconosciuta: prova con un altro nome o con il codice IATA."
          ))
        }
        dest <- ris_dest$nome
        dest_id <- ris_dest$id
        showNotification(paste("Destinazione:", dest), type = "message")
      }

      flessibile <- isTRUE(input$prev_flessibile)
      passeggeri <- v$viaggiatori
      offerte <- tryCatch(
        withProgress(message = "Ricerca voli su Google Voli...", {
          if (flessibile) {
            cerca_voli_flessibile(dest_id, andata, ritorno, passeggeri)
          } else {
            cerca_voli(dest_id, andata, ritorno, passeggeri) |>
              mutate(base = TRUE)
          }
        }),
        error = function(e) {
          showNotification(
            paste("Ricerca voli non riuscita:", conditionMessage(e)),
            type = "error",
            duration = 10
          )
          NULL
        }
      )
      req(offerte)

      # Destinazione e date restano sul viaggio
      dbExecute(
        con,
        "UPDATE viaggi
         SET destinazione = $2, destinazione_id = $3,
             data_andata = $4, data_ritorno = $5
         WHERE id = $1",
        list(v$id, dest, dest_id, andata, ritorno)
      )
      azzera_ricerca_voli()
      risultati_voli(list(
        offerte = mutate(offerte, k = row_number()),
        ricerche = attr(offerte, "ricerche") %||% 1,
        flessibile = flessibile,
        dest_id = dest_id,
        passeggeri = passeggeri
      ))
      refresh(refresh() + 1)
      log_quota_voli(sprintf(
        "Ricerca voli per '%s' (%s ricerche)",
        dest,
        attr(offerte, "ricerche") %||% 1
      ))
    })

    # Salva il volo scelto (andata ed eventuale ritorno) nel preventivo e
    # allinea le date del viaggio a quelle del volo
    salva_volo_preventivo <- function(v, ris, andata, ritorno = NULL) {
      token <- if (is.null(ritorno)) andata$token else ritorno$token
      link <- tryCatch(
        link_itinerario(
          ris$dest_id,
          andata$data_andata,
          andata$data_ritorno,
          token,
          ris$passeggeri
        ),
        error = function(e) {
          log4r::warn(
            logger_voli,
            paste("Link itinerario non ottenuto:", conditionMessage(e))
          )
          NA_character_
        }
      )
      importo <- if (is.null(ritorno)) andata$prezzo else ritorno$prezzo
      dettaglio <- paste(
        c(
          testo_tratta(andata, andata$data_andata),
          if (!is.null(ritorno)) testo_tratta(ritorno, andata$data_ritorno)
        ),
        collapse = "\n"
      )
      dbExecute(
        con,
        "INSERT INTO viaggi_preventivi
           (viaggio_id, voce, importo, dettaglio, link, data_andata, data_ritorno)
         VALUES ($1, 'Volo', $2, $3, $4, $5, $6)
         ON CONFLICT (viaggio_id, voce)
         DO UPDATE SET importo = EXCLUDED.importo,
                       dettaglio = EXCLUDED.dettaglio,
                       link = EXCLUDED.link,
                       data_andata = EXCLUDED.data_andata,
                       data_ritorno = EXCLUDED.data_ritorno,
                       creato_il = now()",
        list(
          v$id,
          importo,
          dettaglio,
          link,
          andata$data_andata,
          andata$data_ritorno
        )
      )

      # Date del viaggio = date del volo scelto
      uguali <- function(a, b) {
        (is.na(a) && is.na(b)) || (!is.na(a) && !is.na(b) && a == b)
      }
      if (
        !uguali(v$data_andata, andata$data_andata) ||
          !uguali(v$data_ritorno, andata$data_ritorno)
      ) {
        dbExecute(
          con,
          "UPDATE viaggi SET data_andata = $2, data_ritorno = $3 WHERE id = $1",
          list(v$id, andata$data_andata, andata$data_ritorno)
        )
        showNotification(
          paste0(
            "Date del viaggio aggiornate: ",
            testo_date(andata$data_andata, andata$data_ritorno),
            "."
          ),
          type = "message"
        )
      }
      azzera_ricerca_voli()
      refresh(refresh() + 1)
      showNotification("Volo aggiunto al preventivo.", type = "message")
      log_quota_voli("Volo aggiunto al preventivo")
    }

    observeEvent(input$scegli_volo, {
      v <- viaggio_sel()
      ris <- risultati_voli()
      req(v, ris)
      andata <- filter(ris$offerte, k == input$scegli_volo)
      req(nrow(andata) == 1)

      # Sola andata: il volo scelto e' l'itinerario completo
      if (is.na(andata$data_ritorno)) {
        return(salva_volo_preventivo(v, ris, andata))
      }

      ritorni <- tryCatch(
        withProgress(message = "Cerco i voli di ritorno...", {
          cerca_voli_ritorno(
            ris$dest_id,
            andata$data_andata,
            andata$data_ritorno,
            andata$token,
            ris$passeggeri
          )
        }),
        error = function(e) {
          showNotification(
            paste("Ricerca del ritorno non riuscita:", conditionMessage(e)),
            type = "error",
            duration = 10
          )
          NULL
        }
      )
      req(ritorni)
      scelta_andata(andata)
      ritorni_voli(ritorni |> slice_head(n = 4) |> mutate(k = row_number()))
      log_quota_voli("Voli di ritorno cercati")
    })

    observeEvent(input$btn_cambia_andata, {
      scelta_andata(NULL)
      ritorni_voli(NULL)
    })

    observeEvent(input$scegli_ritorno, {
      v <- viaggio_sel()
      ris <- risultati_voli()
      andata <- scelta_andata()
      ritorni <- ritorni_voli()
      req(v, ris, andata, ritorni)
      ritorno <- filter(ritorni, k == input$scegli_ritorno)
      req(nrow(ritorno) == 1)
      withProgress(
        message = "Preparo l'itinerario...",
        salva_volo_preventivo(v, ris, andata, ritorno)
      )
    })

    list(preventivo = preventivo_volo, scelta_andata = scelta_andata)
  })
}
