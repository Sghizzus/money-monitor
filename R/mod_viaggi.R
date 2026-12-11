# Modulo: scheda Viaggi (elenco, testata, preventivo e spese effettive).

#' Finestra di dialogo per creare o rinominare un viaggio
#'
#' @param ns Funzione di namespace del modulo (`session$ns`).
#' @return Un [shiny::modalDialog()] con il campo `viaggio_nome` e il pulsante
#'   `btn_salva_viaggio`.
modal_viaggio_dlg <- function(ns) {
  modalDialog(
    title = "Viaggio",
    size = "m",
    easyClose = TRUE,
    textInput(ns("viaggio_nome"), "Nome"),
    footer = tagList(
      modalButton("Annulla"),
      actionButton(ns("btn_salva_viaggio"), "Salva", class = "btn-primary")
    )
  )
}

#' UI della scheda Viaggi
#'
#' Barra di selezione del viaggio, testata e le due schede Preventivo
#' ([preventivo_ui()]) e Spese effettive.
#'
#' @param id Id del modulo (namespace).
#' @return Un [htmltools::div()].
viaggi_ui <- function(id) {
  ns <- NS(id)

  div(
    class = "pb-4",
    # Barra superiore: scelta del viaggio e azioni
    tags$style(".viaggi-barra .shiny-input-container { margin-bottom: 0; }"),
    div(
      class = "viaggi-barra d-flex flex-wrap align-items-center gap-2 mb-3",
      div(
        style = "flex: 1 1 240px; max-width: 380px;",
        uiOutput(ns("viaggi_nav"))
      ),
      actionButton(
        ns("btn_add_viaggio"),
        "Nuovo viaggio",
        icon = icon("plus"),
        class = "btn-primary"
      ),
      div(
        class = "ms-auto d-flex align-items-center gap-2",
        tooltip(
          bs_icon("info-circle"),
          "Il budget è una percentuale del saldo attuale: in pianificazione si aggiorna col saldo, alla partenza viene congelato. A viaggio terminato non è più assegnabile ai movimenti. Non riduce la disponibilità del mese.",
          placement = "left"
        ),
        actionButton(
          ns("btn_edit_viaggio"),
          "Rinomina",
          icon = icon("pencil"),
          class = "btn-outline-secondary"
        ),
        actionButton(
          ns("btn_del_viaggio"),
          "Elimina",
          icon = icon("trash"),
          class = "btn-outline-danger"
        ),
        actionButton(
          ns("btn_impostazioni_viaggi"),
          NULL,
          icon = icon("gear"),
          class = "btn-outline-secondary",
          title = "Impostazioni dei viaggi"
        )
      )
    ),

    # Nessun viaggio
    conditionalPanel(
      condition = "!output.ha_viaggi",
      ns = ns,
      card(
        fill = FALSE,
        class = "text-center py-5",
        card_body(
          fill = FALSE,
          fillable = FALSE,
          bs_icon("airplane", size = "3em", class = "text-muted mb-3"),
          h4("Nessun viaggio"),
          p(
            class = "text-muted",
            "Crea il primo viaggio per preventivare i costi e tenere sotto controllo le spese."
          ),
          actionButton(
            ns("btn_add_viaggio_vuoto"),
            "Crea un viaggio",
            icon = icon("plus"),
            class = "btn-primary"
          )
        )
      )
    ),

    # Viaggio selezionato
    conditionalPanel(
      condition = "output.ha_viaggi",
      ns = ns,
      uiOutput(ns("testata_viaggio")),
      navset_card_tab(
        id = ns("dett_tab"),
        wrapper = \(...) card_body(..., fillable = FALSE, fill = FALSE),
        nav_panel(
          "Preventivo",
          preventivo_ui(ns("preventivo"))
        ),
        nav_panel(
          "Spese effettive",
          uiOutput(ns("dettaglio_viaggio")),
          div(
            class = "d-flex flex-wrap align-items-center gap-2 mb-3",
            tooltip(
              bs_icon("info-circle"),
              "Le spese manuali sono costi non presenti tra i movimenti del conto (es. un volo pagato dal conto in comune con soldi inviati da te) e si sommano alla spesa del viaggio.",
              placement = "right"
            ),
            div(
              class = "ms-auto d-flex gap-2",
              actionButton(
                ns("btn_add_spesa_viaggio"),
                "Aggiungi spesa",
                icon = icon("plus"),
                class = "btn-outline-primary btn-sm"
              ),
              actionButton(
                ns("btn_del_spesa_viaggio"),
                "Elimina selezionata",
                icon = icon("trash"),
                class = "btn-outline-danger btn-sm"
              )
            )
          ),
          DTOutput(ns("tbl_voci_viaggio"))
        )
      )
    )
  )
}

#' Server della scheda Viaggi
#'
#' Gestisce elenco e selezione dei viaggi (nuovo, rinomina, elimina,
#' impostazioni), la testata con fase e numero di viaggiatori, i riquadri
#' budget/speso/disponibile e la tabella delle spese del viaggio (movimenti
#' assegnati e spese manuali). Avvia il sottomodulo del preventivo.
#'
#' @param id Id del modulo (namespace).
#' @param con Pool di connessioni al database ([db_connect()]).
#' @param utente Id dell'utente proprietario dei dati.
#' @param refresh `reactiveVal` contatore: va incrementato dopo ogni modifica ai dati per ridisegnare le viste.
#' @return Lista con il reactive `viaggi_rv` (riepilogo di tutti i viaggi).
viaggi_server <- function(id, con, utente, refresh) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    # ---- Viaggi ----

    viaggio_editing <- reactiveVal(NULL) # NULL = add, list = viaggio da modificare

    viaggi_rv <- reactive({
      refresh()
      viaggi_riepilogo(con, utente)
    })

    # Elenco id/nome: la pill list si ridisegna solo se cambia (non a ogni refresh)
    viaggi_elenco <- reactiveVal(NULL)
    viaggio_focus <- reactiveVal(NULL) # viaggio da selezionare al prossimo redraw

    observe({
      viaggi_elenco(select(viaggi_rv(), id, nome, stato))
    })

    output$ha_viaggi <- reactive(nrow(viaggi_rv()) > 0)
    outputOptions(output, "ha_viaggi", suspendWhenHidden = FALSE)

    output$viaggi_nav <- renderUI({
      el <- viaggi_elenco()
      req(el)
      if (nrow(el) == 0) {
        return(NULL)
      }
      corrente <- isolate(viaggio_focus()) %||% isolate(input$viaggio_nav)
      isolate(viaggio_focus(NULL))
      sel <- if (!is.null(corrente) && as.character(corrente) %in% el$id) {
        as.character(corrente)
      } else {
        as.character(el$id[1])
      }
      selectInput(
        ns("viaggio_nav"),
        NULL,
        choices = setNames(as.character(el$id), el$nome),
        selected = sel,
        width = "100%"
      )
    })

    observeEvent(input$btn_impostazioni_viaggi, {
      showModal(modalDialog(
        title = "Impostazioni viaggi",
        size = "m",
        easyClose = TRUE,
        numericInput(
          ns("viaggi_perc_default"),
          "Budget dei viaggi: % del saldo attuale del conto (valida per tutti i viaggi in pianificazione)",
          value = perc_viaggi(con, utente),
          min = 0,
          max = 100,
          step = 0.01
        ),
        footer = tagList(
          modalButton("Annulla"),
          actionButton(
            ns("btn_salva_impostazioni_viaggi"),
            "Salva",
            class = "btn-primary"
          )
        )
      ))
    })

    observeEvent(input$btn_salva_impostazioni_viaggi, {
      req(!is.na(input$viaggi_perc_default))
      imposta_perc_viaggi(con, utente, min(100, max(0, input$viaggi_perc_default)))
      removeModal()
      refresh(refresh() + 1)
    })

    observeEvent(input$btn_add_viaggio, {
      viaggio_editing(NULL)
      showModal(modal_viaggio_dlg(ns))
      updateTextInput(session, "viaggio_nome", value = "")
    })

    observeEvent(input$btn_edit_viaggio, {
      v <- viaggio_sel()
      req(v)
      viaggio_editing(v)
      showModal(modal_viaggio_dlg(ns))
      updateTextInput(session, "viaggio_nome", value = v$nome)
    })

    observeEvent(input$btn_add_viaggio_vuoto, {
      viaggio_editing(NULL)
      showModal(modal_viaggio_dlg(ns))
      updateTextInput(session, "viaggio_nome", value = "")
    })

    observeEvent(input$btn_del_viaggio, {
      v <- viaggio_sel()
      req(v)
      showModal(modalDialog(
        title = "Elimina viaggio",
        easyClose = TRUE,
        p(
          "Vuoi eliminare il viaggio ",
          strong(v$nome),
          "? Verranno eliminati anche il preventivo e le spese manuali; i movimenti assegnati torneranno senza budget."
        ),
        footer = tagList(
          modalButton("Annulla"),
          actionButton(
            ns("btn_conferma_del_viaggio"),
            "Elimina",
            class = "btn-danger"
          )
        )
      ))
    })

    observeEvent(input$btn_conferma_del_viaggio, {
      v <- viaggio_sel()
      req(v)
      # I movimenti assegnati tornano senza budget (ON DELETE SET NULL)
      dbExecute(
        con,
        "DELETE FROM viaggi WHERE id = $1 AND utente_id = $2",
        list(v$id, id_utente(utente))
      )
      removeModal()
      refresh(refresh() + 1)
    })

    observeEvent(input$btn_salva_viaggio, {
      v <- viaggio_editing()
      nome <- trimws(input$viaggio_nome)
      req(nchar(nome) > 0)

      if (is.null(v)) {
        id <- dbGetQuery(
          con,
          "INSERT INTO viaggi (nome, utente_id) VALUES ($1, $2) RETURNING id",
          params = list(nome, id_utente(utente))
        )$id
      } else {
        dbExecute(
          con,
          "UPDATE viaggi SET nome = $1 WHERE id = $2 AND utente_id = $3",
          list(nome, v$id, id_utente(utente))
        )
        id <- v$id
      }
      viaggio_focus(as.character(id))
      removeModal()
      refresh(refresh() + 1)
    })

    # ---- Dettaglio del viaggio selezionato ----

    # Id selezionato: un reactiveVal non invalida a valle se il valore non cambia.
    # Senza, il passaggio da "primo viaggio" (fallback) a input$viaggio_nav,
    # appena il selectInput e' disegnato, faceva ricalcolare tutto il preventivo.
    viaggio_id <- reactiveVal(NULL)
    observe({
      el <- viaggi_rv()
      viaggio_id(
        if (nrow(el) == 0) {
          NULL
        } else {
          input$viaggio_nav %||% as.character(el$id[1])
        }
      )
    })

    viaggio_sel <- reactive({
      el <- viaggi_rv()
      id <- viaggio_id()
      if (nrow(el) == 0 || is.null(id)) {
        return(NULL)
      }
      r <- el[as.character(el$id) == id, ]
      if (nrow(r) == 0) NULL else r
    })

    # Movimenti effettivi e spese manuali del viaggio, come costi (positivi)
    voci_viaggio <- reactive({
      refresh()
      v <- viaggio_sel()
      req(v)
      effettivi <- dbGetQuery(
        con,
        sprintf(
          "SELECT id, data_movimento AS data, movimento AS descrizione,
                  -importo::float8 AS importo, preventivo_voce
           FROM (%s) m
           WHERE viaggio_id = $1 AND NOT ignora",
          sql_movimenti_utente(utente)
        ),
        params = list(v$id)
      ) |>
        mutate(origine = "Conto")
      manuali <- dbGetQuery(
        con,
        "SELECT s.id, s.data, s.descrizione, s.importo::float8 AS importo,
                s.preventivo_voce
         FROM viaggi_spese s JOIN viaggi v ON v.id = s.viaggio_id
         WHERE s.viaggio_id = $1 AND v.utente_id = $2",
        params = list(v$id, id_utente(utente))
      ) |>
        mutate(origine = "Manuale")
      bind_rows(effettivi, manuali) |>
        arrange(desc(data), desc(id))
    })

    output$testata_viaggio <- renderUI({
      v <- viaggio_sel()
      req(v)
      classi <- c(
        pianificazione = "text-bg-secondary",
        partenza = "text-bg-primary",
        terminato = "text-bg-success"
      )
      etichette <- c(
        pianificazione = "Pianificazione",
        partenza = "Partenza",
        terminato = "Terminato"
      )
      meta <- c(
        if (!is.na(v$destinazione)) v$destinazione,
        if (!is.na(v$data_andata)) testo_date(v$data_andata, v$data_ritorno)
      )
      div(
        class = "d-flex flex-wrap align-items-center gap-3 mb-3",
        div(
          div(
            class = "d-flex align-items-center gap-2",
            h3(class = "mb-0", v$nome),
            span(
              class = paste("badge", classi[[v$stato]]),
              etichette[[v$stato]]
            )
          ),
          if (length(meta) > 0) {
            div(class = "text-muted", paste(meta, collapse = " · "))
          }
        ),
        div(
          class = "ms-auto d-flex align-items-center gap-3",
          div(
            style = "width: 7.5em;",
            numericInput(
              ns("dett_viaggiatori"),
              "Viaggiatori",
              value = v$viaggiatori,
              min = 1,
              max = 20,
              step = 1
            )
          ),
          radioButtons(
            ns("dett_stato"),
            NULL,
            choices = c(
              "Pianificazione" = "pianificazione",
              "Partenza" = "partenza",
              "Terminato" = "terminato"
            ),
            selected = v$stato,
            inline = TRUE
          )
        )
      )
    })

    output$dettaglio_viaggio <- renderUI({
      v <- viaggio_sel()
      req(v)
      eur <- function(x) {
        paste0(
          "€ ",
          formatC(
            x,
            format = "f",
            digits = 2,
            big.mark = ".",
            decimal.mark = ","
          )
        )
      }
      layout_column_wrap(
        width = 1 / 3,
        fill = FALSE,
        class = "mb-3",
        value_box(
          title = "Budget",
          value = eur(v$budget),
          theme = "primary",
          showcase = bs_icon("wallet2")
        ),
        value_box(
          title = "Speso",
          value = eur(v$speso),
          theme = "secondary",
          showcase = bs_icon("cart")
        ),
        value_box(
          title = "Disponibile",
          value = eur(v$disponibile),
          theme = if (v$disponibile < -0.005) "danger" else "success",
          showcase = bs_icon("piggy-bank")
        )
      )
    })

    observeEvent(input$dett_viaggiatori, {
      v <- viaggio_sel()
      n <- input$dett_viaggiatori
      req(v, !is.na(n), n >= 1, n == round(n), n != v$viaggiatori)
      dbExecute(
        con,
        "UPDATE viaggi SET viaggiatori = $1 WHERE id = $2 AND utente_id = $3",
        list(as.integer(n), v$id, id_utente(utente))
      )
      refresh(refresh() + 1)
    })
    observeEvent(input$dett_stato, {
      v <- viaggio_sel()
      req(v, input$dett_stato != v$stato)
      cambia_stato_viaggio(con, utente, v$id, input$dett_stato)
      refresh(refresh() + 1)
    })

    output$tbl_voci_viaggio <- renderDT({
      # <select> per associare la spesa a una voce del preventivo
      select_voce <- function(origine, id, corrente) {
        opts <- paste0(
          sprintf(
            '<option value=""%s>\u2014</option>',
            if (is.na(corrente)) " selected" else ""
          ),
          paste(
            sprintf(
              '<option value="%s"%s>%s</option>',
              VOCI_PREVENTIVO,
              if_else(
                !is.na(corrente) & VOCI_PREVENTIVO == corrente,
                " selected",
                ""
              ),
              VOCI_PREVENTIVO
            ),
            collapse = ""
          )
        )
        sprintf(
          '<select class="voce-sel form-select form-select-sm" data-origine="%s" data-id="%s" style="min-width:130px">%s</select>',
          origine,
          format(id, scientific = FALSE, trim = TRUE),
          opts
        )
      }

      voci_viaggio() |>
        mutate(
          Voce = pmap_chr(list(origine, id, preventivo_voce), select_voce)
        ) |>
        transmute(
          Data = data,
          Descrizione = descrizione,
          Origine = origine,
          Importo = importo,
          `Voce del preventivo` = Voce
        ) |>
        datatable(
          rownames = FALSE,
          selection = "single",
          fillContainer = FALSE,
          escape = c("Data", "Descrizione", "Origine", "Importo"),
          options = list(dom = "t", pageLength = 100, ordering = FALSE),
          class = "compact stripe",
          callback = JS(sprintf(
            "
            table.on('change', '.voce-sel', function() {
              Shiny.setInputValue('%s', {
                origine: $(this).data('origine'),
                id: parseInt($(this).data('id')),
                voce: $(this).val()
              }, {priority: 'event'});
            });
          ",
            ns("assegna_voce")
          ))
        ) |>
        formatCurrency(
          columns = "Importo",
          currency = "\u20ac ",
          before = TRUE,
          digits = 2,
          mark = ".",
          dec.mark = ","
        )
    })

    observeEvent(input$btn_add_spesa_viaggio, {
      req(viaggio_sel())
      showModal(modalDialog(
        title = "Spesa manuale",
        size = "m",
        easyClose = TRUE,
        dateInput(
          ns("spesa_viaggio_data"),
          "Data",
          value = today(),
          language = "it"
        ),
        textInput(ns("spesa_viaggio_desc"), "Descrizione"),
        selectInput(
          ns("spesa_viaggio_voce"),
          "Voce del preventivo (opzionale)",
          choices = c("Nessuna" = "", VOCI_PREVENTIVO)
        ),
        numericInput(
          ns("spesa_viaggio_importo"),
          "Importo (\u20ac, negativo per un rimborso)",
          value = 0,
          step = 0.01
        ),
        footer = tagList(
          modalButton("Annulla"),
          actionButton(
            ns("btn_salva_spesa_viaggio"),
            "Salva",
            class = "btn-primary"
          )
        )
      ))
    })

    observeEvent(input$btn_salva_spesa_viaggio, {
      v <- viaggio_sel()
      desc <- trimws(input$spesa_viaggio_desc)
      req(v, nchar(desc) > 0, !is.na(input$spesa_viaggio_importo))
      req(viaggio_di_utente(con, utente, v$id))
      dbExecute(
        con,
        "INSERT INTO viaggi_spese (viaggio_id, data, descrizione, importo, preventivo_voce)
         VALUES ($1, $2, $3, $4, $5)",
        list(
          v$id,
          input$spesa_viaggio_data,
          desc,
          input$spesa_viaggio_importo,
          if (nzchar(input$spesa_viaggio_voce)) {
            input$spesa_viaggio_voce
          } else {
            NA_character_
          }
        )
      )
      removeModal()
      refresh(refresh() + 1)
    })

    observeEvent(input$assegna_voce, {
      info <- input$assegna_voce
      associa_spesa_voce(con, utente, info$origine, info$id, info$voce)
      refresh(refresh() + 1)
    })

    observeEvent(input$btn_del_spesa_viaggio, {
      sel <- input$tbl_voci_viaggio_rows_selected
      req(sel)
      voce <- voci_viaggio()[sel, ]
      if (voce$origine != "Manuale") {
        showNotification(
          "Si possono eliminare solo le spese manuali; i movimenti si riassegnano dalla tab Movimenti.",
          type = "warning"
        )
        return()
      }
      dbExecute(
        con,
        "DELETE FROM viaggi_spese
         WHERE id = $1 AND viaggio_id IN (SELECT id FROM viaggi WHERE utente_id = $2)",
        list(voce$id, id_utente(utente))
      )
      refresh(refresh() + 1)
    })

    preventivo_server("preventivo", con, utente, refresh, viaggio_sel)

    list(viaggi_rv = viaggi_rv)
  })
}
