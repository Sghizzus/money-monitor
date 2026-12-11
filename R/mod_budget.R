# Modulo: scheda Budget (ripartizione del mese e configurazione).

#' Finestra di dialogo per aggiungere o modificare un budget
#'
#' Contiene i campi `budget_*` e il pulsante `btn_salva_budget`; i valori
#' vengono compilati dal server prima di mostrarla.
#'
#' @param ns Funzione di namespace del modulo (`session$ns`).
#' @return Un [shiny::modalDialog()].
modal_budget_dlg <- function(ns) {
  modalDialog(
    title = "Budget",
    size = "m",
    easyClose = TRUE,
    textInput(ns("budget_nome"), "Nome"),
    numericInput(
      ns("budget_ordine"),
      "Ordine (sequenza di applicazione)",
      value = 99,
      min = 1,
      step = 1
    ),
    selectInput(
      ns("budget_tipo"),
      "Tipo",
      choices = c(
        "Importo fisso (\u20ac)" = "fisso",
        "% dei guadagni lordi" = "perc_guadagni",
        "% del residuo precedente" = "perc_residuo",
        "% del saldo a inizio mese" = "perc_saldo"
      )
    ),
    numericInput(
      ns("budget_valore"),
      "Valore (importo in \u20ac oppure percentuale)",
      value = 0,
      min = 0,
      step = 0.01
    ),
    checkboxInput(
      ns("budget_accantonamento"),
      "Accantonamento \u2014 nessuna spesa da tracciare (es. risparmio)",
      value = FALSE
    ),
    checkboxInput(
      ns("budget_extra"),
      "Extra \u2014 non riduce la disponibilit\u00e0 del mese (es. regali); se la spesa supera l'importo il mese \u00e8 sforato",
      value = FALSE
    ),
    checkboxInput(
      ns("budget_auto_consuntivo"),
      "Ricalcola a inizio mese come media delle spese effettive degli ultimi 3 mesi (il valore resta modificabile a mano durante il mese)",
      value = FALSE
    ),
    footer = tagList(
      modalButton("Annulla"),
      actionButton(ns("btn_salva_budget"), "Salva", class = "btn-primary")
    )
  )
}

#' UI della scheda Budget
#'
#' Ripartizione del mese e tabella di configurazione dei budget.
#'
#' @param id Id del modulo (namespace).
#' @return Un [shiny::tagList()].
budget_ui <- function(id) {
  ns <- NS(id)

  tagList(
    card(
      card_header(
        class = "d-flex align-items-center gap-3",
        "Ripartizione del mese",
        div(
          class = "ms-auto",
          selectInput(ns("mese_budget"), NULL, choices = NULL, width = "200px")
        )
      ),
      DTOutput(ns("tbl_budget_mese"))
    ),
    card(
      card_header(
        class = "d-flex align-items-center gap-2",
        "Configurazione budget",
        span(
          class = "ms-auto d-flex gap-2",
          actionButton(
            ns("btn_add_budget"),
            "Aggiungi",
            icon = icon("plus"),
            class = "btn-sm btn-primary"
          ),
          actionButton(
            ns("btn_edit_budget"),
            "Modifica",
            icon = icon("pencil"),
            class = "btn-sm btn-secondary"
          ),
          actionButton(
            ns("btn_del_budget"),
            "Elimina",
            icon = icon("trash"),
            class = "btn-sm btn-danger"
          )
        )
      ),
      DTOutput(ns("tbl_budget_config"))
    )
  )
}

#' Server della scheda Budget
#'
#' Ripartizione del mese (consuntivo e storico) e configurazione dei budget
#' (aggiunta, modifica, eliminazione tramite modal).
#'
#' @param id Id del modulo (namespace).
#' @param con Pool di connessioni al database ([db_connect()]).
#' @param utente Id dell'utente proprietario dei dati.
#' @param refresh `reactiveVal` contatore: va incrementato dopo ogni modifica ai dati per ridisegnare le viste.
#' @param budgets_refresh `reactiveVal` contatore dei budget configurati.
#' @param budgets_data,budgets_config_data Reactive restituiti da [budgets_reattivi()].
#' @param guadagni_rv Reactive dei guadagni del mese ([dashboard_server()]).
#' @return `NULL`, invisibilmente.
budget_server <- function(id, con, utente, refresh, budgets_refresh, budgets_data, budgets_config_data, guadagni_rv) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    budget_editing <- reactiveVal(NULL) # NULL = add, list = budget row da modificare

    # ---- Pagina Budget: ripartizione del mese ----

    # Mesi per cui esiste uno snapshot di configurazione (il piu' recente per primo)
    observe({
      refresh()
      mesi <- budgets_storico_utente(con, utente) |>
        distinct(mese) |>
        arrange(desc(mese)) |>
        pull(mese) |>
        as.Date()
      etichette <- paste(mesi_italiani[as.character(month(mesi))], year(mesi))
      prev <- isolate(input$mese_budget)
      sel <- if (!is.null(prev) && prev %in% format(mesi)) {
        prev
      } else {
        format(mesi[1])
      }
      updateSelectInput(
        session,
        "mese_budget",
        choices = setNames(format(mesi), etichette),
        selected = sel
      )
    })

    output$tbl_budget_mese <- renderDT({
      refresh()
      req(input$mese_budget)

      da <- as.Date(input$mese_budget)
      a <- as.Date(da %m+% months(1))
      da_str <- format(da, "%Y-%m-%d")
      a_str <- format(a, "%Y-%m-%d")
      corrente <- da == as.Date(floor_date(today(), "month"))

      if (corrente) {
        guadagni <- guadagni_rv()$valore
        stipendio <- guadagni_del_mese(con, utente)
        budgets_mese <- budgets_data()
      } else {
        # Mese passato: configurazione storicizzata e stipendio effettivo
        guadagni <- stipendi_per_mese(con, utente, da, a)$tot |> sum()
        stipendio <- guadagni
        budgets_mese <- budgets_storico_utente(con, utente) |>
          filter(mese == !!da, attivo) |>
          transmute(
            id = budget_id,
            nome,
            ordine,
            tipo,
            valore,
            accantonamento,
            attivo,
            extra
          ) |>
          arrange(ordine) |>
          collect()
      }
      calc <- calcola_budgets(
        guadagni,
        stipendio,
        budgets_mese,
        saldo = saldo_inizio_mese(con, utente, da)
      )

      # Spese assegnate a ciascun budget dal giorno dello stipendio
      spese_per_budget <- dbGetQuery(
        con,
        sprintf(
          "SELECT budget_id, SUM(-importo) AS speso
           FROM (%s) m
           WHERE data_movimento >= $1::date
             AND data_movimento < $2::date
             AND NOT ignora
             AND budget_id IS NOT NULL
           GROUP BY budget_id",
          sql_movimenti_utente(utente)
        ),
        params = list(da_str, a_str)
      )

      # Spese correnti (non assegnate) dal giorno dello stipendio
      spese_correnti <- dbGetQuery(
        con,
        sprintf(
          "SELECT COALESCE(SUM(-importo), 0) AS speso
           FROM (%s) m
           WHERE data_movimento >= $1::date
             AND data_movimento < $2::date
             AND importo < 0
             AND NOT ignora
             AND budget_id IS NULL AND viaggio_id IS NULL",
          sql_movimenti_utente(utente)
        ),
        params = list(da_str, a_str)
      )$speso
      # Tolgo le uscite compensate da un rimborso dello stesso importo
      spese_correnti <- spese_correnti -
        sum(
          -filter(
            rimborsi_abbinati(con, utente, as.Date(da_str), as.Date(a_str)),
            importo < 0
          )$importo
        )

      budget_spendibile <- if (nrow(calc) == 0) {
        guadagni
      } else {
        last(calc$residuo_dopo)
      }

      # Riga per ogni budget configurato
      righe_budget <- calc |>
        left_join(spese_per_budget, by = c("id" = "budget_id")) |>
        mutate(
          Tipo = tipo_label(tipo, valore),
          Allocato = importo_calcolato,
          Speso = if_else(accantonamento, NA_real_, coalesce(speso, 0)),
          Disponibile = if_else(
            accantonamento,
            NA_real_,
            importo_calcolato - coalesce(speso, 0)
          )
        ) |>
        select(Budget = nome, Tipo, Allocato, Speso, Disponibile)

      # Riga spese correnti
      riga_correnti <- tibble(
        Budget = "Spese correnti",
        Tipo = "Residuo disponibile",
        Allocato = budget_spendibile,
        Speso = spese_correnti,
        Disponibile = budget_spendibile - spese_correnti
      )

      df_mese <- bind_rows(righe_budget, riga_correnti)

      datatable(
        df_mese,
        rownames = FALSE,
        selection = "none",
        options = list(dom = "t", pageLength = 100, ordering = FALSE),
        class = "compact stripe"
      ) |>
        formatCurrency(
          columns = c("Allocato", "Speso", "Disponibile"),
          currency = "\u20ac ",
          before = TRUE,
          digits = 2,
          mark = ".",
          dec.mark = ","
        ) |>
        formatStyle(
          "Disponibile",
          color = styleInterval(0, c("var(--bs-danger)", "inherit"))
        ) |>
        formatStyle(
          "Budget",
          target = "row",
          fontWeight = styleEqual("Spese correnti", "bold")
        )
    })

    # ---- Pagina Budget: configurazione ----

    output$tbl_budget_config <- renderDT({
      budgets_refresh()

      budgets_config_data() |>
        mutate(
          Tipo = tipo_label(tipo, valore),
          Accantonamento = if_else(accantonamento, "S\u00ec", "No"),
          Extra = if_else(extra, "S\u00ec", "No")
        ) |>
        select(
          Ordine = ordine,
          Nome = nome,
          Tipo,
          Accantonamento,
          Extra
        ) |>
        datatable(
          rownames = FALSE,
          selection = "single",
          options = list(dom = "t", pageLength = 100, ordering = FALSE),
          class = "compact stripe"
        )
    })

    # Add
    observeEvent(input$btn_add_budget, {
      budget_editing(NULL)
      showModal(modal_budget_dlg(ns))
      updateTextInput(session, "budget_nome", value = "")
      updateNumericInput(session, "budget_ordine", value = 99)
      updateSelectInput(session, "budget_tipo", selected = "fisso")
      updateNumericInput(session, "budget_valore", value = 0)
      updateCheckboxInput(session, "budget_accantonamento", value = FALSE)
      updateCheckboxInput(session, "budget_extra", value = FALSE)
      updateCheckboxInput(session, "budget_auto_consuntivo", value = FALSE)
    })

    # Edit
    observeEvent(input$btn_edit_budget, {
      sel <- input$tbl_budget_config_rows_selected
      req(sel)
      b <- budgets_config_data()[sel, ]
      budget_editing(b)
      showModal(modal_budget_dlg(ns))
      updateTextInput(session, "budget_nome", value = b$nome)
      updateNumericInput(session, "budget_ordine", value = b$ordine)
      updateSelectInput(session, "budget_tipo", selected = b$tipo)
      updateNumericInput(session, "budget_valore", value = b$valore)
      updateCheckboxInput(
        session,
        "budget_accantonamento",
        value = b$accantonamento
      )
      updateCheckboxInput(session, "budget_extra", value = b$extra)
      updateCheckboxInput(
        session,
        "budget_auto_consuntivo",
        value = b$auto_consuntivo
      )
    })

    # Delete
    observeEvent(input$btn_del_budget, {
      sel <- input$tbl_budget_config_rows_selected
      req(sel)
      b <- budgets_config_data()[sel, ]
      # Archivia invece di cancellare: cosi' i movimenti passati mantengono il budget
      dbExecute(
        con,
        "UPDATE budgets SET attivo = FALSE WHERE id = $1 AND utente_id = $2",
        list(b$id, id_utente(utente))
      )
      sincronizza_budgets_storico(con, utente)
      budgets_refresh(budgets_refresh() + 1)
      refresh(refresh() + 1)
    })

    # Save (insert o update)
    observeEvent(input$btn_salva_budget, {
      b <- budget_editing()
      nome <- trimws(input$budget_nome)
      req(nchar(nome) > 0)

      if (is.null(b)) {
        dbExecute(
          con,
          "INSERT INTO budgets (nome, ordine, tipo, valore, accantonamento, auto_consuntivo, extra, utente_id)
           VALUES ($1, $2, $3, $4, $5, $6, $7, $8)",
          list(
            nome,
            input$budget_ordine,
            input$budget_tipo,
            input$budget_valore,
            input$budget_accantonamento,
            input$budget_auto_consuntivo,
            input$budget_extra,
            id_utente(utente)
          )
        )
      } else {
        dbExecute(
          con,
          "UPDATE budgets
           SET nome=$1, ordine=$2, tipo=$3, valore=$4, accantonamento=$5,
               auto_consuntivo=$6, extra=$7
           WHERE id=$8 AND utente_id=$9",
          list(
            nome,
            input$budget_ordine,
            input$budget_tipo,
            input$budget_valore,
            input$budget_accantonamento,
            input$budget_auto_consuntivo,
            input$budget_extra,
            b$id,
            id_utente(utente)
          )
        )
      }

      sincronizza_budgets_storico(con, utente)
      removeModal()
      budgets_refresh(budgets_refresh() + 1)
      refresh(refresh() + 1)
    })
  })
}
