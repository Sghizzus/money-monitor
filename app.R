library(shiny)
library(bslib)
library(bsicons)
library(tidyverse)
library(DBI)
library(RPostgres)
library(scales)
library(thematic)
library(lubridate)
library(tidyr)
library(DT)

fmt_eur <- label_currency(
  prefix = "\u20ac ",
  big.mark = ".",
  decimal.mark = ",",
  accuracy = 0.01
)

mesi_italiani <- c(
  "1" = "Gennaio",
  "2" = "Febbraio",
  "3" = "Marzo",
  "4" = "Aprile",
  "5" = "Maggio",
  "6" = "Giugno",
  "7" = "Luglio",
  "8" = "Agosto",
  "9" = "Settembre",
  "10" = "Ottobre",
  "11" = "Novembre",
  "12" = "Dicembre"
)

tipo_label <- function(tipo, valore) {
  case_when(
    tipo == "fisso" ~ paste0("Fisso (", fmt_eur(valore), ")"),
    tipo == "perc_guadagni" ~ paste0(valore, "% dei guadagni"),
    tipo == "perc_residuo" ~ paste0(valore, "% del residuo"),
    tipo == "perc_saldo" ~ paste0(valore, "% del saldo a inizio mese"),
    .default = tipo
  )
}

# ---- Modal budget (add / edit) ----

modal_budget_dlg <- function() {
  modalDialog(
    title = "Budget",
    size = "m",
    easyClose = TRUE,
    textInput("budget_nome", "Nome"),
    numericInput(
      "budget_ordine",
      "Ordine (sequenza di applicazione)",
      value = 99,
      min = 1,
      step = 1
    ),
    selectInput(
      "budget_tipo",
      "Tipo",
      choices = c(
        "Importo fisso (\u20ac)" = "fisso",
        "% dei guadagni lordi" = "perc_guadagni",
        "% del residuo precedente" = "perc_residuo",
        "% del saldo a inizio mese" = "perc_saldo"
      )
    ),
    numericInput(
      "budget_valore",
      "Valore (importo in \u20ac oppure percentuale)",
      value = 0,
      min = 0,
      step = 0.01
    ),
    checkboxInput(
      "budget_accantonamento",
      "Accantonamento \u2014 nessuna spesa da tracciare (es. risparmio)",
      value = FALSE
    ),
    checkboxInput(
      "budget_extra",
      "Extra \u2014 non riduce la disponibilit\u00e0 del mese (es. regali); se la spesa supera l'importo il mese \u00e8 sforato",
      value = FALSE
    ),
    checkboxInput(
      "budget_auto_consuntivo",
      "Ricalcola a inizio mese come media delle spese effettive degli ultimi 3 mesi (il valore resta modificabile a mano durante il mese)",
      value = FALSE
    ),
    footer = tagList(
      modalButton("Annulla"),
      actionButton("btn_salva_budget", "Salva", class = "btn-primary")
    )
  )
}

modal_viaggio_dlg <- function() {
  modalDialog(
    title = "Viaggio",
    size = "m",
    easyClose = TRUE,
    textInput("viaggio_nome", "Nome"),
    footer = tagList(
      modalButton("Annulla"),
      actionButton("btn_salva_viaggio", "Salva", class = "btn-primary")
    )
  )
}

# ---- UI ----

achievement_ui <- card(
  card_header(
    class = "d-flex align-items-center gap-2",
    "Budget giornaliero rispettato",
    tooltip(
      bs_icon("info-circle"),
      "Verde: nessun giorno sforato e budget extra (es. regali) rispettato. Rosso: almeno un giorno sforato o un budget extra superato. Grigio: budget non configurato, dati insufficienti.",
      placement = "right"
    )
  ),
  uiOutput("achievement_mesi")
)

dashboard_ui <- tagList(
  layout_column_wrap(
    width = 1 / 4,
    fill = FALSE,
    value_box(
      title = textOutput("guadagni_label"),
      value = textOutput("guadagni"),
      uiOutput("guadagni_disclaimer"),
      theme = "success",
      showcase = bs_icon("graph-up-arrow")
    ),
    value_box(
      title = "Budget spese correnti",
      value = textOutput("budget_spendibile"),
      theme = "primary",
      showcase = bs_icon("wallet2")
    ),
    value_box(
      title = "Budget giornaliero",
      value = textOutput("budget_giorn"),
      theme = "info",
      showcase = bs_icon("calendar-day")
    ),
    uiOutput("box_regali")
  ),
  layout_columns(
    col_widths = breakpoints(sm = 12, lg = c(8, 4)),
    navset_card_tab(
      full_screen = TRUE,
      nav_panel("Andamento saldo", plotOutput("grafico", height = "400px")),
      nav_panel(
        "Entrate meno uscite per mese",
        plotOutput("grafico_mensile", height = "400px")
      )
    ),
    achievement_ui
  )
)

budget_ui <- tagList(
  card(
    card_header(
      class = "d-flex align-items-center gap-3",
      "Ripartizione del mese",
      div(
        class = "ms-auto",
        selectInput("mese_budget", NULL, choices = NULL, width = "200px")
      )
    ),
    DTOutput("tbl_budget_mese")
  ),
  card(
    card_header(
      class = "d-flex align-items-center gap-2",
      "Configurazione budget",
      span(
        class = "ms-auto d-flex gap-2",
        actionButton(
          "btn_add_budget",
          "Aggiungi",
          icon = icon("plus"),
          class = "btn-sm btn-primary"
        ),
        actionButton(
          "btn_edit_budget",
          "Modifica",
          icon = icon("pencil"),
          class = "btn-sm btn-secondary"
        ),
        actionButton(
          "btn_del_budget",
          "Elimina",
          icon = icon("trash"),
          class = "btn-sm btn-danger"
        )
      )
    ),
    DTOutput("tbl_budget_config")
  )
)

viaggi_tab_ui <- div(
  class = "pb-4",
  # Barra superiore: scelta del viaggio e azioni
  tags$style(".viaggi-barra .shiny-input-container { margin-bottom: 0; }"),
  div(
    class = "viaggi-barra d-flex flex-wrap align-items-center gap-2 mb-3",
    div(
      style = "flex: 1 1 240px; max-width: 380px;",
      uiOutput("viaggi_nav")
    ),
    actionButton(
      "btn_add_viaggio",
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
        "btn_edit_viaggio",
        "Rinomina",
        icon = icon("pencil"),
        class = "btn-outline-secondary"
      ),
      actionButton(
        "btn_del_viaggio",
        "Elimina",
        icon = icon("trash"),
        class = "btn-outline-danger"
      ),
      actionButton(
        "btn_impostazioni_viaggi",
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
          "btn_add_viaggio_vuoto",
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
    uiOutput("testata_viaggio"),
    navset_card_tab(
      id = "dett_tab",
      wrapper = \(...) card_body(..., fillable = FALSE, fill = FALSE),
      nav_panel(
        "Preventivo",
        layout_sidebar(
          fill = FALSE,
          fillable = FALSE,
          sidebar = sidebar(
            title = "Cerca un volo",
            width = 320,
            uiOutput("preventivo_form")
          ),
          uiOutput("preventivo_viaggio")
        )
      ),
      nav_panel(
        "Spese effettive",
        uiOutput("dettaglio_viaggio"),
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
              "btn_add_spesa_viaggio",
              "Aggiungi spesa",
              icon = icon("plus"),
              class = "btn-outline-primary btn-sm"
            ),
            actionButton(
              "btn_del_spesa_viaggio",
              "Elimina selezionata",
              icon = icon("trash"),
              class = "btn-outline-danger btn-sm"
            )
          )
        ),
        DTOutput("tbl_voci_viaggio")
      )
    )
  )
)

movimenti_ui <- layout_sidebar(
  sidebar = sidebar(
    width = 200,
    selectInput("anno", "Anno", choices = NULL),
    selectInput("mese", "Mese", choices = NULL)
  ),
  card(
    full_screen = TRUE,
    card_header("Movimenti"),
    DTOutput("tbl_movimenti")
  ),
  card(
    card_header("Giorni con budget giornaliero sforato"),
    DTOutput("tbl_sforamenti")
  )
)

ui <- page_navbar(
  title = "Money Monitor",
  theme = bs_theme(version = 5, preset = "shiny"),
  nav_panel("Dashboard", dashboard_ui),
  nav_panel("Budget", budget_ui),
  nav_panel("Viaggi", viaggi_tab_ui, fillable = FALSE),
  nav_panel("Movimenti", movimenti_ui),
  nav_spacer(),
  nav_item(uiOutput("info_aggiornamento"))
)

# ---- Server ----

server <- function(input, output, session) {
  thematic_shiny()

  con <- db_connect()
  onStop(function() poolClose(con))

  refresh <- reactiveVal(0)
  budgets_refresh <- reactiveVal(0)
  budget_editing <- reactiveVal(NULL) # NULL = add, list = budget row da modificare

  # Garantisce lo snapshot storico del mese corrente (anche a cambio mese)
  sincronizza_budgets_storico(con)

  # ---- Info aggiornamento (navbar) ----

  scheduler_timer <- reactiveTimer(60000)

  info_scheduler <- reactive({
    scheduler_timer()
    tryCatch(
      dbGetQuery(con, "SELECT last_run FROM scheduler WHERE id = 1"),
      error = function(e) data.frame(last_run = NA)
    )
  })

  fmt_dt <- function(x) {
    if (length(x) == 0 || is.na(x)) {
      return("\u2014")
    }
    format(with_tz(as.POSIXct(x), "Europe/Rome"), "%d/%m %H:%M")
  }

  output$info_aggiornamento <- renderUI({
    info <- info_scheduler()
    tags$small(
      class = "text-muted d-flex align-items-center gap-3 pe-2",
      tags$span(bs_icon("clock-history"), " ", fmt_dt(info$last_run[1])),
      tags$span(bs_icon("arrow-clockwise"), " ", fmt_dt(prossima_esecuzione()))
    )
  })

  # ---- Reactives budgets ----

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

  # ---- Dashboard ----

  guadagni_rv <- reactive({
    refresh()
    guadagni_info(con, solo_stipendio = FALSE)
  })

  output$guadagni_label <- renderText({
    p <- periodo_attuale(con)
    paste0("Guadagni dal ", format(p$da, "%d/%m"))
  })

  output$guadagni <- renderText({
    fmt_eur(guadagni_rv()$valore)
  })

  output$guadagni_disclaimer <- renderUI({
    if (guadagni_rv()$stimato) {
      p(
        class = "mb-0 opacity-75",
        style = "font-size: 0.8rem;",
        bs_icon("exclamation-triangle-fill"),
        "Stima da media ultimi 3 mesi"
      )
    }
  })

  output$budget_spendibile <- renderText({
    guadagni <- guadagni_rv()$valore
    stipendio <- guadagni_del_mese(con)
    calc <- calcola_budgets(guadagni, stipendio, budgets_data())
    spendibile <- if (nrow(calc) == 0) guadagni else last(calc$residuo_dopo)
    fmt_eur(spendibile)
  })

  output$budget_giorn <- renderText({
    refresh()
    fmt_eur(budget_giornaliero(con))
  })

  regali_rv <- reactive({
    refresh()
    extra_mese(con, floor_date(today(), "month")) |>
      filter(nome == "Regali")
  })

  output$box_regali <- renderUI({
    r <- regali_rv()
    superato <- nrow(r) > 0 && r$speso > r$allocato + 0.005
    value_box(
      title = "Budget regali",
      value = if (nrow(r) == 0) "—" else fmt_eur(r$allocato - r$speso),
      if (nrow(r) > 0) {
        p(
          class = "mb-0 opacity-75",
          style = "font-size: 0.8rem;",
          paste0("Speso ", fmt_eur(r$speso), " su ", fmt_eur(r$allocato))
        )
      },
      theme = if (superato) "danger" else "secondary",
      showcase = bs_icon("gift")
    )
  })

  output$grafico <- renderPlot({
    refresh()
    grafico_saldo(con)
  })

  output$grafico_mensile <- renderPlot({
    refresh()
    grafico_mensile(con)
  })

  output$tbl_sforamenti <- renderDT({
    refresh()
    req(input$anno, input$mese)
    r <- sforamenti_giornalieri(
      con,
      make_date(as.integer(input$anno), as.integer(input$mese), 1)
    )
    esc <- htmltools::htmlEscape
    dettaglio <- r$movimenti |>
      mutate(
        riga = paste0(
          esc(stringr::str_trunc(movimento, 70)),
          " <b>",
          fmt_eur(importo),
          "</b>"
        )
      ) |>
      summarise(movimenti = paste(riga, collapse = "<br>"), .by = data)
    df <- r$giorni |>
      left_join(dettaglio, by = "data") |>
      transmute(
        Giorno = format(data, "%d/%m/%Y"),
        Speso = fmt_eur(speso),
        Soglia = fmt_eur(soglia),
        Eccesso = fmt_eur(eccesso),
        `Movimenti oltre la soglia` = movimenti
      )
    datatable(
      df,
      rownames = FALSE,
      escape = FALSE,
      selection = "none",
      options = list(
        dom = "t",
        pageLength = 31,
        ordering = FALSE,
        language = list(
          emptyTable = "Nessuno sforamento (o budget non configurato) in questo mese"
        )
      )
    ) |>
      formatStyle(
        c("Giorno", "Eccesso"),
        color = "#c0392b",
        fontWeight = "bold"
      )
  })

  output$achievement_mesi <- renderUI({
    refresh()
    colori <- c(rispettato = "#2e9e5b", sforato = "#d64545", nd = "#b8bcc2")
    df <- achievement_mesi(con)
    quadrati <- lapply(seq_len(nrow(df)), function(i) {
      r <- df[i, ]
      dettaglio <- switch(
        r$stato,
        rispettato = if (r$in_corso) {
          "nessuno sforamento finora"
        } else {
          "nessuno sforamento"
        },
        sforato = paste(
          c(
            if (r$giorni_sforati > 0) {
              paste0(r$giorni_sforati, " giorni sforati")
            },
            if (r$extra_sforati > 0) "budget extra superato"
          ),
          collapse = ", "
        ),
        nd = "budget non configurato"
      )
      div(
        class = "text-center",
        title = paste0(
          mesi_italiani[as.character(month(r$mese))],
          " ",
          year(r$mese),
          ": ",
          dettaglio
        ),
        div(
          style = paste0(
            "width: 64px; height: 64px; border-radius: 8px; background: ",
            colori[[r$stato]],
            if (r$in_corso) "; border: 3px dashed rgba(0,0,0,.35);" else ";"
          )
        ),
        div(
          class = "small mt-1",
          paste(
            substr(mesi_italiani[as.character(month(r$mese))], 1, 3),
            year(r$mese)
          )
        )
      )
    })
    # Streak: mesi verdi consecutivi, dal piu' recente (il mese in corso conta
    # se finora e' verde; un mese rosso o grigio interrompe la serie)
    streak <- match(TRUE, df$stato != "rispettato", nomatch = nrow(df) + 1L) -
      1L
    tagList(
      div(
        class = "mb-3",
        span(class = "display-6 fw-bold", streak),
        span(
          class = "ms-2 text-muted",
          if (streak == 1) {
            "mese consecutivo in verde"
          } else {
            "mesi consecutivi in verde"
          }
        )
      ),
      div(class = "d-flex flex-wrap gap-3", quadrati)
    )
  })

  # ---- Pagina Budget: ripartizione del mese ----

  # Mesi per cui esiste uno snapshot di configurazione (il piu' recente per primo)
  observe({
    refresh()
    mesi <- tbl(con, "budgets_storico") |>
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
      stipendio <- guadagni_del_mese(con)
      budgets_mese <- budgets_data()
    } else {
      # Mese passato: configurazione storicizzata e stipendio effettivo
      guadagni <- stipendi_per_mese(con, da, a)$tot |> sum()
      stipendio <- guadagni
      budgets_mese <- tbl(con, "budgets_storico") |>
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
      saldo = saldo_inizio_mese(con, da)
    )

    # Spese assegnate a ciascun budget dal giorno dello stipendio
    spese_per_budget <- dbGetQuery(
      con,
      "SELECT budget_id, SUM(-importo) AS speso
       FROM movimenti
       WHERE data_movimento >= $1::date
         AND data_movimento < $2::date
         AND NOT ignora
         AND budget_id IS NOT NULL
       GROUP BY budget_id",
      params = list(da_str, a_str)
    )

    # Spese correnti (non assegnate) dal giorno dello stipendio
    spese_correnti <- dbGetQuery(
      con,
      "SELECT COALESCE(SUM(-importo), 0) AS speso
       FROM movimenti
       WHERE data_movimento >= $1::date
         AND data_movimento < $2::date
         AND importo < 0
         AND NOT ignora
         AND budget_id IS NULL AND viaggio_id IS NULL",
      params = list(da_str, a_str)
    )$speso
    # Tolgo le uscite compensate da un rimborso dello stesso importo
    spese_correnti <- spese_correnti -
      sum(
        -filter(
          rimborsi_abbinati(con, as.Date(da_str), as.Date(a_str)),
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
    showModal(modal_budget_dlg())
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
    showModal(modal_budget_dlg())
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
      "UPDATE budgets SET attivo = FALSE WHERE id = $1",
      list(b$id)
    )
    sincronizza_budgets_storico(con)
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
        "INSERT INTO budgets (nome, ordine, tipo, valore, accantonamento, auto_consuntivo, extra)
         VALUES ($1, $2, $3, $4, $5, $6, $7)",
        list(
          nome,
          input$budget_ordine,
          input$budget_tipo,
          input$budget_valore,
          input$budget_accantonamento,
          input$budget_auto_consuntivo,
          input$budget_extra
        )
      )
    } else {
      dbExecute(
        con,
        "UPDATE budgets
         SET nome=$1, ordine=$2, tipo=$3, valore=$4, accantonamento=$5,
             auto_consuntivo=$6, extra=$7
         WHERE id=$8",
        list(
          nome,
          input$budget_ordine,
          input$budget_tipo,
          input$budget_valore,
          input$budget_accantonamento,
          input$budget_auto_consuntivo,
          input$budget_extra,
          b$id
        )
      )
    }

    sincronizza_budgets_storico(con)
    removeModal()
    budgets_refresh(budgets_refresh() + 1)
    refresh(refresh() + 1)
  })

  # ---- Viaggi ----

  viaggio_editing <- reactiveVal(NULL) # NULL = add, list = viaggio da modificare

  viaggi_rv <- reactive({
    refresh()
    viaggi_riepilogo(con)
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
      "viaggio_nav",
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
        "viaggi_perc_default",
        "Budget dei viaggi: % del saldo attuale del conto (valida per tutti i viaggi in pianificazione)",
        value = perc_viaggi(con),
        min = 0,
        max = 100,
        step = 0.01
      ),
      footer = tagList(
        modalButton("Annulla"),
        actionButton(
          "btn_salva_impostazioni_viaggi",
          "Salva",
          class = "btn-primary"
        )
      )
    ))
  })

  observeEvent(input$btn_salva_impostazioni_viaggi, {
    req(!is.na(input$viaggi_perc_default))
    imposta_perc_viaggi(con, min(100, max(0, input$viaggi_perc_default)))
    removeModal()
    refresh(refresh() + 1)
  })

  observeEvent(input$btn_add_viaggio, {
    viaggio_editing(NULL)
    showModal(modal_viaggio_dlg())
    updateTextInput(session, "viaggio_nome", value = "")
  })

  observeEvent(input$btn_edit_viaggio, {
    v <- viaggio_sel()
    req(v)
    viaggio_editing(v)
    showModal(modal_viaggio_dlg())
    updateTextInput(session, "viaggio_nome", value = v$nome)
  })

  observeEvent(input$btn_add_viaggio_vuoto, {
    viaggio_editing(NULL)
    showModal(modal_viaggio_dlg())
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
          "btn_conferma_del_viaggio",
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
    dbExecute(con, "DELETE FROM viaggi WHERE id = $1", list(v$id))
    removeModal()
    refresh(refresh() + 1)
  })

  observeEvent(input$btn_salva_viaggio, {
    v <- viaggio_editing()
    nome <- trimws(input$viaggio_nome)
    req(nchar(nome) > 0)

    if (is.null(v)) {
      dbExecute(con, "INSERT INTO viaggi (nome) VALUES ($1)", list(nome))
      id <- dbGetQuery(con, "SELECT max(id) AS id FROM viaggi")$id
    } else {
      dbExecute(
        con,
        "UPDATE viaggi SET nome = $1 WHERE id = $2",
        list(nome, v$id)
      )
      id <- v$id
    }
    viaggio_focus(as.character(id))
    removeModal()
    refresh(refresh() + 1)
  })

  # ---- Dettaglio del viaggio selezionato ----

  viaggio_sel <- reactive({
    el <- viaggi_rv()
    if (nrow(el) == 0) {
      return(NULL)
    }
    id <- input$viaggio_nav %||% as.character(el$id[1])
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
      "SELECT id, data_movimento AS data, movimento AS descrizione,
              -importo::float8 AS importo
       FROM movimenti
       WHERE viaggio_id = $1 AND NOT ignora",
      params = list(v$id)
    ) |>
      mutate(origine = "Conto")
    manuali <- dbGetQuery(
      con,
      "SELECT id, data, descrizione, importo::float8 AS importo
       FROM viaggi_spese WHERE viaggio_id = $1",
      params = list(v$id)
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
          span(class = paste("badge", classi[[v$stato]]), etichette[[v$stato]])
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
            "dett_viaggiatori",
            "Viaggiatori",
            value = v$viaggiatori,
            min = 1,
            max = 20,
            step = 1
          )
        ),
        radioButtons(
          "dett_stato",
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
        formatC(x, format = "f", digits = 2, big.mark = ".", decimal.mark = ",")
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

  # ---- Preventivo del viaggio (volo: Google Voli via SerpApi) ----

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

  # Cambiando viaggio la ricerca precedente non vale piu'
  observeEvent(input$viaggio_nav, azzera_ricerca_voli(), ignoreInit = TRUE)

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

  hhmm <- function(x) {
    format(as.POSIXct(x, format = "%Y-%m-%d %H:%M", tz = "UTC"), "%H:%M")
  }

  descrizione_scali <- function(n) {
    if (n == 0) {
      "Diretto"
    } else if (n == 1) {
      "1 scalo"
    } else {
      paste(n, "scali")
    }
  }

  testo_date <- function(andata, ritorno) {
    paste0(
      "Andata ",
      format(andata, "%d/%m/%Y"),
      if (!is.na(ritorno)) {
        paste0(" \u00b7 Ritorno ", format(ritorno, "%d/%m/%Y"))
      }
    )
  }

  # Una tratta in una riga: "MXP 06:30 -> LGW 07:50 · Ryanair · Diretto"
  testo_tratta <- function(r, data) {
    paste(
      paste0(
        r$origine,
        " ",
        format(data, "%d/%m"),
        " ",
        hhmm(r$partenza),
        " \u2192 ",
        r$destinazione,
        " ",
        hhmm(r$arrivo)
      ),
      r$compagnie,
      descrizione_scali(r$scali),
      sep = " \u00b7 "
    )
  }

  # Scheda di un volo proposto. `azione` e' l'input Shiny impostato al clic,
  # con valore `k` (indice nella tabella dei risultati).
  scheda_volo <- function(
    r,
    k,
    azione,
    bottone,
    data_txt,
    prezzo_txt,
    badge = NULL,
    evidenzia = FALSE
  ) {
    div(
      class = paste(
        "border rounded p-3 mb-2 d-flex align-items-center gap-3",
        if (evidenzia) "border-success"
      ),
      if (!is.na(r$logo)) {
        tags$img(
          src = r$logo,
          alt = r$compagnie,
          width = 36,
          height = 36,
          style = "object-fit: contain;"
        )
      },
      div(
        class = "flex-grow-1",
        div(
          class = "fw-semibold",
          r$compagnie,
          if (!is.null(badge)) {
            span(class = "badge text-bg-success ms-2", badge)
          }
        ),
        div(
          paste0(
            r$origine,
            " ",
            hhmm(r$partenza),
            "  \u2192  ",
            r$destinazione,
            " ",
            hhmm(r$arrivo)
          )
        ),
        div(
          class = "small text-muted",
          paste(
            sprintf("%dh %02dm", r$durata_min %/% 60, r$durata_min %% 60),
            descrizione_scali(r$scali),
            sep = " \u00b7 "
          )
        ),
        div(class = "small text-muted", data_txt)
      ),
      div(
        class = "text-end",
        div(class = "fs-4 fw-bold lh-1", fmt_eur(r$prezzo)),
        div(class = "small text-muted mb-2", prezzo_txt),
        tags$button(
          type = "button",
          class = "btn btn-sm btn-primary",
          onclick = sprintf(
            "Shiny.setInputValue('%s', %d, {priority: 'event'})",
            azione,
            k
          ),
          bottone
        )
      )
    )
  }

  output$preventivo_viaggio <- renderUI({
    v <- viaggio_sel()
    req(v)
    p_volo <- preventivo_volo()
    p_aer <- preventivo_aeroporto()
    p_all <- preventivo_alloggio()
    p_nol <- preventivo_noleggio()
    totale <- sum(p_volo$importo) +
      sum(p_aer$importo) +
      sum(p_all$importo) +
      sum(p_nol$importo)

    riga <- function(icona, titolo, voce, id_rimuovi, link = NA) {
      div(
        class = "border rounded p-3 mb-3 d-flex align-items-center gap-3",
        bs_icon(icona, size = "1.5em"),
        div(
          class = "flex-grow-1",
          div(class = "fw-semibold", titolo),
          lapply(
            strsplit(voce$dettaglio, "\n", fixed = TRUE)[[1]],
            \(r) div(class = "small text-muted", r)
          )
        ),
        div(class = "fs-5 fw-bold", fmt_eur(voce$importo)),
        if (!is.na(link)) {
          tags$a(
            href = link,
            target = "_blank",
            rel = "noopener noreferrer",
            class = "btn btn-sm btn-outline-primary",
            icon("up-right-from-square"),
            "Prenota"
          )
        },
        actionButton(
          id_rimuovi,
          NULL,
          icon = icon("trash"),
          class = "btn-sm btn-outline-danger",
          title = "Rimuovi dal preventivo"
        )
      )
    }

    riepilogo <- tagList(
      layout_column_wrap(
        width = 1 / 3,
        fill = FALSE,
        value_box(
          title = paste0(
            "Preventivo per viaggiatore (",
            v$viaggiatori,
            if (v$viaggiatori == 1) " persona)" else " persone)"
          ),
          value = fmt_eur(totale / v$viaggiatori),
          theme = "secondary",
          showcase = bs_icon("calculator")
        ),
        value_box(
          title = "Preventivo totale del gruppo",
          value = fmt_eur(totale),
          theme = "light",
          showcase = bs_icon("people")
        )
      ),
      if (nrow(p_volo) > 0) {
        riga("airplane", "Volo", p_volo, "btn_rimuovi_volo", p_volo$link)
      } else {
        p(class = "text-muted", "Nessun volo nel preventivo.")
      },
      if (nrow(p_aer) > 0) {
        riga(
          if (grepl("^Auto", p_aer$dettaglio)) "car-front" else "train-front",
          "Per raggiungere l'aeroporto",
          p_aer,
          "btn_rimuovi_aeroporto"
        )
      } else {
        p(
          class = "text-muted",
          "Nessun costo per raggiungere l'aeroporto nel preventivo."
        )
      },
      if (nrow(p_all) > 0) {
        riga(
          "house-door",
          "Alloggio",
          p_all,
          "btn_rimuovi_alloggio",
          p_all$link
        )
      } else {
        p(class = "text-muted", "Nessun alloggio nel preventivo.")
      },
      if (nrow(p_nol) > 0) {
        riga(
          "car-front-fill",
          "Noleggio auto",
          p_nol,
          "btn_rimuovi_noleggio",
          p_nol$link
        )
      }
    )
    tagList(riepilogo, uiOutput("voli_proposte"), uiOutput("alloggi_proposte"))
  })

  output$preventivo_form <- renderUI({
    v <- viaggio_sel()
    req(v)
    accordion(
      id = "prev_acc",
      multiple = TRUE,
      open = c("Volo", "Aeroporto di partenza"),
      accordion_panel(
        "Volo",
        icon = bs_icon("airplane"),
        tagList(
          textInput(
            "prev_destinazione",
            "Destinazione",
            value = if (is.na(v$destinazione)) "" else v$destinazione,
            placeholder = "es. Londra"
          ),
          selectInput(
            "prev_tratta",
            "Tipo di viaggio",
            choices = c(
              "Andata e ritorno" = "ar",
              "Solo andata" = "so"
            ),
            selected = isolate(input$prev_tratta) %||%
              if (!is.na(v$data_andata) && is.na(v$data_ritorno)) "so" else "ar"
          ),
          dateInput(
            "prev_andata",
            "Andata",
            value = v$data_andata,
            language = "it",
            weekstart = 1
          ),
          conditionalPanel(
            condition = "input.prev_tratta == 'ar'",
            dateInput(
              "prev_ritorno",
              "Ritorno",
              value = v$data_ritorno,
              language = "it",
              weekstart = 1
            )
          ),
          input_switch(
            "prev_flessibile",
            "Verifica date vicine",
            value = isolate(input$prev_flessibile) %||% TRUE
          ),
          actionButton(
            "btn_cerca_voli",
            "Cerca voli",
            icon = icon("magnifying-glass"),
            class = "btn-primary w-100 mt-2"
          )
        )
      ),
      accordion_panel(
        "Aeroporto di partenza",
        icon = bs_icon("signpost-split"),
        selectInput(
          "aer_aeroporto",
          "Aeroporto",
          choices = aeroporti_partenza,
          selected = isolate(input$aer_aeroporto) %||% "MXP"
        ),
        selectInput(
          "aer_modo",
          "Come ci arrivi",
          choices = c("In auto" = "auto", "Mezzi pubblici" = "mezzi"),
          selected = isolate(input$aer_modo) %||% "auto"
        ),
        conditionalPanel(
          condition = "input.aer_modo == 'auto'",
          textInput(
            "aer_indirizzo",
            "Indirizzo di partenza",
            value = indirizzo_partenza(con),
            placeholder = "es. Via Roma 1, Brescia"
          ),
          numericInput(
            "aer_parcheggio",
            "Parcheggio in aeroporto (\u20ac totali)",
            value = isolate(input$aer_parcheggio) %||% 0,
            min = 0,
            step = 0.5
          ),
          uiOutput("aer_info_parcheggio")
        ),
        conditionalPanel(
          condition = "input.aer_modo == 'mezzi'",
          numericInput(
            "aer_mezzi_costo",
            "Costo dei mezzi per tratta (\u20ac)",
            value = isolate(input$aer_mezzi_costo) %||% 0,
            min = 0,
            step = 0.5
          )
        ),
        actionButton(
          "btn_calcola_aeroporto",
          "Calcola e aggiungi",
          icon = icon("calculator"),
          class = "btn-primary w-100 mt-2"
        )
      ),
      accordion_panel(
        "Alloggio",
        icon = bs_icon("house-door"),
        textInput(
          "all_localita",
          "Localit\u00e0",
          value = isolate(input$all_localita) %||%
            if (is.na(v$destinazione)) "" else v$destinazione,
          placeholder = "es. Londra"
        ),
        dateInput(
          "all_checkin",
          "Check-in",
          value = v$data_andata,
          language = "it",
          weekstart = 1
        ),
        dateInput(
          "all_checkout",
          "Check-out",
          value = v$data_ritorno,
          language = "it",
          weekstart = 1
        ),
        selectInput(
          "all_tipo",
          "Tipo di struttura",
          choices = c(
            "Tutte" = "tutti",
            "Hotel" = "hotel",
            "Appartamenti" = "appartamenti"
          ),
          selected = isolate(input$all_tipo) %||% "tutti"
        ),
        selectInput(
          "all_voto",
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
          "all_prezzo_max",
          "Prezzo massimo del soggiorno (\u20ac, 0 = nessun limite)",
          value = isolate(input$all_prezzo_max) %||% 0,
          min = 0,
          step = 50
        ),
        actionButton(
          "btn_cerca_alloggi",
          "Cerca alloggi",
          icon = icon("magnifying-glass"),
          class = "btn-primary w-100 mt-2"
        ),
        actionButton(
          "btn_alloggio_amici",
          "Ospiti da amici (costo zero)",
          icon = icon("heart"),
          class = "btn-outline-secondary w-100 mt-2"
        )
      ),
      accordion_panel(
        "Noleggio auto",
        icon = bs_icon("car-front-fill"),
        textInput(
          "nol_localita",
          "Localit\u00e0 di ritiro",
          value = isolate(input$nol_localita) %||%
            if (is.na(v$destinazione)) "" else v$destinazione,
          placeholder = "es. Londra"
        ),
        dateInput(
          "nol_ritiro",
          "Ritiro",
          value = v$data_andata,
          language = "it",
          weekstart = 1
        ),
        dateInput(
          "nol_riconsegna",
          "Riconsegna",
          value = v$data_ritorno,
          language = "it",
          weekstart = 1
        ),
        uiOutput("nol_info"),
        numericInput(
          "nol_costo",
          "Costo totale del noleggio (\u20ac, offerta pi\u00f9 economica)",
          value = isolate(input$nol_costo) %||% 0,
          min = 0,
          step = 1
        ),
        actionButton(
          "btn_aggiungi_noleggio",
          "Aggiungi al preventivo",
          icon = icon("plus"),
          class = "btn-primary w-100 mt-2"
        )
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
  output$voli_proposte <- renderUI({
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
            "btn_cambia_andata",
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
              azione = "scegli_ritorno",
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
            azione = "scegli_volo",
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
                azione = "scegli_volo",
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
      imposta_indirizzo_partenza(con, indirizzo)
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

  observeEvent(input$btn_rimuovi_aeroporto, {
    v <- viaggio_sel()
    req(v)
    dbExecute(
      con,
      "DELETE FROM viaggi_preventivi WHERE viaggio_id = $1 AND voce = 'Aeroporto'",
      list(v$id)
    )
    refresh(refresh() + 1)
  })
  # --- Alloggio ---------------------------------------------------------
  # risultati_alloggi: list(strutture, localita, check_in, check_out, ospiti)
  risultati_alloggi <- reactiveVal(NULL)
  observeEvent(input$viaggio_nav, risultati_alloggi(NULL), ignoreInit = TRUE)

  # --- Noleggio auto ----------------------------------------------------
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

  observeEvent(input$btn_rimuovi_noleggio, {
    v <- viaggio_sel()
    req(v)
    dbExecute(
      con,
      "DELETE FROM viaggi_preventivi WHERE viaggio_id = $1 AND voce = 'Noleggio auto'",
      list(v$id)
    )
    refresh(refresh() + 1)
  })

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
          tipo = input$all_tipo %||% "tutti",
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

  output$alloggi_proposte <- renderUI({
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
                  span(class = "badge text-bg-success ms-1", "Miglior rapporto")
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
                  "Shiny.setInputValue('alloggio_scelto', %d, {priority: 'event'})",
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
        link_alloggio(r, ris$localita, ris$check_in, ris$check_out, ris$ospiti)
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

  observeEvent(input$btn_rimuovi_alloggio, {
    v <- viaggio_sel()
    req(v)
    dbExecute(
      con,
      "DELETE FROM viaggi_preventivi WHERE viaggio_id = $1 AND voce = 'Alloggio'",
      list(v$id)
    )
    refresh(refresh() + 1)
  })

  observeEvent(input$btn_rimuovi_volo, {
    v <- viaggio_sel()
    req(v)
    dbExecute(
      con,
      "DELETE FROM viaggi_preventivi WHERE viaggio_id = $1 AND voce = 'Volo'",
      list(v$id)
    )
    refresh(refresh() + 1)
  })
  observeEvent(input$dett_viaggiatori, {
    v <- viaggio_sel()
    n <- input$dett_viaggiatori
    req(v, !is.na(n), n >= 1, n == round(n), n != v$viaggiatori)
    dbExecute(
      con,
      "UPDATE viaggi SET viaggiatori = $1 WHERE id = $2",
      list(as.integer(n), v$id)
    )
    risultati_alloggi(NULL)
    azzera_ricerca_voli()
    refresh(refresh() + 1)
  })
  observeEvent(input$dett_stato, {
    v <- viaggio_sel()
    req(v, input$dett_stato != v$stato)
    cambia_stato_viaggio(con, v$id, input$dett_stato)
    refresh(refresh() + 1)
  })

  output$tbl_voci_viaggio <- renderDT({
    voci_viaggio() |>
      transmute(
        Data = data,
        Descrizione = descrizione,
        Origine = origine,
        Importo = importo
      ) |>
      datatable(
        rownames = FALSE,
        selection = "single",
        fillContainer = FALSE,
        options = list(dom = "t", pageLength = 100, ordering = FALSE),
        class = "compact stripe"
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
      dateInput("spesa_viaggio_data", "Data", value = today(), language = "it"),
      textInput("spesa_viaggio_desc", "Descrizione"),
      numericInput(
        "spesa_viaggio_importo",
        "Importo (\u20ac, negativo per un rimborso)",
        value = 0,
        step = 0.01
      ),
      footer = tagList(
        modalButton("Annulla"),
        actionButton("btn_salva_spesa_viaggio", "Salva", class = "btn-primary")
      )
    ))
  })

  observeEvent(input$btn_salva_spesa_viaggio, {
    v <- viaggio_sel()
    desc <- trimws(input$spesa_viaggio_desc)
    req(v, nchar(desc) > 0, !is.na(input$spesa_viaggio_importo))
    dbExecute(
      con,
      "INSERT INTO viaggi_spese (viaggio_id, data, descrizione, importo)
       VALUES ($1, $2, $3, $4)",
      list(v$id, input$spesa_viaggio_data, desc, input$spesa_viaggio_importo)
    )
    removeModal()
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
    dbExecute(con, "DELETE FROM viaggi_spese WHERE id = $1", list(voce$id))
    refresh(refresh() + 1)
  })

  # ---- Tabella movimenti ----

  movimenti_data <- reactiveVal()
  mantieni_pagina <- reactiveVal(FALSE) # TRUE dopo un cambio budget: il redraw non deve tornare a pagina 1

  observe({
    refresh()
    df <- tbl(con, "movimenti") |>
      select(
        id,
        data_movimento,
        movimento,
        importo,
        budget_id,
        viaggio_id,
        ignora
      ) |>
      arrange(desc(data_movimento), desc(id)) |>
      collect()
    movimenti_data(df)
  })

  observe({
    df <- movimenti_data()
    req(df)
    anni <- sort(unique(year(df$data_movimento)), decreasing = TRUE)
    prev <- isolate(input$anno)
    sel <- if (!is.null(prev) && prev %in% anni) prev else year(today())
    updateSelectInput(session, "anno", choices = anni, selected = sel)
  })

  observe({
    df <- movimenti_data()
    req(df, input$anno)

    mesi_disp <- df |>
      filter(year(data_movimento) == as.integer(input$anno)) |>
      pull(data_movimento) |>
      month() |>
      unique() |>
      sort(decreasing = TRUE)

    scelte <- setNames(mesi_disp, mesi_italiani[as.character(mesi_disp)])
    prev <- isolate(input$mese)
    sel <- if (!is.null(prev) && as.integer(prev) %in% mesi_disp) {
      as.integer(prev)
    } else if (as.integer(input$anno) == year(today())) {
      month(today())
    } else {
      max(mesi_disp)
    }
    updateSelectInput(session, "mese", choices = scelte, selected = sel)
  })

  output$tbl_movimenti <- renderDT({
    df <- movimenti_data()
    budgets <- budgets_data() |> filter(!accantonamento) # accantonamenti esclusi dal dropdown
    req(df, input$anno, input$mese)

    # Costruisce il <select> per l'assegnazione del budget
    # Viaggi assegnabili: non terminati, piu' quello gia' assegnato al movimento
    viaggi <- viaggi_rv()

    build_budget_select <- function(row_id, current_bid, current_vid) {
      viaggi_ok <- filter(
        viaggi,
        stato != "terminato" | (!is.na(current_vid) & id == current_vid)
      )
      opts <- paste0(
        sprintf(
          '<option value=""%s>\u2014</option>',
          if (is.na(current_bid) && is.na(current_vid)) " selected" else ""
        ),
        paste(
          sprintf(
            '<option value="%s"%s>%s</option>',
            format(budgets$id, scientific = FALSE, trim = TRUE),
            if_else(
              !is.na(current_bid) & budgets$id == current_bid,
              " selected",
              ""
            ),
            budgets$nome
          ),
          collapse = ""
        ),
        if (nrow(viaggi_ok) > 0) {
          paste0(
            '<optgroup label="Viaggi">',
            paste(
              sprintf(
                '<option value="v%s"%s>%s</option>',
                format(viaggi_ok$id, scientific = FALSE, trim = TRUE),
                if_else(
                  !is.na(current_vid) & viaggi_ok$id == current_vid,
                  " selected",
                  ""
                ),
                viaggi_ok$nome
              ),
              collapse = ""
            ),
            "</optgroup>"
          )
        }
      )
      sprintf(
        '<select class="budget-sel form-select form-select-sm" data-id="%s" style="min-width:140px">%s</select>',
        format(row_id, scientific = FALSE, trim = TRUE),
        opts
      )
    }

    df |>
      filter(
        year(data_movimento) == as.integer(input$anno),
        month(data_movimento) == as.integer(input$mese)
      ) |>
      mutate(
        budget = pmap_chr(list(id, budget_id, viaggio_id), build_budget_select)
      ) |>
      select(
        data_movimento,
        movimento,
        importo,
        budget
      ) |>
      datatable(
        escape = FALSE,
        selection = "none",
        rownames = FALSE,
        options = list(
          pageLength = 25,
          displayStart = {
            start <- if (isolate(mantieni_pagina())) {
              isolate(input$tbl_movimenti_start %||% 0)
            } else {
              0
            }
            isolate(mantieni_pagina(FALSE))
            start
          }
        ),
        callback = JS(
          "
          table.on('draw.dt', function() {
            Shiny.setInputValue('tbl_movimenti_start', table.page.info().start);
          });
          table.on('change', '.budget-sel', function() {
            var id  = parseInt($(this).data('id'));
            var val = $(this).val();
            var viaggio_id = (val.charAt(0) === 'v') ? parseInt(val.substring(1)) : null;
            var budget_id = (val === '' || viaggio_id !== null) ? null : parseInt(val);
            Shiny.setInputValue('assegna_budget', {id: id, budget_id: budget_id, viaggio_id: viaggio_id}, {priority: 'event'});
          });
        "
        )
      ) |>
      formatCurrency(
        columns = "importo",
        currency = "\u20ac ",
        before = TRUE,
        digits = 2,
        mark = ".",
        dec.mark = ","
      )
  })

  observeEvent(input$toggle_ignora, {
    info <- input$toggle_ignora
    dbExecute(
      con,
      "UPDATE movimenti SET ignora = $1 WHERE id = $2",
      list(info$valore, info$id)
    )
    refresh(refresh() + 1)
  })

  observeEvent(input$assegna_budget, {
    info <- input$assegna_budget
    mantieni_pagina(TRUE)
    # budget_id e viaggio_id sono alternativi
    dbExecute(
      con,
      "UPDATE movimenti SET budget_id = $1, viaggio_id = $2 WHERE id = $3",
      list(
        info$budget_id %||% NA_integer_,
        info$viaggio_id %||% NA_integer_,
        info$id
      )
    )
    refresh(refresh() + 1)
  })
}

shinyApp(ui, server)
