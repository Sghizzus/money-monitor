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

source("R/db_connect.R")
source("R/guadagni_mese.R")
source("R/calcola_budgets.R")
source("R/budgets_storico.R")
source("R/consuntivo_budget.R")
source("R/rimborsi.R")
source("R/budget_giornaliero.R")
source("R/budget_extra.R")
source("R/viaggi.R")
source("R/sforamenti_giornalieri.R")
source("R/achievement.R")
source("R/grafico_saldo.R")
source("R/grafico_mensile.R")
source("R/eb_schedule.R")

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

viaggi_ui <- card(
  card_header(
    class = "d-flex align-items-center gap-2",
    "Viaggi",
    tooltip(
      bs_icon("info-circle"),
      "Il budget \u00e8 una percentuale del saldo attuale: in pianificazione si aggiorna col saldo, alla partenza viene congelato. A viaggio terminato non \u00e8 pi\u00f9 assegnabile ai movimenti. Non riduce la disponibilit\u00e0 del mese.",
      placement = "right"
    ),
    toolbar(
      class = "ms-auto",
      toolbar_input_button("btn_impostazioni_viaggi", "Impostazioni", icon = icon("gear")),
      toolbar_input_button("btn_add_viaggio", "Aggiungi viaggio", icon = icon("plus")),
      toolbar_input_button("btn_edit_viaggio", "Modifica viaggio", icon = icon("pencil")),
      toolbar_input_button("btn_del_viaggio", "Elimina viaggio", icon = icon("trash"))
    )
  ),
  uiOutput("viaggi_nav")
)

viaggio_dettaglio_ui <- card(
  card_header(
    class = "d-flex align-items-center gap-2",
    textOutput("titolo_dettaglio_viaggio", inline = TRUE),
    tooltip(
      bs_icon("info-circle"),
      "Le spese manuali sono costi non presenti tra i movimenti del conto (es. un volo pagato dal conto in comune con soldi inviati da te) e si sommano alla spesa del viaggio.",
      placement = "right"
    ),
    toolbar(
      class = "ms-auto",
      toolbar_input_button("btn_add_spesa_viaggio", "Aggiungi spesa manuale", icon = icon("plus")),
      toolbar_input_button("btn_del_spesa_viaggio", "Elimina spesa manuale", icon = icon("trash"))
    )
  ),
  uiOutput("dettaglio_viaggio")
)

viaggi_tab_ui <- layout_columns(
  col_widths = breakpoints(sm = 12, lg = c(4, 8)),
  viaggi_ui,
  viaggio_dettaglio_ui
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
  nav_panel("Viaggi", viaggi_tab_ui),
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

  output$viaggi_nav <- renderUI({
    el <- viaggi_elenco()
    req(el)
    if (nrow(el) == 0) {
      return(p(class = "text-muted", "Nessun viaggio: aggiungine uno."))
    }
    corrente <- isolate(viaggio_focus()) %||% isolate(input$viaggio_nav)
    isolate(viaggio_focus(NULL))
    sel <- if (!is.null(corrente) && as.character(corrente) %in% el$id) {
      as.character(corrente)
    } else {
      as.character(el$id[1])
    }
    icone <- c(
      pianificazione = "calendar3",
      partenza = "airplane",
      terminato = "check-circle"
    )
    etichette <- c(
      pianificazione = "Pianificazione",
      partenza = "Partenza",
      terminato = "Terminato"
    )
    panels <- pmap(el, \(id, nome, stato) {
      nav_panel(
        span(
          class = "d-flex align-items-center gap-2",
          nome,
          span(
            class = "ms-auto",
            title = etichette[[stato]],
            bs_icon(icone[[stato]])
          )
        ),
        "",
        value = as.character(id)
      )
    })
    do.call(
      navset_pill_list,
      c(
        panels,
        list(id = "viaggio_nav", selected = sel, well = FALSE, widths = c(12, 12))
      )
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
        actionButton("btn_salva_impostazioni_viaggi", "Salva", class = "btn-primary")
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

  observeEvent(input$btn_del_viaggio, {
    v <- viaggio_sel()
    req(v)
    # I movimenti assegnati tornano senza budget (ON DELETE SET NULL)
    dbExecute(con, "DELETE FROM viaggi WHERE id = $1", list(v$id))
    refresh(refresh() + 1)
  })

  observeEvent(input$btn_salva_viaggio, {
    v <- viaggio_editing()
    nome <- trimws(input$viaggio_nome)
    req(nchar(nome) > 0)

    if (is.null(v)) {
      dbExecute(
        con,
        "INSERT INTO viaggi (nome) VALUES ($1)",
        list(nome)
      )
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

  output$titolo_dettaglio_viaggio <- renderText({
    v <- viaggio_sel()
    if (is.null(v)) "Dettaglio viaggio" else paste("Dettaglio \u2014", v$nome)
  })

  output$dettaglio_viaggio <- renderUI({
    v <- viaggio_sel()
    if (is.null(v)) {
      return(p(class = "text-muted", "Nessun viaggio selezionato."))
    }
    eur <- function(x) {
      paste0(
        "\u20ac ",
        formatC(x, format = "f", digits = 2, big.mark = ".", decimal.mark = ",")
      )
    }
    tagList(
      radioButtons(
        "dett_stato",
        "Stato",
        choices = c(
          "Pianificazione" = "pianificazione",
          "Partenza" = "partenza",
          "Terminato" = "terminato"
        ),
        selected = v$stato,
        inline = TRUE
      ),
      layout_column_wrap(
        width = 1 / 3,
        fill = FALSE,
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
      ),
      DTOutput("tbl_voci_viaggio")
    )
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
        booking_date,
        movimento,
        importo,
        note,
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
        booking_date,
        movimento,
        importo,
        note,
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
