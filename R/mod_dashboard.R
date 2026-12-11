# Modulo: scheda Dashboard.

#' UI della scheda Dashboard
#'
#' Riquadri con guadagni, budget e budget giornaliero, grafico dell'andamento
#' del saldo, grafico mensile e card degli achievement (mesi in cui il budget
#' giornaliero e' stato rispettato).
#'
#' @param id Id del modulo (namespace).
#' @return Un [shiny::tagList()].
dashboard_ui <- function(id) {
  ns <- NS(id)

  achievement <- card(
    card_header(
      class = "d-flex align-items-center gap-2",
      "Budget giornaliero rispettato",
      tooltip(
        bs_icon("info-circle"),
        "Verde: nessun giorno sforato e budget extra (es. regali) rispettato. Rosso: almeno un giorno sforato o un budget extra superato. Grigio: budget non configurato, dati insufficienti.",
        placement = "right"
      )
    ),
    uiOutput(ns("achievement_mesi"))
  )

  tagList(
    layout_column_wrap(
      width = 1 / 4,
      fill = FALSE,
      value_box(
        title = textOutput(ns("guadagni_label")),
        value = textOutput(ns("guadagni")),
        uiOutput(ns("guadagni_disclaimer")),
        theme = "success",
        showcase = bs_icon("graph-up-arrow")
      ),
      value_box(
        title = "Budget spese correnti",
        value = textOutput(ns("budget_spendibile")),
        theme = "primary",
        showcase = bs_icon("wallet2")
      ),
      value_box(
        title = "Budget giornaliero",
        value = textOutput(ns("budget_giorn")),
        theme = "info",
        showcase = bs_icon("calendar-day")
      ),
      uiOutput(ns("box_regali"))
    ),
    layout_columns(
      col_widths = breakpoints(sm = 12, lg = c(8, 4)),
      navset_card_tab(
        full_screen = TRUE,
        nav_panel("Andamento saldo", plotOutput(ns("grafico"), height = "400px")),
        nav_panel(
          "Entrate meno uscite per mese",
          plotOutput(ns("grafico_mensile"), height = "400px")
        )
      ),
      achievement
    )
  )
}

#' Server della scheda Dashboard
#'
#' Riquadri (guadagni, budget spendibile, budget giornaliero, regali), grafici
#' del saldo e mensile, tabella degli sforamenti e achievement.
#'
#' @param id Id del modulo (namespace).
#' @param con Pool di connessioni al database ([db_connect()]).
#' @param utente Id dell'utente proprietario dei dati.
#' @param refresh `reactiveVal` contatore: va incrementato dopo ogni modifica ai dati per ridisegnare le viste.
#' @param budgets_data Reactive dei budget attivi ([budgets_reattivi()]).
#' @return Lista con il reactive `guadagni_rv`, usato anche dalla scheda Budget.
dashboard_server <- function(id, con, utente, refresh, budgets_data) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    guadagni_rv <- reactive({
      refresh()
      guadagni_info(con, utente, solo_stipendio = FALSE)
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
      stipendio <- guadagni_del_mese(con, utente)
      calc <- calcola_budgets(guadagni, stipendio, budgets_data())
      spendibile <- if (nrow(calc) == 0) guadagni else last(calc$residuo_dopo)
      fmt_eur(spendibile)
    })

    output$budget_giorn <- renderText({
      refresh()
      fmt_eur(budget_giornaliero(con, utente))
    })

    regali_rv <- reactive({
      refresh()
      extra_mese(con, utente, floor_date(today(), "month")) |>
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
      grafico_saldo(con, utente)
    })

    output$grafico_mensile <- renderPlot({
      refresh()
      grafico_mensile(con, utente)
    })

    output$tbl_sforamenti <- renderDT({
      refresh()
      req(input$anno, input$mese)
      r <- sforamenti_giornalieri(
        con,
        utente,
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
      df <- achievement_mesi(con, utente)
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

    list(guadagni_rv = guadagni_rv)
  })
}
