# Modulo: scheda Movimenti.

#' UI della scheda Movimenti
#'
#' Tabella dei movimenti per anno e mese e tabella dei giorni con budget
#' giornaliero sforato.
#'
#' @param id Id del modulo (namespace).
#' @return Un [bslib::layout_sidebar()].
movimenti_ui <- function(id) {
  ns <- NS(id)

  layout_sidebar(
    sidebar = sidebar(
      width = 200,
      selectInput(ns("anno"), "Anno", choices = NULL),
      selectInput(ns("mese"), "Mese", choices = NULL)
    ),
    card(
      full_screen = TRUE,
      card_header("Movimenti"),
      DTOutput(ns("tbl_movimenti"))
    ),
    card(
      card_header("Giorni con budget giornaliero sforato"),
      DTOutput(ns("tbl_sforamenti"))
    )
  )
}

#' Server della scheda Movimenti
#'
#' Tabella dei movimenti per anno e mese, con selezione del budget o del
#' viaggio a cui assegnare ciascun movimento, e flag "ignora".
#'
#' @param id Id del modulo (namespace).
#' @param con Pool di connessioni al database ([db_connect()]).
#' @param refresh `reactiveVal` contatore: va incrementato dopo ogni modifica ai dati per ridisegnare le viste.
#' @param budgets_data Reactive dei budget attivi ([budgets_reattivi()]).
#' @param viaggi_rv Reactive con il riepilogo dei viaggi ([viaggi_server()]).
#' @return `NULL`, invisibilmente.
movimenti_server <- function(id, con, refresh, budgets_data, viaggi_rv) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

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
          callback = JS(sprintf("
            table.on('draw.dt', function() {
              Shiny.setInputValue('%s', table.page.info().start);
            });
            table.on('change', '.budget-sel', function() {
              var id  = parseInt($(this).data('id'));
              var val = $(this).val();
              var viaggio_id = (val.charAt(0) === 'v') ? parseInt(val.substring(1)) : null;
              var budget_id = (val === '' || viaggio_id !== null) ? null : parseInt(val);
              Shiny.setInputValue('%s', {id: id, budget_id: budget_id, viaggio_id: viaggio_id}, {priority: 'event'});
            });
          ", ns("tbl_movimenti_start"), ns("assegna_budget")))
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
  })
}
