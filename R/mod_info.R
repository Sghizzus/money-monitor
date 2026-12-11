# Modulo: indicatore dell'ultimo e del prossimo aggiornamento (navbar).

#' UI dell'indicatore di aggiornamento
#'
#' @param id Id del modulo (namespace).
#' @return Un [shiny::uiOutput()].
info_aggiornamento_ui <- function(id) {
  uiOutput(NS(id, "info"))
}

#' Server dell'indicatore di aggiornamento
#'
#' Legge `scheduler.last_run` ogni 12 minuti ([shiny::reactivePoll()]) e calcola la prossima esecuzione
#' del job con [prossima_esecuzione()].
#'
#' @param id Id del modulo (namespace).
#' @param con Pool di connessioni al database ([db_connect()]).
#' @return `NULL`, invisibilmente.
info_aggiornamento_server <- function(id, con) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    leggi_last_run <- function() {
      tryCatch(
        dbGetQuery(con, "SELECT last_run FROM scheduler WHERE id = 1"),
        error = function(e) data.frame(last_run = NA)
      )
    }

    # Il job gira ogni ~4 ore: basta controllare il DB ogni 12 minuti
    info_scheduler <- reactivePoll(
      12 * 60 * 1000,
      session,
      checkFunc = function() as.character(leggi_last_run()$last_run[1]),
      valueFunc = leggi_last_run
    )

    output$info <- renderUI({
      info <- info_scheduler()
      tags$small(
        class = "text-muted d-flex align-items-center gap-3 pe-2",
        tags$span(bs_icon("clock-history"), " ", fmt_dt(info$last_run[1])),
        tags$span(
          bs_icon("arrow-clockwise"),
          " ",
          fmt_dt(prossima_esecuzione())
        )
      )
    })
  })
}
