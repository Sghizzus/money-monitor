#' Entrate meno uscite per mese
#'
#' Somma degli importi (entrate positive, uscite negative) per mese di
#' calendario di `data_movimento`. I movimenti marcati come ignorati sono
#' esclusi, come nei calcoli dei budget. Il mese corrente e' parziale.
#'
#' @param con Connessione al database (oggetto DBI connection).
#' @param utente Id dell'utente proprietario dei dati.
#' @param mesi Numero massimo di mesi da mostrare (incluso il corrente).
#'   Default 12.
#'
#' @return Un data frame con colonne `mese` (Date, primo giorno del mese) e
#'   `netto` (numeric).
netto_mensile <- function(con, utente, mesi = 12) {
  da <- as.Date(floor_date(today() %m-% months(mesi - 1), "month"))

  movimenti_utente(con, utente) |>
    filter(!ignora, data_movimento >= !!da) |>
    select(data_movimento, importo) |>
    collect() |>
    mutate(mese = as.Date(floor_date(data_movimento, "month"))) |>
    summarise(netto = sum(importo), .by = mese) |>
    arrange(mese)
}

#' Grafico a barre di entrate meno uscite per mese
#'
#' @param con Connessione al database (oggetto DBI connection).
#' @param utente Id dell'utente proprietario dei dati.
#' @param mesi Numero massimo di mesi da mostrare. Default 12.
#'
#' @return Un oggetto ggplot, con etichette in euro.
grafico_mensile <- function(con, utente, mesi = 12) {
  netto_mensile(con, utente, mesi) |>
    ggplot(aes(mese, netto, fill = netto >= 0)) +
    geom_col(show.legend = FALSE) +
    scale_fill_manual(values = c(`TRUE` = "#2e9e5b", `FALSE` = "#d64545")) +
    geom_hline(yintercept = 0) +
    scale_x_date(date_breaks = "1 month", date_labels = "%b %Y") +
    scale_y_continuous(labels = scales::label_currency(prefix = "€")) +
    labs(x = NULL, y = "Entrate meno uscite")
}
