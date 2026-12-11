#' Media mensile delle spese effettive assegnate a dei budget
#'
#' Per ciascun budget calcola la media mensile delle spese assegnate (netto: le
#' entrate assegnate al budget riducono la spesa) nei `n` mesi di calendario
#' precedenti a `mese`. I movimenti ignorati sono esclusi. La media e' sui mesi
#' della finestra in cui il database ha almeno un movimento, cosi' i mesi senza
#' dati (prima dell'inizio dello storico) non abbassano la media.
#'
#' @param con Connessione al database.
#' @param utente Id dell'utente proprietario dei dati.
#' @param budget_ids Vettore di id di budget.
#' @param mese Primo giorno del mese di riferimento (Date). Default: mese corrente.
#' @param n Numero di mesi precedenti da mediare. Default 3.
#' @return Vettore numerico (>= 0, arrotondato a 2 decimali) nello stesso ordine
#'   di `budget_ids`.
consuntivo_medio <- function(
  con,
  utente,
  budget_ids,
  mese = floor_date(today(), "month"),
  n = 3
) {
  a <- as.Date(mese)
  da <- as.Date(a %m-% months(n))

  mov <- movimenti_utente(con, utente) |>
    filter(!ignora, data_movimento >= !!da, data_movimento < !!a) |>
    select(data_movimento, importo, budget_id) |>
    collect()

  n_mesi <- n_distinct(floor_date(mov$data_movimento, "month"))
  if (n_mesi == 0) {
    return(rep(0, length(budget_ids)))
  }

  speso <- mov |>
    filter(!is.na(budget_id)) |>
    summarise(speso = sum(-importo), .by = budget_id)

  media <- coalesce(speso$speso[match(budget_ids, speso$budget_id)], 0) / n_mesi
  round(pmax(media, 0), 2)
}
