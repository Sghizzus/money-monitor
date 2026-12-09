#' Saldo attuale del conto
#'
#' Ultimo saldo giornaliero disponibile (vedi [saldo_giornaliero()]).
#'
#' @param con Connessione al database.
#' @return Numero.
saldo_attuale <- function(con) {
  s <- saldo_giornaliero(con, mesi = 1)
  s$saldo[which.max(s$data)]
}

#' Riepilogo dei viaggi
#'
#' Il budget di un viaggio e' `perc_saldo`% del saldo attuale finche' e' in
#' pianificazione; da "partenza" in poi e' il valore congelato. La spesa e' la
#' somma netta dei movimenti assegnati (non ignorati). I viaggi non entrano nel
#' calcolo della disponibilita' del mese (come i budget extra).
#'
#' @param con Connessione al database.
#' @param saldo Saldo attuale (default: [saldo_attuale()]).
#' @return Tibble con `id`, `nome`, `stato`, `perc_saldo`, `budget`, `speso`,
#'   `disponibile`.
viaggi_riepilogo <- function(con, saldo = saldo_attuale(con)) {
  spese <- dbGetQuery(
    con,
    "SELECT viaggio_id, SUM(-importo) AS speso
     FROM movimenti
     WHERE viaggio_id IS NOT NULL AND NOT ignora
     GROUP BY viaggio_id"
  )
  manuali <- dbGetQuery(
    con,
    "SELECT viaggio_id, SUM(importo)::float8 AS manuale
     FROM viaggi_spese GROUP BY viaggio_id"
  )
  dbGetQuery(
    con,
    "SELECT id, nome, stato, perc_saldo::float8 AS perc_saldo,
            budget_congelato::float8 AS budget_congelato
     FROM viaggi
     ORDER BY CASE stato WHEN 'terminato' THEN 1 ELSE 0 END, creato_il DESC"
  ) |>
    as_tibble() |>
    left_join(spese, by = c("id" = "viaggio_id")) |>
    left_join(manuali, by = c("id" = "viaggio_id")) |>
    mutate(
      speso = coalesce(speso, 0) + coalesce(manuale, 0),
      budget = if_else(
        stato == "pianificazione" | is.na(budget_congelato),
        coalesce(saldo, 0) * perc_saldo / 100,
        budget_congelato
      ),
      speso = coalesce(speso, 0),
      disponibile = budget - speso
    ) |>
    select(id, nome, stato, perc_saldo, budget, speso, disponibile)
}

#' Cambia lo stato di un viaggio
#'
#' Passando a "partenza" (o direttamente a "terminato") congela il budget al
#' saldo attuale, se non e' gia' congelato; tornando a "pianificazione" lo
#' sblocca.
#'
#' @param con Connessione al database.
#' @param id Id del viaggio.
#' @param stato Uno tra "pianificazione", "partenza", "terminato".
cambia_stato_viaggio <- function(con, id, stato) {
  stopifnot(stato %in% c("pianificazione", "partenza", "terminato"))
  if (stato == "pianificazione") {
    dbExecute(
      con,
      "UPDATE viaggi SET stato = $1, budget_congelato = NULL WHERE id = $2",
      list(stato, id)
    )
  } else {
    saldo <- saldo_attuale(con)
    dbExecute(
      con,
      "UPDATE viaggi
       SET stato = $1,
           budget_congelato = COALESCE(budget_congelato, ROUND(($3::numeric) * perc_saldo / 100, 2))
       WHERE id = $2",
      list(stato, id, saldo)
    )
  }
}
