#' Voci del preventivo di un viaggio
VOCI_PREVENTIVO <- c(
  "Volo",
  "Aeroporto",
  "Alloggio",
  "Noleggio auto",
  "In loco"
)

#' Rimuove una voce dal preventivo di un viaggio
#'
#' @param con Pool di connessioni al database ([db_connect()]).
#' @param viaggio_id Id del viaggio.
#' @param voce Nome della voce (`Volo`, `Aeroporto`, `Alloggio`, `Noleggio auto`, `In loco`).
#' @return Numero di righe eliminate, invisibilmente.
rimuovi_voce_preventivo <- function(con, viaggio_id, voce) {
  invisible(dbExecute(
    con,
    "DELETE FROM viaggi_preventivi WHERE viaggio_id = $1 AND voce = $2",
    list(viaggio_id, voce)
  ))
}

#' Spese effettive di un viaggio associate alle voci del preventivo
#'
#' Somma, per voce, i movimenti del conto (non ignorati) e le spese manuali
#' con `preventivo_voce` valorizzato. Gli importi sono costi (positivi).
#' Ogni spesa e' considerata la quota personale di chi la ha sostenuta, quindi
#' il totale della voce e' moltiplicato per i viaggiatori (le voci del
#' preventivo sono totali del gruppo).
#'
#' @param con Pool di connessioni al database ([db_connect()]).
#' @param viaggio_id Id del viaggio.
#' @param viaggiatori Numero di viaggiatori del viaggio (default 1).
#' @return Tibble con `voce` e `importo` (totale del gruppo).
spese_per_voce <- function(con, viaggio_id, viaggiatori = 1) {
  dbGetQuery(
    con,
    "SELECT preventivo_voce AS voce, SUM(-importo)::float8 AS importo
     FROM movimenti
     WHERE viaggio_id = $1 AND NOT ignora AND preventivo_voce IS NOT NULL
     GROUP BY preventivo_voce
     UNION ALL
     SELECT preventivo_voce, SUM(importo)::float8
     FROM viaggi_spese
     WHERE viaggio_id = $1 AND preventivo_voce IS NOT NULL
     GROUP BY preventivo_voce",
    params = list(viaggio_id)
  ) |>
    as_tibble() |>
    summarise(importo = sum(importo) * viaggiatori, .by = voce)
}

#' Associa una spesa effettiva a una voce del preventivo
#'
#' @param con Pool di connessioni al database ([db_connect()]).
#' @param origine `"Conto"` (tabella `movimenti`) o `"Manuale"` (`viaggi_spese`).
#' @param id Id della riga.
#' @param voce Una voce di [VOCI_PREVENTIVO], o `NA`/`""` per togliere l'associazione.
associa_spesa_voce <- function(con, origine, id, voce) {
  stopifnot(origine %in% c("Conto", "Manuale"))
  if (is.null(voce) || is.na(voce) || !nzchar(voce)) {
    voce <- NA_character_
  } else {
    stopifnot(voce %in% VOCI_PREVENTIVO)
  }
  sql <- if (origine == "Conto") {
    "UPDATE movimenti SET preventivo_voce = $1 WHERE id = $2"
  } else {
    "UPDATE viaggi_spese SET preventivo_voce = $1 WHERE id = $2"
  }
  invisible(dbExecute(con, sql, list(voce, id)))
}
