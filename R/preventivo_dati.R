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
#' @param utente Id dell'utente proprietario dei dati.
#' @param viaggio_id Id del viaggio.
#' @param voce Nome della voce (`Volo`, `Aeroporto`, `Alloggio`, `Noleggio auto`, `In loco`).
#' @return Numero di righe eliminate, invisibilmente.
rimuovi_voce_preventivo <- function(con, utente, viaggio_id, voce) {
  invisible(dbExecute(
    con,
    "DELETE FROM viaggi_preventivi
     WHERE viaggio_id = $1 AND voce = $2
       AND viaggio_id IN (SELECT id FROM viaggi WHERE utente_id = $3)",
    list(viaggio_id, voce, id_utente(utente))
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
#' @param utente Id dell'utente proprietario dei dati.
#' @param viaggio_id Id del viaggio.
#' @param viaggiatori Numero di viaggiatori del viaggio (default 1).
#' @return Tibble con `voce` e `importo` (totale del gruppo).
spese_per_voce <- function(con, utente, viaggio_id, viaggiatori = 1) {
  dbGetQuery(
    con,
    sprintf(
      "SELECT preventivo_voce AS voce, SUM(-importo)::float8 AS importo
       FROM (%s) m
       WHERE viaggio_id = $1 AND NOT ignora AND preventivo_voce IS NOT NULL
       GROUP BY preventivo_voce
       UNION ALL
       SELECT s.preventivo_voce, SUM(s.importo)::float8
       FROM viaggi_spese s JOIN viaggi v ON v.id = s.viaggio_id
       WHERE s.viaggio_id = $1 AND v.utente_id = $2
         AND s.preventivo_voce IS NOT NULL
       GROUP BY s.preventivo_voce",
      sql_movimenti_utente(utente)
    ),
    params = list(viaggio_id, id_utente(utente))
  ) |>
    as_tibble() |>
    summarise(importo = sum(importo) * viaggiatori, .by = voce)
}

#' Associa una spesa effettiva a una voce del preventivo
#'
#' @param con Pool di connessioni al database ([db_connect()]).
#' @param utente Id dell'utente proprietario dei dati.
#' @param origine `"Conto"` (tabella `movimenti`) o `"Manuale"` (`viaggi_spese`).
#' @param id Id della riga.
#' @param voce Una voce di [VOCI_PREVENTIVO], o `NA`/`""` per togliere l'associazione.
associa_spesa_voce <- function(con, utente, origine, id, voce) {
  stopifnot(origine %in% c("Conto", "Manuale"))
  if (is.null(voce) || is.na(voce) || !nzchar(voce)) {
    voce <- NA_character_
  } else {
    stopifnot(voce %in% VOCI_PREVENTIVO)
  }
  u <- id_utente(utente)
  if (origine == "Conto") {
    # Annotazione personale; il movimento deve essere di un conto dell'utente
    n <- dbExecute(
      con,
      "INSERT INTO movimenti_annotazioni (movimento_id, utente_id, preventivo_voce)
       SELECT m.id, $3, $1::text FROM movimenti m
       JOIN conti_utenti cu ON cu.account_uid = m.account_uid AND cu.utente_id = $3
       WHERE m.id = $2
       ON CONFLICT (movimento_id, utente_id)
       DO UPDATE SET preventivo_voce = EXCLUDED.preventivo_voce",
      list(voce, id, u)
    )
  } else {
    n <- dbExecute(
      con,
      "UPDATE viaggi_spese SET preventivo_voce = $1
       WHERE id = $2 AND viaggio_id IN (SELECT id FROM viaggi WHERE utente_id = $3)",
      list(voce, id, u)
    )
  }
  invisible(n)
}
