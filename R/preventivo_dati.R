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
