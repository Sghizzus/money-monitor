#' Indirizzo di partenza per raggiungere l'aeroporto
#'
#' Salvato nella tabella `impostazioni` (chiave `viaggi_indirizzo_partenza`).
indirizzo_partenza <- function(con, utente) {
  impostazione(con, utente, "viaggi_indirizzo_partenza", default = "")
}
imposta_indirizzo_partenza <- function(con, utente, indirizzo) {
  imposta(con, utente, "viaggi_indirizzo_partenza", indirizzo)
}
#' Percentuale del saldo destinata ai viaggi
#'
#' Impostazione predefinita (tabella `impostazioni`, chiave
#' `viaggi_perc_saldo`), uguale per tutti i viaggi.
#'
#' @param con Connessione al database.
#' @param utente Id dell'utente proprietario dei dati.
#' @return Numero (percentuale); 33.333 se non configurata.
perc_viaggi <- function(con, utente) {
  as.numeric(impostazione(con, utente, "viaggi_perc_saldo", default = 33.333))
}

#' Imposta la percentuale del saldo destinata ai viaggi
#'
#' @param con Connessione al database.
#' @param utente Id dell'utente proprietario dei dati.
#' @param perc Percentuale (0-100).
imposta_perc_viaggi <- function(con, utente, perc) {
  imposta(con, utente, "viaggi_perc_saldo", perc)
}

#' Saldo attuale del conto
#'
#' Ultimo saldo giornaliero disponibile (vedi [saldo_giornaliero()]).
#'
#' @param con Connessione al database.
#' @param utente Id dell'utente proprietario dei dati.
#' @return Numero.
saldo_attuale <- function(con, utente) {
  s <- saldo_giornaliero(con, utente, mesi = 1)
  if (nrow(s) == 0) {
    return(NA_real_)
  }
  s$saldo[which.max(s$data)]
}

#' Riepilogo dei viaggi
#'
#' Il budget di un viaggio e' [perc_viaggi()]% del saldo attuale finche' e' in
#' pianificazione; da "partenza" in poi e' il valore congelato. La spesa e' la
#' somma netta dei movimenti assegnati (non ignorati). I viaggi non entrano nel
#' calcolo della disponibilita' del mese (come i budget extra).
#'
#' @param con Connessione al database.
#' @param utente Id dell'utente proprietario dei dati.
#' @param saldo Saldo attuale (default: [saldo_attuale()]).
#' @return Tibble con `id`, `nome`, `stato`, `destinazione`,
#'   `destinazione_id`, `data_andata`, `data_ritorno`, `viaggiatori`, `budget`, `speso`, `disponibile`.
viaggi_riepilogo <- function(con, utente, saldo = saldo_attuale(con, utente)) {
  perc <- perc_viaggi(con, utente)
  spese <- dbGetQuery(
    con,
    sprintf(
      "SELECT viaggio_id, SUM(-importo) AS speso
       FROM (%s) m
       WHERE viaggio_id IS NOT NULL AND NOT ignora
       GROUP BY viaggio_id",
      sql_movimenti_utente(utente)
    )
  )
  manuali <- dbGetQuery(
    con,
    "SELECT s.viaggio_id, SUM(s.importo)::float8 AS manuale
     FROM viaggi_spese s JOIN viaggi v ON v.id = s.viaggio_id
     WHERE v.utente_id = $1
     GROUP BY s.viaggio_id",
    params = list(id_utente(utente))
  )
  dbGetQuery(
    con,
    "SELECT id, nome, stato, destinazione, destinazione_id,
            data_andata, data_ritorno, viaggiatori,
            budget_congelato::float8 AS budget_congelato
     FROM viaggi
     WHERE utente_id = $1
     ORDER BY CASE stato WHEN 'terminato' THEN 1 ELSE 0 END, creato_il DESC",
    params = list(id_utente(utente))
  ) |>
    as_tibble() |>
    left_join(spese, by = c("id" = "viaggio_id")) |>
    left_join(manuali, by = c("id" = "viaggio_id")) |>
    mutate(
      speso = coalesce(speso, 0) + coalesce(manuale, 0),
      budget = if_else(
        stato == "pianificazione" | is.na(budget_congelato),
        coalesce(saldo, 0) * perc / 100,
        budget_congelato
      ),
      speso = coalesce(speso, 0),
      disponibile = budget - speso
    ) |>
    select(
      id,
      nome,
      stato,
      destinazione,
      destinazione_id,
      data_andata,
      data_ritorno,
      viaggiatori,
      budget,
      speso,
      disponibile
    )
}

#' Cambia lo stato di un viaggio
#'
#' Passando a "partenza" (o direttamente a "terminato") congela il budget al
#' saldo attuale, se non e' gia' congelato; tornando a "pianificazione" lo
#' sblocca.
#'
#' @param con Connessione al database.
#' @param utente Id dell'utente proprietario dei dati.
#' @param id Id del viaggio.
#' @param stato Uno tra "pianificazione", "partenza", "terminato".
cambia_stato_viaggio <- function(con, utente, id, stato) {
  stopifnot(stato %in% c("pianificazione", "partenza", "terminato"))
  if (stato == "pianificazione") {
    dbExecute(
      con,
      "UPDATE viaggi SET stato = $1, budget_congelato = NULL
       WHERE id = $2 AND utente_id = $3",
      list(stato, id, id_utente(utente))
    )
  } else {
    saldo <- saldo_attuale(con, utente)
    perc <- perc_viaggi(con, utente)
    dbExecute(
      con,
      "UPDATE viaggi
       SET stato = $1,
           budget_congelato = COALESCE(budget_congelato, ROUND(($3::numeric) * $4::numeric / 100, 2))
       WHERE id = $2 AND utente_id = $5",
      list(stato, id, saldo, perc, id_utente(utente))
    )
  }
}
