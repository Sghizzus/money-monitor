#' Identifica il periodo finanziario corrente (mese di calendario)
#'
#' Restituisce l'inizio e la fine del mese di calendario corrente.
#'
#' @param con Connessione al database (non utilizzata, mantenuta per compatibilità).
#' @return Lista con elementi \code{da} (Date, primo giorno del mese corrente) e
#'   \code{a} (Date, primo giorno del mese successivo).

periodo_attuale <- function(con) {
  da <- floor_date(today(), "month")
  a <- ceiling_date(today(), "month")

  list(da = as.Date(da), a = as.Date(a))
}


#' Stipendio per mese di calendario
#'
#' Somma, per ciascun mese di `data_movimento`, dei movimenti in entrata il cui
#' IBAN ordinante (`debtor_iban`) e' quello del datore di lavoro
#' (impostazione `iban_stipendio`, vedi [iban_stipendio()]).
#'
#' @param con Connessione al database.
#' @param utente Id dell'utente proprietario dei dati.
#' @param da,a Estremi dell'intervallo (`da` incluso, `a` escluso).
#' @param includi_ignorati Se \code{TRUE}, include i record marcati come ignorati.
#' @return Data frame con colonne `mese` (Date) e `tot` (numeric).
stipendi_per_mese <- function(con, utente, da, a, includi_ignorati = FALSE) {
  cache_calcolo(
    utente,
    list("stipendi_per_mese", da, a, includi_ignorati),
    stipendi_per_mese_calcola(con, utente, da, a, includi_ignorati)
  )
}

stipendi_per_mese_calcola <- function(
  con,
  utente,
  da,
  a,
  includi_ignorati = FALSE
) {
  movimenti_utente(con, utente) |>
    filter(
      debtor_iban == !!iban_stipendio(con, utente),
      importo > 0,
      data_movimento >= !!da,
      data_movimento < !!a,
      includi_ignorati | !ignora
    ) |>
    select(data_movimento, importo) |>
    collect() |>
    mutate(mese = as.Date(floor_date(data_movimento, "month"))) |>
    summarise(tot = sum(importo), .by = mese)
}

#' Calcola la media mensile dello stipendio degli ultimi 3 mesi completi
#'
#' Utilizzata come stima quando nel mese corrente lo stipendio non e' ancora
#' arrivato. Considera solo i mesi in cui uno stipendio e' presente.
#'
#' @param con Connessione al database.
#' @param utente Id dell'utente proprietario dei dati.
#' @param includi_ignorati Se \code{TRUE}, include i record marcati come ignorati.
#' @return Media dello stipendio degli ultimi 3 mesi (\code{NaN} se non ce ne sono).

media_ultimi_3_mesi <- function(con, utente, includi_ignorati = FALSE) {
  da <- as.Date(floor_date(today() %m-% months(3), "month"))
  a <- as.Date(floor_date(today(), "month"))

  mean(stipendi_per_mese(con, utente, da, a, includi_ignorati)$tot)
}

#' Calcola i guadagni del mese con metadato di stima
#'
#' I guadagni del mese sono lo stipendio, identificato dall'IBAN del datore di
#' lavoro (impostazione `iban_stipendio`, vedi [iban_stipendio()]); gli altri movimenti positivi (rimborsi, giroconti,
#' ecc.) non contano. Se nel mese lo stipendio non e' ancora arrivato, si
#' ripiega sulla media degli ultimi 3 mesi completi e si segnala la stima.
#'
#' @param con Connessione al database.
#' @param utente Id dell'utente proprietario dei dati.
#' @param includi_ignorati Se \code{TRUE}, include i record marcati come ignorati.
#' @param solo_stipendio Mantenuto per compatibilita': ora i guadagni sono sempre
#'   e solo lo stipendio.
#' @return Lista con elementi:
#'   \describe{
#'     \item{valore}{Numeric. Importo guadagni (reale o stimato).}
#'     \item{stimato}{Logical. \code{TRUE} se il valore e' una stima.}
#'   }
#' @seealso [guadagni_del_mese()], [media_ultimi_3_mesi()]

guadagni_info <- function(
  con,
  utente,
  includi_ignorati = FALSE,
  solo_stipendio = TRUE
) {
  periodo <- periodo_attuale(con)

  tot <- sum(
    stipendi_per_mese(con, utente, periodo$da, periodo$a, includi_ignorati)$tot
  )
  stimato <- tot == 0

  if (stimato) {
    tot <- media_ultimi_3_mesi(con, utente, includi_ignorati)
  }

  list(valore = coalesce(tot, 0), stimato = stimato)
}

#' Calcola i guadagni del mese di calendario corrente
#'
#' Restituisce lo stipendio del mese corrente (identificato dall'IBAN del datore
#' di lavoro). Se non è ancora arrivato, restituisce la media degli ultimi 3
#' mesi (vedi [guadagni_info()] per ottenere anche il flag di stima).
#'
#' @param con Connessione al database (oggetto DBI connection).
#' @param utente Id dell'utente proprietario dei dati.
#' @param includi_ignorati Se \code{TRUE}, include i record marcati come ignorati.
#' @return Valore numerico: guadagni del mese (reali o stimati).
#' @seealso [guadagni_info()], [periodo_attuale()]

guadagni_del_mese <- function(
  con,
  utente,
  includi_ignorati = FALSE,
  solo_stipendio = TRUE
) {
  guadagni_info(con, utente, includi_ignorati, solo_stipendio)$valore
}
