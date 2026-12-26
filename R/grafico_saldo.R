#' Saldo contabile a fine giornata
#'
#' BBVA non fornisce il saldo dopo ogni movimento, quindi lo si ricostruisce a
#' ritroso: si parte dall'ultimo saldo contabile (`CLBD`) scaricato da Enable
#' Banking (tabella `saldi`) e si sottraggono i movimenti successivi a ogni
#' giorno:
#'
#' saldo(fine giorno d) = saldo_attuale - somma(importo dei movimenti con data > d)
#'
#' La data usata e' quella di contabilizzazione (`booking_date`), perche' e' la
#' data a cui la banca riferisce il saldo contabile. Tutti i movimenti
#' contano, anche quelli marcati come ignorati: sono denaro reale.
#'
#' La finestra va dagli ultimi `mesi` mesi fino a oggi, ma parte comunque dal
#' primo giorno con dati nel database. Ogni giorno del periodo e' presente;
#' nei giorni senza movimenti il saldo resta quello del giorno prima.
#'
#' @param con Connessione al database (oggetto DBI connection).
#' @param utente Id dell'utente proprietario dei dati.
#' @param mesi Numero massimo di mesi da mostrare. Default 12.
#'
#' @return Un data frame con colonne `data` (Date) e `saldo` (numeric), una
#'   riga per giorno.
saldo_giornaliero <- function(con, utente, mesi = 12) {
  cache_calcolo(
    utente,
    list("saldo_giornaliero", mesi, today()),
    saldo_giornaliero_calcola(con, utente, mesi)
  )
}

saldo_giornaliero_calcola <- function(con, utente, mesi = 12) {
  # Ultimo saldo contabile di ciascun conto
  ancora <- saldi_utente(con, utente) |>
    filter(balance_type == "CLBD") |>
    select(account_uid, amount, fetched_at) |>
    collect() |>
    slice_max(fetched_at, n = 1, by = account_uid, with_ties = FALSE)

  vuoto <- tibble(data = as.Date(character()), saldo = numeric())
  if (nrow(ancora) == 0) {
    return(vuoto)
  }
  saldo_attuale <- sum(ancora$amount)

  # Movimento netto per giorno di contabilizzazione
  netto <- movimenti_utente(con, utente) |>
    transmute(
      data = coalesce(booking_date, value_date, transaction_date),
      importo
    ) |>
    filter(!is.na(data)) |>
    collect() |>
    summarise(netto = sum(importo), .by = data)

  if (nrow(netto) == 0) {
    return(vuoto)
  }
  inizio <- max(as.Date(today() %m-% months(mesi)), min(netto$data))

  tibble(data = seq(min(netto$data), today(), by = "day")) |>
    left_join(netto, by = "data") |>
    mutate(
      netto = coalesce(netto, 0),
      saldo = saldo_attuale - (sum(netto) - cumsum(netto))
    ) |>
    filter(data >= inizio) |>
    select(data, saldo)
}

#' Grafico dell'andamento del saldo contabile
#'
#' Grafico a linee del saldo a fine giornata (vedi [saldo_giornaliero()]),
#' con una linea di tendenza smoothed. I giorni in cui il budget giornaliero e'
#' stato sforato (vedi [giorni_sforati()]) hanno un punto rosso.
#'
#' @param con Connessione al database (oggetto DBI connection).
#' @param utente Id dell'utente proprietario dei dati.
#' @param mesi Numero massimo di mesi da mostrare. Default 12.
#'
#' @return Un oggetto ggplot, con etichette in euro.
#'
#' @examples
#' \dontrun{
#' con <- db_connect()
#' grafico_saldo(con)
#' }

grafico_saldo <- function(con, utente, mesi = 12) {
  saldo <- saldo_giornaliero(con, utente, mesi)
  sforati <- filter(saldo, data %in% giorni_sforati(con, utente))

  ggplot(saldo, aes(data, saldo)) +
    geom_line() +
    geom_point() +
    geom_point(data = sforati, color = "red", size = 3) +
    scale_y_continuous(labels = scales::label_currency(prefix = "€")) +
    geom_smooth() +
    labs(x = "Data", y = "Saldo contabile a fine giornata")
}
