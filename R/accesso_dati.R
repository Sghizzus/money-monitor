# Livello di accesso ai dati per utente. Ogni lettura di movimenti, saldi,
# budget e impostazioni passa da qui, cosi' un utente vede solo i propri dati
# (conti collegati tramite `conti_utenti`, annotazioni in
# `movimenti_annotazioni`). `utente` e' l'id in `utenti`.

#' Valida l'id utente (intero singolo, non NA)
id_utente <- function(utente) {
  if (length(utente) != 1 || is.na(utente)) {
    stop("Utente non valido", call. = FALSE)
  }
  as.integer(utente)
}

#' Query dei movimenti visibili a un utente
#'
#' Movimenti dei conti dell'utente con le sue annotazioni (`ignora`, `budget_id`,
#' `viaggio_id`, `preventivo_voce`). Le colonne di annotazione di `movimenti`
#' non si usano piu'. L'id e' un intero validato, quindi si puo' interpolare.
#'
#' @param utente Id dell'utente.
#' @return Stringa SQL di una subquery.
sql_movimenti_utente <- function(utente) {
  u <- id_utente(utente)
  sprintf(
    "SELECT m.id, m.account_uid, m.status, m.credit_debit_indicator, m.amount,
            m.currency, m.importo, m.booking_date, m.value_date,
            m.transaction_date, m.data_movimento, m.creditor_name,
            m.creditor_iban, m.debtor_name, m.debtor_iban, m.controparte,
            m.descrizione, m.movimento,
            COALESCE(a.ignora, FALSE) AS ignora,
            a.budget_id, a.viaggio_id, a.preventivo_voce
     FROM movimenti m
     JOIN conti_utenti cu ON cu.account_uid = m.account_uid AND cu.utente_id = %d
     LEFT JOIN movimenti_annotazioni a
       ON a.movimento_id = m.id AND a.utente_id = %d",
    u,
    u
  )
}

#' Movimenti di un utente come tabella dbplyr
movimenti_utente <- function(con, utente) {
  tbl(con, sql(sql_movimenti_utente(utente)))
}

#' Saldi dei conti di un utente come tabella dbplyr
saldi_utente <- function(con, utente) {
  u <- id_utente(utente)
  tbl(
    con,
    sql(sprintf(
      "SELECT s.account_uid, s.balance_type, s.amount, s.fetched_at
       FROM saldi s
       JOIN conti_utenti cu ON cu.account_uid = s.account_uid AND cu.utente_id = %d",
      u
    ))
  )
}

#' Budget configurati di un utente come tabella dbplyr
budgets_utente <- function(con, utente) {
  u <- id_utente(utente)
  tbl(con, "budgets") |> filter(utente_id == !!u)
}

#' Snapshot mensile dei budget di un utente come tabella dbplyr
budgets_storico_utente <- function(con, utente) {
  u <- id_utente(utente)
  tbl(con, "budgets_storico") |> filter(utente_id == !!u)
}

#' Imposta `ignora` su un movimento dell'utente
#'
#' Verifica che il movimento appartenga a un conto dell'utente.
#' @return Numero di righe modificate (0 se il movimento non e' dell'utente).
annota_ignora <- function(con, utente, id, ignora) {
  u <- id_utente(utente)
  invisible(dbExecute(
    con,
    "INSERT INTO movimenti_annotazioni (movimento_id, utente_id, ignora)
     SELECT m.id, $2, $3 FROM movimenti m
     JOIN conti_utenti cu ON cu.account_uid = m.account_uid AND cu.utente_id = $2
     WHERE m.id = $1
     ON CONFLICT (movimento_id, utente_id) DO UPDATE SET ignora = EXCLUDED.ignora",
    params = list(id, u, isTRUE(as.logical(ignora)))
  ))
}

#' Assegna un movimento a un budget o a un viaggio dell'utente
#'
#' `budget_id` e `viaggio_id` sono alternativi; `NA` toglie l'assegnazione.
#' Budget e viaggio devono essere dell'utente, e anche il movimento.
#' @return Numero di righe modificate (0 se qualcosa non e' dell'utente).
annota_assegnazione <- function(con, utente, id, budget_id, viaggio_id) {
  u <- id_utente(utente)
  invisible(dbExecute(
    con,
    "INSERT INTO movimenti_annotazioni (movimento_id, utente_id, budget_id, viaggio_id)
     SELECT m.id, $2, $3::int, $4::int FROM movimenti m
     JOIN conti_utenti cu ON cu.account_uid = m.account_uid AND cu.utente_id = $2
     WHERE m.id = $1
       AND ($3::int IS NULL OR EXISTS (SELECT 1 FROM budgets WHERE id = $3::int AND utente_id = $2))
       AND ($4::int IS NULL OR EXISTS (SELECT 1 FROM viaggi WHERE id = $4::int AND utente_id = $2))
     ON CONFLICT (movimento_id, utente_id)
     DO UPDATE SET budget_id = EXCLUDED.budget_id, viaggio_id = EXCLUDED.viaggio_id",
    params = list(
      id,
      u,
      budget_id %||% NA_integer_,
      viaggio_id %||% NA_integer_
    )
  ))
}

#' Verifica che un viaggio sia dell'utente
viaggio_di_utente <- function(con, utente, viaggio_id) {
  u <- id_utente(utente)
  nrow(dbGetQuery(
    con,
    "SELECT 1 FROM viaggi WHERE id = $1 AND utente_id = $2",
    params = list(viaggio_id, u)
  )) >
    0
}

#' Legge un'impostazione dell'utente
#'
#' @param chiave Nome dell'impostazione.
#' @param default Valore restituito se non e' impostata.
#' @return Stringa, oppure `default`.
impostazione <- function(con, utente, chiave, default = NA_character_) {
  u <- id_utente(utente)
  v <- dbGetQuery(
    con,
    "SELECT valore FROM impostazioni WHERE utente_id = $1 AND chiave = $2",
    params = list(u, chiave)
  )$valore
  if (length(v) == 0) default else v
}

#' Salva un'impostazione dell'utente
imposta <- function(con, utente, chiave, valore) {
  u <- id_utente(utente)
  invisible(dbExecute(
    con,
    "INSERT INTO impostazioni (utente_id, chiave, valore) VALUES ($1, $2, $3)
     ON CONFLICT (utente_id, chiave) DO UPDATE SET valore = EXCLUDED.valore",
    params = list(u, chiave, as.character(valore))
  ))
}

#' IBAN da cui l'utente riceve lo stipendio
#'
#' Impostazione `iban_stipendio`; senza di essa nessun movimento e' riconosciuto
#' come stipendio.
iban_stipendio <- function(con, utente) {
  impostazione(con, utente, "iban_stipendio", default = "")
}
