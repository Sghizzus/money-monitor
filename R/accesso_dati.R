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

# Nomi delle colonne per tabella/subquery, memorizzati per tutto il processo.
# `tbl()` di dbplyr fa una query "sonda" (WHERE 0 = 1) a ogni chiamata per
# scoprire le colonne: con il database remoto e' un round trip in piu' ogni
# volta. Se lo schema cambia serve riavviare l'app.
colonne_cache <- new.env()

#' `tbl()` senza la query sonda ripetuta
#'
#' @param src Nome della tabella o `sql()` della subquery.
#' @param chiave Nome stabile con cui memorizzare le colonne.
tbl_rapida <- function(con, src, chiave) {
  vars <- colonne_cache[[chiave]]
  if (is.null(vars)) {
    t <- tbl(con, src)
    colonne_cache[[chiave]] <- colnames(t)
    return(t)
  }
  tbl(con, src, vars = vars)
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
  tbl_rapida(con, sql(sql_movimenti_utente(utente)), "movimenti_utente")
}

#' Saldi dei conti di un utente come tabella dbplyr
saldi_utente <- function(con, utente) {
  u <- id_utente(utente)
  tbl_rapida(
    con,
    sql(sprintf(
      "SELECT s.account_uid, s.balance_type, s.amount, s.fetched_at
       FROM saldi s
       JOIN conti_utenti cu ON cu.account_uid = s.account_uid AND cu.utente_id = %d",
      u
    )),
    "saldi_utente"
  )
}

#' Budget configurati di un utente come tabella dbplyr
budgets_utente <- function(con, utente) {
  u <- id_utente(utente)
  tbl_rapida(con, "budgets", "budgets") |> filter(utente_id == !!u)
}

#' Snapshot mensile dei budget di un utente come tabella dbplyr
budgets_storico_utente <- function(con, utente) {
  u <- id_utente(utente)
  tbl_rapida(con, "budgets_storico", "budgets_storico") |>
    filter(utente_id == !!u)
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
  k <- paste(u, chiave, sep = "|")
  ora <- as.numeric(Sys.time())
  v <- impostazioni_cache[[k]]
  if (is.null(v) || ora - v$ora > IMPOSTAZIONI_TTL) {
    valore <- dbGetQuery(
      con,
      "SELECT valore FROM impostazioni WHERE utente_id = $1 AND chiave = $2",
      params = list(u, chiave)
    )$valore
    v <- list(ora = ora, valore = valore)
    assign(k, v, envir = impostazioni_cache)
  }
  if (length(v$valore) == 0) default else v$valore
}

# Cache a breve scadenza: le funzioni di calcolo rileggono la stessa
# impostazione (es. l'IBAN dello stipendio) decine di volte per login.
# `imposta()` la invalida; la scadenza copre scritture da altri processi.
impostazioni_cache <- new.env()
IMPOSTAZIONI_TTL <- 60 # secondi

#' Salva un'impostazione dell'utente
imposta <- function(con, utente, chiave, valore) {
  u <- id_utente(utente)
  n <- dbExecute(
    con,
    "INSERT INTO impostazioni (utente_id, chiave, valore) VALUES ($1, $2, $3)
     ON CONFLICT (utente_id, chiave) DO UPDATE SET valore = EXCLUDED.valore",
    params = list(u, chiave, as.character(valore))
  )
  suppressWarnings(rm(
    list = paste(u, chiave, sep = "|"),
    envir = impostazioni_cache
  ))
  invisible(n)
}

#' IBAN da cui l'utente riceve lo stipendio
#'
#' Impostazione `iban_stipendio`; senza di essa nessun movimento e' riconosciuto
#' come stipendio.
iban_stipendio <- function(con, utente) {
  impostazione(con, utente, "iban_stipendio", default = "")
}

# Cache dei calcoli costosi, per utente ----------------------------------------
# Lo stesso calcolo (saldo giornaliero, stipendi, sforamenti per mese) serve a
# piu' viste dello stesso caricamento: senza cache si rifanno le stesse query
# decine di volte, e con il database remoto ogni query e' un round trip.
# Le voci scadono dopo `CACHE_TTL` secondi (il job aggiorna il database in
# background) e si svuotano quando i dati cambiano (`cache_svuota()`, chiamata
# da server.R a ogni `refresh`/`budgets_refresh`).
CACHE_TTL <- 120
cache_dati <- new.env()

#' Valuta `expr` una sola volta per (utente, chiave) finche' la voce e' valida
#'
#' @param utente Id dell'utente: la cache non mescola mai utenti diversi.
#' @param chiave Lista (o valore) che identifica il calcolo e i suoi argomenti.
#' @param expr Calcolo da memorizzare (valutato solo se manca in cache).
cache_calcolo <- function(utente, chiave, expr) {
  k <- paste0(
    id_utente(utente),
    ":",
    paste(unlist(lapply(chiave, as.character)), collapse = "|")
  )
  voce <- cache_dati[[k]]
  if (!is.null(voce) && difftime(Sys.time(), voce$ora, units = "secs") < CACHE_TTL) {
    return(voce$valore)
  }
  valore <- expr
  cache_dati[[k]] <- list(ora = Sys.time(), valore = valore)
  valore
}

#' Svuota la cache di un utente (o di tutti se `utente` e' NULL)
cache_svuota <- function(utente = NULL) {
  chiavi <- ls(cache_dati)
  if (!is.null(utente)) {
    chiavi <- chiavi[startsWith(chiavi, paste0(id_utente(utente), ":"))]
  }
  rm(list = chiavi, envir = cache_dati)
  invisible()
}

#' Movimenti dell'utente, caricati una sola volta e riusati
#'
#' Tutte le colonne che servono ai calcoli della Dashboard (saldo, stipendi,
#' budget giornaliero, sforamenti, rimborsi), in cache per utente. Le funzioni
#' filtrano poi in R invece di fare una query a testa.
#'
#' @return Tibble con un movimento per riga.
movimenti_cache <- function(con, utente) {
  cache_calcolo(
    utente,
    list("movimenti_cache"),
    movimenti_utente(con, utente) |>
      select(
        id,
        data_movimento,
        booking_date,
        value_date,
        transaction_date,
        importo,
        movimento,
        debtor_iban,
        ignora,
        budget_id,
        viaggio_id
      ) |>
      collect()
  )
}
