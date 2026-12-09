library(DBI)
library(jsonlite)

# Gestione della sessione Enable Banking.
#
# L'autorizzazione con BBVA richiede un login interattivo (SCA), quindi si fa
# a mano una volta ogni ~90 giorni con `autorizza.R`. La sessione risultante
# (session_id + uid dei conti) viene salvata nella tabella `eb_session` e il
# job nel cloud la legge da li'.

EB_REDIRECT_URL <- Sys.getenv("EB_REDIRECT_URL")
EB_BANK_NAME <- Sys.getenv("EB_BANK_NAME", "BBVA")
EB_BANK_COUNTRY <- Sys.getenv("EB_BANK_COUNTRY", "IT")

#' Avvia il flusso di autorizzazione e salva la sessione nel database.
#' Da eseguire in locale (apre il browser e chiede il `code` di redirect).
eb_autorizza <- function(con, giorni = 90) {
  if (!nzchar(EB_REDIRECT_URL)) {
    stop(
      "Imposta EB_REDIRECT_URL (deve essere registrato nell'app).",
      call. = FALSE
    )
  }
  valid_until <- format(
    Sys.time() + giorni * 86400,
    "%Y-%m-%dT%H:%M:%SZ",
    tz = "UTC"
  )

  auth <- eb_request("auth") |>
    req_body_json(list(
      access = list(valid_until = valid_until),
      aspsp = list(name = EB_BANK_NAME, country = EB_BANK_COUNTRY),
      state = as.character(as.integer(Sys.time())),
      redirect_url = EB_REDIRECT_URL,
      psu_type = "personal"
    )) |>
    eb_perform()

  message("Apro il browser per l'autorizzazione con ", EB_BANK_NAME, "...")
  browseURL(auth$url)
  code <- trimws(readline("Incolla il parametro `code` dall'URL di redirect: "))

  sess <- eb_request("sessions") |>
    req_body_json(list(code = code)) |>
    eb_perform()

  eb_sessione_salva(con, sess, valid_until_richiesto = valid_until)
  invisible(sess)
}

eb_sessione_salva <- function(
  con,
  sess,
  valid_until_richiesto = NA_character_
) {
  valid_until <- sess$access$valid_until %||% valid_until_richiesto
  dbExecute(
    con,
    "INSERT INTO eb_session (id, session_id, accounts, valid_until, raw, updated_at)
     VALUES (1, $1, $2::jsonb, $3::timestamptz, $4::jsonb, now())
     ON CONFLICT (id) DO UPDATE SET
       session_id = EXCLUDED.session_id,
       accounts = EXCLUDED.accounts,
       valid_until = EXCLUDED.valid_until,
       raw = EXCLUDED.raw,
       updated_at = now()",
    params = list(
      sess$session_id,
      as.character(toJSON(sess$accounts, auto_unbox = TRUE, null = "null")),
      valid_until,
      as.character(toJSON(sess, auto_unbox = TRUE, null = "null"))
    )
  )
}

#' Legge la sessione dal database. Errore se manca o e' scaduta.
#' @return lista con `session_id`, `accounts` (lista con `uid` e `account_id`),
#'   `valid_until` (POSIXct)
eb_sessione_carica <- function(con) {
  r <- dbGetQuery(
    con,
    "SELECT session_id, accounts::text AS accounts, valid_until
     FROM eb_session WHERE id = 1"
  )
  if (nrow(r) == 0) {
    stop(
      "Nessuna sessione Enable Banking nel db: esegui autorizza.R.",
      call. = FALSE
    )
  }
  if (!is.na(r$valid_until) && r$valid_until < Sys.time()) {
    stop(
      "Sessione Enable Banking scaduta il ",
      format(r$valid_until),
      ": esegui autorizza.R per rinnovarla.",
      call. = FALSE
    )
  }
  list(
    session_id = r$session_id,
    accounts = fromJSON(r$accounts, simplifyVector = FALSE),
    valid_until = r$valid_until
  )
}
