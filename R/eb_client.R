library(httr2)
library(jose)
library(jsonlite)

# Client minimale per l'API Enable Banking (https://enablebanking.com/docs/api).
#
# Credenziali (in ordine di priorita'):
#   EB_APP_ID       Application ID (default: nome del file .pem nella cartella)
#   EB_PRIVATE_KEY  contenuto PEM della chiave privata (usato nel cloud)
#   <app_id>.pem    file locale con la chiave privata

EB_BASE <- "https://api.enablebanking.com"

eb_app_id <- function() {
  id <- Sys.getenv("EB_APP_ID")
  if (nzchar(id)) {
    return(id)
  }
  pem <- list.files(pattern = "^[0-9a-f-]{36}\\.pem$")
  if (length(pem) == 1) {
    return(sub("\\.pem$", "", pem))
  }
  stop("Imposta EB_APP_ID (Application ID di Enable Banking).", call. = FALSE)
}

eb_private_key <- function() {
  pem <- Sys.getenv("EB_PRIVATE_KEY")
  if (nzchar(pem)) {
    # I secret possono contenere "\n" letterali al posto degli a-capo
    pem <- gsub("\\n", "\n", pem, fixed = TRUE)
    return(openssl::read_key(pem))
  }
  openssl::read_key(paste0(eb_app_id(), ".pem"))
}

eb_jwt <- function() {
  now <- as.numeric(Sys.time())
  claim <- jwt_claim(
    iss = "enablebanking.com",
    aud = "api.enablebanking.com",
    iat = now,
    exp = now + 3600
  )
  jwt_encode_sig(claim, eb_private_key(), header = list(kid = eb_app_id()))
}

eb_request <- function(...) {
  request(EB_BASE) |>
    req_url_path_append(...) |>
    req_auth_bearer_token(eb_jwt()) |>
    req_user_agent("money-monitor") |>
    # Si ritenta solo su errori transitori del gateway, mai su 429:
    # ogni tentativo consuma la quota giornaliera PSD2 della banca.
    req_retry(
      max_tries = 3,
      is_transient = \(resp) resp_status(resp) %in% c(502, 503, 504)
    )
}

# Esegue la richiesta e restituisce il body JSON, oppure solleva un errore
# con classe "eb_rate_limit", "eb_auth" o "eb_error".
eb_perform <- function(req) {
  resp <- req |>
    req_error(is_error = \(r) FALSE) |>
    req_perform()

  status <- resp_status(resp)
  if (status < 400) {
    return(resp_body_json(resp))
  }

  body <- tryCatch(resp_body_json(resp), error = \(e) list())
  codice <- body$error %||% body$code %||% ""
  dettaglio <- body$message %||% ""
  classe <- if (
    status == 429 || identical(codice, "ASPSP_RATE_LIMIT_EXCEEDED")
  ) {
    "eb_rate_limit"
  } else if (status %in% c(401, 403)) {
    "eb_auth"
  } else {
    "eb_error"
  }

  rlang::abort(
    sprintf("Enable Banking HTTP %s %s %s", status, codice, dettaglio),
    class = c(classe, "eb_error"),
    status = status,
    body = body
  )
}

#' Scarica tutte le pagine di movimenti di un conto
#' @return lista di transazioni cosi' come restituite dall'API
eb_transactions <- function(uid, date_from = NULL, date_to = NULL) {
  out <- list()
  cont_key <- NULL
  repeat {
    resp <- eb_request("accounts", uid, "transactions") |>
      req_url_query(
        date_from = date_from,
        date_to = date_to,
        continuation_key = cont_key
      ) |>
      eb_perform()
    out <- c(out, resp$transactions)
    cont_key <- resp$continuation_key
    if (is.null(cont_key)) break
  }
  out
}

#' Saldi di un conto (lista di balances cosi' come restituiti dall'API)
eb_balances <- function(uid) {
  eb_perform(eb_request("accounts", uid, "balances"))$balances
}
