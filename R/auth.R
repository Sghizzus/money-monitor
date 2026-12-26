# Login con Microsoft Entra ID (AzureAuth), flusso authorization code scambiato
# lato server. L'identita' e' la coppia (tid, sub) del token.
# Variabili d'ambiente: AZURE_APP_ID, AZURE_CLIENT_SECRET, AZURE_TENANT
# (default "common"), APP_URL (URL esatto registrato come redirect URI).

AUTH_SCOPE <- c("openid", "profile", "email")
AUTH_STATE_PREFISSO <- "ms"
AUTH_STATE_SCADENZA <- 600 # secondi
AUTH_MAX_NUOVI_ORA <- 5 # registrazioni massime per ora

auth_app_url <- function() Sys.getenv("APP_URL")

auth_configurato <- function() {
  all(nzchar(Sys.getenv(c("AZURE_APP_ID", "AZURE_CLIENT_SECRET", "APP_URL"))))
}

auth_tenant <- function() {
  t <- Sys.getenv("AZURE_TENANT")
  if (nzchar(t)) t else "common"
}

auth_firma <- function(msg, chiave) {
  paste(unclass(openssl::sha256(charToRaw(msg), key = chiave)), collapse = "")
}

# State firmato: "ms:<timestamp>.<nonce>.<hmac>"
auth_state <- function(
  ora = Sys.time(),
  chiave = Sys.getenv("AZURE_CLIENT_SECRET")
) {
  corpo <- paste0(
    AUTH_STATE_PREFISSO,
    ":",
    as.integer(ora),
    ".",
    paste(as.character(openssl::rand_bytes(8)), collapse = "")
  )
  paste0(corpo, ".", auth_firma(corpo, chiave))
}

auth_state_valido <- function(
  state,
  ora = Sys.time(),
  chiave = Sys.getenv("AZURE_CLIENT_SECRET")
) {
  if (!is.character(state) || length(state) != 1 || is.na(state)) {
    return(FALSE)
  }
  if (!startsWith(state, paste0(AUTH_STATE_PREFISSO, ":"))) {
    return(FALSE)
  }
  parti <- strsplit(state, ".", fixed = TRUE)[[1]]
  if (length(parti) != 3) {
    return(FALSE)
  }
  corpo <- paste(parti[1:2], collapse = ".")
  if (!identical(auth_firma(corpo, chiave), parti[3])) {
    return(FALSE)
  }
  t <- suppressWarnings(as.numeric(sub("^[^:]*:", "", parti[1])))
  if (is.na(t)) {
    return(FALSE)
  }
  eta <- as.numeric(ora) - t
  eta >= 0 && eta <= AUTH_STATE_SCADENZA
}

# `hint`: account da preselezionare; `scegli`: forza la scelta dell account.
auth_uri <- function(hint = NULL, scegli = FALSE) {
  AzureAuth::build_authorization_uri(
    resource = AUTH_SCOPE,
    tenant = auth_tenant(),
    app = Sys.getenv("AZURE_APP_ID"),
    redirect_uri = auth_app_url(),
    state = auth_state(),
    login_hint = if (!scegli && !is.null(hint)) hint,
    prompt = if (scegli) "select_account",
    version = 2
  )
}

# Scambia il code con i token e restituisce le claim dell'id_token.
auth_claims <- function(code) {
  token <- AzureAuth::get_azure_token(
    resource = AUTH_SCOPE,
    tenant = auth_tenant(),
    app = Sys.getenv("AZURE_APP_ID"),
    password = Sys.getenv("AZURE_CLIENT_SECRET"),
    auth_type = "authorization_code",
    authorize_args = list(redirect_uri = auth_app_url()),
    version = 2,
    use_cache = FALSE,
    auth_code = code
  )
  AzureAuth::decode_jwt(token$credentials$id_token)$payload
}

# Crea o aggiorna l'utente dalle claim. Restituisce list(id, stato, nuovo),
# oppure NULL se il limite di nuove registrazioni all'ora e' raggiunto.
utente_da_claims <- function(con, claims, max_nuovi_ora = AUTH_MAX_NUOVI_ORA) {
  tid <- claims$tid
  sub <- claims$sub
  if (!nzchar(tid %||% "") || !nzchar(sub %||% "")) {
    stop("Token senza identita' (tid/sub)")
  }
  nome <- claims$name %||% NA_character_
  email <- claims$email %||% claims$preferred_username %||% NA_character_

  esiste <- DBI::dbGetQuery(
    con,
    "SELECT 1 FROM utenti WHERE tid = $1 AND sub = $2",
    params = list(tid, sub)
  )
  nuovo <- nrow(esiste) == 0
  if (nuovo) {
    recenti <- DBI::dbGetQuery(
      con,
      "SELECT COUNT(*)::int AS n FROM utenti
       WHERE creato_il > now() - interval '1 hour'"
    )$n
    if (recenti >= max_nuovi_ora) {
      return(NULL)
    }
  }

  r <- DBI::dbGetQuery(
    con,
    "INSERT INTO utenti (tid, sub, nome, email, ultimo_accesso)
     VALUES ($1, $2, $3, $4, now())
     ON CONFLICT (tid, sub) DO UPDATE
       SET nome = EXCLUDED.nome, email = EXCLUDED.email,
           ultimo_accesso = now()
     RETURNING id, stato",
    params = list(tid, sub, nome, email)
  )
  list(id = r$id, stato = r$stato, nuovo = nuovo)
}

AUTH_COOKIE <- "mm_account"

# Account dell'ultimo accesso, dal cookie della richiesta (NULL se assente o
# non valido: il valore finisce in un URL, quindi si accetta solo un'email).
auth_hint_cookie <- function(request) {
  c <- request$HTTP_COOKIE %||% ""
  m <- regmatches(c, regexpr(paste0(AUTH_COOKIE, "=[^;]*"), c))
  if (length(m) == 0) {
    return(NULL)
  }
  v <- utils::URLdecode(sub(paste0("^", AUTH_COOKIE, "="), "", m))
  if (grepl("^[A-Za-z0-9._%+@-]{3,254}$", v) && grepl("@", v, fixed = TRUE)) v
}

# Valore da salvare nel cookie per le claim dell'utente (NULL se non c'e').
auth_hint_da_claims <- function(claims) {
  v <- claims$preferred_username %||% claims$email %||% ""
  if (nzchar(v) && grepl("@", v, fixed = TRUE)) v
}
