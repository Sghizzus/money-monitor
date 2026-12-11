# Carica pacchetti e funzioni dell'app e apre il pool sul database reale
# (solo letture: i test non modificano i dati).
radice <- normalizePath(file.path("..", ".."))
withr::local_dir(radice, .local_envir = teardown_env())
suppressMessages({
  source("global.R", encoding = "UTF-8")
  for (f in list.files("R", "\\.R$", full.names = TRUE)) {
    source(f, encoding = "UTF-8")
  }
})

# Una connessione singola estratta dal pool: dbGetQuery() sul pool dentro un
# output blocca testServer(), con una connessione normale funziona.
pool_test <- db_connect()
con <- poolCheckout(pool_test)
withr::defer(
  {
    poolReturn(con)
    poolClose(pool_test)
  },
  teardown_env()
)

refresh <- reactiveVal(0)
budgets_refresh <- reactiveVal(0)

# Utente reale (sola lettura): il primo titolare di un conto.
utente <- DBI::dbGetQuery(
  con,
  "SELECT min(utente_id) AS id FROM conti_utenti"
)$id
