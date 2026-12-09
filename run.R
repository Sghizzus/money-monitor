# Entrypoint del Container Apps Job: scarica movimenti e saldi da Enable
# Banking e li salva nel database. La pianificazione e' nel cron del job
# (vedi azure-setup.sh), non qui. I log vanno su stdout (Log Analytics).

library(logger)
library(DBI)
library(RPostgres)

source("R/eb_client.R")
source("R/eb_sessione.R")
source("R/aggiorna_db.R")

main <- function() {
  con <- dbConnect(
    Postgres(),
    dbname = "postgres",
    host = "aws-1-eu-west-3.pooler.supabase.com",
    port = 5432,
    user = "postgres.pntkrsospmzbuyelbmac",
    password = Sys.getenv("DB_PWD")
  )
  on.exit(dbDisconnect(con))

  date_from <- Sys.getenv("EB_DATE_FROM")
  log_info("Avvio aggiornamento...")
  aggiorna_db(con, date_from = if (nzchar(date_from)) as.Date(date_from))
  log_info("Aggiornamento completato con successo.")
}

tryCatch(
  main(),
  eb_rate_limit = function(e) {
    log_error("Limite giornaliero della banca raggiunto (429): {conditionMessage(e)}")
    quit(status = 1)
  },
  error = function(e) {
    log_error("Aggiornamento fallito: {conditionMessage(e)}")
    quit(status = 1)
  }
)
