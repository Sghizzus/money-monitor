# Autorizzazione (o rinnovo) dell'accesso al conto BBVA via Enable Banking.
# Da eseguire in locale ogni ~90 giorni, o quando il job segnala che la
# sessione e' scaduta. Richiede nel .Renviron: DB_PWD, EB_REDIRECT_URL
# (e opzionalmente EB_BANK_NAME / EB_BANK_COUNTRY) e il file <app_id>.pem.

library(DBI)
library(RPostgres)

source("R/eb_client.R")
source("R/eb_sessione.R")

con <- dbConnect(
  Postgres(),
  dbname = "postgres",
  host = "aws-1-eu-west-3.pooler.supabase.com",
  port = 5432,
  user = "postgres.pntkrsospmzbuyelbmac",
  password = Sys.getenv("DB_PWD")
)

sess <- eb_autorizza(con)
message("Sessione salvata. Conti collegati: ", length(sess$accounts))
dbDisconnect(con)
