# Orari di esecuzione del Container Apps Job, in UTC.
# Devono coincidere con il cron di azure-setup.sh ("0 7,11,15,19 * * *").
# Sono 4 al giorno perche' PSD2 consente alle banche di limitare a ~4 le
# letture senza utente presente: oltre, l'API risponde 429.
ORARI_AGGIORNAMENTO_UTC <- c(7, 11, 15, 19)

#' Prossima esecuzione pianificata del job (POSIXct)
prossima_esecuzione <- function(adesso = Sys.time()) {
  oggi <- as.Date(format(adesso, tz = "UTC"))
  giorni <- c(oggi, oggi + 1)
  candidati <- as.POSIXct(
    paste(
      rep(format(giorni), each = length(ORARI_AGGIORNAMENTO_UTC)),
      sprintf("%02d:00:00", rep(ORARI_AGGIORNAMENTO_UTC, times = 2))
    ),
    tz = "UTC"
  )
  min(candidati[candidati > adesso])
}
