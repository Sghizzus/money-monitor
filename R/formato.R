# Costanti e funzioni di formattazione condivise da UI e server.

#' Formatta un importo in euro
#'
#' Funzione generata da [scales::label_currency()]: prefisso euro, separatore
#' delle migliaia `.`, decimali `,`, due cifre decimali.
#'
#' @param x Vettore numerico.
#' @return Vettore di stringhe, es. `"€ 1.234,50"`.
#' @examples
#' fmt_eur(1234.5)
fmt_eur <- scales::label_currency(
  prefix = "\u20ac ",
  big.mark = ".",
  decimal.mark = ",",
  accuracy = 0.01
)

#' Nomi dei mesi in italiano
#'
#' Vettore con nome (numero del mese come stringa) usato per le selezioni.
mesi_italiani <- c(
  "1" = "Gennaio",
  "2" = "Febbraio",
  "3" = "Marzo",
  "4" = "Aprile",
  "5" = "Maggio",
  "6" = "Giugno",
  "7" = "Luglio",
  "8" = "Agosto",
  "9" = "Settembre",
  "10" = "Ottobre",
  "11" = "Novembre",
  "12" = "Dicembre"
)

#' Descrizione testuale del tipo di budget
#'
#' @param tipo Tipo del budget: `fisso`, `perc_guadagni`, `perc_residuo` o
#'   `perc_saldo`.
#' @param valore Valore configurato (importo in euro o percentuale).
#' @return Vettore di stringhe, es. `"Fisso (€ 100,00)"`.
tipo_label <- function(tipo, valore) {
  case_when(
    tipo == "fisso" ~ paste0("Fisso (", fmt_eur(valore), ")"),
    tipo == "perc_guadagni" ~ paste0(valore, "% dei guadagni"),
    tipo == "perc_residuo" ~ paste0(valore, "% del residuo"),
    tipo == "perc_saldo" ~ paste0(valore, "% del saldo a inizio mese"),
    .default = tipo
  )
}

#' Formatta un istante per la navbar
#'
#' @param x Data-ora (`POSIXct` o convertibile).
#' @return Stringa `gg/mm HH:MM` nel fuso Europe/Rome, oppure un trattino
#'   lungo se `x` e' vuoto o `NA`.
fmt_dt <- function(x) {
  if (length(x) == 0 || is.na(x)) {
    return("\u2014")
  }
  format(with_tz(as.POSIXct(x), "Europe/Rome"), "%d/%m %H:%M")
}
