#' Link di confronto per il noleggio auto
#'
#' Non esistono API pubbliche gratuite per i prezzi del noleggio: si rimanda
#' alla ricerca di Kayak (confronta molti fornitori) con localita' e date gia'
#' compilate. Il costo si inserisce a mano nel preventivo.
#'
#' @param localita Localita' di ritiro (es. "Londra").
#' @param ritiro,riconsegna Date di ritiro e riconsegna (`Date`).
#' @return Stringa con l'URL, `NA_character_` se mancano dati.
link_noleggio <- function(localita, ritiro, riconsegna) {
  localita <- trimws(localita %||% "")
  if (
    nchar(localita) == 0 ||
      length(ritiro) != 1 ||
      length(riconsegna) != 1 ||
      is.na(ritiro) ||
      is.na(riconsegna)
  ) {
    return(NA_character_)
  }
  paste0(
    "https://www.kayak.it/cars/",
    utils::URLencode(localita, reserved = TRUE),
    "/",
    format(as.Date(ritiro), "%Y-%m-%d"),
    "/",
    format(as.Date(riconsegna), "%Y-%m-%d")
  )
}
