#' Stima le spese in loco con Gemini
#'
#' Chiede a Gemini (tramite `ellmer`) una stima puntuale, a prezzi attuali e per
#' uno stile di viaggio medio, di cibo, trasporti locali e attivita' a persona
#' al giorno e, se c'e' un'auto a noleggio, del carburante totale del gruppo.
#' Usa il piano gratuito: la chiave e' in `GEMINI_API_KEY`; il modello si puo'
#' cambiare con `GEMINI_MODEL` (default `gemini-3.1-flash-lite`).
#'
#' @param destinazione Destinazione del viaggio (es. "Londra").
#' @param giorni Numero di giorni di permanenza.
#' @param viaggiatori Numero di viaggiatori.
#' @param auto `TRUE` se si usa un'auto a noleggio.
#' @param api_key Chiave API di Gemini.
#' @return Lista con `cibo`, `trasporti`, `attivita` (euro a persona al giorno)
#'   e `carburante` (euro totali per il gruppo, 0 senza auto).
stima_in_loco <- function(
  destinazione,
  giorni,
  viaggiatori,
  auto = FALSE,
  api_key = Sys.getenv("GEMINI_API_KEY")
) {
  if (!nzchar(api_key)) {
    stop("GEMINI_API_KEY non impostata (vedi .Renviron).", call. = FALSE)
  }
  modello <- Sys.getenv("GEMINI_MODEL", "gemini-3.1-flash-lite")
  tipo <- ellmer::type_object(
    "Stima delle spese in loco di un viaggio, in euro.",
    cibo = ellmer::type_number(
      "Cibo e bevande: euro a persona al giorno (colazione, pranzo, cena)."
    ),
    trasporti = ellmer::type_number(
      paste(
        "Trasporti locali: euro a persona al giorno.",
        "Con auto a noleggio solo parcheggi e pedaggi, altrimenti mezzi",
        "pubblici e taxi."
      )
    ),
    attivita = ellmer::type_number(
      "Attivita', ingressi ed esperienze: euro a persona al giorno."
    ),
    carburante = ellmer::type_number(
      paste(
        "Carburante dell'auto a noleggio: euro totali per tutto il gruppo e",
        "tutto il soggiorno. 0 se non c'e' l'auto."
      )
    )
  )
  chat <- ellmer::chat_google_gemini(
    system_prompt = paste(
      "Sei un assistente che prepara preventivi di viaggio.",
      "Dai una stima puntuale (un solo numero per voce), a prezzi attuali,",
      "per uno stile di viaggio medio: ristoranti normali, qualche attivita'",
      "a pagamento, niente lusso. Non spiegare, restituisci solo i valori."
    ),
    api_key = api_key,
    model = modello,
    echo = "none"
  )
  r <- chat$chat_structured(
    paste0(
      "Destinazione: ",
      destinazione,
      ". Permanenza: ",
      giorni,
      if (giorni == 1) " giorno" else " giorni",
      ", ",
      viaggiatori,
      if (viaggiatori == 1) {
        " viaggiatore adulto. "
      } else {
        " viaggiatori adulti. "
      },
      if (auto) {
        "Si usa un'auto a noleggio."
      } else {
        "Non c'e' auto a noleggio: carburante = 0."
      }
    ),
    type = tipo
  )
  num <- \(x) if (is.null(x) || is.na(x) || x < 0) 0 else round(as.numeric(x))
  list(
    cibo = num(r$cibo),
    trasporti = num(r$trasporti),
    attivita = num(r$attivita),
    carburante = if (auto) num(r$carburante) else 0
  )
}
