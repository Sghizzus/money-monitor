#' Punteggio qualita'/prezzo di un alloggio
#'
#' `(V * n + 5) / (n + 2) / P`: voto medio `V` (scala Google 1-5) corretto per
#' il numero di recensioni `n` (senza recensioni vale 2,5) e diviso per il
#' prezzo `P` del soggiorno.
punteggio_alloggio <- function(voto, recensioni, prezzo) {
  n <- ifelse(is.na(recensioni), 0, recensioni)
  v <- ifelse(is.na(voto), 0, voto)
  (v * n + 5) / (n + 2) / prezzo
}

# Parametri comuni alle ricerche Google Hotels
richiesta_hotels <- function(
  localita,
  check_in,
  check_out,
  ospiti,
  api_key,
  extra = list()
) {
  httr2::request("https://serpapi.com/search.json") |>
    httr2::req_url_query(
      engine = "google_hotels",
      q = localita,
      check_in_date = format(as.Date(check_in)),
      check_out_date = format(as.Date(check_out)),
      adults = ospiti,
      currency = "EUR",
      hl = "it",
      gl = "it",
      !!!extra,
      api_key = api_key
    ) |>
    httr2::req_error(body = \(r) {
      httr2::resp_body_json(r)$error %||% "Errore SerpApi"
    })
}

#' Categorie di struttura selezionabili (valori di `property_types` di Google
#' Hotels), piu' `"appartamenti"` che usa la modalita' `vacation_rentals`.
tipi_alloggio <- c(
  "Appartamenti" = "appartamenti",
  "Ostelli" = "14",
  "Bed and breakfast" = "19",
  "Aparthotel" = "21",
  "Boutique hotel" = "13",
  "Hotel sulla spiaggia" = "12",
  "Locande" = "15",
  "Motel" = "16",
  "Resort" = "17",
  "Hotel con spa" = "18",
  "Altro" = "20"
)

#' Cerca alloggi e propone i migliori per rapporto qualita'/prezzo
#'
#' Usa Google Hotels tramite SerpApi: **consuma 1 ricerca**. Il prezzo e' quello
#' dell'intero soggiorno per `ospiti` persone secondo Google.
#'
#' @param localita Localita' (es. "Londra").
#' @param check_in,check_out Date del soggiorno.
#' @param ospiti Numero di persone.
#' @param tipo Vettore di valori di `tipi_alloggio`; `NULL` o vuoto per tutte
#'   le strutture. `"appartamenti"` e' esclusivo: se presente insieme ad altre
#'   categorie, queste vengono ignorate.
#' @param voto_min Voto minimo (1-5); `NULL` o 0 per nessun filtro.
#' @param prezzo_max Prezzo massimo del soggiorno in euro; `NULL` per nessun
#'   filtro.
#' @param quante Numero di strutture da restituire.
#' @return Tibble ordinata per punteggio decrescente, con `punteggio`.
cerca_alloggi <- function(
  localita,
  check_in,
  check_out,
  ospiti,
  tipo = NULL,
  voto_min = NULL,
  prezzo_max = NULL,
  quante = 4,
  api_key = Sys.getenv("SERPAPI_KEY")
) {
  if (!nzchar(api_key)) {
    stop("SERPAPI_KEY non impostata (vedi .Renviron).", call. = FALSE)
  }
  notti <- as.integer(as.Date(check_out) - as.Date(check_in))
  extra <- list()
  if ("appartamenti" %in% tipo) {
    extra$vacation_rentals <- "true"
  } else if (length(tipo) > 0) {
    extra$property_types <- paste(tipo, collapse = ",")
  }
  if (!is.null(voto_min) && !is.na(voto_min) && voto_min >= 3.5) {
    extra$rating <- c(`3.5` = 7, `4` = 8, `4.5` = 9)[[as.character(voto_min)]]
  }
  risposta <- richiesta_hotels(
    localita,
    check_in,
    check_out,
    ospiti,
    api_key,
    extra
  ) |>
    httr2::req_perform() |>
    httr2::resp_body_json()

  num <- \(x) if (is.null(x)) NA_real_ else as.numeric(x)
  chr <- \(x) if (is.null(x)) NA_character_ else as.character(x)
  strutture <- purrr::map(risposta$properties, \(s) {
    totale <- num(s$total_rate$extracted_lowest)
    notte <- num(s$rate_per_night$extracted_lowest)
    if (is.na(totale) && !is.na(notte)) {
      totale <- notte * notti
    }
    tibble::tibble(
      nome = chr(s$name),
      tipo = if (identical(s$type, "vacation rental")) {
        "Appartamento"
      } else if (length(tipo) == 1 && tipo %in% tipi_alloggio) {
        names(tipi_alloggio)[match(tipo, tipi_alloggio)]
      } else {
        "Hotel"
      },
      voto = num(s$overall_rating),
      recensioni = num(s$reviews),
      prezzo = totale,
      prezzo_notte = if (is.na(notte) && !is.na(totale)) {
        totale / notti
      } else {
        notte
      },
      token = chr(s$property_token),
      info = paste(unlist(s$essential_info), collapse = " \u00b7 "),
      foto = chr(s$images[[1]]$thumbnail),
      sito = chr(s$link)
    )
  }) |>
    purrr::list_rbind()
  if (nrow(strutture) == 0) {
    return(strutture |> dplyr::mutate(punteggio = numeric()))
  }

  strutture <- strutture[!is.na(strutture$prezzo) & strutture$prezzo > 0, ]
  if (!is.null(voto_min) && !is.na(voto_min) && voto_min > 0) {
    strutture <- strutture[
      !is.na(strutture$voto) & strutture$voto >= voto_min,
    ]
  }
  if (!is.null(prezzo_max) && !is.na(prezzo_max) && prezzo_max > 0) {
    strutture <- strutture[strutture$prezzo <= prezzo_max, ]
  }
  strutture$punteggio <- punteggio_alloggio(
    strutture$voto,
    strutture$recensioni,
    strutture$prezzo
  )
  strutture <- strutture[order(-strutture$punteggio), ]
  utils::head(strutture, quante)
}

#' Link di prenotazione di una struttura
#'
#' Interroga i dettagli della struttura su Google Hotels (**1 ricerca**) e
#' sceglie l'offerta piu' economica tra i fornitori con link (Booking.com compreso).
#' Se non trova nulla, restituisce un link di ricerca su Booking.
#'
#' @return Lista con `link` e `fonte`.
link_alloggio <- function(
  struttura,
  localita,
  check_in,
  check_out,
  ospiti,
  api_key = Sys.getenv("SERPAPI_KEY")
) {
  ricerca_booking <- paste0(
    "https://www.booking.com/searchresults.it.html?ss=",
    utils::URLencode(paste(struttura$nome, localita), reserved = TRUE),
    "&checkin=",
    format(as.Date(check_in)),
    "&checkout=",
    format(as.Date(check_out)),
    "&group_adults=",
    ospiti
  )
  if (is.na(struttura$token)) {
    return(list(link = ricerca_booking, fonte = "Booking.com (ricerca)"))
  }
  dettagli <- richiesta_hotels(
    localita,
    check_in,
    check_out,
    ospiti,
    api_key,
    list(property_token = struttura$token)
  ) |>
    httr2::req_perform() |>
    httr2::resp_body_json()
  # Le offerte stanno in `featured_prices` e/o in `prices`, a seconda della struttura
  offerte <- purrr::keep(
    c(dettagli$featured_prices, dettagli$prices),
    \(o) !is.null(o$link)
  )
  if (length(offerte) > 0) {
    prezzi <- vapply(
      offerte,
      \(o) o$rate_per_night$extracted_lowest %||% Inf,
      numeric(1)
    )
    o <- offerte[[which.min(prezzi)]]
    return(list(link = o$link, fonte = o$source))
  }
  list(link = ricerca_booking, fonte = "Booking.com (ricerca)")
}
