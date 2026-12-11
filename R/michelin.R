#' Costo del viaggio in auto verso l'aeroporto (ViaMichelin)
#'
#' ViaMichelin non ha un'API ufficiale gratuita: si usa lo stesso servizio
#' GraphQL (senza autenticazione) che alimenta il sito pubblico
#' www.viamichelin.it. Non e' documentato e puo' cambiare senza preavviso.

michelin_url <- "https://bff.viamichelin.com/graphql"

#' Coordinate degli aeroporti di partenza
aeroporti_coordinate <- list(
  MXP = c(lat = 45.6306, lng = 8.7281),
  LIN = c(lat = 45.4451, lng = 9.2767),
  BGY = c(lat = 45.6739, lng = 9.7042),
  VRN = c(lat = 45.3957, lng = 10.8885),
  VCE = c(lat = 45.5053, lng = 12.3519),
  BLQ = c(lat = 44.5354, lng = 11.2887),
  TRN = c(lat = 45.2008, lng = 7.6496)
)

#' Pagina di un comparatore di parcheggi per l'aeroporto
#'
#' Per gli aeroporti senza pagina nota si rimanda alla home del comparatore.
link_parcheggi <- function(aeroporto) {
  slug <- c(
    MXP = "malpensa-airport-parking",
    LIN = "parking-linate-airport",
    BGY = "bergamo-orio-al-serio-parking",
    VRN = "parking-verona-airport",
    VCE = "venice-airport-parking",
    BLQ = "bologna-airport-parking",
    TRN = "turin-airport-parking"
  )[aeroporto]
  if (is.na(slug)) {
    "https://eu.parkos.com/"
  } else {
    paste0("https://eu.parkos.com/", slug, "/")
  }
}

#' Esegue una richiesta GraphQL a ViaMichelin
michelin_graphql <- function(operazione, query, variabili) {
  risposta <- httr2::request(michelin_url) |>
    httr2::req_user_agent("money-monitor/1.0 (uso personale)") |>
    httr2::req_body_json(list(
      operationName = operazione,
      query = query,
      variables = variabili
    )) |>
    httr2::req_timeout(30) |>
    httr2::req_retry(max_tries = 2) |>
    httr2::req_perform() |>
    httr2::resp_body_json()
  if (!is.null(risposta$errors)) {
    stop(
      "ViaMichelin: ",
      paste(vapply(risposta$errors, \(e) e$message, ""), collapse = "; "),
      call. = FALSE
    )
  }
  risposta$data
}

#' Trasforma un indirizzo in coordinate
#'
#' @param testo Indirizzo scritto a parole.
#' @return Lista con `nome`, `lat`, `lng` (primo risultato); `NULL` se nessuno.
geocodifica_indirizzo <- function(testo) {
  dati <- michelin_graphql(
    "SearchAddress",
    "query SearchAddress($proximity: CoordinatesInput!, $query: String!) {
       searchAddress(input: {query: $query, proximity: $proximity}) {
         formattedName
         mapLocation { location { lat lng } }
       }
     }",
    list(
      query = trimws(testo),
      # Italia settentrionale: favorisce i risultati vicini
      proximity = list(lat = 45.5, lng = 9.2)
    )
  )
  ris <- dati$searchAddress
  if (length(ris) == 0) {
    return(NULL)
  }
  list(
    nome = ris[[1]]$formattedName,
    lat = ris[[1]]$mapLocation$location$lat,
    lng = ris[[1]]$mapLocation$location$lng
  )
}

#' Costo di una tratta in auto tra due punti (percorso consigliato)
#'
#' Carburante e pedaggi calcolati da ViaMichelin per l'auto predefinita del sito.
#' Le vignette non sono incluse.
#'
#' @param da,a Vettori con `lat` e `lng`.
#' @return Lista con `carburante`, `pedaggi`, `km`, `durata_min`, `percorso`.
costo_tratta_auto <- function(da, a) {
  dati <- michelin_graphql(
    "SearchItinerary",
    "query SearchItinerary($input: SearchItineraryInput!) {
       searchItinerary(input: $input) {
         __typename
         ... on SearchItinerarySuccessResult {
           routes {
             summary
             duration
             routeDistance { value unit }
             costs {
               fuel { amount }
               tolls { amount }
             }
           }
         }
       }
     }",
    list(
      input = list(
        coordinates = list(
          list(lat = unname(da[["lat"]]), lng = unname(da[["lng"]])),
          list(lat = unname(a[["lat"]]), lng = unname(a[["lng"]]))
        ),
        constraint = "NONE",
        distanceSystem = "METRIC",
        mode = "CAR",
        device = "DESKTOP",
        currency = "eur"
      )
    )
  )
  rotte <- dati$searchItinerary$routes
  if (length(rotte) == 0) {
    stop("ViaMichelin non ha trovato un percorso.", call. = FALSE)
  }
  r <- rotte[[1]]
  list(
    carburante = r$costs$fuel$amount %||% 0,
    pedaggi = r$costs$tolls$amount %||% 0,
    km = r$routeDistance$value,
    durata_min = round(r$duration / 60000),
    percorso = r$summary
  )
}
