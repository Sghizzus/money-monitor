#' Aeroporti di partenza
#'
#' Fissi: MXP, LIN, BGY (Milano), VRN, VCE, BLQ, TRN.
aeroporti_partenza <- c("MXP", "LIN", "BGY", "VRN", "VCE", "BLQ", "TRN")

#' Riconosce una destinazione scritta a parole (es. "Londra")
#'
#' Se `testo` e' gia' un codice IATA di 3 lettere lo restituisce com'e' (nessuna
#' chiamata). Altrimenti interroga l'autocompletamento di Google Voli tramite
#' SerpApi e prende la prima citta' suggerita: **consuma 1 ricerca** del piano.
#'
#' @param testo Nome della citta' o codice IATA.
#' @param api_key Chiave SerpApi.
#' @return Lista con `nome` (da mostrare) e `id` (da passare a [cerca_voli()]:
#'   codice IATA o id Google della citta'); `NULL` se non riconosciuta.
risolvi_destinazione <- function(testo, api_key = Sys.getenv("SERPAPI_KEY")) {
  testo <- trimws(testo)
  if (grepl("^[A-Za-z]{3}$", testo)) {
    return(list(nome = toupper(testo), id = toupper(testo)))
  }
  if (!nzchar(api_key)) {
    stop("SERPAPI_KEY non impostata (vedi .Renviron).", call. = FALSE)
  }
  risposta <- httr2::request("https://serpapi.com/search.json") |>
    httr2::req_url_query(
      engine = "google_flights_autocomplete",
      q = testo,
      exclude_regions = "true",
      hl = "it",
      gl = "it",
      api_key = api_key
    ) |>
    httr2::req_perform() |>
    httr2::resp_body_json()
  citta <- purrr::keep(risposta$suggestions, \(s) identical(s$type, "city"))
  if (length(citta) == 0) {
    return(NULL)
  }
  list(nome = citta[[1]]$name, id = citta[[1]]$id)
}

# Richiesta SerpApi per una singola combinazione di date
richiesta_voli <- function(
  destinazione,
  data_andata,
  data_ritorno,
  passeggeri,
  api_key,
  extra = list()
) {
  destinazione <- trimws(destinazione)
  if (grepl("^[A-Za-z]{3}$", destinazione)) {
    destinazione <- toupper(destinazione)
  }
  solo_andata <- is.null(data_ritorno) || is.na(data_ritorno)
  httr2::request("https://serpapi.com/search.json") |>
    httr2::req_url_query(
      engine = "google_flights",
      departure_id = paste(aeroporti_partenza, collapse = ","),
      arrival_id = destinazione,
      outbound_date = format(as.Date(data_andata)),
      return_date = if (!solo_andata) format(as.Date(data_ritorno)),
      type = if (solo_andata) 2 else 1,
      adults = passeggeri,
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

voli_vuoti <- function() {
  tibble::tibble(
    prezzo = numeric(),
    origine = character(),
    destinazione = character(),
    partenza = character(),
    arrivo = character(),
    compagnie = character(),
    logo = character(),
    scali = integer(),
    durata_min = integer(),
    data_andata = as.Date(character()),
    data_ritorno = as.Date(character()),
    link = character(),
    token = character()
  )
}

# Converte la risposta JSON di SerpApi in un tibble di offerte
leggi_offerte <- function(risposta, data_andata, data_ritorno) {
  if (!is.null(risposta$error)) {
    if (grepl("hasn't returned any results", risposta$error, fixed = TRUE)) {
      return(voli_vuoti())
    }
    stop(risposta$error, call. = FALSE)
  }
  offerte <- c(risposta$best_flights, risposta$other_flights)
  if (length(offerte) == 0) {
    return(voli_vuoti())
  }
  link <- risposta$search_metadata$google_flights_url %||% NA_character_
  purrr::map(offerte, \(o) {
    tratte <- o$flights
    tibble::tibble(
      prezzo = as.numeric(o$price %||% NA),
      origine = tratte[[1]]$departure_airport$id,
      destinazione = tratte[[length(tratte)]]$arrival_airport$id,
      partenza = tratte[[1]]$departure_airport$time,
      arrivo = tratte[[length(tratte)]]$arrival_airport$time,
      compagnie = paste(
        unique(purrr::map_chr(tratte, \(t) t$airline %||% "?")),
        collapse = ", "
      ),
      logo = o$airline_logo %||% tratte[[1]]$airline_logo %||% NA_character_,
      scali = length(tratte) - 1L,
      durata_min = as.integer(o$total_duration %||% NA),
      data_andata = as.Date(data_andata),
      data_ritorno = as.Date(data_ritorno),
      link = link,
      # departure_token: da usare per cercare il ritorno; booking_token: per
      # la sola andata e per i voli di ritorno (itinerario completo)
      token = o$departure_token %||% o$booking_token %||% NA_character_
    )
  }) |>
    purrr::list_rbind() |>
    dplyr::filter(!is.na(prezzo)) |>
    dplyr::arrange(prezzo)
}

#' Cerca i voli piu' economici su Google Voli (tramite SerpApi)
#'
#' Una sola chiamata (= una ricerca del piano SerpApi) interroga tutti gli
#' [aeroporti_partenza] insieme, come la ricerca multi-aeroporto di Google Voli.
#' La chiave API si legge da `SERPAPI_KEY`.
#'
#' @param destinazione Codice IATA o id Google della citta' di arrivo (vedi
#'   [risolvi_destinazione()]).
#' @param data_andata Data di andata (`Date` o stringa `YYYY-MM-DD`).
#' @param data_ritorno Data di ritorno; `NULL` o `NA` per sola andata.
#' @param passeggeri Numero di adulti (default 1). Il prezzo restituito da
#'   Google e' il totale per tutti i passeggeri.
#' @param api_key Chiave SerpApi.
#'
#' @return Tibble ordinato per prezzo crescente, con `prezzo` (EUR, andata e
#'   ritorno), `origine`, `destinazione`, `partenza`, `arrivo`, `compagnie`,
#'   `logo`, `scali`, `durata_min` (volo di andata), `data_andata`,
#'   `data_ritorno`, `link` (pagina Google Voli per proseguire con la
#'   prenotazione). Vuoto se non ci sono risultati.
cerca_voli <- function(
  destinazione,
  data_andata,
  data_ritorno = NULL,
  passeggeri = 1,
  api_key = Sys.getenv("SERPAPI_KEY")
) {
  if (!nzchar(api_key)) {
    stop("SERPAPI_KEY non impostata (vedi .Renviron).", call. = FALSE)
  }
  stopifnot(nzchar(trimws(destinazione)), !is.na(data_andata))
  richiesta_voli(
    destinazione,
    data_andata,
    data_ritorno,
    passeggeri,
    api_key
  ) |>
    httr2::req_perform() |>
    httr2::resp_body_json() |>
    leggi_offerte(data_andata, data_ritorno %||% NA)
}

#' Cerca i voli anche spostando le date di qualche giorno
#'
#' Oltre alle date richieste prova ad anticipare/posticipare di 1..`giorni`
#' giorni l'andata (a ritorno fisso) e, se c'e' il ritorno, il ritorno (ad
#' andata fissa). Con `giorni = 2` sono 9 ricerche SerpApi (5 per la sola
#' andata), eseguite in parallelo. Le date nel passato o con ritorno non
#' successivo all'andata sono saltate.
#'
#' @inheritParams cerca_voli
#' @param giorni Massimo spostamento in giorni (default 2).
#' @return Come [cerca_voli()], piu' le colonne `base` (`TRUE` per le date
#'   richieste) e l'attributo `ricerche` (numero di ricerche eseguite).
cerca_voli_flessibile <- function(
  destinazione,
  data_andata,
  data_ritorno = NULL,
  passeggeri = 1,
  giorni = 2,
  api_key = Sys.getenv("SERPAPI_KEY")
) {
  if (!nzchar(api_key)) {
    stop("SERPAPI_KEY non impostata (vedi .Renviron).", call. = FALSE)
  }
  andata <- as.Date(data_andata)
  solo_andata <- is.null(data_ritorno) || is.na(data_ritorno)
  ritorno <- if (solo_andata) as.Date(NA) else as.Date(data_ritorno)
  spost <- setdiff(seq(-giorni, giorni), 0)

  combo <- dplyr::bind_rows(
    tibble::tibble(andata = andata, ritorno = ritorno, base = TRUE),
    tibble::tibble(andata = andata + spost, ritorno = ritorno, base = FALSE),
    if (!solo_andata) {
      tibble::tibble(andata = andata, ritorno = ritorno + spost, base = FALSE)
    }
  ) |>
    dplyr::filter(
      andata >= Sys.Date(),
      is.na(ritorno) | ritorno > andata
    )

  richieste <- purrr::map2(combo$andata, combo$ritorno, \(a, r) {
    richiesta_voli(destinazione, a, r, passeggeri, api_key)
  })
  risposte <- httr2::req_perform_parallel(
    richieste,
    on_error = "continue",
    max_active = 4,
    progress = FALSE
  )

  offerte <- purrr::pmap(
    list(risposte, combo$andata, combo$ritorno, combo$base),
    \(resp, a, r, base) {
      out <- tryCatch(
        leggi_offerte(httr2::resp_body_json(resp), a, r),
        error = \(e) e
      )
      if (inherits(out, "error")) {
        # Un errore sulle date richieste e' un errore vero; sulle varianti no
        if (base) {
          stop(conditionMessage(out), call. = FALSE)
        }
        out <- voli_vuoti()
      }
      dplyr::mutate(out, base = base)
    }
  ) |>
    purrr::list_rbind() |>
    dplyr::arrange(prezzo)
  attr(offerte, "ricerche") <- nrow(combo)
  offerte
}

#' Voli di ritorno dopo aver scelto il volo di andata
#'
#' Una ricerca SerpApi. Il prezzo di ciascun risultato e' il totale
#' andata + ritorno per l'andata scelta.
#'
#' @inheritParams cerca_voli
#' @param departure_token Token del volo di andata scelto (colonna `token`).
#' @return Come [cerca_voli()]: `origine`/`destinazione`, orari e compagnie
#'   sono quelli del volo di ritorno; `token` e' il `booking_token` per
#'   [link_itinerario()].
cerca_voli_ritorno <- function(
  destinazione,
  data_andata,
  data_ritorno,
  departure_token,
  passeggeri = 1,
  api_key = Sys.getenv("SERPAPI_KEY")
) {
  richiesta_voli(
    destinazione,
    data_andata,
    data_ritorno,
    passeggeri,
    api_key,
    extra = list(departure_token = departure_token)
  ) |>
    httr2::req_perform() |>
    httr2::resp_body_json() |>
    leggi_offerte(data_andata, data_ritorno)
}

#' Link Google Voli dell'itinerario completo scelto
#'
#' Una ricerca SerpApi. Restituisce la pagina Google Voli con andata e ritorno
#' gia' selezionati.
#'
#' @inheritParams cerca_voli
#' @param booking_token Token dell'itinerario (colonna `token` del volo di
#'   ritorno scelto, o del volo di andata per la sola andata).
#' @return Stringa con l'URL.
link_itinerario <- function(
  destinazione,
  data_andata,
  data_ritorno,
  booking_token,
  passeggeri = 1,
  api_key = Sys.getenv("SERPAPI_KEY")
) {
  risposta <- richiesta_voli(
    destinazione,
    data_andata,
    data_ritorno,
    passeggeri,
    api_key,
    extra = list(booking_token = booking_token)
  ) |>
    httr2::req_perform() |>
    httr2::resp_body_json()
  risposta$search_metadata$google_flights_url %||% NA_character_
}

#' Logger delle ricerche voli
logger_voli <- log4r::logger(
  threshold = "INFO",
  appenders = log4r::console_appender()
)

#' Scrive nel log le ricerche SerpApi rimaste (non consuma ricerche)
#'
#' @param contesto Testo che dice cosa e' appena stato fatto.
log_quota_voli <- function(contesto) {
  q <- tryCatch(voli_quota(), error = \(e) NULL)
  if (is.null(q)) {
    log4r::warn(logger_voli, paste0(contesto, ": quota SerpApi non leggibile"))
  } else {
    log4r::info(
      logger_voli,
      sprintf(
        "%s: ricerche SerpApi rimaste %s/%s",
        contesto,
        q$rimaste,
        q$totali
      )
    )
  }
  invisible(q)
}

#' Ricerche SerpApi rimaste questo mese
#'
#' Interroga l'endpoint account di SerpApi, che non consuma ricerche.
#'
#' @param api_key Chiave SerpApi.
#' @return Lista con `usate`, `totali`, `rimaste`.
voli_quota <- function(api_key = Sys.getenv("SERPAPI_KEY")) {
  a <- httr2::request("https://serpapi.com/account.json") |>
    httr2::req_url_query(api_key = api_key) |>
    httr2::req_perform() |>
    httr2::resp_body_json()
  list(
    usate = a$this_month_usage,
    totali = a$searches_per_month,
    rimaste = a$total_searches_left
  )
}
