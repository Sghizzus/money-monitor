# Funzioni di presentazione di voli e date del viaggio (usate dai server).

#' Ora (HH:MM) da un orario di Google Voli
#'
#' @param x Stringa `"%Y-%m-%d %H:%M"` restituita da SerpApi.
#' @return Stringa `HH:MM`.
hhmm <- function(x) {
  format(as.POSIXct(x, format = "%Y-%m-%d %H:%M", tz = "UTC"), "%H:%M")
}

#' Descrizione del numero di scali
#'
#' @param n Numero di scali.
#' @return `"Diretto"`, `"1 scalo"` o `"n scali"`.
descrizione_scali <- function(n) {
  if (n == 0) {
    "Diretto"
  } else if (n == 1) {
    "1 scalo"
  } else {
    paste(n, "scali")
  }
}

#' Testo delle date di un viaggio
#'
#' @param andata Data di andata (`Date`).
#' @param ritorno Data di ritorno (`Date`), `NA` per la sola andata.
#' @return Stringa tipo `"Andata 30/12/2026 · Ritorno 02/01/2027"`.
testo_date <- function(andata, ritorno) {
  paste0(
    "Andata ",
    format(andata, "%d/%m/%Y"),
    if (!is.na(ritorno)) {
      paste0(" \u00b7 Ritorno ", format(ritorno, "%d/%m/%Y"))
    }
  )
}

#' Una tratta di volo in una riga
#'
#' Esempio: `"MXP 06:30 -> LGW 07:50 · Ryanair · Diretto"`.
#'
#' @param r Riga di un tibble di voli (`origine`, `destinazione`, `partenza`,
#'   `arrivo`, `compagnie`, `scali`).
#' @param data Data della tratta (`Date`).
#' @return Stringa.
testo_tratta <- function(r, data) {
  paste(
    paste0(
      r$origine,
      " ",
      format(data, "%d/%m"),
      " ",
      hhmm(r$partenza),
      " \u2192 ",
      r$destinazione,
      " ",
      hhmm(r$arrivo)
    ),
    r$compagnie,
    descrizione_scali(r$scali),
    sep = " \u00b7 "
  )
}

#' Scheda di un volo proposto
#'
#' Mostra la tratta, il prezzo e un pulsante che al clic imposta l'input
#' Shiny `azione` al valore `k`.
#'
#' @param r Riga del volo (vedi [testo_tratta()]) con `prezzo`.
#' @param k Indice del volo nella tabella dei risultati.
#' @param azione Nome dell'input Shiny da impostare al clic.
#' @param bottone Etichetta del pulsante.
#' @param data_txt Testo con la data della tratta.
#' @param prezzo_txt Testo sotto il prezzo.
#' @param badge Contenuto opzionale mostrato come badge.
#' @param evidenzia Se `TRUE`, evidenzia la scheda col bordo verde.
#' @return Un [htmltools::div()].
scheda_volo <- function(
  r,
  k,
  azione,
  bottone,
  data_txt,
  prezzo_txt,
  badge = NULL,
  evidenzia = FALSE
) {
  div(
    class = paste(
      "border rounded p-3 mb-2 d-flex align-items-center gap-3",
      if (evidenzia) "border-success"
    ),
    if (!is.na(r$logo)) {
      tags$img(
        src = r$logo,
        alt = r$compagnie,
        width = 36,
        height = 36,
        style = "object-fit: contain;"
      )
    },
    div(
      class = "flex-grow-1",
      div(
        class = "fw-semibold",
        r$compagnie,
        if (!is.null(badge)) {
          span(class = "badge text-bg-success ms-2", badge)
        }
      ),
      div(
        paste0(
          r$origine,
          " ",
          hhmm(r$partenza),
          "  \u2192  ",
          r$destinazione,
          " ",
          hhmm(r$arrivo)
        )
      ),
      div(
        class = "small text-muted",
        paste(
          sprintf("%dh %02dm", r$durata_min %/% 60, r$durata_min %% 60),
          descrizione_scali(r$scali),
          sep = " \u00b7 "
        )
      ),
      div(class = "small text-muted", data_txt)
    ),
    div(
      class = "text-end",
      div(class = "fs-4 fw-bold lh-1", fmt_eur(r$prezzo)),
      div(class = "small text-muted mb-2", prezzo_txt),
      tags$button(
        type = "button",
        class = "btn btn-sm btn-primary",
        onclick = sprintf(
          "Shiny.setInputValue('%s', %d, {priority: 'event'})",
          azione,
          k
        ),
        bottone
      )
    )
  )
}

