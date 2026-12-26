#' Spese e rimborsi che si compensano
#'
#' Tra i movimenti non ignorati e senza budget del periodo, abbina ogni uscita
#' a un'entrata dello stesso importo avvenuta entro `giorni_max` giorni (un
#' rimborso). Le coppie si compensano e non vanno contate come spesa corrente.
#' L'abbinamento e' uno a uno: con piu' movimenti uguali si accoppiano in ordine
#' di data.
#'
#' @param con Connessione al database.
#' @param utente Id dell'utente proprietario dei dati.
#' @param da,a Periodo (`a` escluso); se `a` e' NULL arriva a oggi compreso.
#' @param giorni_max Distanza massima in giorni tra spesa e rimborso.
#' @return Tibble con `id`, `data_movimento`, `importo` delle uscite e delle
#'   entrate abbinate (entrambi i lati della coppia).
rimborsi_abbinati <- function(con, utente, da, a = NULL, giorni_max = 7L) {
  movs <- movimenti_cache(con, utente) |>
    filter(
      data_movimento >= !!da,
      !ignora,
      is.na(budget_id),
      is.na(viaggio_id)
    ) |>
    select(id, data_movimento, importo)
  movs <- if (is.null(a)) {
    filter(movs, data_movimento <= today())
  } else {
    filter(movs, data_movimento < !!a)
  }
  movs <- arrange(movs, data_movimento, id)

  abbinati <- list()
  for (imp in unique(abs(movs$importo))) {
    uscite <- filter(movs, importo == -imp)
    entrate <- filter(movs, importo == imp)
    usate <- logical(nrow(entrate))
    for (i in seq_len(nrow(uscite))) {
      ok <- which(
        !usate &
          abs(as.integer(entrate$data_movimento - uscite$data_movimento[i])) <=
            giorni_max
      )
      if (length(ok) > 0) {
        usate[ok[1]] <- TRUE
        abbinati[[length(abbinati) + 1]] <- bind_rows(
          uscite[i, ],
          entrate[ok[1], ]
        )
      }
    }
  }
  bind_rows(movs[0, ], abbinati)
}
