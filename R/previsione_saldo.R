#' Saldo previsto a una data futura
#'
#' Stima il trend del saldo con una regressione quadratica sul tempo, adattata
#' sull'ultima parte (default tre quarti) dei saldi giornalieri, e la
#' estrapola alla data richiesta. Piu' la data e' lontana, piu' la previsione
#' e' grossolana. Non c'e' componente stagionale.
#'
#' Per date fino a oggi si restituisce l'ultimo saldo osservato.
#'
#' @param saldi Data frame con `data` e `saldo` (vedi [saldo_giornaliero()]).
#' @param data Data (Date) a cui prevedere il saldo.
#' @param prop Quota finale del dataset usata per adattare il modello.
#' @return Numero, oppure `NA` se la data manca o i dati sono insufficienti.
saldo_previsto <- function(saldi, data, prop = 0.75) {
  if (length(data) != 1 || is.na(data)) {
    return(NA_real_)
  }
  data <- as.Date(data)
  ultimo <- saldi$saldo[which.max(saldi$data)]
  if (data <= max(saldi$data)) {
    return(ultimo)
  }
  dati <- slice_max(saldi, data, prop = prop)
  if (nrow(dati) < 10) {
    return(NA_real_)
  }
  mod <- lm(saldo ~ poly(as.numeric(data), 2), data = dati)
  as.numeric(predict(mod, newdata = data.frame(data = as.numeric(data))))
}

#' Budget previsto per un viaggio
#'
#' [perc_viaggi()]% del [saldo_previsto()] alla data di partenza, piu' le spese
#' gia' sostenute per il viaggio (altrimenti il budget verrebbe ridotto per una
#' spesa che ha gia' lasciato il conto). Mai negativo.
#'
#' @param saldi Saldi giornalieri (vedi [saldo_giornaliero()]).
#' @param data_partenza Data di partenza (Date). Se manca si usa il saldo attuale.
#' @param perc Percentuale del saldo destinata al viaggio.
#' @param speso Spese effettive gia' sostenute per il viaggio (movimenti e spese manuali).
#' @return Lista con `budget`, `saldo` (saldo previsto, senza le spese del
#'   viaggio), `speso` e `previsione` (logico: `TRUE` se il saldo e'
#'   estrapolato, `FALSE` se e' quello attuale).
budget_previsto <- function(saldi, data_partenza, perc, speso = 0) {
  # Senza saldi (utente senza conti collegati) il budget e' zero
  if (nrow(saldi) == 0) {
    return(list(budget = 0, saldo = 0, speso = speso, previsione = FALSE))
  }
  previsione <- !is.na(data_partenza) &&
    as.Date(data_partenza) > max(saldi$data)
  saldo <- saldo_previsto(saldi, data_partenza)
  if (is.na(saldo)) {
    saldo <- saldi$saldo[which.max(saldi$data)]
    previsione <- FALSE
  }
  list(
    budget = max(0, (saldo + speso) * perc / 100),
    saldo = saldo,
    speso = speso,
    previsione = previsione
  )
}
