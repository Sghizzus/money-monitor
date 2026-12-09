#' Saldo contabile a inizio mese
#'
#' Saldo a fine giornata del giorno precedente al primo del mese (vedi
#' [saldo_giornaliero()]); resta stabile per tutto il mese.
#'
#' @param con Connessione al database.
#' @param mese Primo giorno del mese.
#' @return Numero, `NA` se non ci sono dati per quel giorno.
saldo_inizio_mese <- function(con, mese) {
  giorno <- as.Date(mese) - 1
  s <- saldo_giornaliero(con, mesi = 120)
  if (!giorno %in% s$data) {
    return(NA_real_)
  }
  s$saldo[s$data == giorno]
}

#' Budget extra del mese: importo previsto e speso
#'
#' Per ogni budget extra (es. regali) attivo nel mese, in base alla
#' configurazione storicizzata, restituisce l'importo previsto e la spesa netta
#' assegnata nel mese.
#'
#' @param con Connessione al database.
#' @param mese Primo giorno del mese.
#' @return Tibble con `nome`, `allocato`, `speso` (una riga per budget extra).
extra_mese <- function(con, mese) {
  da <- as.Date(mese)
  a <- as.Date(da %m+% months(1))

  budgets_df <- tbl(con, "budgets_storico") |>
    filter(mese == !!da, attivo) |>
    transmute(id = budget_id, nome, ordine, tipo, valore, accantonamento, extra) |>
    arrange(ordine) |>
    collect()
  vuoto <- tibble(nome = character(), allocato = numeric(), speso = numeric())
  if (!any(budgets_df$extra)) {
    return(vuoto)
  }

  if (da == as.Date(floor_date(today(), "month"))) {
    guadagni <- guadagni_del_mese(con, solo_stipendio = FALSE)
    stipendio <- guadagni_del_mese(con)
  } else {
    guadagni <- sum(stipendi_per_mese(con, da, a)$tot)
    stipendio <- guadagni
  }
  calc <- calcola_budgets(
    guadagni,
    stipendio,
    budgets_df,
    saldo = saldo_inizio_mese(con, da)
  )

  spese <- dbGetQuery(
    con,
    "SELECT budget_id, SUM(-importo) AS speso
     FROM movimenti
     WHERE data_movimento >= $1::date AND data_movimento < $2::date
       AND NOT ignora AND budget_id IS NOT NULL
     GROUP BY budget_id",
    params = list(format(da), format(a))
  )

  calc |>
    filter(extra) |>
    left_join(spese, by = c("id" = "budget_id")) |>
    transmute(nome, allocato = importo_calcolato, speso = coalesce(speso, 0))
}

#' Budget extra sforati nel mese
#'
#' Conta i budget extra del mese le cui spese assegnate superano l'importo
#' previsto (vedi [extra_mese()]).
#'
#' @param con Connessione al database.
#' @param mese Primo giorno del mese.
#' @return Numero intero di budget extra sforati (0 se non ce ne sono).
extra_sforati <- function(con, mese) {
  extra_mese(con, mese) |>
    filter(speso > allocato + 0.005) |>
    nrow()
}
