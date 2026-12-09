#' Calcola l'importo di ciascun budget dati i guadagni del mese
#'
#' Applica sequenzialmente i budget configurati. Ogni budget puo' ridurre
#' il residuo disponibile per i successivi (in base al campo \code{ordine}),
#' tranne quelli "extra" (\code{extra = TRUE}): hanno un importo proprio ma non
#' riducono il residuo, quindi non erodono la disponibilita' del mese.
#'
#' @param guadagni Numeric. Guadagni lordi del mese.
#' @param stipendio Numeric. Stipendio del mese (base dei budget percentuali).
#' @param budgets_df Data frame con colonne: id, nome, ordine, tipo, valore,
#'   accantonamento e, opzionale, extra.
#'   \code{tipo} puo' essere:
#'   \describe{
#'     \item{"fisso"}{Importo fisso in euro}
#'     \item{"perc_guadagni"}{Percentuale dei guadagni lordi}
#'     \item{"perc_residuo"}{Percentuale del residuo dopo i budget precedenti}
#'     \item{"perc_saldo"}{Percentuale del saldo a inizio mese}
#'   }
#' @param saldo Numeric. Saldo del conto a inizio mese (per \code{perc_saldo});
#'   se \code{NA} questi budget valgono 0.
#'
#' @return Il data frame di input ordinato per \code{ordine}, con colonne aggiuntive:
#'   \describe{
#'     \item{importo_calcolato}{Importo allocato per questo budget (euro)}
#'     \item{residuo_dopo}{Residuo spendibile dopo aver detratto questo budget}
#'   }

calcola_budgets <- function(guadagni, stipendio, budgets_df, saldo = NA_real_) {
  df <- arrange(budgets_df, ordine)
  if (!"extra" %in% names(df)) {
    df$extra <- FALSE
  }

  valido <- !(is.na(guadagni) || guadagni <= 0)
  residuo <- if (valido) stipendio else 0
  base_stipendio <- if (valido) stipendio else 0
  importi <- numeric(nrow(df))

  for (i in seq_len(nrow(df))) {
    imp <- switch(
      df$tipo[i],
      "fisso" = df$valore[i],
      "perc_guadagni" = base_stipendio * df$valore[i] / 100,
      "perc_residuo" = residuo * df$valore[i] / 100,
      "perc_saldo" = coalesce(saldo, 0) * df$valore[i] / 100,
      0
    )
    if (df$extra[i]) {
      importi[i] <- max(0, imp)
    } else {
      imp <- max(0, min(imp, residuo))
      importi[i] <- imp
      residuo <- residuo - imp
    }
  }

  mutate(
    df,
    importo_calcolato = importi,
    residuo_dopo = if (valido) {
      guadagni - cumsum(importi * !extra)
    } else {
      coalesce(guadagni, 0)
    }
  )
}
