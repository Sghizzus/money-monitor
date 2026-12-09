#' Copia la configurazione attuale dei budget nello snapshot del mese corrente
#'
#' `budgets` e' la configurazione attuale; `budgets_storico` ne tiene uno
#' snapshot per mese. Questa funzione lavora solo sul mese corrente; i mesi
#' precedenti non vengono mai toccati. Va chiamata dopo ogni modifica ai budget
#' e all'avvio dell'app.
#'
#' Alla generazione dello snapshot di un mese nuovo (nessuna riga per quel
#' mese), i budget con `auto_consuntivo` ricevono come `valore` la media delle
#' spese effettive degli ultimi 3 mesi ([consuntivo_medio()]). Il valore puo'
#' poi essere modificato a mano per il resto del mese: lo snapshot lo segue ma
#' non viene ricalcolato fino al mese successivo.
#'
#' @param con Connessione al database (DBI o pool).
#' @return Invisibile, `NULL`.
sincronizza_budgets_storico <- function(con) {
  mese <- as.Date(floor_date(today(), "month"))

  esiste <- dbGetQuery(
    con,
    "SELECT COUNT(*) AS n FROM budgets_storico WHERE mese = $1::date",
    params = list(format(mese))
  )$n > 0

  if (!esiste) {
    auto <- dbGetQuery(
      con,
      "SELECT id FROM budgets WHERE attivo AND auto_consuntivo"
    )$id
    if (length(auto) > 0) {
      valori <- consuntivo_medio(con, auto, mese)
      for (i in seq_along(auto)) {
        dbExecute(
          con,
          "UPDATE budgets SET tipo = 'fisso', valore = $1 WHERE id = $2",
          params = list(valori[i], auto[i])
        )
      }
    }
  }

  dbExecute(
    con,
    "INSERT INTO budgets_storico
       (mese, budget_id, nome, ordine, tipo, valore, accantonamento, attivo,
        auto_consuntivo, extra)
     SELECT $1::date, id, nome, ordine, tipo, valore, accantonamento, attivo,
            auto_consuntivo, extra
     FROM budgets
     ON CONFLICT (mese, budget_id) DO UPDATE SET
       nome = EXCLUDED.nome,
       ordine = EXCLUDED.ordine,
       tipo = EXCLUDED.tipo,
       valore = EXCLUDED.valore,
       accantonamento = EXCLUDED.accantonamento,
       attivo = EXCLUDED.attivo,
       auto_consuntivo = EXCLUDED.auto_consuntivo,
       extra = EXCLUDED.extra",
    params = list(format(mese))
  )
  # Budget eliminati definitivamente dalla tabella: via dal mese corrente
  dbExecute(
    con,
    "DELETE FROM budgets_storico
     WHERE mese = $1::date AND budget_id NOT IN (SELECT id FROM budgets)",
    params = list(format(mese))
  )
  invisible(NULL)
}
