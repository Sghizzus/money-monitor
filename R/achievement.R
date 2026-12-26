#' Esito mensile del rispetto del budget giornaliero
#'
#' Per ogni mese da quello del primo movimento a quello corrente:
#' - `"rispettato"`: budget configurato, nessun giorno sforato e nessun budget
#'   extra (es. regali) oltre l'importo previsto;
#' - `"sforato"`: budget configurato e almeno un giorno sforato o un budget
#'   extra superato;
#' - `"nd"`: nessun budget configurato (righe assenti in `budgets_storico`),
#'   dati insufficienti per giudicare.
#' Il mese corrente e' giudicato sui giorni trascorsi finora (`in_corso`).
#'
#' @param con Connessione al database.
#' @param utente Id dell'utente proprietario dei dati.
#' @return Tibble con `mese` (Date), `stato`, `giorni_sforati` (intero),
#'   `extra_sforati` (intero) e `in_corso` (logico), dal mese piu' recente al piu' vecchio.
achievement_mesi <- function(con, utente) {
  primo <- suppressWarnings(min(
    movimenti_cache(con, utente)$data_movimento,
    na.rm = TRUE
  )) |>
    as.Date()
  if (is.na(primo) || is.infinite(primo)) {
    return(tibble(
      mese = as.Date(character()),
      stato = character(),
      giorni_sforati = integer(),
      extra_sforati = integer(),
      in_corso = logical()
    ))
  }
  corrente <- as.Date(floor_date(today(), "month"))
  mesi <- seq(as.Date(floor_date(primo, "month")), corrente, by = "month")

  con_budget <- budgets_storico_utente(con, utente) |>
    filter(attivo) |>
    distinct(mese) |>
    pull(mese) |>
    as.Date()

  tibble(mese = mesi) |>
    mutate(
      giorni_sforati = vapply(
        mese,
        \(m) {
          if (m %in% con_budget) {
            nrow(sforamenti_giornalieri(con, utente, m)$giorni)
          } else {
            NA_integer_
          }
        },
        integer(1)
      ),
      extra_sforati = vapply(
        mese,
        \(m) {
          if (m %in% con_budget) extra_sforati(con, utente, m) else NA_integer_
        },
        integer(1)
      ),
      stato = case_when(
        is.na(giorni_sforati) ~ "nd",
        giorni_sforati == 0 & extra_sforati == 0 ~ "rispettato",
        .default = "sforato"
      ),
      in_corso = mese == corrente
    ) |>
    arrange(desc(mese))
}
