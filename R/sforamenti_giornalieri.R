#' Giorni del mese corrente in cui il budget giornaliero e' stato sforato
#'
#' Per ogni giorno del mese (fino a oggi) calcola la soglia giornaliera con la
#' stessa logica di [budget_giornaliero()] (pesi per giorno, ricalibrati sulle
#' spese dei giorni precedenti) e la confronta con le spese correnti del giorno,
#' cioe' le uscite senza budget e non ignorate.
#'
#' Nei giorni di sforamento i movimenti "responsabili" si individuano
#' ordinandoli dal piu' piccolo al piu' grande, facendo la somma cumulata e
#' tenendo quelli per cui la cumulata supera la soglia del giorno.
#'
#' @param con Connessione al database.
#' @param utente Id dell'utente proprietario dei dati.
#' @param mese Primo giorno del mese da analizzare (NULL = mese corrente). Per i
#'   mesi passati si usano la configurazione storicizzata e lo stipendio
#'   effettivo del mese, come nella ripartizione del tab Budget.
#' @return Lista con `giorni` (una riga per giorno sforato: data, speso, soglia,
#'   eccesso) e `movimenti` (movimenti responsabili: data, movimento, importo).
sforamenti_giornalieri <- function(con, utente, mese = NULL) {
  cache_calcolo(
    utente,
    list("sforamenti_giornalieri", mese %||% "corrente", today()),
    sforamenti_giornalieri_calcola(con, utente, mese)
  )
}

sforamenti_giornalieri_calcola <- function(con, utente, mese = NULL) {
  periodo <- periodo_attuale(con)
  corrente <- is.null(mese) || as.Date(mese) == as.Date(periodo$da)

  if (corrente) {
    da <- periodo$da
    a <- periodo$a
    guadagni <- guadagni_del_mese(con, utente, solo_stipendio = FALSE)
    stipendio <- guadagni_del_mese(con, utente)
    budgets_df <- budgets_utente(con, utente) |> filter(attivo) |> collect()
  } else {
    da <- as.Date(mese)
    a <- as.Date(da %m+% months(1))
    guadagni <- sum(stipendi_per_mese(con, utente, da, a)$tot)
    stipendio <- guadagni
    budgets_df <- budgets_storico_utente(con, utente) |>
      filter(mese == !!da, attivo) |>
      transmute(
        id = budget_id,
        nome,
        ordine,
        tipo,
        valore,
        accantonamento,
        attivo,
        extra
      ) |>
      arrange(ordine) |>
      collect()
    # Mese passato senza budget configurati: nessuna soglia, nessuno sforamento
    if (nrow(budgets_df) == 0) {
      return(list(
        giorni = tibble(
          data = as.Date(character()),
          speso = numeric(),
          soglia = numeric(),
          eccesso = numeric()
        ),
        movimenti = tibble(
          data = as.Date(character()),
          movimento = character(),
          importo = numeric()
        )
      ))
    }
  }
  calc <- calcola_budgets(guadagni, stipendio, budgets_df)
  budget <- if (nrow(calc) == 0) guadagni else last(calc$residuo_dopo)

  n <- as.integer(a - da)
  oggi <- if (corrente) as.integer(today() - da) + 1L else n

  spese <- movimenti_utente(con, utente) |>
    filter(
      data_movimento >= !!da,
      data_movimento < !!(if (corrente) today() + 1 else a),
      importo < 0,
      !ignora,
      is.na(budget_id),
      is.na(viaggio_id)
    ) |>
    select(id, data_movimento, movimento, importo) |>
    collect() |>
    anti_join(
      rimborsi_abbinati(con, utente, da, if (corrente) NULL else a),
      by = "id"
    ) |>
    mutate(
      spesa = -importo,
      giorno = as.integer(data_movimento - da) + 1L
    )

  x <- numeric(n)
  per_giorno <- spese |> group_by(giorno) |> summarise(tot = sum(spesa))
  x[per_giorno$giorno] <- per_giorno$tot

  # Soglia del giorno d: budget residuo dopo le spese dei giorni precedenti
  weights <- c(3, 4, rep(5, n - 4), 4, 3)
  d <- seq_len(n)
  prima <- c(0, cumsum(x))[d]
  soglia <- pmax(weights * (budget - prima) / (n + 1 - pmax(d - 1, 1)), 0)

  giorni <- tibble(
    giorno = d,
    data = da + d - 1,
    speso = x,
    soglia = soglia,
    eccesso = x - soglia
  ) |>
    filter(giorno <= oggi, speso > soglia)

  movimenti <- spese |>
    inner_join(select(giorni, giorno, soglia), by = "giorno") |>
    arrange(giorno, spesa, id) |>
    group_by(giorno) |>
    mutate(cumulata = cumsum(spesa)) |>
    ungroup() |>
    filter(cumulata > soglia) |>
    select(data = data_movimento, movimento, importo = spesa)

  list(giorni = select(giorni, -giorno), movimenti = movimenti)
}

#' Tutti i giorni con budget giornaliero sforato
#'
#' Applica [sforamenti_giornalieri()] a ogni mese per cui esiste una
#' configurazione storicizzata (`budgets_storico`).
#'
#' @param con Connessione al database.
#' @param utente Id dell'utente proprietario dei dati.
#' @return Vettore di date.
giorni_sforati <- function(con, utente) {
  mesi <- budgets_storico_utente(con, utente) |>
    distinct(mese) |>
    pull(mese) |>
    as.Date()
  mesi |>
    lapply(\(m) sforamenti_giornalieri(con, utente, m)$giorni$data) |>
    (\(x) do.call(c, c(list(as.Date(character())), x)))()
}
