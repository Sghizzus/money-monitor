# Isolamento tra utenti: dati di prova creati in una transazione con rollback.

test_that("un utente non vede ne' modifica i dati di un altro", {
  DBI::dbBegin(con)
  withr::defer(DBI::dbRollback(con))

  q1 <- function(sql, ...) {
    p <- list(...)
    if (length(p) == 0) DBI::dbGetQuery(con, sql) else DBI::dbGetQuery(con, sql, params = p)
  }
  ex <- function(sql, ...) {
    p <- list(...)
    if (length(p) == 0) DBI::dbExecute(con, sql) else DBI::dbExecute(con, sql, params = p)
  }

  a <- q1("INSERT INTO utenti (tid, sub) VALUES ('t-iso', 'a') RETURNING id")$id
  b <- q1("INSERT INTO utenti (tid, sub) VALUES ('t-iso', 'b') RETURNING id")$id

  # Conto di A, conto in comune (A e B)
  ex("INSERT INTO conti (account_uid) VALUES ('iso-a'), ('iso-c')")
  ex("INSERT INTO conti_utenti VALUES ('iso-a', $1), ('iso-c', $1), ('iso-c', $2)", a, b)
  mov <- function(conto, chiave, importo) {
    q1(
      "INSERT INTO movimenti (account_uid, dedup_key, credit_debit_indicator, amount, booking_date, movimento, raw)
       VALUES ($1, $2, 'DBIT', $3, current_date, 'prova', '{}'::jsonb) RETURNING id",
      conto, chiave, importo
    )$id
  }
  m_a <- mov("iso-a", "k1", 10)
  m_c <- mov("iso-c", "k2", 20)
  ex("INSERT INTO saldi (account_uid, balance_type, amount) VALUES ('iso-a', 'CLBD', 100)")

  bud_a <- q1("INSERT INTO budgets (nome, ordine, tipo, valore, utente_id) VALUES ('Bud-a', 1, 'fisso', 5, $1) RETURNING id", a)$id
  via_a <- q1("INSERT INTO viaggi (nome, utente_id) VALUES ('Viaggio-a', $1) RETURNING id", a)$id
  ex("INSERT INTO viaggi_preventivi (viaggio_id, voce, importo) VALUES ($1, 'Volo', 50)", via_a)

  ids <- function(u) sort(pull(movimenti_utente(con, u), id))
  expect_equal(ids(a), sort(c(m_a, m_c)))
  expect_equal(ids(b), m_c)

  # Saldi e conti
  expect_equal(nrow(saldi_utente(con, a) |> collect()), 1)
  expect_equal(nrow(saldi_utente(con, b) |> collect()), 0)
  expect_equal(nrow(saldo_giornaliero(con, b)), 0)

  # Budget e viaggi
  expect_equal(nrow(budgets_utente(con, a) |> collect()), 1)
  expect_equal(nrow(budgets_utente(con, b) |> collect()), 0)
  expect_equal(viaggi_riepilogo(con, a, saldo = 0)$nome, "Viaggio-a")
  expect_equal(nrow(viaggi_riepilogo(con, b, saldo = 0)), 0)
  expect_false(viaggio_di_utente(con, b, via_a))

  # Annotazioni separate sul conto in comune
  expect_equal(annota_ignora(con, a, m_c, TRUE), 1)
  expect_true(movimenti_utente(con, a) |> filter(id == !!m_c) |> pull(ignora))
  expect_false(movimenti_utente(con, b) |> filter(id == !!m_c) |> pull(ignora))

  # B non puo' annotare il movimento di A, ne' usare il budget o il viaggio di A
  expect_equal(annota_ignora(con, b, m_a, TRUE), 0)
  expect_false(movimenti_utente(con, a) |> filter(id == !!m_a) |> pull(ignora))
  expect_equal(annota_assegnazione(con, b, m_c, bud_a, NA), 0)
  expect_equal(annota_assegnazione(con, b, m_c, NA, via_a), 0)
  expect_equal(annota_assegnazione(con, a, m_c, bud_a, NA), 1)
  expect_true(is.na(movimenti_utente(con, b) |> filter(id == !!m_c) |> pull(budget_id)))
  expect_equal(associa_spesa_voce(con, b, "Conto", m_a, "Volo"), 0)

  # Preventivo e stato del viaggio di A: B non ci arriva
  expect_equal(rimuovi_voce_preventivo(con, b, via_a, "Volo"), 0)
  cambia_stato_viaggio(con, b, via_a, "terminato")
  expect_equal(q1("SELECT stato FROM viaggi WHERE id = $1", via_a)$stato, "pianificazione")
  expect_equal(nrow(spese_per_voce(con, b, via_a)), 0)

  # Impostazioni
  imposta(con, a, "prova", "1")
  expect_equal(impostazione(con, a, "prova"), "1")
  expect_true(is.na(impostazione(con, b, "prova")))
  expect_equal(iban_stipendio(con, b), "")

  # Utente non valido
  expect_error(movimenti_utente(con, NA))
  expect_error(sql_movimenti_utente(c(1, 2)))
})
