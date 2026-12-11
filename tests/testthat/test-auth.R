chiave <- "chiave-di-prova"

test_that("state valido, scaduto, alterato e con prefisso sbagliato", {
  ora <- Sys.time()
  s <- auth_state(ora, chiave)
  expect_true(auth_state_valido(s, ora + 5, chiave))
  expect_false(auth_state_valido(s, ora + AUTH_STATE_SCADENZA + 5, chiave))
  expect_false(auth_state_valido(s, ora - 60, chiave))
  expect_false(auth_state_valido(s, ora + 5, "altra-chiave"))

  alterato <- sub("^ms:", "ms:9", s)
  expect_false(auth_state_valido(alterato, ora + 5, chiave))
  expect_false(auth_state_valido(sub("^ms:", "eb:", s), ora + 5, chiave))
  expect_false(auth_state_valido(NULL, ora, chiave))
  expect_false(auth_state_valido(NA_character_, ora, chiave))
  expect_false(auth_state_valido("ms:1.2", ora, chiave))
})

test_that("utente_da_claims crea, aggiorna e limita le registrazioni", {
  skip_if_not(DBI::dbExistsTable(con, "utenti"), "tabella utenti assente")
  DBI::dbBegin(con)
  withr::defer(DBI::dbRollback(con))

  claims <- list(
    tid = "tid-test",
    sub = "sub-test",
    name = "Prova",
    email = "p@x.it"
  )
  u <- utente_da_claims(con, claims)
  expect_true(u$nuovo)
  expect_equal(u$stato, "onboarding")

  u2 <- utente_da_claims(con, modifyList(claims, list(name = "Nuovo nome")))
  expect_false(u2$nuovo)
  expect_equal(u2$id, u$id)
  expect_equal(
    DBI::dbGetQuery(
      con,
      "SELECT nome FROM utenti WHERE id = $1",
      params = list(u$id)
    )$nome,
    "Nuovo nome"
  )

  # Limite: con soglia 0 un nuovo utente viene rifiutato, uno esistente no
  expect_null(utente_da_claims(con, list(tid = "tid-test", sub = "altro"), 0))
  expect_false(is.null(utente_da_claims(con, claims, 0)))

  expect_error(utente_da_claims(con, list(tid = "", sub = "x")), "identita")
})
