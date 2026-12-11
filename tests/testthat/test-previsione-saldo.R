test_that("saldo_previsto estrapola il trend e usa l'ultimo saldo per date passate", {
  saldi <- tibble::tibble(
    data = seq(as.Date("2026-01-01"), by = "day", length.out = 100),
    saldo = 1000 + 10 * seq_len(100)
  )
  expect_equal(saldo_previsto(saldi, as.Date("2026-02-01")), 2000)
  expect_equal(
    saldo_previsto(saldi, as.Date("2026-04-20")),
    2100,
    tolerance = 1e-6
  )
  expect_true(is.na(saldo_previsto(saldi, NA)))
})

test_that("budget_previsto applica la percentuale e non va sotto zero", {
  saldi <- tibble::tibble(
    data = seq(as.Date("2026-01-01"), by = "day", length.out = 100),
    saldo = 1000 + 10 * seq_len(100)
  )
  b <- budget_previsto(saldi, as.Date("2026-04-20") + 10, 50)
  expect_true(b$previsione)
  expect_equal(b$budget, b$saldo / 2)
  saldi$saldo <- 1000 - 10 * seq_len(100)
  expect_equal(
    budget_previsto(saldi, as.Date("2026-04-20") + 200, 50)$budget,
    0
  )
})
