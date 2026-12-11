# Ogni modulo viene avviato con testServer() e gli output vengono valutati:
# il test fallisce se un output solleva un errore.

viaggio_prova <- function() {
  v <- viaggi_riepilogo(con, utente)
  reactiveVal(v[1, ])
}

test_that("info_aggiornamento", {
  testServer(info_aggiornamento_server, args = list(con = con), {
    espandi(output$info)
  })
})

test_that("budgets_reattivi", {
  b <- budgets_reattivi(con, utente, refresh, budgets_refresh)
  expect_named(b, c("budgets_data", "budgets_config_data"), ignore.order = TRUE)
})

test_that("dashboard", {
  b <- budgets_reattivi(con, utente, refresh, budgets_refresh)
  testServer(
    dashboard_server,
    args = list(con = con,
      utente = utente, refresh = refresh, budgets_data = b$budgets_data),
    {
      for (o in c(
        "guadagni_label",
        "guadagni",
        "budget_spendibile",
        "budget_giorn",
        "grafico",
        "grafico_mensile",
        "tbl_sforamenti"
      )) {
        espandi(output[[o]])
      }
    }
  )
})

test_that("budget", {
  b <- budgets_reattivi(con, utente, refresh, budgets_refresh)
  testServer(
    budget_server,
    args = list(
      con = con,
      utente = utente,
      refresh = refresh,
      budgets_refresh = budgets_refresh,
      budgets_data = b$budgets_data,
      budgets_config_data = b$budgets_config_data,
      guadagni_rv = reactiveVal(0)
    ),
    {
      espandi(output$tbl_budget_mese)
      espandi(output$tbl_budget_config)
    }
  )
})

test_that("movimenti", {
  b <- budgets_reattivi(con, utente, refresh, budgets_refresh)
  testServer(
    movimenti_server,
    args = list(
      con = con,
      utente = utente,
      refresh = refresh,
      budgets_data = b$budgets_data,
      viaggi_rv = reactiveVal(viaggi_riepilogo(con, utente))
    ),
    {
      espandi(output$tbl_movimenti)
    }
  )
})

test_that("viaggi", {
  testServer(viaggi_server, args = list(con = con, utente = utente, refresh = refresh), {
    for (o in c(
      "viaggi_nav",
      "testata_viaggio",
      "dettaglio_viaggio",
      "tbl_voci_viaggio"
    )) {
      espandi(output[[o]])
    }
  })
})

test_that("preventivo", {
  testServer(
    preventivo_server,
    args = list(con = con,
      utente = utente, refresh = refresh, viaggio_sel = viaggio_prova()),
    {
      espandi(output$riepilogo)
    }
  )
})

test_that("volo", {
  testServer(
    volo_server,
    args = list(con = con, refresh = refresh, viaggio_sel = viaggio_prova()),
    {
      espandi(output$form)
      espandi(output$proposte)
    }
  )
})

test_that("aeroporto", {
  testServer(
    aeroporto_server,
    args = list(
      con = con,
      utente = utente,
      refresh = refresh,
      viaggio_sel = viaggio_prova(),
      scelta_andata = reactiveVal(NULL)
    ),
    {
      espandi(output$form)
    }
  )
})

test_that("alloggio", {
  testServer(
    alloggio_server,
    args = list(con = con, refresh = refresh, viaggio_sel = viaggio_prova()),
    {
      espandi(output$form)
      espandi(output$proposte)
    }
  )
})

test_that("noleggio", {
  testServer(
    noleggio_server,
    args = list(con = con, refresh = refresh, viaggio_sel = viaggio_prova()),
    {
      espandi(output$form)
    }
  )
})

test_that("in loco", {
  testServer(
    in_loco_server,
    args = list(
      con = con,
      refresh = refresh,
      viaggio_sel = viaggio_prova(),
      noleggio = reactive(data.frame()),
      alloggio = reactive(data.frame())
    ),
    {
      espandi(output$form)
    }
  )
})
