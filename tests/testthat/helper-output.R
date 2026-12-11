# Valuta un output: fallisce solo per errori veri. Un `req()` non soddisfatto
# (shiny.silent.error) e' normale quando manca un input dell'utente.
espandi <- function(expr) {
  expect_no_error(tryCatch(expr, shiny.silent.error = function(e) NULL))
}
