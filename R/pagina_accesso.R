# Pagina di benvenuto con il pulsante "Accedi con Microsoft" (non redirige in
# automatico, per non cadere in loop).
pagina_accesso <- function(tema, js, query = list(), hint = NULL) {
  messaggio <- NULL
  if (!is.null(query$errore) || !is.null(query$error)) {
    testo <- switch(
      query$errore %||% "accesso",
      limite = "Troppe nuove registrazioni in questo momento: riprova piu' tardi.",
      "Accesso non riuscito: riprova."
    )
    messaggio <- div(class = "alert alert-warning", testo)
  }

  contenuto <- if (auth_configurato()) {
    tagList(tags$a(
      class = "btn btn-primary btn-lg",
      href = auth_uri(hint),
      bsicons::bs_icon("microsoft"),
      " Accedi con Microsoft"
    ), if (!is.null(hint)) div(
      class = "mt-3 small",
      tags$a(href = auth_uri(scegli = TRUE), "Usa un altro account")
    ))
  } else {
    div(class = "alert alert-danger", "Accesso non configurato.")
  }

  page_fluid(
    theme = tema,
    title = "Money Monitor",
    tags$head(js),
    div(
      class = "d-flex justify-content-center mt-5",
      card(
        class = "text-center",
        style = "max-width: 28rem;",
        card_header(h3("Money Monitor", class = "m-0")),
        card_body(
          p("Monitora le tue finanze: movimenti, budget e viaggi."),
          messaggio,
          contenuto
        )
      )
    )
  )
}
