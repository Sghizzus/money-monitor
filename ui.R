# Interfaccia. Senza `?code` (ritorno del login Microsoft) mostra la pagina di
# accesso; con `?code` mostra la navbar con le schede, ciascuna un modulo Shiny di R/.
# Il server verifica il code e, se non valido, rimanda alla pagina di accesso.
function(request) {
  tema <- bs_theme(version = 5, preset = "shiny")
  js <- tags$script(HTML(
    "Shiny.addCustomMessageHandler('vai', function(u) { window.location.replace(u); });
     Shiny.addCustomMessageHandler('pulisci_url', function(u) {
       window.history.replaceState({}, '', u); });
     Shiny.addCustomMessageHandler('salva_account', function(v) {
       document.cookie = 'mm_account=' + encodeURIComponent(v) +
         '; max-age=31536000; path=/; SameSite=Lax; Secure'; });"
  ))

  query <- parseQueryString(request$QUERY_STRING %||% "")

  if (is.null(query$code)) {
    return(pagina_accesso(tema, js, query, auth_hint_cookie(request)))
  }

  page_navbar(
    title = "Money Monitor",
    theme = tema,
    header = js,
    nav_panel("Dashboard", dashboard_ui("dashboard")),
    nav_panel("Budget", budget_ui("budget")),
    nav_panel("Viaggi", viaggi_ui("viaggi"), fillable = FALSE),
    nav_panel("Movimenti", movimenti_ui("movimenti")),
    nav_spacer(),
    nav_item(info_aggiornamento_ui("info")),
    nav_item(actionLink("esci", "Esci"))
  )
}
