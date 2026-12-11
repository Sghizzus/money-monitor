# Modulo: preventivo del viaggio (riepilogo e sottomoduli delle voci).

#' UI del preventivo di un viaggio
#'
#' Sidebar con l'accordion dei pannelli di inserimento (Volo, Aeroporto,
#' Alloggio, Noleggio auto, Spese in loco) e, nel corpo, il riepilogo del preventivo seguito
#' dalle proposte di voli e alloggi.
#'
#' @param id Id del modulo (namespace).
#' @return Un [bslib::layout_sidebar()].
preventivo_ui <- function(id) {
  ns <- NS(id)

  layout_sidebar(
    fill = FALSE,
    fillable = FALSE,
    sidebar = sidebar(
      title = "Voci del preventivo",
      width = 320,
      accordion(
        id = ns("voci"),
        multiple = TRUE,
        open = FALSE,
        volo_pannello_ui(ns("volo")),
        aeroporto_pannello_ui(ns("aeroporto")),
        alloggio_pannello_ui(ns("alloggio")),
        noleggio_pannello_ui(ns("noleggio")),
        in_loco_pannello_ui(ns("in_loco"))
      )
    ),
    uiOutput(ns("riepilogo")),
    volo_proposte_ui(ns("volo")),
    alloggio_proposte_ui(ns("alloggio"))
  )
}

#' Server del preventivo di un viaggio
#'
#' Avvia i sottomoduli delle voci ([volo_server()], [aeroporto_server()],
#' [alloggio_server()], [noleggio_server()], [in_loco_server()]), disegna il riepilogo (totale
#' per viaggiatore e del gruppo, una riga per voce con "Prenota"/rimuovi) e
#' gestisce la rimozione delle voci.
#'
#' @param id Id del modulo (namespace).
#' @param con Pool di connessioni al database ([db_connect()]).
#' @param utente Id dell'utente proprietario dei dati.
#' @param refresh `reactiveVal` contatore: va incrementato dopo ogni modifica ai dati per ridisegnare le viste.
#' @param viaggio_sel `reactive` con la riga del viaggio selezionato (vedi [viaggi_server()]).
#' @return `NULL`, invisibilmente.
preventivo_server <- function(id, con, utente, refresh, viaggio_sel) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    volo <- volo_server("volo", con, refresh, viaggio_sel)
    aeroporto <- aeroporto_server(
      "aeroporto",
      con,
      utente,
      refresh,
      viaggio_sel,
      volo$scelta_andata
    )
    alloggio <- alloggio_server("alloggio", con, refresh, viaggio_sel)
    noleggio <- noleggio_server("noleggio", con, refresh, viaggio_sel)
    in_loco <- in_loco_server(
      "in_loco",
      con,
      refresh,
      viaggio_sel,
      noleggio$preventivo,
      alloggio$preventivo
    )

    # Saldi storici e percentuale: non dipendono dal preventivo, si calcolano una volta
    saldi <- reactive(saldo_giornaliero(con, utente, mesi = 12))
    perc <- reactive(perc_viaggi(con, utente))

    # Spese effettive associate alle voci (movimenti e spese manuali)
    effettive <- reactive({
      refresh()
      v <- viaggio_sel()
      req(v)
      spese_per_voce(con, utente, v$id, v$viaggiatori)
    })

    # Se per la voce ci sono spese effettive, il loro totale sostituisce la stima
    # (`pagato` = TRUE); se la voce non era nel preventivo la riga viene creata.
    con_effettivo <- function(p, voce, eff, n) {
      reale <- eff$importo[eff$voce == voce]
      if (length(reale) == 0) {
        return(mutate(p, pagato = rep(FALSE, nrow(p))))
      }
      stima <- if (nrow(p) > 0) paste0("\nStima: ", fmt_eur(p$importo)) else ""
      tibble(
        importo = reale,
        dettaglio = paste0(
          "Spesa effettiva: ",
          fmt_eur(reale / n),
          " a persona",
          stima
        ),
        link = if (nrow(p) > 0 && "link" %in% names(p)) {
          p$link
        } else {
          NA_character_
        },
        pagato = TRUE
      )
    }

    output$riepilogo <- renderUI({
      v <- viaggio_sel()
      req(v)
      eff <- effettive()
      bp <- budget_previsto(saldi(), v$data_andata, perc(), speso = v$speso)
      p_volo <- con_effettivo(volo$preventivo(), "Volo", eff, v$viaggiatori)
      p_aer_orig <- aeroporto$preventivo()
      auto_aer <- nrow(p_aer_orig) > 0 && grepl("^Auto", p_aer_orig$dettaglio)
      p_aer <- con_effettivo(p_aer_orig, "Aeroporto", eff, v$viaggiatori)
      p_all <- con_effettivo(alloggio$preventivo(), "Alloggio", eff, v$viaggiatori)
      p_nol <- con_effettivo(noleggio$preventivo(), "Noleggio auto", eff, v$viaggiatori)
      p_loc <- con_effettivo(in_loco$preventivo(), "In loco", eff, v$viaggiatori)
      totale <- sum(p_volo$importo) +
        sum(p_aer$importo) +
        sum(p_all$importo) +
        sum(p_nol$importo) +
        sum(p_loc$importo)

      riga <- function(icona, titolo, voce, id_rimuovi, link = NA) {
        div(
          class = "border rounded p-3 mb-3 d-flex align-items-center gap-3",
          bs_icon(icona, size = "1.5em"),
          div(
            class = "flex-grow-1",
            div(class = "fw-semibold", titolo),
            lapply(
              strsplit(voce$dettaglio, "\n", fixed = TRUE)[[1]],
              \(r) div(class = "small text-muted", r)
            )
          ),
          if (isTRUE(voce$pagato)) {
            span(class = "badge text-bg-success", "Pagato")
          },
          div(class = "fs-5 fw-bold", fmt_eur(voce$importo)),
          if (!is.na(link) && !isTRUE(voce$pagato)) {
            tags$a(
              href = link,
              target = "_blank",
              rel = "noopener noreferrer",
              class = "btn btn-sm btn-outline-primary",
              icon("up-right-from-square"),
              "Prenota"
            )
          },
          if (!isTRUE(voce$pagato)) {
            actionButton(
              ns(id_rimuovi),
              NULL,
              icon = icon("trash"),
              class = "btn-sm btn-outline-danger",
              title = "Rimuovi dal preventivo"
            )
          }
        )
      }

      # Il budget e' personale: si confronta con la quota per viaggiatore
      sforato <- totale / v$viaggiatori > bp$budget
      riepilogo <- tagList(
        layout_column_wrap(
          width = 1 / 3,
          fill = FALSE,
          value_box(
            title = paste0(
              "Preventivo per viaggiatore (",
              v$viaggiatori,
              if (v$viaggiatori == 1) " persona)" else " persone)"
            ),
            value = fmt_eur(totale / v$viaggiatori),
            theme = "secondary",
            showcase = bs_icon("calculator")
          ),
          value_box(
            title = "Preventivo totale del gruppo",
            value = fmt_eur(totale),
            theme = "light",
            showcase = bs_icon("people")
          ),
          value_box(
            title = if (bp$previsione) {
              "Budget previsto alla partenza"
            } else {
              "Budget attuale"
            },
            value = fmt_eur(bp$budget),
            theme = if (sforato) "danger" else "success",
            showcase = bs_icon("wallet2"),
            p(
              class = "small mb-0",
              paste0(
                round(perc(), 1),
                "% del saldo ",
                if (bp$previsione) "previsto" else "attuale",
                " (",
                fmt_eur(bp$saldo),
                if (abs(bp$speso) > 0.005) {
                  paste0(" + ", fmt_eur(bp$speso), " gia' spesi")
                },
                ")"
              )
            ),
            if (sforato) {
              p(
                class = "fw-bold mb-0",
                bs_icon("exclamation-triangle-fill"),
                " Il preventivo per viaggiatore supera il budget previsto: il viaggio va oltre ",
                "le capacita' del conto ed e' sconsigliato."
              )
            }
          )
        ),
        if (nrow(p_volo) > 0) {
          riga("airplane", "Volo", p_volo, "btn_rimuovi_volo", p_volo$link)
        } else {
          p(class = "text-muted", "Nessun volo nel preventivo.")
        },
        if (nrow(p_aer) > 0) {
          riga(
            if (auto_aer) {
              "car-front"
            } else {
              "train-front"
            },
            "Per raggiungere l'aeroporto",
            p_aer,
            "btn_rimuovi_aeroporto"
          )
        } else {
          p(
            class = "text-muted",
            "Nessun costo per raggiungere l'aeroporto nel preventivo."
          )
        },
        if (nrow(p_all) > 0) {
          riga(
            "house-door",
            "Alloggio",
            p_all,
            "btn_rimuovi_alloggio",
            p_all$link
          )
        } else {
          p(class = "text-muted", "Nessun alloggio nel preventivo.")
        },
        if (nrow(p_nol) > 0) {
          riga(
            "car-front-fill",
            "Noleggio auto",
            p_nol,
            "btn_rimuovi_noleggio",
            p_nol$link
          )
        },
        if (nrow(p_loc) > 0) {
          riga("geo-alt", "Spese in loco", p_loc, "btn_rimuovi_in_loco")
        } else {
          p(class = "text-muted", "Nessuna spesa in loco nel preventivo.")
        }
      )
      riepilogo
    })

    # Pulsanti di rimozione delle righe del riepilogo (id -> voce)
    rimovibili <- c(
      btn_rimuovi_volo = "Volo",
      btn_rimuovi_aeroporto = "Aeroporto",
      btn_rimuovi_alloggio = "Alloggio",
      btn_rimuovi_noleggio = "Noleggio auto",
      btn_rimuovi_in_loco = "In loco"
    )
    lapply(names(rimovibili), function(id_btn) {
      observeEvent(input[[id_btn]], {
        v <- viaggio_sel()
        req(v)
        rimuovi_voce_preventivo(con, utente, v$id, rimovibili[[id_btn]])
        refresh(refresh() + 1)
      })
    })

    invisible(NULL)
  })
}
