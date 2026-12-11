library(DBI)
library(dplyr)
library(purrr)
library(jsonlite)
library(log4r)

# Scrittura nel database dei dati ottenuti da Enable Banking.

logger_db <- log4r::logger(
  threshold = "INFO",
  appenders = log4r::console_appender()
)

# Primo valore non vuoto
primo <- function(...) {
  for (x in list(...)) {
    if (!is.null(x) && length(x) > 0 && !is.na(x[[1]]) && nzchar(x[[1]])) {
      return(as.character(x[[1]]))
    }
  }
  NA_character_
}

to_json <- function(x) as.character(toJSON(x, auto_unbox = TRUE, null = "null"))

#' Converte la lista di transazioni dell'API in un data frame con una riga per
#' movimento, nello stesso formato della tabella `movimenti`.
eb_parse_transactions <- function(
  transactions,
  account_uid,
  iban = NA_character_
) {
  if (length(transactions) == 0) {
    return(tibble())
  }

  map(transactions, \(t) {
    dbit <- identical(t$credit_debit_indicator, "DBIT")
    controparte <- if (dbit) {
      primo(t$creditor$name, t$debtor$name)
    } else {
      primo(t$debtor$name, t$creditor$name)
    }
    remittance <- unlist(t$remittance_information)
    descrizione <- if (length(remittance) > 0) {
      trimws(paste(remittance, collapse = " "))
    } else {
      NA_character_
    }
    movimento <- trimws(paste(
      c(controparte, descrizione)[!is.na(c(controparte, descrizione))],
      collapse = " "
    ))
    if (!nzchar(movimento)) {
      movimento <- primo(t$bank_transaction_code$description, t$note)
    }

    tibble(
      account_uid = account_uid,
      iban = iban,
      # Chiave di deduplicazione: riferimento della banca, altrimenti hash
      dedup_key = primo(
        t$entry_reference,
        t$transaction_id,
        as.character(openssl::md5(to_json(t)))
      ),
      entry_reference = primo(t$entry_reference),
      transaction_id = primo(t$transaction_id),
      status = primo(t$status),
      credit_debit_indicator = primo(t$credit_debit_indicator),
      amount = as.numeric(primo(t$transaction_amount$amount)),
      currency = primo(t$transaction_amount$currency),
      booking_date = as.Date(primo(t$booking_date)),
      value_date = as.Date(primo(t$value_date)),
      transaction_date = as.Date(primo(t$transaction_date)),
      creditor_name = primo(t$creditor$name),
      creditor_iban = primo(t$creditor_account$iban),
      debtor_name = primo(t$debtor$name),
      debtor_iban = primo(t$debtor_account$iban),
      merchant_category_code = primo(t$merchant_category_code),
      bank_transaction_code = primo(t$bank_transaction_code$code),
      bank_transaction_code_description = primo(
        t$bank_transaction_code$description
      ),
      bank_transaction_sub_code = primo(t$bank_transaction_code$sub_code),
      reference_number = primo(t$reference_number),
      note = primo(t$note),
      remittance_information = to_json(t$remittance_information),
      controparte = controparte,
      descrizione = descrizione,
      movimento = movimento,
      raw = to_json(t)
    )
  }) |>
    list_rbind()
}

#' IBAN del conto in comune. Solo le uscite verso questo conto (`creditor_iban`
#' uguale) vengono assegnate in automatico; le entrate si assegnano a mano.
IBAN_CONTO_COMUNE <- "IT80K0367401600007383335511"
BUDGET_CONTO_COMUNE <- "Conto in comune"

#' Regole di assegnazione automatica ai budget, valide per le sole uscite.
#' `importo` e' l'importo in valore assoluto richiesto (NA = qualsiasi).
REGOLE_BUDGET_AUTO <- data.frame(
  iban = c(
    IBAN_CONTO_COMUNE,
    "IT77D0538701801000004752284", # mutuo (conto della fidanzata)
    "IT46T0343901600000001015007" # Gimme5
  ),
  importo = c(NA, 291, NA),
  budget = c(BUDGET_CONTO_COMUNE, "Mutuo", "Gimme5")
)

#' Espressione SQL che vale l'id del budget (dell'utente `cu.utente_id`, per
#' nome) indicato dalla prima regola che corrisponde (uscita, IBAN del
#' beneficiario e, se presente, importo) e NULL per tutti gli altri movimenti.
#' Va usata in una query con `movimenti m` e `conti_utenti cu`.
sql_budget_automatico <- function(regole = REGOLE_BUDGET_AUTO) {
  quota <- function(x) paste0("'", gsub("'", "''", x), "'")
  casi <- vapply(
    seq_len(nrow(regole)),
    function(i) {
      r <- regole[i, ]
      sprintf(
        "WHEN m.credit_debit_indicator = 'DBIT' AND m.creditor_iban = %s%s
         THEN (SELECT b.id FROM budgets b
               WHERE b.nome = %s AND b.utente_id = cu.utente_id LIMIT 1)",
        quota(r$iban),
        if (is.na(r$importo)) "" else sprintf(" AND m.amount = %s", r$importo),
        quota(r$budget)
      )
    },
    character(1)
  )
  paste("CASE", paste(casi, collapse = "\n"), "END")
}

#' Assegna in automatico i budget ai movimenti nuovi
#'
#' Per ogni titolare del conto crea l'annotazione col budget indicato dalle
#' regole ([sql_budget_automatico()]), se l'utente ha un budget con quel nome.
#' Le annotazioni gia' presenti non si toccano.
#' @param ids Id dei movimenti appena inseriti.
assegna_budget_automatico <- function(con, ids) {
  if (length(ids) == 0) {
    return(invisible(0L))
  }
  invisible(dbExecute(
    con,
    sprintf(
      "INSERT INTO movimenti_annotazioni (movimento_id, utente_id, budget_id)
       SELECT id, utente_id, budget_id FROM (
         SELECT m.id, cu.utente_id, %s AS budget_id
         FROM movimenti m
         JOIN conti_utenti cu ON cu.account_uid = m.account_uid
         WHERE m.id IN (%s)
       ) t
       WHERE budget_id IS NOT NULL
       ON CONFLICT (movimento_id, utente_id) DO NOTHING",
      sql_budget_automatico(),
      paste(as.integer(ids), collapse = ", ")
    )
  ))
}

#' Inserisce i nuovi movimenti e aggiorna quelli gia' presenti (per esempio
#' quando cambia lo stato). Le uscite nuove verso il conto in comune
#' ricevono il budget "Conto in comune" per ogni titolare
#' ([assegna_budget_automatico()]); le annotazioni (`movimenti_annotazioni`)
#' non si toccano mai sui movimenti gia' presenti.
#' @return numero di movimenti nuovi
salva_movimenti <- function(con, df) {
  if (nrow(df) == 0) {
    return(0L)
  }

  # Una stessa chiave puo' comparire due volte nella stessa risposta
  df <- distinct(df, account_uid, dedup_key, .keep_all = TRUE)

  dbWriteTable(con, "tmp_movimenti", df, temporary = TRUE, overwrite = TRUE)

  colonne <- names(df)
  aggiornabili <- setdiff(colonne, c("account_uid", "dedup_key"))
  select_list <- ifelse(
    colonne %in% c("remittance_information", "raw"),
    paste0(colonne, "::jsonb"),
    colonne
  )

  res <- dbGetQuery(
    con,
    sprintf(
      "INSERT INTO movimenti (%s)
       SELECT %s FROM tmp_movimenti
       ON CONFLICT (account_uid, dedup_key) DO UPDATE SET %s, updated_at = now()
       WHERE movimenti.raw IS DISTINCT FROM EXCLUDED.raw
       RETURNING id, (xmax = 0) AS inserito",
      paste(colonne, collapse = ", "),
      paste(select_list, collapse = ", "),
      paste0(aggiornabili, " = EXCLUDED.", aggiornabili, collapse = ", ")
    )
  )
  dbExecute(con, "DROP TABLE IF EXISTS tmp_movimenti")

  assegna_budget_automatico(con, res$id[res$inserito])

  sum(res$inserito)
}

#' Salva uno snapshot dei saldi di un conto
salva_saldi <- function(con, balances, account_uid) {
  for (b in balances) {
    dbExecute(
      con,
      "INSERT INTO saldi
         (account_uid, balance_type, name, amount, currency,
          reference_date, last_change_at, raw)
       VALUES ($1, $2, $3, $4, $5, $6::date, $7::timestamptz, $8::jsonb)",
      params = list(
        account_uid,
        primo(b$balance_type),
        primo(b$name),
        as.numeric(primo(b$balance_amount$amount)),
        primo(b$balance_amount$currency),
        primo(b$reference_date),
        primo(b$last_change_date_time),
        to_json(b)
      )
    )
  }
  length(balances)
}

#' Scarica da Enable Banking movimenti e saldi di tutti i conti della
#' sessione e li salva nel database.
#' @param date_from data iniziale (Date). Se NULL: 7 giorni prima dell'ultimo
#'   movimento gia' presente per quel conto, oppure 90 giorni fa.
aggiorna_db <- function(con, date_from = NULL) {
  sess <- eb_sessione_carica(con)
  giorni_rimasti <- as.numeric(difftime(
    sess$valid_until,
    Sys.time(),
    units = "days"
  ))
  if (!is.na(giorni_rimasti) && giorni_rimasti < 7) {
    log4r::warn(
      logger_db,
      paste0(
        "La sessione Enable Banking scade tra ",
        round(giorni_rimasti, 1),
        " giorni: esegui autorizza.R"
      )
    )
  }

  for (acc in sess$accounts) {
    uid <- acc$uid
    iban <- primo(acc$account_id$iban)
    log4r::info(logger_db, paste("Conto", iban))

    da <- date_from
    if (is.null(da)) {
      ultimo <- dbGetQuery(
        con,
        "SELECT MAX(booking_date) AS d FROM movimenti WHERE account_uid = $1",
        params = list(uid)
      )$d
      da <- if (is.na(ultimo)) Sys.Date() - 90 else ultimo - 7
    }

    trans <- eb_transactions(uid, date_from = format(da))
    log4r::info(
      logger_db,
      paste("Ricevuti", length(trans), "movimenti dal", format(da))
    )
    nuovi <- salva_movimenti(con, eb_parse_transactions(trans, uid, iban))
    log4r::info(logger_db, paste(nuovi, "nuovi movimenti salvati"))

    # I saldi non devono far fallire l'aggiornamento dei movimenti
    tryCatch(
      {
        n <- salva_saldi(con, eb_balances(uid), uid)
        log4r::info(logger_db, paste("Salvati", n, "saldi"))
      },
      error = \(e) {
        log4r::warn(
          logger_db,
          paste("Saldi non aggiornati:", conditionMessage(e))
        )
      }
    )
  }

  dbExecute(
    con,
    "INSERT INTO scheduler (id, last_run) VALUES (1, now())
     ON CONFLICT (id) DO UPDATE SET last_run = now()"
  )
  invisible(TRUE)
}
