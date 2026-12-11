# money-monitor — architettura e setup

Applicazione di monitoraggio delle finanze personali.

## Architettura

- **Dati bancari**: API [Enable Banking](https://enablebanking.com/docs/api) (PSD2), nessuno scraping.
- **Aggiornamento**: Azure Container Apps Job (`run.R`), 4 volte al giorno (08, 12, 16, 20 ora italiana in inverno). Il limite e' dovuto a PSD2: le banche possono rifiutare piu' di ~4 letture al giorno senza utente presente (HTTP 429).
- **Database**: PostgreSQL su Supabase. Tabelle principali: `movimenti` (tutti i campi dell'API piu' la risposta completa in `raw`), `saldi` (snapshot), `eb_session` (sessione Enable Banking), `scheduler` (ultimo aggiornamento), `budgets`.
- **App**: Shiny (`global.R`, `ui.R`, `server.R`; schede come moduli in `R/mod_*.R`).
- **Deploy**: ogni push su `main` costruisce l'immagine e aggiorna il job (`.github/workflows/deploy.yml`).

## Autorizzazione bancaria (ogni ~90 giorni)

L'accesso al conto richiede un login interattivo con la banca, quindi non puo' essere fatto dal job. Da locale:

```r
source("autorizza.R")
```

Serve `DB_PWD`, `EB_REDIRECT_URL` (e opzionalmente `EB_BANK_NAME`, `EB_BANK_COUNTRY`) nel `.Renviron` e il file `<app_id>.pem` nella cartella. Il job avvisa nei log quando mancano meno di 7 giorni alla scadenza e fallisce se la sessione e' scaduta.

## Setup

1. Eseguire `sql/enable_banking_setup.sql` nella SQL Editor di Supabase. La vecchia tabella diventa `movimenti_legacy`.
2. Eseguire `autorizza.R`.
3. Primo deploy: `azure-setup.sh`. Per migrare il job gia' esistente: `azure-update-job.sh`.
4. Prova manuale: `az containerapp job start --name money-monitor-job --resource-group money-monitor-rg`.

Variabili d'ambiente del job: `DB_PWD`, `EB_APP_ID`, `EB_PRIVATE_KEY` (contenuto del PEM, come secret). Facoltativa `EB_DATE_FROM` per riscaricare lo storico da una certa data.
