# Money Monitor

App Shiny personale (bslib) per monitorare le finanze. Cartella: `money-monitor`.
App ospitata su Posit Connect Cloud; su Azure (Container Apps Job) gira solo il job
che aggiorna i movimenti bancari (`azure-setup.sh`, `Dockerfile`).
DB PostgreSQL su Supabase tramite `db_connect()` (password in `.Renviron` come `DB_PWD`).
Chiavi in `.Renviron` (`DB_PWD`, `SERPAPI_KEY`): mai stamparle.

## Preferenze di lavoro
- L'utente scrive in italiano: rispondere in italiano, in modo conciso, senza emoji.
- Le modifiche al database (ALTER, CREATE) vanno eseguite solo dopo conferma esplicita.
  Gli script vanno sempre salvati in `sql/`.
- Commit in sottocommit tematici; non fare push se non richiesto.
- Su Windows i comandi bash lunghi con heredoc danno problemi: per script lunghi
  scrivere un file nello scratch e poi eseguirlo.
- Le funzioni in `R/` sono caricate automaticamente da Shiny; i log usano `log4r`
  (non `logger`).
- Tenere aggiornato questo file con la logica e le funzionalita' dell'app.

## Accesso (R/auth.R, R/pagina_accesso.R, sql/utenti.sql)
- Login Microsoft Entra ID con AzureAuth (authorization code scambiato lato server, `use_cache = FALSE`,
  scope `openid profile email`). Env: `AZURE_APP_ID`, `AZURE_CLIENT_SECRET`, `AZURE_TENANT` (default
  `common`), `APP_URL` (URL esatto del redirect URI; in locale `http://localhost:8100`).
- `ui.R` e' `function(request)`: senza `?code` pagina di accesso, con `?code` la navbar. `server.R`
  verifica lo `state` firmato (HMAC, prefisso `ms:`, scade in 10 min), identifica l'utente e avvia i moduli
  solo se lo stato non e' `sospeso`; altrimenti rimanda all'accesso o mostra "Account sospeso".
- Ultimo account: dopo un login riuscito `server.R` salva l'email (`preferred_username`/`email`) nel cookie `mm_account`
  (1 anno, `SameSite=Lax`, `Secure`, scritto da JS con il messaggio `salva_account`). `ui.R` lo legge da `request$HTTP_COOKIE`
  (`auth_hint_cookie()`, accetta solo email valide) e la pagina di accesso lo passa come `login_hint` (`auth_uri(hint)`),
  cosi' Microsoft salta la scelta dell'account. Il link "Usa un altro account" usa `auth_uri(scegli = TRUE)` (`prompt=select_account`,
  senza hint). Con il cookie valido `ui.R` risponde con un 302 diretto a Microsoft (login automatico, nessuna pagina intermedia);
  niente redirect se l'URL ha `errore`, `error` o `esci` (anti-loop, e per poter cambiare account): "Esci" e gli errori
  portano a `?esci=1` / `?errore=...`, che mostrano la pagina di accesso con il pulsante.
- Tabella `utenti` (identita' = `tid` + `sub`; stato attivo/sospeso, `onboarding` non usato per ora). Registrazione
  aperta con limite di 5 nuovi account all'ora; i nuovi utenti sono attivi subito e, senza conti, vedono schede vuote.
- Piano completo (fase 3: onboarding con collegamento bancario dall'app, job multi-sessione, chiavi API proprie
  cifrate, scadenza consensi, cancellazione account):
  `~/.posit/assistant/plans/2026-12-11-1921-autenticazione-e-conti-per-utente.md`. App pensata per un uso privato
  (io e la mia fidanzata); la fase 3 e' solo predisposizione a un eventuale pubblico piu' ampio.

## Dati per utente (R/accesso_dati.R, sql/separazione_utenti.sql)
- Ogni dato e' di un utente. `conti` + `conti_utenti` dicono quali conti vede l'utente (il conto in comune ha una riga per
  titolare). `budgets`, `budgets_storico`, `viaggi` e `impostazioni` (PK `utente_id`, `chiave`) hanno `utente_id`;
  `viaggi_spese` e `viaggi_preventivi` ereditano il proprietario dal viaggio.
- Le annotazioni dei movimenti (`ignora`, `budget_id`, `viaggio_id`, `preventivo_voce`) stanno in
  `movimenti_annotazioni` (PK `movimento_id`, `utente_id`): il conto in comune ha annotazioni separate per utente.
  Le colonne omonime su `movimenti` sono legacy e non si usano piu'.
- Mai leggere `movimenti`, `saldi`, `budgets`, `budgets_storico` direttamente: usare `movimenti_utente()`,
  `saldi_utente()`, `budgets_utente()`, `budgets_storico_utente()` (dbplyr) o `sql_movimenti_utente()` (subquery SQL).
  Le scritture passano da `annota_ignora()`, `annota_assegnazione()`, `associa_spesa_voce()`, e ogni
  UPDATE/DELETE su budget e viaggi filtra per `utente_id`. Impostazioni con `impostazione()` / `imposta()`.
- `utente` (id) e' il secondo argomento di tutte le funzioni di dominio e dei moduli dashboard, budget, movimenti,
  viaggi, preventivo, aeroporto (`server.R` lo ricava dal login). Gli altri sottomoduli ricevono solo il viaggio
  scelto (sempre dell'utente, perche' deriva da `viaggi_riepilogo()`).
- L'IBAN dello stipendio e' l'impostazione `iban_stipendio` (senza, nessun movimento conta come stipendio).
- Utente senza conti: `saldo_giornaliero()` restituisce una tabella vuota, `saldo_attuale()` NA.
- Il job (`aggiorna_db`) scrive solo `movimenti`/`saldi` per `account_uid`; l'assegnazione automatica ai budget
  (`REGOLE_BUDGET_AUTO`) crea annotazioni per ogni titolare del conto (`assegna_budget_automatico()`, budget per nome).
  Un conto nuovo va inserito a mano in `conti` e `conti_utenti` finche' non c'e' l'onboarding (fase 3);
  `eb_session` resta con una sola riga (`id = 1`) e il job va ridistribuito su Azure per usare il nuovo codice.
- Cache dei calcoli costosi (`cache_calcolo()` in `R/accesso_dati.R`, per utente, TTL 120 s): `saldo_giornaliero`,
  `stipendi_per_mese`, `sforamenti_giornalieri` (le versioni `*_calcola` fanno il lavoro). `server.R` la svuota a ogni
  `refresh`/`budgets_refresh`: ogni nuova scrittura sui dati deve incrementare uno dei due, altrimenti le viste restano
  vecchie fino alla scadenza. Motivo: con il DB remoto ogni query e' un round trip e lo stesso calcolo veniva rifatto
  per mese e per vista (caricamento Dashboard ~40 query). `movimenti_cache()` carica una sola volta i movimenti
  dell'utente (colonne dei calcoli della Dashboard) e saldo, stipendi, budget giornaliero, sforamenti, rimborsi, grafico
  mensile e achievement filtrano in R: usarla al posto di `movimenti_utente()` per questi calcoli.
- Test di isolamento: `tests/testthat/test-isolamento.R` (due utenti di prova in transazione con rollback).

## Struttura dell'app (4 schede, ciascuna un modulo Shiny)
- Codice organizzato come `global.R` (pacchetti), `ui.R`, `server.R` (solo collegamento
  dei moduli) e tutto il resto in `R/`. Ogni scheda e' un modulo (`xxx_ui(id)` +
  `xxx_server(id, ...)`, in `R/mod_*.R`): `dashboard`, `budget`, `movimenti`, `viaggi`
  (con sottomoduli `preventivo`, `volo`, `aeroporto`, `alloggio`, `noleggio`) e
  `info_aggiornamento` (navbar). Input e output dei moduli sono in namespace: negli
  `renderUI` usare `ns <- session$ns`; per il JavaScript (`Shiny.setInputValue`) passare
  `ns("id")`; nei `conditionalPanel` aggiungere `ns = ns`. I reactive condivisi si
  passano come argomenti e si restituiscono come lista (es. `viaggi_server` restituisce
  `viaggi_rv`; `budgets_reattivi()` fornisce i budget a Dashboard, Budget e Movimenti).
  Funzioni di formattazione in `R/formato.R`, schede dei voli in `R/voli_ui.R`.
1. **Dashboard**: andamento saldo (`R/grafico_saldo.R`, usa `booking_date`), grafico
   mensile (`grafico_mensile.R`), budget giornaliero, guadagni del mese, sforamenti.
2. **Budget**: budget mensili configurabili (tabella `budgets`), consuntivo e storico
   (`calcola_budgets.R`, `consuntivo_budget.R`, `budgets_storico.R`, `budget_extra.R`,
   `budget_mensile.R`), accantonamenti.
3. **Viaggi**: vedi sotto.
4. **Movimenti**: tabella DT dei movimenti per anno/mese. Colonne: data_movimento,
   movimento, importo, budget (select per assegnare un budget o un viaggio).
   `booking_date` e' stata tolta dalla vista.

## Dati e movimenti
- Tabella `movimenti` (Enable Banking). `data_movimento` e' una colonna generata:
  `COALESCE(value_date, booking_date, transaction_date)`. Quasi tutte le analisi per
  periodo usano `data_movimento`; solo il grafico del saldo usa `booking_date`.
- Le spese "correnti" sono i movimenti con `importo < 0`, `!ignora`, senza `budget_id`
  e senza `viaggio_id`, esclusi i rimborsi abbinati (`R/rimborsi.R`).
- Il job di aggiornamento e' in `R/aggiorna_db.R` / `run.R` (con `eb_client.R`,
  `eb_sessione.R`, `eb_schedule.R`). Le transazioni possono arrivare in ritardo con
  `value_date` retrodatata: sposta spese su giorni passati e cambia il budget odierno.
- Tabella `impostazioni` (per utente, chiave/valore): `viaggi_perc_saldo`, `viaggi_indirizzo_partenza`, `iban_stipendio`.

## Budget giornaliero (`R/budget_giornaliero.R`)
- Budget = guadagni del mese meno i budget configurati (residuo di `calcola_budgets`),
  distribuito sui giorni del periodo con pesi `c(3, 4, 5..., 4, 3)` (primi e ultimi
  giorni pesano meno). Si ricalibra ogni giorno sulle spese correnti effettive.
- Il valore di oggi e' il minimo, su una finestra di 5 giorni attorno a oggi, del budget
  di ciascun giorno meno le spese recenti: serve a mantenere la media mobile su 5 giorni
  sotto la soglia. E' VOLUTO che confronti spese e budget di giorni diversi.
- Una spesa grande, o una transazione contabilizzata in ritardo, abbassa il budget dei
  giorni successivi: comportamento corretto, non un bug.

## Viaggi
- Barra superiore: select viaggio, Nuovo viaggio, Rinomina, Elimina (con conferma),
  impostazioni. Testata con nome, fase (`stato`), destinazione e date.
- Due schede: **Preventivo** (prima) e **Spese effettive** (budget/speso/disponibile e
  tabella delle spese del viaggio).
- Tabelle: `viaggi` (destinazione, destinazione_id, data_andata, data_ritorno, stato),
  `viaggi_spese`, `viaggi_preventivi` (viaggio_id, voce, importo, dettaglio, link,
  data_andata, data_ritorno; UNIQUE(viaggio_id, voce)). Una riga per voce.
- Viaggiatori: `viaggi.viaggiatori` (INTEGER >= 1, default 1; `sql/viaggi_viaggiatori.sql`),
  impostato nella testata. E' l'unico numero di persone: tutte le voci di
  `viaggi_preventivi` sono totali del gruppo, il preventivo per viaggiatore = totale /
  viaggiatori (nessun campo persone nei singoli pannelli).
- Preventivo: sidebar `accordion` con pannelli **Volo**, **Aeroporto di partenza**,
  **Alloggio**; nel corpo, totale e riga per voce con "Prenota"/rimuovi.
  Pannello **Noleggio auto** (non sempre usato): vedi sotto.
  Pannello **Spese in loco**: vedi sotto.

### Volo (`R/voli.R`)
- SerpApi, engine `google_flights` (non ufficiale; piano gratuito 250 ricerche/mese,
  condivise con gli alloggi). `SERPAPI_KEY` va impostata anche su Azure se serve.
- Aeroporti di partenza fissi: MXP, LIN, BGY, VRN, VCE, BLQ, TRN.
- Flusso: destinazione (`risolvi_destinazione`, 1 ricerca) -> andata (`cerca_voli`, con
  date vicine `cerca_voli_flessibile` ~9 ricerche in parallelo) -> ritorno
  (`cerca_voli_ritorno`) -> link itinerario. Ricerca completa ~11, senza date vicine ~3.
- Passeggeri = viaggiatori del viaggio. Il prezzo del volo e' il totale per tutti. Salvato come voce `Volo`.
- `log_quota_voli()` scrive nel log le ricerche rimaste (`voli_quota()`).

### Aeroporto (`R/michelin.R`)
- Voce `Aeroporto`. Modo auto: ViaMichelin GraphQL (`bff.viamichelin.com/graphql`,
  non documentato, serve user agent custom) per carburante + pedaggi, vignette escluse.
  Costo (totale per il gruppo, in auto tutti i viaggiatori) =
  (carburante + pedaggi) x tratte + parcheggio.
  Tratte: 2 per andata e ritorno, 1 per sola andata (senza parcheggio).
- Modo mezzi pubblici: costo a persona per tratta inserito a mano x tratte x viaggiatori.
- Parcheggio: inserimento manuale; `link_parcheggi()` rimanda alla pagina Parkos
  dell'aeroporto (tutti e 7 hanno la pagina). Prezzi Parkos per date: non automatizzati
  (richiederebbero un browser headless, non disponibile su Connect Cloud).
- Indirizzo di partenza salvato in `impostazioni`.

### Alloggio (`R/alloggi.R`)
- Voce `Alloggio`. Booking.com blocca lo scraping (WAF), quindi si usa Google Hotels via
  SerpApi (`cerca_alloggi`, 1 ricerca; `link_alloggio`, 1 ricerca per il link).
- Filtri: localita', check-in/out (default dalle date del viaggio), tipo (selezione multipla: ostelli, B&B, aparthotel, ecc. via `property_types`; "Appartamenti" e' esclusivo, `vacation_rentals`; vuoto = tutte),
  voto minimo, prezzo massimo del soggiorno.
- Badge del tipo: Google restituisce solo hotel/vacation rental, quindi con una sola categoria selezionata il badge mostra quella, altrimenti "Hotel".
- Si propongono 4 strutture ordinate per `(V*n + 5) / (n + 2) / P` (`punteggio_alloggio`):
  V voto Google 1-5, n recensioni (senza recensioni vale 2,5), P prezzo del soggiorno.
  Strutture senza prezzo scartate.
- Il link di prenotazione e' quello dell'offerta piu' economica tra tutti i fornitori
  (Booking non e' preferito); fallback: ricerca su Booking. Il prezzo salvato e' quello
  dell'elenco Google (indicativo), non quello dell'offerta scelta.
- "Ospiti da amici" salva l'alloggio a costo zero. Salvato il totale dell'alloggio.

### Noleggio auto (`R/noleggio.R`)
- Voce `Noleggio auto`, opzionale (se non c'e' non pesa sul totale). Nessuna API gratuita
  per i prezzi: `link_noleggio()` genera il link di ricerca Kayak (localita' e date) e il
  costo si inserisce a mano (offerta piu' economica, assicurazione e carburante inclusi).
- Salvato importo = costo totale per tutto il gruppo (nessuna divisione per persona).

### Spese in loco (`R/in_loco.R`, `R/mod_in_loco.R`)
- Voce `In loco`, una sola riga col totale del gruppo. `stima_in_loco()` chiede a Claude Haiku
  (`ellmer::chat_anthropic`, chiave `ANTHROPIC_API_KEY`, modello `ANTHROPIC_MODEL`, default
  `claude-haiku-5-5`, a pagamento)
  valori puntuali (niente intervalli) per stile medio: cibo, trasporti, attivita' in euro a
  persona al giorno e, se c'e' il noleggio, carburante totale del gruppo.
- Input al modello: destinazione, giorni, viaggiatori, noleggio si/no, "Ospiti da amici"
  (casella, preselezionata se l'alloggio salvato e' "Ospiti da amici": cibo piu' basso) e
  stile di viaggio (select economico/medio/lussuoso, default medio).
- I valori compilano i campi del pannello e si correggono a mano prima di salvare.
  Totale = (cibo + trasporti + attivita') x giorni x viaggiatori + carburante. I giorni
  partono da data_ritorno - data_andata + 1. Il campo carburante c'e' solo con il noleggio.
- La chiave va impostata anche su Connect Cloud (variabile d'ambiente dell'app).

### Budget previsto (`R/previsione_saldo.R`)
- Value box nel riepilogo del preventivo. Budget previsto = `viaggi_perc_saldo`% (default
  33,333, impostazione utente) del saldo previsto alla `data_andata`. Il saldo si prevede con
  `lm(saldo ~ poly(data, 2))` sugli ultimi tre quarti dei saldi giornalieri (`saldo_giornaliero`);
  niente stagionalita'. Senza data o con data passata si usa il saldo attuale.
  Al saldo previsto si sommano le spese gia' sostenute per il viaggio (`viaggi_riepilogo()$speso`:
  movimenti assegnati e spese manuali), perche' sono gia' uscite dal conto.
- Spese effettive e preventivo (`R/preventivo_dati.R`, `sql/preventivo_voce.sql`): colonna
  `preventivo_voce` su `movimenti` e `viaggi_spese`, impostata dal select "Voce del
  preventivo" nella tabella delle spese del viaggio (e nel modale della spesa manuale, per
  prenotazioni non ancora addebitate). Le spese associate sono la quota personale: il loro
  totale x viaggiatori (`spese_per_voce()`) sostituisce la stima, mentre il budget previsto
  somma solo il denaro realmente uscito. Se una voce ha spese associate, la stima nel riepilogo, con badge "Pagato" e senza
  pulsante di rimozione; la stima resta indicata nel dettaglio.
- Se il preventivo per viaggiatore (totale / viaggiatori) supera il budget previsto, la carta diventa rossa con un avviso
  (viaggio sconsigliato). Il budget non scende mai sotto zero. La qualita' della previsione
  (l'estrapolazione quadratica diverge a distanza di mesi) va rivista.

## Test
- `tests/testthat/` (`setup.R` carica app e DB reale, solo letture; `test-moduli.R` avvia
  ogni modulo con `testServer`). Eseguirli in un processo separato con timeout (`callr`).
- `dbGetQuery` sul pool dentro un output blocca `testServer`: i test usano una connessione
  singola (`poolCheckout`). `output$x <- reactive(...)` (es. `ha_viaggi`) non e' gestito da
  `testServer`. shinytest2 non ha dato risultati affidabili.

## Possibili sviluppi (non decisi)
- RLS: attiva su tutte le tabelle di `public` (`sql/rls_tabelle_mancanti.sql`), senza policy. L'app si collega come
  `postgres` (BYPASSRLS), quindi la RLS blocca solo l'API Supabase (`anon`/`authenticated`); l'isolamento tra utenti
  resta nei filtri `utente_id` del codice. Da aggiungere RLS alle nuove tabelle di `public`.
- Idea valutata e per ora scartata (valore aggiunto limitato): ruolo applicativo `app_money` senza BYPASSRLS, policy basate
  su `current_setting('app.utente_id')` e wrapper che apre una transazione con `SET LOCAL app.utente_id` a ogni richiesta
  (il job resterebbe su `postgres`). Protegge da filtri dimenticati, non da chi ottiene la password del ruolo.
  Alternativa piu' forte, solo con un pubblico ampio: autenticazione per utente sul database (Supabase Auth con Azure come provider).
