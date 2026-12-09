-- ============================================================
-- Migrazione al flusso Enable Banking
-- Eseguire UNA VOLTA nella SQL Editor di Supabase, subito prima di
-- pubblicare il nuovo codice (app e job). Tutto in una transazione.
--
--  * la vecchia tabella `movimenti` diventa `movimenti_legacy` (non viene
--    cancellato nulla)
--  * nuova tabella `movimenti` con tutti i campi restituiti dall'API
--  * nuove tabelle `eb_session` e `saldi`
--  * `scheduler` tiene solo `last_run` (gli orari sono nel cron del job)
--  * si elimina `otp_relay` (serviva solo al vecchio scraping)
-- ============================================================

BEGIN;

-- 1. Archivia la vecchia tabella (rinomina anche indice e sequenza per
--    evitare conflitti di nome con la nuova tabella)
ALTER TABLE movimenti RENAME TO movimenti_legacy;
ALTER INDEX IF EXISTS movimenti_pkey RENAME TO movimenti_legacy_pkey;
ALTER SEQUENCE IF EXISTS movimenti_id_seq RENAME TO movimenti_legacy_id_seq;

-- 2. Nuova tabella movimenti
CREATE TABLE movimenti (
  id            BIGINT GENERATED ALWAYS AS IDENTITY PRIMARY KEY,

  -- identificazione
  account_uid   TEXT NOT NULL,            -- uid del conto in Enable Banking
  iban          TEXT,
  dedup_key     TEXT NOT NULL,            -- entry_reference, o hash del movimento
  entry_reference TEXT,
  transaction_id  TEXT,

  -- importo e stato
  status        TEXT,                     -- BOOK, PDNG, ...
  credit_debit_indicator TEXT,            -- CRDT / DBIT
  amount        NUMERIC(14,2) NOT NULL,   -- sempre positivo, come da API
  currency      TEXT,
  importo       NUMERIC(14,2) GENERATED ALWAYS AS (
                  CASE WHEN credit_debit_indicator = 'DBIT' THEN -amount ELSE amount END
                ) STORED,                 -- con segno: uscite negative

  -- date
  booking_date     DATE,
  value_date       DATE,
  transaction_date DATE,
  data_movimento   DATE GENERATED ALWAYS AS (
                     COALESCE(value_date, booking_date, transaction_date)
                   ) STORED,              -- data usata dall'app per i calcoli

  -- controparti
  creditor_name  TEXT,
  creditor_iban  TEXT,
  debtor_name    TEXT,
  debtor_iban    TEXT,

  -- dettagli della banca
  merchant_category_code            TEXT,
  bank_transaction_code             TEXT,
  bank_transaction_code_description TEXT,
  bank_transaction_sub_code         TEXT,
  reference_number                  TEXT,
  note                              TEXT,
  remittance_information JSONB,           -- causale (lista di stringhe)

  -- campi derivati per l'app
  controparte    TEXT,
  descrizione    TEXT,
  movimento      TEXT,                    -- controparte + causale

  -- risposta completa dell'API, per non perdere nessun campo
  raw            JSONB NOT NULL,

  -- annotazioni dell'utente (mai sovrascritte dal job)
  ignora         BOOLEAN NOT NULL DEFAULT FALSE,
  budget_id      INTEGER REFERENCES budgets(id) ON DELETE SET NULL,

  first_seen_at  TIMESTAMPTZ NOT NULL DEFAULT now(),
  updated_at     TIMESTAMPTZ NOT NULL DEFAULT now(),

  UNIQUE (account_uid, dedup_key)
);

CREATE INDEX movimenti_data_movimento_idx ON movimenti (data_movimento);
CREATE INDEX movimenti_budget_id_idx ON movimenti (budget_id);

ALTER TABLE movimenti ENABLE ROW LEVEL SECURITY;

-- 3. Sessione Enable Banking (una sola riga)
CREATE TABLE eb_session (
  id          INTEGER PRIMARY KEY DEFAULT 1 CHECK (id = 1),
  session_id  TEXT NOT NULL,
  accounts    JSONB NOT NULL,             -- conti con uid e iban
  valid_until TIMESTAMPTZ,
  raw         JSONB,
  updated_at  TIMESTAMPTZ NOT NULL DEFAULT now()
);
ALTER TABLE eb_session ENABLE ROW LEVEL SECURITY;

-- 4. Snapshot dei saldi
CREATE TABLE saldi (
  id             BIGINT GENERATED ALWAYS AS IDENTITY PRIMARY KEY,
  account_uid    TEXT NOT NULL,
  balance_type   TEXT,
  name           TEXT,
  amount         NUMERIC(14,2),
  currency       TEXT,
  reference_date DATE,
  last_change_at TIMESTAMPTZ,
  raw            JSONB,
  fetched_at     TIMESTAMPTZ NOT NULL DEFAULT now()
);
CREATE INDEX saldi_account_fetched_idx ON saldi (account_uid, fetched_at DESC);
ALTER TABLE saldi ENABLE ROW LEVEL SECURITY;

-- 5. scheduler: resta solo last_run (mostrato nell'app)
ALTER TABLE scheduler DROP COLUMN IF EXISTS next_run;

-- 6. Legacy dello scraping
DROP TABLE IF EXISTS otp_relay;

COMMIT;
