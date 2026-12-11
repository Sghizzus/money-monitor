-- Fase 2: conti, proprietari e separazione dei dati per utente.
-- Tutti i dati esistenti vengono assegnati all'unico utente registrato (lo script
-- si ferma se gli utenti non sono esattamente uno). Nessuna riga viene cancellata:
-- le colonne di annotazione su `movimenti` (ignora, budget_id, viaggio_id,
-- preventivo_voce) restano dove sono ma l'app smette di usarle.
BEGIN;

DO $$
BEGIN
  IF (SELECT count(*) FROM utenti) <> 1 THEN
    RAISE EXCEPTION 'Atteso esattamente un utente, trovati %', (SELECT count(*) FROM utenti);
  END IF;
END $$;

-- Gli utenti nuovi sono attivi subito (senza conti collegati vedono schermate vuote).
ALTER TABLE utenti ALTER COLUMN stato SET DEFAULT 'attivo';
UPDATE utenti SET stato = 'attivo' WHERE stato = 'onboarding';

-- Conti e titolari (un conto in comune ha una riga per ciascun titolare).
CREATE TABLE conti (
  account_uid TEXT PRIMARY KEY,
  nome        TEXT,
  iban        TEXT,
  creato_il   TIMESTAMPTZ NOT NULL DEFAULT now()
);
CREATE TABLE conti_utenti (
  account_uid TEXT    NOT NULL REFERENCES conti(account_uid) ON DELETE CASCADE,
  utente_id   INTEGER NOT NULL REFERENCES utenti(id) ON DELETE CASCADE,
  PRIMARY KEY (account_uid, utente_id)
);
CREATE INDEX conti_utenti_utente_idx ON conti_utenti (utente_id);

INSERT INTO conti (account_uid, iban)
SELECT account_uid, max(iban) FROM movimenti GROUP BY account_uid;
INSERT INTO conti (account_uid)
SELECT DISTINCT account_uid FROM saldi
ON CONFLICT (account_uid) DO NOTHING;
INSERT INTO conti_utenti (account_uid, utente_id)
SELECT account_uid, (SELECT id FROM utenti) FROM conti;

-- Proprietario di budget, storico budget e viaggi.
ALTER TABLE budgets ADD COLUMN utente_id INTEGER REFERENCES utenti(id) ON DELETE CASCADE;
UPDATE budgets SET utente_id = (SELECT id FROM utenti);
ALTER TABLE budgets ALTER COLUMN utente_id SET NOT NULL;
CREATE INDEX budgets_utente_idx ON budgets (utente_id);

ALTER TABLE budgets_storico ADD COLUMN utente_id INTEGER REFERENCES utenti(id) ON DELETE CASCADE;
UPDATE budgets_storico SET utente_id = (SELECT id FROM utenti);
ALTER TABLE budgets_storico ALTER COLUMN utente_id SET NOT NULL;
CREATE INDEX budgets_storico_utente_idx ON budgets_storico (utente_id);

ALTER TABLE viaggi ADD COLUMN utente_id INTEGER REFERENCES utenti(id) ON DELETE CASCADE;
UPDATE viaggi SET utente_id = (SELECT id FROM utenti);
ALTER TABLE viaggi ALTER COLUMN utente_id SET NOT NULL;
CREATE INDEX viaggi_utente_idx ON viaggi (utente_id);

-- Impostazioni per utente (compreso l'IBAN dello stipendio, prima fisso nel codice).
ALTER TABLE impostazioni ADD COLUMN utente_id INTEGER REFERENCES utenti(id) ON DELETE CASCADE;
UPDATE impostazioni SET utente_id = (SELECT id FROM utenti);
ALTER TABLE impostazioni ALTER COLUMN utente_id SET NOT NULL;
ALTER TABLE impostazioni DROP CONSTRAINT impostazioni_pkey;
ALTER TABLE impostazioni ADD PRIMARY KEY (utente_id, chiave);
INSERT INTO impostazioni (utente_id, chiave, valore)
SELECT id, 'iban_stipendio', 'IT87O0830401813000013086658' FROM utenti
ON CONFLICT (utente_id, chiave) DO NOTHING;

-- Annotazioni dei movimenti, per utente.
CREATE TABLE movimenti_annotazioni (
  movimento_id    BIGINT  NOT NULL REFERENCES movimenti(id) ON DELETE CASCADE,
  utente_id       INTEGER NOT NULL REFERENCES utenti(id) ON DELETE CASCADE,
  ignora          BOOLEAN NOT NULL DEFAULT FALSE,
  budget_id       INTEGER REFERENCES budgets(id) ON DELETE SET NULL,
  viaggio_id      INTEGER REFERENCES viaggi(id) ON DELETE SET NULL,
  preventivo_voce TEXT CHECK (preventivo_voce IN ('Volo', 'Aeroporto', 'Alloggio', 'Noleggio auto', 'In loco')),
  PRIMARY KEY (movimento_id, utente_id),
  CHECK (budget_id IS NULL OR viaggio_id IS NULL)
);
CREATE INDEX movimenti_annotazioni_utente_idx ON movimenti_annotazioni (utente_id);
CREATE INDEX movimenti_annotazioni_budget_idx ON movimenti_annotazioni (budget_id);
CREATE INDEX movimenti_annotazioni_viaggio_idx ON movimenti_annotazioni (viaggio_id);

INSERT INTO movimenti_annotazioni
  (movimento_id, utente_id, ignora, budget_id, viaggio_id, preventivo_voce)
SELECT id, (SELECT id FROM utenti), ignora, budget_id, viaggio_id, preventivo_voce
FROM movimenti
WHERE ignora OR budget_id IS NOT NULL OR viaggio_id IS NOT NULL OR preventivo_voce IS NOT NULL;

ALTER TABLE conti ENABLE ROW LEVEL SECURITY;
ALTER TABLE conti_utenti ENABLE ROW LEVEL SECURITY;
ALTER TABLE movimenti_annotazioni ENABLE ROW LEVEL SECURITY;

COMMIT;
