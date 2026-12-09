-- Budget viaggi: ogni viaggio ha un budget pari a una percentuale del saldo
-- attuale del conto (in pianificazione si aggiorna in tempo reale; a "partenza"
-- viene congelato). I movimenti si assegnano a un viaggio con viaggio_id
-- (alternativo a budget_id). I viaggi non pesano sulla disponibilita' del mese.
CREATE TABLE IF NOT EXISTS viaggi (
  id               SERIAL PRIMARY KEY,
  nome             TEXT          NOT NULL,
  stato            TEXT          NOT NULL DEFAULT 'pianificazione'
                   CHECK (stato IN ('pianificazione', 'partenza', 'terminato')),
  perc_saldo       NUMERIC(6, 3) NOT NULL DEFAULT 33.333,
  budget_congelato NUMERIC(12, 2),
  creato_il        TIMESTAMPTZ   NOT NULL DEFAULT now()
);

ALTER TABLE movimenti
  ADD COLUMN IF NOT EXISTS viaggio_id INTEGER REFERENCES viaggi(id) ON DELETE SET NULL;
ALTER TABLE movimenti DROP CONSTRAINT IF EXISTS movimenti_budget_o_viaggio;
ALTER TABLE movimenti ADD CONSTRAINT movimenti_budget_o_viaggio
  CHECK (budget_id IS NULL OR viaggio_id IS NULL);
CREATE INDEX IF NOT EXISTS movimenti_viaggio_id_idx ON movimenti (viaggio_id);
