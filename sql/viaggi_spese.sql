-- Spese manuali (fittizie) di un viaggio: costi non presenti tra i movimenti
-- del conto, es. un volo pagato dal conto in comune con soldi inviati da me.
-- Si sommano alla spesa del viaggio.
CREATE TABLE IF NOT EXISTS viaggi_spese (
  id          SERIAL PRIMARY KEY,
  viaggio_id  INTEGER       NOT NULL REFERENCES viaggi(id) ON DELETE CASCADE,
  data        DATE          NOT NULL DEFAULT CURRENT_DATE,
  descrizione TEXT          NOT NULL,
  importo     NUMERIC(12, 2) NOT NULL,
  creato_il   TIMESTAMPTZ   NOT NULL DEFAULT now()
);
CREATE INDEX IF NOT EXISTS viaggi_spese_viaggio_idx ON viaggi_spese (viaggio_id);
