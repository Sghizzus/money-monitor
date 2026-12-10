-- Preventivi di costo di un viaggio (per ora solo la voce "Volo", scelta tra i
-- risultati di Google Voli). Non entrano nella spesa del viaggio: servono a
-- confrontare il costo previsto con il budget disponibile.
-- Una sola riga per (viaggio, voce): un nuovo preventivo sostituisce il vecchio.
CREATE TABLE IF NOT EXISTS viaggi_preventivi (
  id          SERIAL PRIMARY KEY,
  viaggio_id  INTEGER        NOT NULL REFERENCES viaggi(id) ON DELETE CASCADE,
  voce        TEXT           NOT NULL DEFAULT 'Volo',
  importo     NUMERIC(12, 2) NOT NULL,
  dettaglio   TEXT,
  creato_il   TIMESTAMPTZ    NOT NULL DEFAULT now(),
  UNIQUE (viaggio_id, voce)
);
