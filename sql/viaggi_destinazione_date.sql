-- Destinazione e date di un viaggio, usate per preventivare il volo.
-- destinazione: codice IATA dell'aeroporto o della citta' (es. LIS, LON).
-- data_ritorno e' facoltativa (NULL = solo andata); le date sono facoltative
-- finche' il viaggio non viene preventivato.
ALTER TABLE viaggi
  ADD COLUMN IF NOT EXISTS destinazione TEXT,
  ADD COLUMN IF NOT EXISTS data_andata  DATE,
  ADD COLUMN IF NOT EXISTS data_ritorno DATE;

ALTER TABLE viaggi
  DROP CONSTRAINT IF EXISTS viaggi_date_check;
ALTER TABLE viaggi
  ADD CONSTRAINT viaggi_date_check
  CHECK (data_ritorno IS NULL OR data_andata IS NULL OR data_ritorno >= data_andata);
