-- Numero di viaggiatori di un viaggio, valido per tutte le voci del preventivo.
-- Le voci di viaggi_preventivi sono totali per tutto il gruppo; il costo per
-- viaggiatore si ottiene dividendo il totale per questo numero.
ALTER TABLE viaggi
  ADD COLUMN IF NOT EXISTS viaggiatori INTEGER NOT NULL DEFAULT 1;

ALTER TABLE viaggi
  DROP CONSTRAINT IF EXISTS viaggi_viaggiatori_check;
ALTER TABLE viaggi
  ADD CONSTRAINT viaggi_viaggiatori_check CHECK (viaggiatori >= 1);
