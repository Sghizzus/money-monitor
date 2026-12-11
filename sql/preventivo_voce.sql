-- Associa le spese effettive di un viaggio a una voce del preventivo.
-- Valori ammessi: le voci di viaggi_preventivi. NULL = spesa non associata.
-- Solo informativo per movimenti con viaggio_id valorizzato.

ALTER TABLE movimenti
  ADD COLUMN IF NOT EXISTS preventivo_voce TEXT
  CHECK (preventivo_voce IN ('Volo', 'Aeroporto', 'Alloggio', 'Noleggio auto', 'In loco'));

ALTER TABLE viaggi_spese
  ADD COLUMN IF NOT EXISTS preventivo_voce TEXT
  CHECK (preventivo_voce IN ('Volo', 'Aeroporto', 'Alloggio', 'Noleggio auto', 'In loco'));
