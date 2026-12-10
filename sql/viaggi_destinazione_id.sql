-- Identificativo della destinazione usato per la ricerca voli: codice IATA
-- oppure id Google della citta' (es. /m/04jpl per Londra). `destinazione`
-- resta il nome da mostrare (es. "Londra, Regno Unito").
ALTER TABLE viaggi ADD COLUMN IF NOT EXISTS destinazione_id TEXT;
