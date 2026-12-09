-- Impostazioni dell'applicazione (chiave/valore).
-- viaggi_perc_saldo: percentuale del saldo attuale destinata al budget di ogni
-- viaggio (uguale per tutti i viaggi, modificabile dall'app).
CREATE TABLE IF NOT EXISTS impostazioni (
  chiave TEXT PRIMARY KEY,
  valore TEXT NOT NULL
);

INSERT INTO impostazioni (chiave, valore) VALUES ('viaggi_perc_saldo', '33.333')
ON CONFLICT (chiave) DO NOTHING;

-- La percentuale non e' piu' per singolo viaggio
ALTER TABLE viaggi DROP COLUMN IF EXISTS perc_saldo;
