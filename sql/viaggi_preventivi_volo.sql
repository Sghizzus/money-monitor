-- Dettagli del volo scelto nel preventivo: link per proseguire con la
-- prenotazione (ricerca su Google Voli) e date del volo scelto, che possono
-- differire da quelle richieste se si e' preferita una data alternativa piu'
-- economica.
ALTER TABLE viaggi_preventivi
  ADD COLUMN IF NOT EXISTS link         TEXT,
  ADD COLUMN IF NOT EXISTS data_andata  DATE,
  ADD COLUMN IF NOT EXISTS data_ritorno DATE;
