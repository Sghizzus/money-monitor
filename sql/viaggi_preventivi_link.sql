-- Link per proseguire con la prenotazione del volo scelto (pagina Google Voli).
ALTER TABLE viaggi_preventivi ADD COLUMN IF NOT EXISTS link TEXT;
