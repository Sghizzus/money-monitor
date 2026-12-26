-- Attiva la row level security sulle tabelle che ne erano prive.
-- Senza policy, i ruoli anon/authenticated (API Supabase) non vedono nulla;
-- l'app si collega come postgres (BYPASSRLS), quindi non cambia nulla.
ALTER TABLE chores_log         ENABLE ROW LEVEL SECURITY;
ALTER TABLE impostazioni       ENABLE ROW LEVEL SECURITY;
ALTER TABLE viaggi             ENABLE ROW LEVEL SECURITY;
ALTER TABLE viaggi_preventivi  ENABLE ROW LEVEL SECURITY;
ALTER TABLE viaggi_spese       ENABLE ROW LEVEL SECURITY;
