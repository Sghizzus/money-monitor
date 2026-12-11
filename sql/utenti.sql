-- Utenti dell'app (login Microsoft Entra ID).
-- L'identita' e' la coppia (tid, sub) del token, non l'email.
-- I nuovi utenti nascono in stato 'onboarding'; finche' l'onboarding (fase 3)
-- non esiste, si attivano a mano: UPDATE utenti SET stato = 'attivo' WHERE id = ...;
CREATE TABLE IF NOT EXISTS utenti (
  id             SERIAL PRIMARY KEY,
  tid            TEXT NOT NULL,
  sub            TEXT NOT NULL,
  nome           TEXT,
  email          TEXT,
  stato          TEXT NOT NULL DEFAULT 'onboarding'
                 CHECK (stato IN ('onboarding', 'attivo', 'sospeso')),
  creato_il      TIMESTAMPTZ NOT NULL DEFAULT now(),
  ultimo_accesso TIMESTAMPTZ,
  UNIQUE (tid, sub)
);

-- Accesso solo dalla connessione di servizio (che bypassa RLS), mai via API pubblica.
ALTER TABLE utenti ENABLE ROW LEVEL SECURITY;
