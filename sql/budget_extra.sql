-- Budget "extra" (es. regali): non riducono la disponibilita' del mese e il
-- loro importo puo' essere una percentuale del saldo a inizio mese
-- (tipo 'perc_saldo'). Se le spese assegnate superano l'importo, il mese e'
-- "sforato" negli achievement.
ALTER TABLE budgets ADD COLUMN IF NOT EXISTS extra BOOLEAN NOT NULL DEFAULT FALSE;
ALTER TABLE budgets_storico ADD COLUMN IF NOT EXISTS extra BOOLEAN NOT NULL DEFAULT FALSE;

ALTER TABLE budgets DROP CONSTRAINT IF EXISTS budgets_tipo_check;
ALTER TABLE budgets ADD CONSTRAINT budgets_tipo_check
  CHECK (tipo IN ('fisso', 'perc_guadagni', 'perc_residuo', 'perc_saldo'));
ALTER TABLE budgets_storico DROP CONSTRAINT IF EXISTS budgets_storico_tipo_check;
ALTER TABLE budgets_storico ADD CONSTRAINT budgets_storico_tipo_check
  CHECK (tipo IN ('fisso', 'perc_guadagni', 'perc_residuo', 'perc_saldo'));
