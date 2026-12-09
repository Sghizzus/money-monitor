-- Budget con valore calcolato a inizio mese: se `auto_consuntivo` e' TRUE, alla
-- creazione dello snapshot del mese (vedi R/budgets_storico.R) il `valore`
-- (tipo 'fisso') diventa la media mensile delle spese effettive assegnate al
-- budget negli ultimi 3 mesi. Durante il mese il valore resta modificabile a mano.
ALTER TABLE budgets ADD COLUMN IF NOT EXISTS auto_consuntivo BOOLEAN NOT NULL DEFAULT FALSE;
ALTER TABLE budgets_storico ADD COLUMN IF NOT EXISTS auto_consuntivo BOOLEAN NOT NULL DEFAULT FALSE;

-- Ripristina i vincoli sul tipo (nessun tipo 'media_consuntivo')
ALTER TABLE budgets DROP CONSTRAINT IF EXISTS budgets_tipo_check;
ALTER TABLE budgets ADD CONSTRAINT budgets_tipo_check
  CHECK (tipo IN ('fisso', 'perc_guadagni', 'perc_residuo'));
ALTER TABLE budgets_storico DROP CONSTRAINT IF EXISTS budgets_storico_tipo_check;
ALTER TABLE budgets_storico ADD CONSTRAINT budgets_storico_tipo_check
  CHECK (tipo IN ('fisso', 'perc_guadagni', 'perc_residuo'));
