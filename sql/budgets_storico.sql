-- ============================================================
-- Storico della configurazione dei budget, uno snapshot per mese.
-- `budgets` resta la configurazione attuale; ogni modifica viene copiata
-- nello snapshot del mese corrente (vedi R/budgets_storico.R), mentre gli
-- snapshot dei mesi precedenti non vengono mai modificati.
-- Nessuna foreign key: lo storico sopravvive anche se un budget sparisce.
-- ============================================================

CREATE TABLE IF NOT EXISTS budgets_storico (
  mese           DATE          NOT NULL,   -- primo giorno del mese
  budget_id      INTEGER       NOT NULL,
  nome           TEXT          NOT NULL,
  ordine         INTEGER       NOT NULL,
  tipo           TEXT          NOT NULL
                   CHECK (tipo IN ('fisso', 'perc_guadagni', 'perc_residuo')),
  valore         NUMERIC(10,2) NOT NULL,
  accantonamento BOOLEAN       NOT NULL,
  attivo         BOOLEAN       NOT NULL,
  PRIMARY KEY (mese, budget_id)
);

ALTER TABLE budgets_storico ENABLE ROW LEVEL SECURITY;

-- Backfill: i mesi precedenti con movimenti ricevono la configurazione
-- attuale (le configurazioni passate non sono note), che da qui in poi
-- resta congelata. Il mese corrente lo gestisce l'app.
INSERT INTO budgets_storico
  (mese, budget_id, nome, ordine, tipo, valore, accantonamento, attivo)
SELECT m.mese, b.id, b.nome, b.ordine, b.tipo, b.valore, b.accantonamento, b.attivo
FROM budgets b
CROSS JOIN (
  SELECT DISTINCT date_trunc('month', data_movimento)::date AS mese
  FROM movimenti
  WHERE data_movimento < date_trunc('month', current_date)
) m
ON CONFLICT (mese, budget_id) DO NOTHING;
