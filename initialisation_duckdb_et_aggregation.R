library(duckdb)
library(DBI)
library(dplyr, warn.conflicts = FALSE)
library(dbplyr)

# Connexion à une base de données en mémoire
#con <- dbConnect(duckdb::duckdb(), dbdir = ":memory:")
data_wd <- "D:/Treatment/R_WorkSpace/prediction-churn-et-alerte/data"
con <- dbConnect(duckdb::duckdb(), dbdir = "data_wd")



# Exposer les fichiers Parquet comme des vues SQL
dbExecute(con, "CREATE VIEW customers AS SELECT * FROM read_parquet('data/customers.parquet')")
dbExecute(con, "CREATE VIEW usage_daily AS SELECT * FROM read_parquet('data/usage_daily.parquet')")
dbExecute(con, "CREATE VIEW billing AS SELECT * FROM read_parquet('data/billing.parquet')")
dbExecute(con, "CREATE VIEW tickets AS SELECT * FROM read_parquet('data/support_tickets.parquet')")

# Requête d'agrégation sur une fenêtre de 90 jours (fenêtre d'observation)
# Nous définissons une date de référence : par exemple 2025-01-01 (début de la fenêtre de prédiction)
ref_date <- as.Date("2025-01-01")
obs_start <- ref_date - days(90)
obs_end   <- ref_date - days(1)

query <- "
CREATE OR REPLACE VIEW customer_features AS
WITH usage_agg AS (
  SELECT 
    customer_id,
    AVG(calls_mins) AS avg_calls_mins,
    AVG(data_mb) AS avg_data_mb,
    AVG(sms_count) AS avg_sms,
    SUM(network_issue) AS total_network_issues,
    COUNT(*) AS days_observed
  FROM usage_daily
  WHERE date BETWEEN ? AND ?
  GROUP BY customer_id
),
billing_agg AS (
  SELECT 
    customer_id,
    COUNT(*) AS months_billed,
    AVG(amount_due) AS avg_bill,
    SUM(CASE WHEN paid = 0 THEN 1 ELSE 0 END) AS unpaid_months,
    AVG(CASE WHEN paid = 1 THEN delay_days ELSE NULL END) AS avg_delay_days,
    MAX(CASE WHEN paid = 0 THEN 1 ELSE 0 END) AS has_unpaid
  FROM billing
  WHERE bill_month BETWEEN ? AND ?
  GROUP BY customer_id
),
ticket_agg AS (
  SELECT 
    customer_id,
    COUNT(*) AS total_tickets,
    COUNT(CASE WHEN category = 'technique' THEN 1 END) AS tech_tickets,
    AVG(resolution_days) AS avg_resolution_days
  FROM tickets
  WHERE ticket_date BETWEEN ? AND ?
  GROUP BY customer_id
)
SELECT 
  c.customer_id,
  c.gender,
  c.age,
  c.senior_citizen,
  c.married,
  c.dependents,
  c.tenure_days,
  c.contract_type,
  c.paperless_billing,
  c.payment_method,
  c.monthly_charge,
  c.total_charges,
  c.churn_label,
  -- features usage
  u.avg_calls_mins,
  u.avg_data_mb,
  u.avg_sms,
  u.total_network_issues,
  u.days_observed,
  -- features billing
  b.months_billed,
  b.avg_bill,
  b.unpaid_months,
  b.avg_delay_days,
  b.has_unpaid,
  -- features tickets
  t.total_tickets,
  t.tech_tickets,
  t.avg_resolution_days
FROM customers c
LEFT JOIN usage_agg u ON c.customer_id = u.customer_id
LEFT JOIN billing_agg b ON c.customer_id = b.customer_id
LEFT JOIN ticket_agg t ON c.customer_id = t.customer_id
WHERE c.churn_label IS NOT NULL  -- seulement les clients avec label connu
"

# Exécution avec paramètres
dbExecute(con, sqlInterpolate(con, query, 
                              obs_start, obs_end,
                              obs_start, obs_end,
                              obs_start, obs_end))

# Rapatrier le résultat dans R
features_tbl <- tbl(con, "customer_features") %>% collect()

# Sauvegarder en format Parquet
write_parquet(features_tbl, "data/features_tbl.parquet")
