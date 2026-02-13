# Simulateur de données télécom – niveau opérateur (version réduite)
# Packages nécessaires : tidyverse, lubridate, arrow, faker (pour noms aléatoires)

library(tidyverse)
library(lubridate)
library(arrow)
set.seed(2026)  # reproductibilité

n_customers <- 100000
start_date <- ymd("2024-01-01")
end_date   <- ymd("2025-06-30")  # période de 18 mois
obs_window <- 90                 # fenêtre d'observation (jours)
churn_lookahead <- 30           # on regarde si churn dans les 30j après obs

# ---- Table customers ----
customers <- tibble(
  customer_id = sprintf("CUST_%07d", 1:n_customers),
  gender = sample(c("M", "F"), n_customers, replace = TRUE, prob = c(0.48, 0.52)),
  age = round(rnorm(n_customers, mean = 42, sd = 14)),
  senior_citizen = as.integer(age > 65),
  married = sample(c(0,1), n_customers, replace = TRUE, prob = c(0.4, 0.6)),
  dependents = sample(c(0,1), n_customers, replace = TRUE, prob = c(0.7, 0.3)),
  tenure_days = round(runif(n_customers, min = 1, max = 1200)),
  contract_type = sample(c("month-to-month", "one-year", "two-year"),
                         n_customers, replace = TRUE, 
                         prob = c(0.45, 0.35, 0.20)),
  paperless_billing = sample(c(0,1), n_customers, replace = TRUE, prob = c(0.4,0.6)),
  payment_method = sample(c("electronic_check", "mailed_check", "bank_transfer", "credit_card"),
                          n_customers, replace = TRUE),
  monthly_charge = round(runif(n_customers, 30, 120), 2),
  total_charges = monthly_charge * (tenure_days/30) * runif(n_customers, 0.9, 1.1),
  churn_label = NA_character_  # rempli plus tard
)

# ---- Table usage_daily : consommation quotidienne sur les 18 mois ----
# Pour chaque client, générer une ligne par jour entre date_debut et date_fin
# On réduit pour l'exemple : on ne génère que pour 20% des clients aléatoires
# (sinon fichier énorme) – en réalité tout serait généré.
# Ici on garde 20% pour illustration; on peut aussi utiliser Spark.

set.seed(2026)
customers_sample <- customers %>% slice_sample(prop = 0.2) %>% pull(customer_id)

usage_daily <- expand_grid(
  customer_id = customers_sample,
  date = seq.Date(start_date, end_date, by = "day")
) %>%
  mutate(
    # consommation voix (minutes), data (Mo), sms
    calls_mins = round(pmax(0, rnorm(n(), mean = 30, sd = 20))),
    data_mb = round(pmax(0, rnorm(n(), mean = 500, sd = 400))),
    sms_count = rpois(n(), lambda = 10),
    # événements réseau : aléatoire, ~1% de jours avec problème
    network_issue = rbinom(n(), 1, prob = 0.01)
  )
# Sauvegarde Parquet
write_parquet(usage_daily, "data/usage_daily.parquet")

# ---- Table billing : factures mensuelles ----
# Pour chaque client, générer une facture par mois de présence
billing <- customers %>%
  mutate(
    start_month = floor_date(start_date - days(tenure_days), "month"),
    n_months = as.integer(interval(start_month, end_date) %/% months(1))
  ) %>%
  slice(rep(1:n(), times = n_months)) %>%
  group_by(customer_id) %>%
  mutate(
    bill_month = start_month + months(0:(n()-1)),
    amount_due = monthly_charge * (1 + rnorm(n(), 0, 0.05)),
    payment_date = bill_month + days(sample(c(5:40), n(), replace = TRUE,
                                            prob = c(rep(0.7,26), rep(0.3,10)))),
    paid = if_else(payment_date <= bill_month + days(30), 1, 0),
    delay_days = if_else(paid == 1, as.integer(payment_date - (bill_month + days(30))), 
                         as.integer(today() - (bill_month + days(30)))  # impayé
    )
  ) %>%
  ungroup() %>%
  select(customer_id, bill_month, amount_due, payment_date, paid, delay_days)
write_parquet(billing, "data/billing.parquet")

# ---- Table support_tickets : SAV ----
# env. 30% des clients ont au moins un ticket
ticket_count <- rbinom(n_customers, 1, 0.3) * rpois(n_customers, lambda = 2)
tickets <- customers %>%
  slice(rep(1:n(), times = ticket_count)) %>%
  group_by(customer_id) %>%
  mutate(
    ticket_date = sample(seq.Date(start_date, end_date, by = "day"), n()),
    category = sample(c("facturation", "technique", "commercial", "autre"),
                      n(), replace = TRUE, prob = c(0.4, 0.3, 0.2, 0.1)),
    resolution_days = round(rgamma(n(), shape = 2, scale = 3))
  ) %>%
  ungroup() %>%
  select(customer_id, ticket_date, category, resolution_days)
write_parquet(tickets, "data/support_tickets.parquet")

# ---- Table network_events : agrégation par jour (déjà incluse dans usage) ----
# Nous n'en créons pas de séparée pour simplifier, mais on pourrait.

# ---- Assignation du churn réel (pour apprentissage supervisé) ----
# On définit le churn si le client résilie dans les 30 jours suivant la fenêtre d'observation.
# Ici, on simule une probabilité de churn fonction de plusieurs indicateurs.

# Calcul du délai de paiement moyen par client
avg_delay <- billing %>%
  group_by(customer_id) %>%
  summarise(avg_delay = mean(delay_days, na.rm = TRUE), .groups = "drop")

# Calcul du nombre de tickets SAV par client (y compris ceux sans ticket)
ticket_count <- tickets %>%
  group_by(customer_id) %>%
  summarise(ticket_count = n(), .groups = "drop") %>%
  right_join(customers %>% select(customer_id), by = "customer_id") %>%
  mutate(ticket_count = replace_na(ticket_count, 0))

# Calcul de la probabilité de churn
churn_prob <- customers %>%
  left_join(avg_delay, by = "customer_id") %>%
  left_join(ticket_count, by = "customer_id") %>%
  mutate(
    tenure_score = -0.01 * tenure_days,
    contract_score = case_when(
      contract_type == "month-to-month" ~ 0.5,
      contract_type == "one-year" ~ 0.2,
      contract_type == "two-year" ~ 0
    ),
    age_score = -0.005 * age,
    avg_delay = replace_na(avg_delay, 0),
    logit = -2 + tenure_score + contract_score + age_score + 0.01 * avg_delay + 0.3 * ticket_count,
    prob = 1 / (1 + exp(-logit))
  ) %>%
  pull(prob)

customers <- customers %>%
  mutate(churn_label = as.integer(runif(n()) < churn_prob))

# Sauvegarde
write_parquet(customers, "data/customers.parquet")
