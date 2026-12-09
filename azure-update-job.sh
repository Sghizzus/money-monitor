#!/bin/bash
# ==============================================================
# Migra il Container App Job ESISTENTE dal vecchio scraping BBVA
# al flusso Enable Banking: nuovo cron (4 volte al giorno), nuovi
# secret, rimozione di quelli vecchi.
#
# Ordine consigliato:
#   1. esegui sql/enable_banking_setup.sql in Supabase
#   2. esegui autorizza.R in locale (salva la sessione nel db)
#   3. push su main (GitHub Actions costruisce e pubblica l'immagine)
#   4. esegui questo script
#   5. az containerapp job start ... per provare
# ==============================================================

set -e

RESOURCE_GROUP="money-monitor-rg"
JOB_NAME="money-monitor-job"
CRON="0 7,11,15,19 * * *"           # UTC: 08, 12, 16, 20 in inverno (CET)

EB_APP_ID="${EB_APP_ID:-a8c8ff29-b271-4126-814b-c24df3ca5cb5}"
EB_PEM_FILE="${EB_PEM_FILE:-${EB_APP_ID}.pem}"
# PEM su una riga, con a-capo letterali (az su Windows non gestisce bene
# gli a-capo veri). Il codice R li riconverte in a-capo.
EB_PRIVATE_KEY="$(awk '{printf "%s\\n", $0}' "$EB_PEM_FILE")"

echo ">>> Nuovo secret con la chiave privata..."
az containerapp job secret set \
  --name "$JOB_NAME" \
  --resource-group "$RESOURCE_GROUP" \
  --secrets "eb-private-key=${EB_PRIVATE_KEY}"

echo ">>> Cron, retry e variabili d'ambiente..."
az containerapp job update \
  --name "$JOB_NAME" \
  --resource-group "$RESOURCE_GROUP" \
  --cron-expression "$CRON" \
  --replica-timeout 600 \
  --replica-retry-limit 0 \
  --set-env-vars \
      "EB_PRIVATE_KEY=secretref:eb-private-key" \
      "EB_APP_ID=${EB_APP_ID}" \
  --remove-env-vars \
      BBVA_USER BBVA_PASSWORD BBVA_CUSTOMER_ID BBVA_ACCOUNT_ID

echo ">>> Rimuovo i vecchi secret BBVA..."
az containerapp job secret remove \
  --name "$JOB_NAME" \
  --resource-group "$RESOURCE_GROUP" \
  --secret-names bbva-user bbva-password bbva-customer-id bbva-account-id \
  --yes

echo ">>> Fatto. Per provare subito:"
echo "  az containerapp job start --name $JOB_NAME --resource-group $RESOURCE_GROUP"
