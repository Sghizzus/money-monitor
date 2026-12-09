#!/bin/bash
# ==============================================================
# Setup Azure Container Registry + Container App Job
# Eseguire una volta sola per il deploy iniziale.
# Richiede Azure CLI installata e autenticata (az login).
#
# Il job scarica movimenti e saldi da Enable Banking e li salva nel db.
# Gira 4 volte al giorno: PSD2 permette alle banche di limitare a ~4 le
# letture senza utente presente, oltre le quali l'API risponde 429.
# Se cambi gli orari, aggiorna anche R/eb_schedule.R (mostra il "prossimo
# aggiornamento" nell'app).
#
# Per un job gia' esistente (migrazione dal vecchio scraping) usa
# azure-update-job.sh.
# ==============================================================

set -e

# --- Variabili (modifica secondo necessità) ---
RESOURCE_GROUP="money-monitor-rg"
LOCATION_RG="westeurope"            # region del resource group già esistente
LOCATION="italynorth"               # region delle risorse (ACR già creato dal portale)
ACR_NAME="moneymonitoracr"          # solo lettere e numeri, unico globalmente
IMAGE_NAME="money-monitor"
IMAGE_TAG="latest"
ENV_NAME="money-monitor-env"
JOB_NAME="money-monitor-job"
CRON="0 7,11,15,19 * * *"           # UTC: 08, 12, 16, 20 in inverno (CET)

# Credenziali — non scrivere i valori qui: vengono letti dall'ambiente/file
DB_PWD="${DB_PWD}"
EB_APP_ID="${EB_APP_ID:-a8c8ff29-b271-4126-814b-c24df3ca5cb5}"
EB_PEM_FILE="${EB_PEM_FILE:-${EB_APP_ID}.pem}"
# PEM su una riga, con a-capo letterali (az su Windows non gestisce bene
# gli a-capo veri). Il codice R li riconverte in a-capo.
EB_PRIVATE_KEY="$(awk '{printf "%s\\n", $0}' "$EB_PEM_FILE")"

# --- 1. Resource Group (già esistente, idempotente) ---
echo ">>> Resource group..."
az group create \
  --name "$RESOURCE_GROUP" \
  --location "$LOCATION_RG"

# --- 2. Azure Container Registry (già creato dal portale, skip) ---
# az acr create \
#   --resource-group "$RESOURCE_GROUP" \
#   --name "$ACR_NAME" \
#   --sku Basic \
#   --admin-enabled true

# --- 3. Build e push dell'immagine ---
echo ">>> Build e push dell'immagine Docker..."
az acr build \
  --registry "$ACR_NAME" \
  --image "$IMAGE_NAME:$IMAGE_TAG" \
  .

# --- 4. Container Apps Environment ---
echo ">>> Creo il Container Apps Environment..."
az containerapp env create \
  --name "$ENV_NAME" \
  --resource-group "$RESOURCE_GROUP" \
  --location "$LOCATION"

# --- 5. Container App Job (4 volte al giorno) ---
echo ">>> Creo il Container App Job..."

ACR_SERVER=$(az acr show --name "$ACR_NAME" --query "loginServer" -o tsv)
az acr update -n "$ACR_NAME" --admin-enabled true
ACR_PASSWORD=$(az acr credential show --name "$ACR_NAME" --query "passwords[0].value" -o tsv)

# replica-retry-limit 0: un retry consumerebbe un'altra lettura della quota PSD2
az containerapp job create \
  --name "$JOB_NAME" \
  --resource-group "$RESOURCE_GROUP" \
  --environment "$ENV_NAME" \
  --trigger-type "Schedule" \
  --cron-expression "$CRON" \
  --replica-timeout 600 \
  --replica-retry-limit 0 \
  --image "${ACR_SERVER}/${IMAGE_NAME}:${IMAGE_TAG}" \
  --registry-server "$ACR_SERVER" \
  --registry-username "$ACR_NAME" \
  --registry-password "$ACR_PASSWORD" \
  --cpu 0.5 \
  --memory 1.0Gi \
  --secrets \
      "db-pwd=${DB_PWD}" \
      "eb-private-key=${EB_PRIVATE_KEY}" \
  --env-vars \
      "DB_PWD=secretref:db-pwd" \
      "EB_PRIVATE_KEY=secretref:eb-private-key" \
      "EB_APP_ID=${EB_APP_ID}"

echo ">>> Deploy completato."
echo "    Job: $JOB_NAME"
echo "    Immagine: ${ACR_SERVER}/${IMAGE_NAME}:${IMAGE_TAG}"
echo ""
echo "Per aggiornare l'immagine dopo modifiche al codice (lo fa GitHub Actions ad ogni push su main):"
echo "  az acr build --registry $ACR_NAME --image $IMAGE_NAME:$IMAGE_TAG ."
echo "  az containerapp job update --name $JOB_NAME --resource-group $RESOURCE_GROUP --image ${ACR_SERVER}/${IMAGE_NAME}:${IMAGE_TAG}"
echo ""
echo "Per lanciare subito un'esecuzione di prova:"
echo "  az containerapp job start --name $JOB_NAME --resource-group $RESOURCE_GROUP"
