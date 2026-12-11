# Pacchetti e impostazioni globali dell'app.
# Le funzioni (UI, moduli server, accesso ai dati) stanno in R/ e vengono
# caricate automaticamente da Shiny.
library(shiny)
library(bslib)
library(bsicons)
library(tidyverse)
library(DBI)
library(RPostgres)
library(scales)
library(thematic)
library(lubridate)
library(tidyr)
library(DT)

# Niente codici colore ANSI (es. [32m) nei messaggi di errore di cli/ellmer
options(cli.num_colors = 1)
