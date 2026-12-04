#!/usr/bin/env bash
# Esegue l'intera pipeline nell'ordine corretto, dalla cartella principale del progetto.
# Requisiti: R con i pacchetti elencati nel README e Quarto.
set -euo pipefail
cd "$(dirname "$0")"
export LANG="${LANG:-C.UTF-8}"

Rscript R/01_simula_dati.R                      # dati simulati in data/
Rscript R/02_dati_aggiuntivi.R                  # imprese e polizze vita in data/
quarto render report/analisi_portafoglio.qmd    # report HTML e liste in output/
Rscript R/03_esporta_powerbi.R                  # file per Power BI in powerbi/
Rscript R/04_dati_simulatori.R                  # simulatori/parametri.json e simulatori/index.html
