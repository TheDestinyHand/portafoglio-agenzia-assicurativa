# =============================================================================
# 02_dati_aggiuntivi.R
# Informazioni aggiuntive simulate, senza modificare i dati di 01_simula_dati.R:
#
#   data/imprese.csv        per ogni cliente impresa: settore, dimensione,
#                           valore dei beni da assicurare, classe di rischio
#                           catastrofale, copertura CatNat risultante in agenzia
#   data/vita_dettagli.csv  per ogni polizza di risparmio: durata, scadenza,
#                           rendimento medio e valore stimato oggi
#
# Tutti i valori (tassi, rendimenti, quote) sono ipotetici.
# Eseguire dalla cartella principale del progetto, dopo 01_simula_dati.R.
# =============================================================================

suppressPackageStartupMessages({ library(dplyr); library(readr) })
set.seed(3)
DATA_RIF <- as.Date("2026-11-30")

clienti <- read_csv("data/clienti.csv", show_col_types = FALSE)
polizze <- read_csv("data/polizze.csv", show_col_types = FALSE)

# --- Imprese ------------------------------------------------------------------
imprese <- clienti |> filter(tipo == "Impresa") |> select(id_cliente)
n <- nrow(imprese)
dimensione <- sample(c("Micro", "Piccola", "Media"), n, TRUE, prob = c(0.70, 0.25, 0.05))
mediana_beni <- c(Micro = 250e3, Piccola = 1.2e6, Media = 6e6)

imprese <- imprese |>
  mutate(
    settore = sample(c("Commercio", "Manifattura e artigianato", "Servizi",
                       "Turismo e ristorazione", "Edilizia"), n, TRUE,
                     prob = c(0.30, 0.25, 0.20, 0.15, 0.10)),
    dimensione = dimensione,
    beni_assicurabili = round(mediana_beni[dimensione] * rlnorm(n, 0, 0.6), -3),
    rischio_catastrofale = sample(c("Basso", "Medio", "Alto"), n, TRUE, prob = c(.4, .4, .2))
  )

ha_multirischi <- polizze |>
  filter(prodotto == "MULTIRISCHI", is.na(data_fine)) |> distinct(id_cliente) |> pull()

imprese <- imprese |>
  mutate(
    multirischi_in_agenzia = id_cliente %in% ha_multirischi,
    # chi ha la multirischi in agenzia ha la garanzia CatNat in circa metà dei casi;
    # per gli altri l'agenzia non sa se sono assicurati altrove
    catnat_in_agenzia = multirischi_in_agenzia & runif(n) < 0.45
  )

write_csv(imprese, "data/imprese.csv")

# --- Polizze di risparmio -----------------------------------------------------
vita <- polizze |>
  filter(prodotto == "RISPARMIO", is.na(data_fine)) |>
  select(id_polizza, id_cliente, data_inizio, capitale_versato = premio)

anni_dal <- function(d) as.numeric(DATA_RIF - d) / 365.25
vita <- vita |>
  rowwise() |>
  mutate(
    # durata contrattuale: la più breve tra 10, 15, 20 e 25 anni che non è ancora scaduta
    durata_anni = c(10, 15, 20, 25)[which(as.Date(sprintf("%d-%s",
                    as.integer(format(data_inizio, "%Y")) + c(10, 15, 20, 25),
                    format(data_inizio, "%m-%d"))) > DATA_RIF)[1]]
  ) |>
  ungroup() |>
  mutate(
    data_scadenza = as.Date(sprintf("%d-%s", as.integer(format(data_inizio, "%Y")) + durata_anni,
                                    format(data_inizio, "%m-%d"))),
    fine_penali = as.Date(sprintf("%d-%s", as.integer(format(data_inizio, "%Y")) + 5,
                                  format(data_inizio, "%m-%d"))),
    rendimento_medio = round(pmax(rnorm(n(), 0.021, 0.004), 0.005), 4),
    valore_attuale = round(capitale_versato * (1 + rendimento_medio)^anni_dal(data_inizio), 2)
  )

write_csv(vita, "data/vita_dettagli.csv")
cat(sprintf("Imprese: %d (attive con multirischi: %d) | Polizze di risparmio in vigore: %d\n",
            nrow(imprese), sum(imprese$multirischi_in_agenzia), nrow(vita)))
