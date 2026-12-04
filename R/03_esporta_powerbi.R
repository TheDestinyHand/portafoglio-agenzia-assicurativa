# =============================================================================
# 03_esporta_powerbi.R
# Prepara i file per Power BI nella cartella powerbi/:
#   - CSV in formato italiano (separatore ";" e virgola decimale), così Power BI
#     con impostazioni italiane legge i numeri correttamente;
#   - valori VERO/FALSO convertiti in 1/0, più comodi da sommare in DAX;
#   - una tabella prodotti (dimensione) e una tabella dei premi di competenza.
# Eseguire dalla cartella principale del progetto, dopo il report
# (le liste in output/ vengono prodotte dal report).
# =============================================================================

source("R/funzioni.R")
d <- carica_dati("data")
dir.create("powerbi", showWarnings = FALSE)

a01 <- function(df) mutate(df, across(where(is.logical), as.integer),
                            across(where(is.double), ~ round(.x, 4)))
scrivi <- function(df, nome) write_csv2(a01(df), file.path("powerbi", nome), na = "")

prodotti <- tibble(
  prodotto = names(PROVV),
  ramo     = ifelse(names(PROVV) %in% DANNI, "Danni", "Vita"),
  gruppo   = case_when(names(PROVV) == "RCA" ~ "RC auto",
                       names(PROVV) %in% DANNI ~ "Altri danni",
                       names(PROVV) == "RISPARMIO" ~ "Vita premi unici",
                       TRUE ~ "Vita premi annui"),
  aliquota_provvigione = unname(PROVV),
  ordine   = seq_along(PROVV)
)

competenza <- competenza_annua(d$titoli |> filter(prodotto %in% DANNI), anni = 2012:2026) |>
  left_join(d$polizze |> select(id_polizza, id_cliente), by = "id_polizza") |>
  group_by(id_cliente, prodotto, anno) |>
  summarise(premio_competenza = round(sum(premio_competenza), 2),
            esposizione_anni = round(sum(esposizione), 4), .groups = "drop") |>
  mutate(data_anno = as.Date(sprintf("%d-01-01", anno)))

scrivi(d$clienti,  "clienti.csv")
scrivi(d$polizze,  "polizze.csv")
scrivi(d$titoli,   "titoli.csv")
scrivi(d$sinistri, "sinistri.csv")
scrivi(d$rinnovi,  "rinnovi.csv")
scrivi(prodotti,   "prodotti.csv")
scrivi(competenza, "premi_competenza.csv")
scrivi(read_csv("output/lista_chiamate_dic2026_gen2027.csv", show_col_types = FALSE),
       "lista_chiamate.csv")
scrivi(read_csv("output/proposte_cross_selling.csv", show_col_types = FALSE),
       "proposte_cross_selling.csv")

cat("File per Power BI scritti in powerbi/\n")
