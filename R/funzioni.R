# =============================================================================
# funzioni.R
# Funzioni di supporto usate dal report: caricamento dati, tema grafico,
# calcolo dei premi di competenza e delle esposizioni.
# =============================================================================

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(readr)
  library(ggplot2)
  library(scales)
})

DATA_RIF <- as.Date("2026-11-30")

# --- Palette (ordine fisso dei colori categoriali) ---------------------------
COL <- c(blu = "#257de0", arancio = "#f47230", acqua = "#00b894", giallo = "#f2a600",
         magenta = "#ee7fac", verde = "#008a17", viola = "#6a4ce2", rosso = "#ec4647")
COL_PROD <- c(RCA = "#257de0", CASA = "#f47230", INFORTUNI = "#00b894",
              SALUTE = "#f2a600", MULTIRISCHI = "#ee7fac", TCM = "#008a17",
              PIP = "#6a4ce2", RISPARMIO = "#ec4647")
GRIGIO <- "#8a8a8a"

tema <- function(base = 11) {
  theme_minimal(base_size = base) +
    theme(
      plot.title       = element_text(face = "bold", size = base + 2),
      plot.subtitle    = element_text(colour = "#555555", margin = margin(b = 8)),
      plot.caption     = element_text(colour = "#777777", size = base - 2, hjust = 0),
      panel.grid.minor = element_blank(),
      panel.grid.major = element_line(colour = "#e6e6e6", linewidth = 0.3),
      axis.title       = element_text(colour = "#555555", size = base - 1),
      axis.text        = element_text(colour = "#555555"),
      legend.position  = "top",
      legend.justification = "left",
      legend.title     = element_blank(),
      strip.text       = element_text(face = "bold", hjust = 0)
    )
}
euro <- label_currency(prefix = "", suffix = " €", big.mark = ".", decimal.mark = ",")
euro_k <- label_currency(prefix = "", suffix = "k €", scale = 1e-3, big.mark = ".",
                         decimal.mark = ",", accuracy = 1)
perc <- label_percent(accuracy = 1, decimal.mark = ",")
num  <- label_number(big.mark = ".", decimal.mark = ",")

# --- Caricamento --------------------------------------------------------------
carica_dati <- function(dir = "data") {
  rd <- function(f) read_csv(file.path(dir, f), show_col_types = FALSE)
  list(
    clienti  = rd("clienti.csv"),
    polizze  = rd("polizze.csv"),
    titoli   = rd("titoli.csv"),
    sinistri = rd("sinistri.csv"),
    rinnovi  = rd("rinnovi.csv"),
    prossimi = rd("prossimi.csv")
  )
}

classe_eta <- function(e) cut(e, c(-Inf, 29, 44, 59, 74, Inf),
                              labels = c("<30", "30-44", "45-59", "60-74", "75+"))

# --- Premi di competenza ------------------------------------------------------
# Un premio annuo che copre [inizio, fine) viene ripartito tra gli anni solari
# in proporzione ai giorni (pro rata temporis), fermandosi alla data di
# riferimento per l'anno in corso.
competenza_annua <- function(titoli, anni = 2014:2026, rif = DATA_RIF) {
  out <- lapply(anni, function(y) {
    a <- as.Date(sprintf("%d-01-01", y))
    b <- min(as.Date(sprintf("%d-01-01", y + 1)), rif + 1)
    giorni <- pmax(0, as.numeric(pmin(titoli$fine_periodo, b) - pmax(titoli$inizio_periodo, a)))
    durata <- as.numeric(titoli$fine_periodo - titoli$inizio_periodo)
    tibble(anno = y, id_polizza = titoli$id_polizza, prodotto = titoli$prodotto,
           premio_competenza = titoli$premio * giorni / durata,
           esposizione = giorni / 365.25)
  })
  bind_rows(out) |> filter(esposizione > 0)
}

# --- Provvigioni (aliquote ipotetiche, uguali a quelle della simulazione) -----
PROVV <- c(RCA = 0.08, CASA = 0.20, INFORTUNI = 0.22, SALUTE = 0.15,
           MULTIRISCHI = 0.18, TCM = 0.25, PIP = 0.06, RISPARMIO = 0.015)
DANNI <- c("RCA", "CASA", "INFORTUNI", "SALUTE", "MULTIRISCHI")

# --- Variabili esplicative comuni ai modelli -----------------------------------
prepara_x <- function(df) {
  df |>
    mutate(
      cl_eta   = forcats::fct_na_value_to_level(classe_eta(eta), "Impresa"),
      cl_eta   = relevel(cl_eta, "45-59"),
      n_prod_c = factor(pmin(n_prod, 3), 1:3, c("1 prodotto", "2 prodotti", "3 o più")),
      anz_c    = cut(anzianita, c(0, 2, 7, Inf), labels = c("1-2 anni", "3-7 anni", "8+ anni")),
      anz_c    = relevel(anz_c, "3-7 anni"),
      pagamento = relevel(factor(pagamento), "In agenzia")
    )
}
