# =============================================================================
# 01_simula_dati.R
# Simulazione del portafoglio di un'agenzia assicurativa (dati fittizi)
#
# I dati sono inventati ma costruiti con meccanismi realistici:
#   - i clienti entrano in agenzia tra il 2012 e il 2026;
#   - a ogni anniversario annuale il cliente rinnova oppure se ne va
#     (probabilità di abbandono che dipende da prodotti posseduti, aumenti di
#     premio, sinistri, età, modalità di pagamento, anzianità);
#   - al rinnovo può acquistare un prodotto in più (cross-selling);
#   - per ogni anno di copertura si simulano i sinistri (frequenza Poisson,
#     costo lognormale con code pesanti).
#
# Output (cartella data/):
#   clienti.csv    anagrafica dei clienti
#   polizze.csv    una riga per polizza
#   titoli.csv     una riga per periodo annuo di premio (quietanze)
#   sinistri.csv   una riga per sinistro
#   rinnovi.csv    una riga per cliente e anniversario (con l'esito)
#   prossimi.csv   clienti attivi con rinnovo a dicembre 2026 - gennaio 2027
#
# Data di riferimento dell'estrazione: 30/11/2026
# =============================================================================

suppressPackageStartupMessages({
  library(dplyr)
  library(readr)
})

set.seed(2026)

DATA_RIF   <- as.Date("2026-11-30")
INIZIO     <- as.Date("2012-01-01")
N_CLIENTI  <- 5200
DIR_DATI   <- "data"   # eseguire lo script dalla cartella principale del progetto
dir.create(DIR_DATI, showWarnings = FALSE, recursive = TRUE)

# -----------------------------------------------------------------------------
# Parametri dei prodotti
# -----------------------------------------------------------------------------
prodotti <- tibble::tribble(
  ~prodotto,      ~ramo,   ~provv, ~freq_sin, ~sev_med, ~sev_sd,
  "RCA",          "Danni", 0.08,   0.055,     2200,     1.0,
  "CASA",         "Danni", 0.20,   0.060,     1200,     1.1,
  "INFORTUNI",    "Danni", 0.22,   0.030,     2500,     1.2,
  "SALUTE",       "Danni", 0.15,   0.500,      700,     0.9,
  "MULTIRISCHI",  "Danni", 0.18,   0.120,     4000,     1.4,
  "TCM",          "Vita",  0.25,   NA,          NA,      NA,
  "PIP",          "Vita",  0.06,   NA,          NA,      NA,
  "RISPARMIO",    "Vita",  0.015,  NA,          NA,      NA
)
PROD      <- prodotti$prodotto
DANNI     <- prodotti$prodotto[prodotti$ramo == "Danni"]
PROVV     <- setNames(prodotti$provv, PROD)

# Variazione tariffaria media RCA per anno (simulata, non dati reali)
trend_rca <- c(`2013` = -0.02, `2014` = -0.03, `2015` = -0.03, `2016` = -0.02,
               `2017` = -0.01, `2018` = -0.01, `2019` = 0.00, `2020` = -0.02,
               `2021` = -0.02, `2022` = 0.01, `2023` = 0.05, `2024` = 0.09,
               `2025` = 0.06, `2026` = 0.03, `2027` = 0.03)

# -----------------------------------------------------------------------------
# 1. Anagrafica clienti
# -----------------------------------------------------------------------------
giorni_tot <- as.integer(DATA_RIF - INIZIO)
# ingressi leggermente crescenti nel tempo
u <- rbeta(N_CLIENTI, 1.15, 1)
ingresso <- INIZIO + floor(u * giorni_tot)
# giorno <= 28 per evitare problemi con gli anniversari
ingresso <- as.Date(sprintf("%s-%02d", format(ingresso, "%Y-%m"),
                            pmin(as.integer(format(ingresso, "%d")), 28)))

tipo <- ifelse(runif(N_CLIENTI) < 0.07, "Impresa", "Persona fisica")
eta_ingresso <- ifelse(tipo == "Impresa", NA,
                       pmin(pmax(round(rnorm(N_CLIENTI, 46, 15)), 19), 88))

clienti <- tibble(
  id_cliente   = sprintf("C%05d", seq_len(N_CLIENTI)),
  tipo         = tipo,
  data_ingresso = ingresso,
  anno_nascita = as.integer(format(ingresso, "%Y")) - eta_ingresso,
  sesso        = ifelse(tipo == "Impresa", NA, sample(c("F", "M"), N_CLIENTI, TRUE)),
  zona         = sample(c("Città", "Prima cintura", "Provincia"), N_CLIENTI, TRUE,
                        prob = c(0.35, 0.35, 0.30)),
  nucleo       = ifelse(tipo == "Impresa", NA,
                        sample(1:5, N_CLIENTI, TRUE, prob = c(.25, .30, .22, .18, .05))),
  pagamento    = sample(c("Addebito SDD", "In agenzia", "Online"), N_CLIENTI, TRUE,
                        prob = c(0.40, 0.45, 0.15)),
  consenso_mkt = runif(N_CLIENTI) < 0.72
)

eta_a <- function(i, data) as.integer(format(data, "%Y")) - clienti$anno_nascita[i]
f_zona <- c(`Città` = 1.25, `Prima cintura` = 1.00, `Provincia` = 0.85)
f_eta_rca <- function(e) ifelse(is.na(e), 1.6,
                         ifelse(e < 25, 1.8, ifelse(e < 30, 1.3,
                         ifelse(e < 65, 1.0, ifelse(e < 75, 1.1, 1.4)))))

# -----------------------------------------------------------------------------
# Funzioni di supporto
# -----------------------------------------------------------------------------
anniversario <- function(d, k) {           # k-esimo anniversario di d
  as.Date(sprintf("%d-%s", as.integer(format(d, "%Y")) + k, format(d, "%m-%d")))
}

premio_base <- function(prod, i, data) {
  e <- eta_a(i, data); z <- clienti$zona[i]; imp <- clienti$tipo[i] == "Impresa"
  switch(prod,
    RCA         = 380 * f_eta_rca(e) * c(`Città` = 1.25, `Prima cintura` = 1, `Provincia` = 0.9)[[z]] *
                  ifelse(imp, 2.2, 1) * rlnorm(1, 0, 0.25),
    CASA        = 220 * rlnorm(1, 0, 0.35),
    INFORTUNI   = 260 * rlnorm(1, 0, 0.30),
    SALUTE      = 750 * (1 + pmax(e - 40, 0) / 50) * rlnorm(1, 0, 0.30),
    MULTIRISCHI = 1800 * rlnorm(1, 0, 0.60),
    TCM         = 280 * rlnorm(1, 0, 0.40),
    PIP         = round(1500 * rlnorm(1, 0, 0.40), -1),
    RISPARMIO   = round(25000 * rlnorm(1, 0, 0.80), -2))
}

primo_prodotto <- function(i) {
  if (clienti$tipo[i] == "Impresa") return(sample(c("MULTIRISCHI", "RCA"), 1, prob = c(.6, .4)))
  sample(c("RCA", "CASA", "INFORTUNI", "RISPARMIO", "TCM", "PIP"), 1,
         prob = c(.75, .08, .05, .07, .03, .02))
}

# pesi di scelta del prodotto aggiuntivo in base al profilo
pesi_nuovo <- function(i, data, posseduti) {
  if (clienti$tipo[i] == "Impresa") {
    w <- c(RCA = 1, MULTIRISCHI = 1.5, INFORTUNI = 0.6)
  } else {
    e <- eta_a(i, data); n <- clienti$nucleo[i]; z <- clienti$zona[i]
    w <- c(
      RCA       = 0.5,
      CASA      = 1.0 * ifelse(e >= 35 & e <= 70, 2.2, 0.7) * ifelse(n >= 2, 1.6, 0.8) *
                  ifelse(z == "Provincia", 1.3, 1),
      INFORTUNI = 0.8 * ifelse(e >= 25 & e <= 60, 1.5, 0.6),
      SALUTE    = 0.5 * ifelse(e >= 40 & e <= 72, 1.8, 0.5),
      TCM       = 0.5 * ifelse(e >= 30 & e <= 55 & n >= 3, 3.0, 0.4),
      PIP       = 0.5 * ifelse(e >= 25 & e <= 50, 2.0, 0.2),
      RISPARMIO = 0.6 * ifelse(e >= 45, 1.8, 0.6))
  }
  w[setdiff(names(w), posseduti)]
}

# -----------------------------------------------------------------------------
# 2. Simulazione della vita di ogni cliente
# -----------------------------------------------------------------------------
pol   <- vector("list", N_CLIENTI * 4); n_pol <- 0
tit   <- vector("list", N_CLIENTI * 30); n_tit <- 0
sin   <- vector("list", N_CLIENTI * 10); n_sin <- 0
rin   <- vector("list", N_CLIENTI * 15); n_rin <- 0
pross <- vector("list", N_CLIENTI);      n_pross <- 0
id_pol <- 0; id_sin <- 0

nuova_polizza <- function(i, prod, data) {
  id_pol <<- id_pol + 1
  list(id_polizza = sprintf("P%06d", id_pol), id_cliente = clienti$id_cliente[i],
       prodotto = prod, data_inizio = data, data_fine = as.Date(NA),
       premio = premio_base(prod, i, data), stato = "Attiva")
}

simula_sinistri <- function(i, p, da, a) {
  par <- prodotti[prodotti$prodotto == p$prodotto, ]
  if (is.na(par$freq_sin)) return(0)
  espo <- as.numeric(a - da) / 365.25
  lam  <- par$freq_sin * espo
  if (p$prodotto == "RCA") {
    lam <- lam * f_eta_rca(eta_a(i, da)) * f_zona[[clienti$zona[i]]]
  }
  k <- rpois(1, lam)
  if (k == 0) return(0)
  for (j in seq_len(k)) {
    costo <- rlnorm(1, log(par$sev_med), par$sev_sd)
    if (p$prodotto == "RCA" && runif(1) < 0.012) costo <- costo + runif(1, 25000, 250000)
    if (p$prodotto == "MULTIRISCHI" && runif(1) < 0.02) costo <- costo + runif(1, 30000, 400000)
    id_sin <<- id_sin + 1; n_sin <<- n_sin + 1
    sin[[n_sin]] <<- list(id_sinistro = sprintf("S%06d", id_sin), id_polizza = p$id_polizza,
                          id_cliente = p$id_cliente, prodotto = p$prodotto,
                          data_sinistro = da + floor(runif(1) * as.numeric(a - da)),
                          importo = round(costo, 2))
  }
  k
}

logit_abbandono <- function(x) {
  -2.95 +
    0.80 * (x$n_prod == 1) - 0.55 * (x$n_prod >= 3) -
    0.45 * x$ha_vita +
    0.075 * pmax(x$aumento_pct, 0) +
    0.35 * x$sinistro +
    0.45 * (!is.na(x$eta) & x$eta < 30) + 0.30 * (!is.na(x$eta) & x$eta >= 75) -
    0.40 * (x$pagamento == "Addebito SDD") + 0.25 * (x$pagamento == "Online") +
    0.40 * (x$anzianita <= 2) - 0.25 * (x$anzianita >= 8)
}

salva_polizza <- function(p) {
  n_pol <<- n_pol + 1
  pol[[n_pol]] <<- p[c("id_polizza", "id_cliente", "prodotto", "data_inizio",
                       "data_fine", "premio", "stato")]
}

for (i in seq_len(N_CLIENTI)) {
  d0 <- clienti$data_ingresso[i]
  uscito <- FALSE
  aperte <- list(nuova_polizza(i, primo_prodotto(i), d0))
  k <- 1
  repeat {
    da <- anniversario(d0, k - 1); a <- anniversario(d0, k)
    fine_periodo <- min(a, DATA_RIF)
    # titoli (premi) del periodo e sinistri
    n_sin_periodo <- 0; n_sin_rca <- 0
    for (p in aperte) {
      if (p$prodotto != "RISPARMIO" || p$data_inizio == da) {
        n_tit <- n_tit + 1
        tit[[n_tit]] <- list(id_polizza = p$id_polizza, id_cliente = p$id_cliente,
                             prodotto = p$prodotto, inizio_periodo = da, fine_periodo = a,
                             premio = round(p$premio, 2),
                             tipo_titolo = ifelse(p$data_inizio == da, "Nuova produzione", "Rinnovo"))
      }
      ns <- simula_sinistri(i, p, da, fine_periodo)
      n_sin_periodo <- n_sin_periodo + ns
      if (p$prodotto == "RCA") n_sin_rca <- n_sin_rca + ns
    }
    prod_att <- vapply(aperte, `[[`, "", "prodotto")
    anno_a <- format(a, "%Y")
    # aumento di premio proposto al rinnovo, polizza per polizza
    premio_vecchio <- sum(vapply(aperte, function(p) if (p$prodotto %in% DANNI) p$premio else 0, 0))
    for (j in seq_along(aperte)) {
      pr <- aperte[[j]]$prodotto
      if (pr == "RCA") {
        v <- trend_rca[[anno_a]] + rnorm(1, 0, 0.03) + 0.12 * (n_sin_rca > 0)
      } else if (pr %in% DANNI) {
        v <- 0.02 + rnorm(1, 0, 0.02) + 0.08 * (n_sin_periodo > 0)
      } else v <- 0
      aperte[[j]]$premio_nuovo <- aperte[[j]]$premio * (1 + v)
    }
    premio_nuovo <- sum(vapply(aperte, function(p) if (p$prodotto %in% DANNI) p$premio_nuovo else 0, 0))
    aum <- if (premio_vecchio > 0) 100 * (premio_nuovo / premio_vecchio - 1) else 0
    x <- list(n_prod = length(unique(prod_att)),
              ha_vita = any(prod_att %in% c("TCM", "PIP", "RISPARMIO")),
              aumento_pct = aum, sinistro = n_sin_periodo > 0,
              eta = eta_a(i, a), pagamento = clienti$pagamento[i], anzianita = k)
    provv_annue <- sum(vapply(aperte, function(p)
      if (p$prodotto == "RISPARMIO") 0 else p$premio_nuovo * PROVV[[p$prodotto]], 0))

    if (a > DATA_RIF) {
      # rinnovo futuro: salvo le informazioni per la lista di chiamate
      if (a <= as.Date("2027-01-31")) {
        n_pross <- n_pross + 1
        pross[[n_pross]] <- c(list(id_cliente = clienti$id_cliente[i], data_rinnovo = a,
                                   prodotti = paste(sort(prod_att), collapse = "+"),
                                   premio_danni = round(premio_nuovo, 2),
                                   provvigioni_annue = round(provv_annue, 2)), x)
      }
      break
    }

    p_ab <- plogis(logit_abbandono(x))
    esce <- runif(1) < p_ab
    # acquisto di un prodotto aggiuntivo
    agg <- NA_character_
    if (!esce) {
      lp_add <- -2.55 + 0.35 * clienti$consenso_mkt[i] + 0.25 * (k <= 3) -
        0.30 * (length(prod_att) >= 3)
      if (runif(1) < plogis(lp_add)) {
        w <- pesi_nuovo(i, a, prod_att)
        if (length(w) > 0) agg <- sample(names(w), 1, prob = w)
      }
    }
    n_rin <- n_rin + 1
    rin[[n_rin]] <- c(list(id_cliente = clienti$id_cliente[i], data_rinnovo = a,
                           prodotti = paste(sort(prod_att), collapse = "+"),
                           premio_danni = round(premio_nuovo, 2),
                           provvigioni_annue = round(provv_annue, 2),
                           abbandono = esce, prodotto_aggiunto = agg), x)
    if (esce) {
      for (p in aperte) {
        resta <- p$prodotto == "RISPARMIO" && runif(1) < 0.6
        if (!resta) {
          p$data_fine <- a; p$stato <- ifelse(p$prodotto == "RISPARMIO", "Riscattata", "Disdetta")
        }
        salva_polizza(p)
      }
      uscito <- TRUE
      break
    }
    for (j in seq_along(aperte)) aperte[[j]]$premio <- aperte[[j]]$premio_nuovo
    if (!is.na(agg)) aperte[[length(aperte) + 1]] <- nuova_polizza(i, agg, a)
    k <- k + 1
  }
  if (!uscito) for (p in aperte) salva_polizza(p)
}

to_df <- function(l, n) bind_rows(lapply(l[seq_len(n)], as_tibble))

polizze  <- to_df(pol, n_pol)   |> mutate(premio = round(premio, 2))
titoli   <- to_df(tit, n_tit)
sinistri <- to_df(sin, n_sin)
rinnovi  <- to_df(rin, n_rin)   |> mutate(aumento_pct = round(aumento_pct, 2))
prossimi <- to_df(pross, n_pross) |> mutate(aumento_pct = round(aumento_pct, 2))

# i sinistri dopo la data di riferimento non sono ancora avvenuti
sinistri <- filter(sinistri, data_sinistro <= DATA_RIF)

write_csv(clienti,  file.path(DIR_DATI, "clienti.csv"))
write_csv(polizze,  file.path(DIR_DATI, "polizze.csv"))
write_csv(titoli,   file.path(DIR_DATI, "titoli.csv"))
write_csv(sinistri, file.path(DIR_DATI, "sinistri.csv"))
write_csv(rinnovi,  file.path(DIR_DATI, "rinnovi.csv"))
write_csv(prossimi, file.path(DIR_DATI, "prossimi.csv"))

cat(sprintf("Clienti: %d | Polizze: %d | Titoli: %d | Sinistri: %d | Rinnovi: %d | Prossimi: %d\n",
            nrow(clienti), nrow(polizze), nrow(titoli), nrow(sinistri), nrow(rinnovi), nrow(prossimi)))
