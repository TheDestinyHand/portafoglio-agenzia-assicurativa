# =============================================================================
# 04_dati_simulatori.R
# Calcola dai dati i parametri dei simulatori, li scrive in
# simulatori/parametri.json e genera la pagina simulatori/index.html inserendoli
# nel modello simulatori/modello.html (segnaposto __PARAMETRI__).
# Eseguire dalla cartella principale del progetto, dopo il report
# (usa output/punteggi_per_prodotto.csv, prodotto dal report).
# =============================================================================
source("R/funzioni.R")
d <- carica_dati("data")
pol_att <- d$polizze |> filter(is.na(data_fine))

# probabilità annua di rinnovo per numero di prodotti (ultimi 3 anni)
ret <- d$rinnovi |> filter(data_rinnovo > as.Date("2023-11-30")) |>
  mutate(n = pmin(n_prod, 4)) |> group_by(n) |>
  summarise(rinnovo = round(1 - mean(abbandono), 4), casi = n())

prodotti <- tibble(prodotto = names(PROVV), provvigione = unname(PROVV)) |>
  left_join(pol_att |> group_by(prodotto) |> summarise(premio_tipico = round(median(premio), -1)),
            by = "prodotto")

# obiettivi: premi altri danni (esclusa RCA), stessa logica del report
serie <- d$titoli |> filter(prodotto %in% setdiff(DANNI, "RCA")) |>
  mutate(anno = as.integer(format(inizio_periodo, "%Y")), dic = format(inizio_periodo, "%m") == "12")
peso_dic <- serie |> filter(anno %in% 2021:2025) |> group_by(anno) |>
  summarise(q = sum(premio[dic]) / sum(premio)) |> pull(q) |> mean()
a2025 <- sum(serie$premio[serie$anno == 2025]); ytd <- sum(serie$premio[serie$anno == 2026])
obiettivi <- list(premi_2025 = round(a2025), premi_2026_ytd = round(ytd),
                  stima_dicembre = round(ytd / (1 - peso_dic) - ytd))

# clienti più propensi per prodotto (persone fisiche con consenso, dal report)
punt <- read_csv("output/punteggi_per_prodotto.csv", show_col_types = FALSE)
liste <- lapply(setNames(c("CASA", "INFORTUNI", "SALUTE"), c("CASA", "INFORTUNI", "SALUTE")), function(t)
  punt |> filter(prodotto == t) |> arrange(desc(prob_acquisto)) |> slice_head(n = 150) |>
    transmute(id = id_cliente, eta, prodotti = prodotti_posseduti, p = round(prob_acquisto, 4)))

dir.create("simulatori", showWarnings = FALSE)
parametri <- jsonlite::toJSON(list(rinnovo = ret, prodotti = prodotti, obiettivi = obiettivi,
                                   liste = liste), auto_unbox = TRUE, pretty = FALSE)
writeLines(parametri, "simulatori/parametri.json", useBytes = TRUE)

# pagina dei simulatori: il modello con i parametri al posto del segnaposto
modello <- readLines("simulatori/modello.html", encoding = "UTF-8")
stopifnot(sum(grepl("__PARAMETRI__", modello, fixed = TRUE)) == 1)
pagina <- sub("__PARAMETRI__", parametri, modello, fixed = TRUE)
writeLines(enc2utf8(pagina), "simulatori/index.html", useBytes = TRUE)
cat("Scritti simulatori/parametri.json e simulatori/index.html\n")
print(ret); print(prodotti); str(obiettivi)
cat("crescita già raggiunta:", round(100 * ((ytd + obiettivi$stima_dicembre) / a2025 - 1), 1), "%\n")
