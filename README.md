# Analisi del portafoglio di un'agenzia assicurativa

Progetto di esempio in R: analisi del portafoglio clienti di un'agenzia assicurativa
su **dati simulati**. Mostra come trasformare le estrazioni del gestionale in liste
operative (clienti da chiamare, prodotti da proporre) e in indicatori per seguire
gli obiettivi.

## Contenuto

```
R/
  01_simula_dati.R         genera il portafoglio fittizio: clienti, polizze, quietanze, rinnovi, sinistri
  02_dati_aggiuntivi.R     dati aggiuntivi: imprese (settore, dimensione, beni, CatNat) e polizze di risparmio
  03_esporta_powerbi.R     prepara i file per Power BI (formato italiano, tabella prodotti, premi di competenza)
  04_dati_simulatori.R     stima i parametri dei simulatori e genera la pagina simulatori/index.html
  funzioni.R               funzioni comuni: caricamento dati, tema dei grafici, premi di competenza, variabili dei modelli
data/                      i dati simulati (CSV)
report/
  analisi_portafoglio.qmd  il report Quarto con tutte le analisi
  analisi_portafoglio.html il report già generato (si apre con qualsiasi browser)
output/                    le liste operative prodotte dal report (CSV)
simulatori/
  modello.html             modello della pagina, con il segnaposto __PARAMETRI__
  index.html               pagina con i simulatori "Valore del cliente" e "Obiettivi" (si apre nel browser)
  parametri.json           i parametri stimati dai dati
powerbi/
  *.csv                    i 9 file CSV per Power BI (generati da R/03_esporta_powerbi.R)
  portafoglio_agenzia.pbit modello del report Power BI (5 pagine: panoramica, fidelizzazione,
                           lista chiamate, cross-selling, sinistri)
esegui_tutto.sh            esegue tutta la pipeline nell'ordine corretto
```

Le liste in `output/`:

| File | Cosa contiene |
|---|---|
| `lista_chiamate_dic2026_gen2027.csv` | Clienti in scadenza a dicembre–gennaio, ordinati per provvigioni a rischio |
| `proposte_cross_selling.csv` | Prodotto da proporre a ogni cliente con consenso commerciale |
| `punteggi_per_prodotto.csv` | Probabilità di acquisto di ogni prodotto per ogni cliente (usata dai simulatori) |
| `imprese_catnat.csv` | Imprese senza copertura catastrofale, con premio e provvigione stimati |
| `scadenze_vita_12mesi.csv` | Polizze di risparmio che scadono o escono dal periodo di penale nei prossimi 12 mesi |

## Le analisi

1. **Fotografia del portafoglio**: clienti, polizze, prodotti per cliente, penetrazione incrociata.
2. **Andamento e obiettivi**: premi per anno, fidelizzazione, proiezione di fine anno sugli obiettivi.
3. **Rischio di abbandono**: modello di Cox (anzianità come scala temporale, dati start–stop),
   regressione logistica validata su un periodo successivo (AUC, lift per decile), lista di chiamate
   con il motivo principale di rischio per ogni cliente.
4. **Cross-selling**: modelli di propensione all'acquisto per prodotto e *next best offer* basata
   sul valore atteso in provvigioni.
5. **Imprese senza polizza catastrofale, polizze vita in scadenza, sconti al rinnovo**: liste operative e
   un'analisi costi/benefici degli sconti sugli aumenti di premio.
6. **Sinistri e redditività**: loss ratio sui premi di competenza, effetto dei grandi sinistri,
   intervalli bootstrap per prodotto, GLM di Poisson per la frequenza RC auto.

## Come riprodurlo

Requisiti: R (≥ 4.1) con i pacchetti `dplyr`, `tidyr`, `readr`, `ggplot2`, `scales`, `forcats`,
`patchwork`, `survival`, `broom`, `pROC`, `jsonlite`, `knitr`, `rmarkdown`, e [Quarto](https://quarto.org).

```r
install.packages(c("dplyr", "tidyr", "readr", "ggplot2", "scales", "forcats", "patchwork",
                   "survival", "broom", "pROC", "jsonlite", "knitr", "rmarkdown"))
```

Tutti i comandi vanno lanciati dalla cartella principale del progetto. Per eseguire tutto:

```bash
./esegui_tutto.sh
```

oppure un passo alla volta, in quest'ordine:

```bash
Rscript R/01_simula_dati.R                      # genera i dati in data/
Rscript R/02_dati_aggiuntivi.R                  # imprese e polizze vita in data/
quarto render report/analisi_portafoglio.qmd    # genera il report e le liste in output/
Rscript R/03_esporta_powerbi.R                  # prepara i file in powerbi/
Rscript R/04_dati_simulatori.R                  # parametri e pagina dei simulatori in simulatori/
```

`03` e `04` vanno eseguiti dopo il report, perché usano le liste in `output/`. Le simulazioni usano
semi fissi: rieseguendo la pipeline si ottengono esattamente gli stessi dati e le stesse liste.

Su Linux, se le lettere accentate non vengono visualizzate correttamente, impostare prima una
lingua UTF-8: `export LANG=C.UTF-8`.

## Il report Power BI

Aprire `powerbi/portafoglio_agenzia.pbit` con Power BI Desktop. All'apertura viene chiesto il
parametro **CartellaPowerBI**: inserire il percorso completo della cartella `powerbi/` sul proprio
computer, con la barra finale (ad esempio `C:\Users\nome\portafoglio-agenzia-assicurativa\powerbi\`).
Power BI carica i CSV e calcola le misure; il report si può poi salvare come `.pbix`. Per cambiare
cartella in seguito: *Trasforma dati → Modifica parametri*.

I CSV sono in formato italiano (separatore `;`, virgola decimale, valori logici come 1/0), quindi
vanno letti con le impostazioni internazionali italiane.

## Usarlo con dati reali

Basta sostituire i file in `data/` con le estrazioni del gestionale, mantenendo gli stessi nomi di
colonna (vedi le prime righe di ciascun CSV). Le parti da adattare sono soprattutto la ricostruzione
dei rinnovi (`rinnovi.csv`), che nei dati reali si ottiene confrontando le polizze in scadenza con
quelle rinnovate, e le aliquote di provvigione in `R/funzioni.R`.

## Nota

Tutti i dati sono inventati. Aliquote di provvigione, tariffe, obiettivi e andamenti di mercato
sono ipotetici e non rappresentano alcuna compagnia o agenzia reale.
