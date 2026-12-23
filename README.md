# Sviluppo umano nell’Africa Sub-Sahariana

Analisi comparativa di **Nigeria, Ghana, Senegal e Sudafrica** (1990–2023).
Progetto di gruppo per Banche Dati, Gruppo F: Bondi, Dal Ben, Michetti, Proietti, Veronese.

## Domande di ricerca

1. La crescita economica si traduce in miglioramenti dell’Indice di Sviluppo Umano (HDI)? Quali fattori pesano di più?
2. Che impatto hanno avuto la crisi del 2008 e il COVID-19 sull’HDI, e i quattro paesi hanno reagito in modo diverso?

## Dati

| Fonte | Variabili |
|---|---|
| UNDP, Human Development Report 2025 | HDI |
| World Bank Open Data | PIL pro capite, accesso a elettricità e acqua, fertilità, mortalità adulta, investimenti diretti esteri, popolazione |

`pres.final.qmd` scarica i dati direttamente dalle fonti online.

## Metodo

- Confronto descrittivo tra i paesi e matrice di correlazione
- Modello panel a effetti fissi con interazioni per paese
- Test di Breusch-Pagan ed errori standard robusti (HC1)
- Secondo modello con variabili dummy per il 2008–09 e il 2020–21

## Struttura del repository

| File | Contenuto |
|---|---|
| `Presentazione finale.pdf` | Slide presentate |
| `pres.final.qmd` | Codice R/Quarto dell’analisi (la sua impaginazione può differire dalle slide) |
| `archivio/` | Analisi precedente (`Project.qmd`) e relativi dati |

## Come eseguire il codice

Servono R, Quarto, una distribuzione LaTeX e la connessione a internet.

```r
install.packages(c("psych", "jsonlite", "ggplot2", "dplyr", "tidyr", "readxl",
                   "httr", "purrr", "gt", "plm", "car", "corrplot", "lmtest",
                   "xtable", "knitr", "rlang"))
```

```bash
quarto render pres.final.qmd
```
