# The tourism value chain in Italy's North-East

How much of local employment depends on tourism, and how is the tourism value chain composed across the local labour market areas (*Sistemi Locali del Lavoro*, SLL) of Veneto, Friuli-Venezia Giulia and Trentino-Alto Adige?

Analysis carried out during my internship at **Fondazione Nord Est**, as part of the project *TourTheFuture – Environmental and economic pathways for the future of tourism*.

> 📄 This work contributed to the research report **"Amici o Nemici: le complementarietà tra turismo e manifattura nel Nord-Est"** (Giacomelli, Gilioli, Toschi, Zec — Fondazione Nord Est, 2026), presented on 3 November 2026 at the *Forum dei Territori Nord Est* promoted by the UniCredit North-East advisory board.
>
> Press coverage: [UniCredit](https://www.unicreditgroup.eu/it/press-media/news/2026/november/manifattura-e-turismo--un-alleanza-strategica-per-la-competitivi.html) · [Il Giornale d'Italia](https://www.ilgiornaleditalia.it/news/mondo-imprese/834686/unicredit-turismo-al-13-7-dell-occupazione-nel-nord-est-manifattura-del-tempo-libero-da-2-93-miliardi-di-euro.html)

## What the analysis does

- **Mapping the value chain.** ATECO 2007 sectors are grouped into the 7 elements of the tourism value chain: accommodation, transport to the destination, catering (food & beverage), ground transport, ground services, cultural and social events, and environmental and cultural heritage.
- **From municipalities to SLL.** ISTAT local-unit employment data for every municipality in the North-East is aggregated to the 62 SLL defined in 2021. Homonymous municipalities, merged municipalities and SLL that cross regional borders are dealt with explicitly.
- **Indicators.** For each SLL the analysis computes:
  - the share of total employment in the tourism value chain;
  - the share in accommodation and catering alone;
  - the internal composition of the chain;
  - how complementary the rest of the chain is to accommodation and catering.

  SLL are also classified by ISTAT degree of urbanisation.
- **Main findings.**
  - Tourism's weight varies hugely: from about 6% of employment (Arzignano) to about 60% (Badia/Abtei).
  - Accommodation and catering account for about 85% of value-chain employment in the median SLL.
  - Trentino-Alto Adige is the most tourism-intensive of the three regions.

<p align="center"><img src="plots/map-tourism-value-chain.png" width="600" alt="Incidence of the tourism value chain by SLL"></p>

## Repository structure

```
├── code/
│   ├── 01_data_cleaning.R    # data cleaning: municipalities → SLL, ATECO → 7 value-chain sectors
│   └── 02_analysis.R         # descriptive statistics, composition, regional comparison, plots
├── data/                    # ISTAT inputs + data/output/NEdati_puliti_7_settori.csv (clean dataset)
├── plots/                   # charts
└── northeast-tourism-value-chain.Rproj
```

## Data sources

- ISTAT: employees in local units by municipality and ATECO 2007 sector (3-digit), composition of SLL 2021, and the classification of SLL by degree of urbanisation.

## Reproducing the analysis

Open the `.Rproj` file in RStudio. Paths use `here()`. Run `code/01_data_cleaning.R`, then `code/02_analysis.R`.

Packages: `here`, `dplyr`, `tidyr`, `stringr`, `readr`, `readxl`, `writexl`, `data.table`, `ggplot2`, `viridis`, `classInt`.

## Author

Riccardo Gilioli
