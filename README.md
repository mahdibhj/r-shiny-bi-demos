# R Shiny BI Demos

Two interactive BI prototypes built with **R / Shiny**, made while designing the BI module of an indoor air-quality data platform (Virtuoso database, French housing measurement campaigns). They were used as demos and proofs of concept during the solution design and tender phase.

| App | What it shows |
|---|---|
| [`air-quality-dashboard/`](air-quality-dashboard/app.R) | Multi-page dashboard connected over **ODBC** to a Virtuoso database: CO, CO₂, humidity and temperature time series per dwelling and room, multi-select filters, server-side tables (DT), dynamic plot sizing and CSV export. |
| [`geo-map/`](geo-map/app.R) | **Leaflet** map of an air-quality index by region with colour-coded thresholds, a data table and CSV export. Runs on built-in sample data. |

## Run

```r
install.packages(c("shiny", "DBI", "odbc", "dplyr", "ggplot2", "DT",
                   "shinycssloaders", "scales", "leaflet"))

shiny::runApp("geo-map")                 # no database needed
shiny::runApp("air-quality-dashboard")   # needs the database below
```

The dashboard reads the series tables `CNL1_SERIE_CO2`, `CNL1_SERIE_CO`, `CNL1_SERIE_HRE` and `CNL1_SERIE_TPT` (columns `CODELIEU`, `IDN_PIECE`, `DATE_HEURE`, `VALEUR`) through an ODBC data source. Set the connection with environment variables, for example in `~/.Renviron`:

```
AQ_ODBC_DSN=LocalVirtuoso
AQ_DB_USER=...
AQ_DB_PASSWORD=...
```

## Author

**Mahdi Belhadj**, Data & AI Solutions Architect, Montréal.
