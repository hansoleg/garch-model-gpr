# GARCH Models and Geopolitical Risk — Commodity–Equity Co-movement

An empirical study of how geopolitical tension affects the relationship between commodity prices and equity indices, using multivariate GARCH frameworks.

## Background

The analysis examines how gold and oil co-move with equity indices (S&P 500, OBX) under varying levels of geopolitical tension, proxied by the Caldara & Iacoviello (2022) GPR index. The approach extends Triki & Maatoug (2021) and models time-varying conditional correlations using DCC-GARCH and Copula-GARCH.

Results:
- Gold acts as a strong diversifier and safe haven for the S&P 500, especially during high-tension periods
- Evidence for oil as a hedge for OBX is present, though patterns are weaker and less consistent

## Repository Contents

- **GARCH_model_GPR.r** — R script implementing the DCC-GARCH and Copula-GARCH models
- **data_commodities.xlsx** — Input data (cleaned and prepared)
