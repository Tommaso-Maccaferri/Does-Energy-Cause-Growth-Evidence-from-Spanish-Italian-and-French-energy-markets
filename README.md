# Does Energy Cause Growth? Evidence from Spanish Italian and French energy markets
 
This repository contains an original econometric research paper that completes a comprehensive cross-country assessment of the relationship between energy production mixes and macroeconomic performance in France, Italy and Spain between 2007 and 2024.
 
## The Paper
 
Does Energy Cause Growth? Evidence from Spanish Italian and French energy markets.pdf
 
## The Code
 
The analysis tests four competing hypotheses from the energy-growth literature (Conservation, Growth, Neutrality, Feedback) across two separate transmission channels — industrial production (supply side) and household consumption (demand side) — using a Bayesian Vector Autoregression framework. The code is split into a data preparation pipeline and a single estimation script covering the fixed-coefficient and time-varying specifications.
 
### Repository Structure:
 
- `Does Energy Cause Growth? Evidence from Spanish Italian and French energy markets.pdf`: The final output describing the empirical strategy and the results.
- `Data Cleaning and Preparation.R`: The foundational script for extracting, transforming and imputing the 40-variable monthly panel.
- `Analysis.R`: The core econometric script estimating the fixed-coefficient and time-varying Bayesian VARs.
- `Final Macro Energy Dataset.xlsx`: The cleaned and merged monthly dataset (2007–2024) for France, Italy and Spain used as the estimation input.
### Script Guide:
 
**1. Data Cleaning and Preparation.R**
 
- *Extraction and harmonization of 40 monthly macroeconomic and energy variables (2007–2024) from Eurostat, the ECB, the IMF and Entso-E.*
- *Unit conversion, log-transformation, and X-13 seasonal adjustment (Findley, 1998) applied across all three countries.*
- *Two-stage imputation of the missing 2007–2015 French wholesale energy price series, combining a structural linear regression with a Kalman Smoother following an auto-ARIMA model on the residuals.*
**2. Analysis.R**
 
- *Augmented Dickey-Fuller and Johansen cointegration tests to assess stationarity and identify cointegrating relationships.*
- *Fixed-coefficient Bayesian VAR (Minnesota Prior, Gibbs sampling) estimated on an 18-variable, 4-lag system.*
- *Impulse Response Functions and Forecast Error Variance Decomposition computed across four Cholesky-ordered transmission channels (production/consumption, direct/inverse).*
- *Time-Varying Parameter BVAR (Primiceri, 2005) estimated across eight country- and sector-specific models, with regime-specific IRFs for the 2012 sovereign debt crisis, the 2019 pre-crisis baseline, the 2020 Covid-19 shock, and the 2022 energy crisis.*
### Data Gathering
 
- Macroeconomic indicators (employment, industrial production, retail sales, HICP, PPI, bond yields, REER, loans) were sourced from Eurostat, the ECB portal and the IMF.
- Energy production mixes, trade balances and wholesale prices were sourced primarily from the Entso-E Transparency Platform, supplemented by OMIE, GME and ISI Fraunhofer for country-specific wholesale prices.
- French day-ahead wholesale energy prices (2015–2024) were retrieved through a restricted-access FactSet subscription; the same series can equally be reconstructed from the Entso-E Transparency Platform for those without FactSet access. The 2007–2015 portion of this series was unavailable from either source and was instead imputed (see `Data Cleaning and Preparation.R`).
- The European Shadow Rate was sourced from Jing Cynthia Wu's website, the VSTOXX from Stoxx.com, and the TTF natural gas price from Investing.com.
**Tools used:** R, Bayesian VAR (Minnesota Prior), Time-Varying Parameter BVAR (Primiceri, 2005), Gibbs Sampling, Kalman Smoother, X-13-ARIMA Seasonal Adjustment, Johansen Cointegration Test.
 
---
 
*This project was conducted as the Final Paper for Empirical Econometrics 2 (EBC–4205) at Maastricht University (Academic Year 2025-2026).*
 
