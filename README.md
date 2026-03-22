# ESG ETFs and Geopolitical Risk

Empirical research on the behaviour of ESG ETF portfolios under rising geopolitical risk, with a focus on broad ESG-screened and thematic ESG exposures.

## Overview

This repository studies whether ESG-oriented ETF portfolios remain resilient when geopolitical risk rises. The project combines portfolio-level performance analysis with regime-sensitive econometric modeling in order to examine not only realized return behaviour, but also how fund return dynamics change across stress and non-stress states.

The research is framed from an investment perspective rather than a purely descriptive ESG perspective. The central question is whether ESG allocations provide robust exposure when geopolitical conditions deteriorate, and whether broad ESG-screened products behave differently from more thematic ESG strategies.

## Research question

The project asks :

 How do broad ESG-screened ETFs and thematic ESG ETFs perform relative to a global equity benchmark?
 Do return dynamics change across volatility or stress regimes?


## Methodological approach

The repository is organized as an applied empirical workflow covering fund selection, portfolio construction, and regime analysis.

### 1. Fund universe construction

The ETF universe is screened using practical investment filters. The selection focuses on:

- ESG-screened and thematic ESG ETFs
- global equity exposure
- USD-denominated products
- minimum fund-size threshold
- launch-date filtering to retain investable histories
- exclusion of hedged and distributing share classes where appropriate

Benchmark instruments are added to create a reference portfolio against which ESG portfolio behaviour can be evaluated.

### 2. Portfolio construction

The analysis constructs simple portfolio return series by aggregating ETF returns within each category. This creates three comparative portfolio groups:

- a global benchmark portfolio
- a broad ESG-screened ETF portfolio
- a thematic ESG ETF portfolio


### 3. Return and distribution analysis

The repository evaluates daily portfolio return characteristics using standard summary statistics, including:

- mean and median returns
- volatility
- minimum and maximum returns
- skewness
- kurtosis

This allows the analysis to compare not only average performance, but also asymmetry and tail behaviour across ESG categories.

### 4. Regime-sensitive modeling

A central contribution of the project is the use of two-state Markov-switching models at the ETF level. These models are used to distinguish between return regimes and to estimate regime-specific parameters.

The empirical specification incorporates:

- lagged ETF returns
- changes in implied volatility proxies
- oil-volatility effects where relevant
- geopolitical-risk information in lagged form

The objective is to test whether ESG ETF dynamics are stable through time or whether they shift materially when the surrounding geopolitical-risk environment changes.

### 5. Geopolitical risk linkage

The project uses a geopolitical risk indicator and related transformations to evaluate whether higher geopolitical stress is associated with changes in ETF regime probabilities.

 Rather than treating ESG performance as unconditional, the repository studies ESG behaviour conditional on the broader geopolitical state of the world.



## Repository structure

```text
ESG-ETFs-Are-they-safe-in-the-face-of-rising-geopolitical-risks/
├── Main.Rmd                        # main empirical report
├── Main.html                       # rendered research output
├── data_preprocessing.R            # data cleaning and preparation
├── model_estimation_functions.R    # Markov-switching estimation functions
├── perform_lm_aik_gpr_lag.R        # lag-selection and GPR linkage analysis
├── plot_functions.R                # visualization of regimes and coefficients
├── gpr_index_cov.Rmd               # supplementary regime/GPR analysis
├── Data/                           # input data
├── Images/                         # figures used in the report
└── *.Rdata / *.csv                 # processed datasets and portfolio series
