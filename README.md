# Mike Stochastic Models: DFA and Ruin Analysis

This project focus on stochastic and probabilistic modeling for natural disaster risks, specifically Hurricane/Typhoons, Tornadoes, and Wildfires. It implements Dynamic Financial Analysis (DFA) and Ruin Analysis to evaluate financial impacts and solvency under various catastrophe scenarios.

This work appears to be part of a Master's Project focused on actuarial science and stochastic modeling.

## Project Overview

The analysis leverages historical data to fit severity distributions, simulate aggregate losses, and perform financial stress testing (Ruin Analysis) for an insurance-like context.

### Key Hazards Analyzed
- **Hurricane & Typhoon**
- **Tornado**
- **Wildfire**

## Repository Structure

### Core Scripts
- `dynamic financial analysis - stochastic modelling.R`: Main script for DFA simulations and aggregate loss modeling.
- `stochastic_probabilistic_models.R`: General probabilistic modeling and distribution fitting.
- `fima_nfip_claims.R`: Analysis of FIMA National Flood Insurance Program (NFIP) claims data.
- `storm_events.R`: Data cleaning and preprocessing for NOAA Storm Events database.

### Documentation & Reports
- `DFA_and_Ruin_Analysis.Rmd`: RMarkdown source for the final analysis report.
- `stochastic_probabilistic_models.Rmd`: RMarkdown source for probabilistic model exploration.

### Configuration
- `.gitignore`: Specifies files and directories to be ignored by Git.

## Data and Results (Not Tracked)
Large data files (`.csv`, `.gz`), binary model objects (`.rds`), Word documents (`.docx`), and generated plots (`.png`) are excluded from version control to maintain repository efficiency. These files must be present locally to run the analysis.

## Methodology

1.  **Data Cleaning:** Preprocessing NOAA and FIMA datasets to isolate relevant catastrophe events and financial losses.
2.  **Severity Fitting:** Fitting heavy-tailed distributions (e.g., Lognormal, Pareto, Gamma) to historical loss data.
3.  **Frequency Modeling:** Estimating event occurrence rates.
4.  **Aggregate Loss Simulation:** Using Monte Carlo methods to combine frequency and severity for total annual loss projections.
5.  **Ruin Analysis:** Simulating the probability of technical ruin based on initial capital, premium income, and simulated losses.

## Setup and Usage

### Prerequisites
- R (version 4.0 or higher recommended)
- Required R packages: `fitdistrplus`, `actuar`, `ggplot2`, `dplyr` (verify specific imports in the `.R` scripts).

### Running the Analysis
1.  Ensure all `.csv` files and the `Data/` folder are in the project root.
2.  Run `storm_events.R` to prepare the base datasets if starting from raw data.
3.  Execute `stochastic_probabilistic_models.R` for distribution fitting.
4.  Run `dynamic financial analysis - stochastic modelling.R` for the final DFA and Ruin simulations.
5.  Knit `DFA_and_Ruin_Analysis.Rmd` to generate the comprehensive report.

## Data Sources
- **NOAA Storm Events Database:** For frequency and physical characteristics of weather events.
- **FIMA NFIP Claims:** For flood-related financial loss data.
