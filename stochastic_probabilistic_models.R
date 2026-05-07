# Detailed R Code for Stochastic Probabilistic Models Aligning with Master's Project
# --------------------------------------------------------------------------------
# This script processes the provided datasets (FIMA NFIP claims, Storm Events, and SWCR Events) 
# to analyze the financial impacts of tornadoes, hurricanes, and wildfires on U.S. insurance companies,
# as outlined in the master's project. The analysis focuses on the period 2000-2025, aligning with 
# the project's scope (Chapter 3: Research Methodology, using NOAA, NIFC, and Kaggle data sources).
#
# Key Alignments with Project:
# - Data Sources: FIMA NFIP claims (Kaggle-like insurance claims), Storm Events (NOAA-derived), 
#   SWCR Events (supplemental disaster costs, proxy for economic impacts).
# - Objectives (Chapter 1.4): Examine financial stability (claims, payouts, losses), adaptation to risk 
#   (reinsurance trends via cost changes), and impact of increased frequency.
# - Variables (Chapter 3.7): Dependent (impacts on insurers), Independent (claims costs, payouts, 
#   underwriting losses, reinsurance costs, frequency, geographical impact).
# - Analysis (Chapter 4): Compute trends in claims, payouts, losses, frequency, geographical areas.
# - Stochastic Models: Implement probabilistic models for frequency (Poisson) and severity (Gamma/Lognormal)
#   to simulate total annual losses, enabling risk modeling for insurer solvency (e.g., compound Poisson process).
#
# Assumptions and Processing:
# - NFIP claims: Primarily flood-related (hurricanes/tornado-induced floods). Aggregate totals for proxies.
# - Storm Events: Filter for "Tornado", "Hurricane (Typhoon)", "Wildfire". Parse damages (e.g., "250K" -> 250000).
# - SWCR Events: Categorize by name keywords (Tornado, Hurricane/Wind/Flood/Storm, Wildfire/Fire). Use CPI-adjusted costs.
# - Years: 2000-2025 (filtering applied).
# - Geographical Impact: Use TOR_LENGTH/TOR_WIDTH for tornadoes; approximate acres for others if available.
# - Stochastic: Fit distributions to frequency and severity; simulate 1000 scenarios for total losses.
#
# Required Libraries: Install if needed (e.g., install.packages(c("dplyr", "ggplot2", "tidyr", "fitdistrplus", "actuar", "Rcpp")))
library(dplyr)
library(ggplot2)
library(lubridate)
library(fitdistrplus)
library(actuar)


# Step 1: Load the Datasets (Line-by-Line from Provided Snippet)
# --------------------------------------------------------------------------------
fima_nfip_claims <- read.csv("fima_nfip_claims_2000_2025.csv")
head(fima_nfip_claims)

storm_events <- read.csv("storm_events_2000_2025_all.csv")
head(storm_events)

events_SWCR <- read.csv("events-SWCR-1980-2024.csv", skip = 2)
head(events_SWCR)


# 2.2: Clean Storm Events
# - Parse DAMAGE_PROPERTY and DAMAGE_CROPS (e.g., "250K" -> 250000, "2.5M" -> 2500000)
# Define a function to parse damage strings (e.g., "250K" to 250000, "2.5M" to 2500000) from storm_events DAMAGE_PROPERTY column
parse_damage <- function(d) {
  d <- as.character(d)
  if (is.na(d) || d == "" || d == "0" || d == "0.00K") {
    return(0)
  }
  d <- gsub("\\$", "", d)
  num <- as.numeric(gsub("[KMBkmb]", "", d, ignore.case = TRUE))
  multiplier <- 1
  if (grepl("K", d, ignore.case = TRUE)) {
    multiplier <- 1e3
  } else if (grepl("M", d, ignore.case = TRUE)) {
    multiplier <- 1e6
  } else if (grepl("B", d, ignore.case = TRUE)) {
    multiplier <- 1e9
  }
  return(num * multiplier)
}

# ---- 2. Damage parser in C++ (the real speed win) -------------
Rcpp::cppFunction('
NumericVector parse_damage_cpp(CharacterVector x) {
  int n = x.size();
  NumericVector out(n);
  for (int i = 0; i < n; ++i) {
    std::string s = as<std::string>(x[i]);
    if (s.empty() || s == "0") { out[i] = 0; continue; }

    // remove $ and commas
    s.erase(std::remove(s.begin(), s.end(), \',\'), s.end());
    s.erase(std::remove(s.begin(), s.end(), \'$\'), s.end());

    // find multiplier
    double mult = 1.0;
    size_t kpos = s.find("K"); if (kpos != std::string::npos) { mult = 1e3; s.erase(kpos); }
    size_t mpos = s.find("M"); if (mpos != std::string::npos) { mult = 1e6; s.erase(mpos); }
    size_t bpos = s.find("B"); if (bpos != std::string::npos) { mult = 1e9; s.erase(bpos); }

    // ignore case
    std::transform(s.begin(), s.end(), s.begin(), ::toupper);

    try {
      out[i] = std::stod(s) * mult;
    } catch (...) { out[i] = NA_REAL; }
  }
  return out;
}')

# Process fima_nfip_claims data (NFIP flood insurance claims)
# Convert dateOfLoss to proper date format using lubridate
fima_nfip_claims$dateOfLoss <- ymd_hms(fima_nfip_claims$dateOfLoss)
# Extract year from dateOfLoss for filtering and grouping
fima_nfip_claims$yearOfLoss <- year(fima_nfip_claims$dateOfLoss)
# Filter for years 2015-2024 to align with project scope
fima_nfip_claims <- fima_nfip_claims %>% filter(yearOfLoss >= 2000 & yearOfLoss <= 2025)

# Calculate total paid per claim using relevant columns (amountPaidOnBuildingClaim, amountPaidOnContentsClaim, amountPaidOnIncreasedCostOfComplianceClaim)
fima_nfip_claims$totalPaid <- rowSums(fima_nfip_claims[, c("amountPaidOnBuildingClaim", "amountPaidOnContentsClaim", "amountPaidOnIncreasedCostOfComplianceClaim")], na.rm = TRUE)

# Categorize claims into disaster types using floodEvent and causeOfDamage columns
# - floodEvent often contains "Hurricane [Name]" for hurricanes
# - causeOfDamage codes: Based on preview (0 for general flood/Katrina, 1 for Hurricane Isabel/storm surge, 4 for flooding/Katrina heavy rain)
# Assume: Hurricane if floodEvent contains "Hurricane" or causeOfDamage == 1 (storm surge)
# Tornado proxy: causeOfDamage == 0 or 4 (general flood/heavy rain, as tornadoes can cause flash floods)
# Wildfire: Rare in NFIP (flood-focused), so proxy via other floods if any, but primarily use storm_events for wildfires
fima_nfip_claims$disasterType <- case_when(
  grepl("Hurricane", fima_nfip_claims$floodEvent, ignore.case = TRUE) | fima_nfip_claims$causeOfDamage == 1 ~ "Hurricane",
  fima_nfip_claims$causeOfDamage %in% c(0, 4) ~ "Tornado/Storm Flood Proxy",  # Proxy for tornado-related floods
  TRUE ~ "Other"  # Wildfires not directly in NFIP, handled separately
)

# Aggregate annual claims data by yearOfLoss and disasterType
# Compute frequency (number of claims), total payout, average severity
annual_claims <- fima_nfip_claims %>%
  group_by(yearOfLoss, disasterType) %>%
  summarise(
    claimFrequency = n(),
    totalClaimCost = sum(totalPaid, na.rm = TRUE),
    avgClaimSeverity = totalClaimCost / claimFrequency,
    .groups = "drop"
  )

# Process storm_events data for frequency, severity, and geographical impact
# Parse DAMAGE_PROPERTY to numeric using the defined function
storm_events$damage_parsed <- parse_damage_cpp(storm_events$DAMAGE_PROPERTY)
# Filter for years 2015-2024 using YEAR column
storm_events <- storm_events %>% filter(YEAR >= 2000 & YEAR <= 2025)
# Filter for relevant EVENT_TYPE: Tornado, Hurricane (Typhoon), Wildfire
storm_relevant <- storm_events %>% filter(EVENT_TYPE %in% c("Tornado", "Hurricane (Typhoon)", "Wildfire"))

# Aggregate annual event data by YEAR and EVENT_TYPE
# Compute frequency (count of events), total damage (sum of damage_parsed), average severity
annual_events <- storm_relevant %>%
  group_by(YEAR, EVENT_TYPE) %>%
  summarise(
    eventFrequency = n(),
    totalDamage = sum(damage_parsed, na.rm = TRUE),
    avgEventSeverity = totalDamage / eventFrequency,
    .groups = "drop"
  )

# Proxy for geographical impact area using available columns (TOR_LENGTH in miles, TOR_WIDTH in yards for tornadoes; approximate for others)
# For hurricanes/wildfires, TOR_LENGTH/TOR_WIDTH may be NA or 0; use as span proxy
# Approximate area: TOR_LENGTH * (TOR_WIDTH / 1760) to convert width to miles, get sq miles (rough estimate)
annual_geo_Impact <- storm_relevant %>%
  group_by(YEAR, EVENT_TYPE) %>%
  summarise(
    totalSpanMiles = sum(TOR_LENGTH, na.rm = TRUE),
    totalWidthYards = sum(TOR_WIDTH, na.rm = TRUE),
    approxImpactAreaSqMiles = sum(TOR_LENGTH * (TOR_WIDTH / 1760), na.rm = TRUE),  # Rough area proxy
    .groups = "drop"
  )

# Process events_SWCR for major disaster costs (proxy for reinsurance/underwriting losses)
# Convert Begin.Date and End.Date to dates
events_SWCR$Begin.Date <- ymd(events_SWCR$Begin.Date)
events_SWCR$End.Date <- ymd(events_SWCR$End.Date)
# Extract year from Begin.Date
events_SWCR$Year <- year(events_SWCR$Begin.Date)
# Filter for 2015-2024
events_SWCR <- events_SWCR %>% filter(Year >= 2000 & Year <= 2025)

# Categorize using Name and Disaster columns
events_SWCR$disasterType <- case_when(
  grepl("Tornado", events_SWCR$Name, ignore.case = TRUE) | grepl("Severe Storm", events_SWCR$Disaster, ignore.case = TRUE) ~ "Tornado",
  grepl("Hurricane", events_SWCR$Name, ignore.case = TRUE) | grepl("Flooding", events_SWCR$Disaster, ignore.case = TRUE) ~ "Hurricane",  # Flooding often hurricane-related
  grepl("Wildfire", events_SWCR$Name, ignore.case = TRUE) | grepl("Freeze", events_SWCR$Disaster, ignore.case = TRUE) ~ "Wildfire",  # Freeze as proxy if needed, but focus on fire
  TRUE ~ "Other"
)

# Aggregate annual costs by Year and disasterType
annual_swcr_costs <- events_SWCR %>%
  group_by(Year, disasterType) %>%
  summarise(
    totalAdjustedCost = sum(CPI.Adjusted.Cost, na.rm = TRUE),
    totalUnadjustedCost = sum(Unadjusted.Cost, na.rm = TRUE),
    totalDeaths = sum(Deaths, na.rm = TRUE),
    .groups = "drop"
  )

# Stochastic Probabilistic Modeling Section
# Models: Frequency modeled as Poisson (using annual counts)
# Severity modeled as Lognormal or Gamma (using per-event/claim amounts >0)
# Aggregate losses as Compound Poisson (sum of N severities, N ~ Poisson)

# Define simulation function for aggregate losses
simulate_aggregate <- function(n_sim = 10000, lambda, dist_type, params) {
  aggregate_sim <- replicate(n_sim, {
    N <- rpois(1, lambda)
    if (N == 0) return(0)
    if (dist_type == "lnorm") {
      sum(rlnorm(N, meanlog = params["meanlog"], sdlog = params["sdlog"]))
    } else if (dist_type == "gamma") {
      sum(rgamma(N, shape = params["shape"], rate = params["rate"]))
    } else {
      stop("Unsupported distribution")
    }
  })
  return(aggregate_sim)
}

# Fit and simulate for each disaster type using storm_events (frequency and damage as proxy for losses)
disaster_types <- c("Tornado", "Hurricane (Typhoon)", "Wildfire")
stochastic_models <- list()

for (dtype in disaster_types) {
  # Extract annual frequency data using EVENT_TYPE
  freq_data <- annual_events %>%
    filter(EVENT_TYPE == dtype) %>%
    pull(eventFrequency)
  
  if (length(freq_data) < 2) next  # Skip if too few years
  
  # Fit Poisson distribution to frequency
  fit_freq <- fitdist(freq_data, "pois")
  lambda_freq <- fit_freq$estimate["lambda"]
  
  # Extract per-event severity data (damage_parsed > 0)
  sev_data <- storm_relevant %>%
    filter(EVENT_TYPE == dtype & damage_parsed > 0) %>%
    pull(damage_parsed)
  
  if (length(sev_data) < 2) next
  
  # Try fitting Lognormal to severity
  fit_sev_lnorm <- try(fitdist(sev_data, "lnorm"), silent = TRUE)
  if (!inherits(fit_sev_lnorm, "try-error")) {
    sev_dist <- "lnorm"
    sev_params <- fit_sev_lnorm$estimate
  } else {
    # Fallback to Gamma
    fit_sev_gamma <- fitdist(sev_data, "gamma")
    sev_dist <- "gamma"
    sev_params <- fit_sev_gamma$estimate
  }
  
  # Store model parameters
  stochastic_models[[dtype]] <- list(
    frequency_lambda = lambda_freq,
    severity_dist = sev_dist,
    severity_params = sev_params
  )
  
  # Simulate aggregate losses for a future year (e.g., 2025)
  sim_losses <- simulate_aggregate(10000, lambda_freq, sev_dist, sev_params)
  
  # Compute summary statistics
  mean_agg_loss <- mean(sim_losses)
  sd_agg_loss <- sd(sim_losses)
  var_agg_loss <- var(sim_losses)
  quantile_95 <- quantile(sim_losses, 0.95)
  
  # Print model details
  cat("\n--- Stochastic Probabilistic Model for", dtype, "---\n")
  cat("Frequency Model: Poisson with lambda =", lambda_freq, "\n")
  cat("Severity Model:", sev_dist, "with parameters:", paste(names(sev_params), sev_params, sep = "=", collapse = ", "), "\n")
  cat("Simulated Mean Aggregate Loss:", mean_agg_loss, "\n")
  cat("Simulated Standard Deviation of Aggregate Loss:", sd_agg_loss, "\n")
  cat("Simulated Variance of Aggregate Loss:", var_agg_loss, "\n")
  cat("95% Value-at-Risk (Quantile):", quantile_95, "\n")
  
  # Plot histogram of simulated aggregate losses
  ggplot(data.frame(AggregateLoss = sim_losses), aes(x = AggregateLoss)) +
    geom_histogram(bins = 50, fill = "blue", color = "black") +
    theme_minimal() +
    ggtitle(paste("Distribution of Simulated Aggregate Losses for", dtype)) +
    xlab("Aggregate Loss Amount") +
    ylab("Frequency")
  ggsave(paste0("aggregate_losses_", gsub(" \\(|\\)", "", dtype), ".png"))
}

fit_severity_safe <- function(x, dist = c("lnorm", "gamma")) {
  dist <- match.arg(dist)
  x <- x[x > 0 & !is.na(x)]
  if (length(x) < 5) return(NULL)
  
  fit <- tryCatch({
    fitdist(x, dist)
  }, error = function(e) NULL)
  
  if (is.null(fit)) return(NULL)
  
  list(dist = dist, estimate = fit$estimate, aic = fit$aic)
}

# ---- 3. Claim-type loop (now works) -----------------------------------
claim_types <- c("Hurricane", "Tornado/Storm Flood Proxy")

for (ctype in claim_types) {
  cat("\n=== Processing claim type:", ctype, "===\n")
  
  claims_data <- fima_nfip_claims %>% filter(disasterType == ctype)
  if (nrow(claims_data) == 0) { cat("  No claims → skip\n"); next }
  
  # ---- frequency -------------------------------------------------
  claim_freq_data <- annual_claims %>%
    filter(disasterType == ctype) %>%
    pull(claimFrequency)
  
  if (length(claim_freq_data) < 2) { cat("  Not enough years → skip\n"); next }
  
  fit_claim_freq <- fitdist(claim_freq_data, "pois")
  lambda_claim_freq <- fit_claim_freq$estimate["lambda"]
  
  # ---- severity --------------------------------------------------
  claim_sev_data <- claims_data$totalPaid[claims_data$totalPaid > 0 & !is.na(claims_data$totalPaid)]
  if (length(claim_sev_data) < 5) { cat("  Not enough positive payouts → skip\n"); next }
  
  # Try log-normal first
  fit_lnorm <- fit_severity_safe(claim_sev_data, "lnorm")
  if (!is.null(fit_lnorm)) {
    sev_dist   <- "lnorm"
    sev_params <- fit_lnorm$estimate
  } else {
    # Fallback to gamma
    fit_gamma <- fit_severity_safe(claim_sev_data, "gamma")
    if (!is.null(fit_gamma)) {
      sev_dist   <- "gamma"
      sev_params <- fit_gamma$estimate
    } else {
      cat("  [FALLBACK] Trying Pareto...\n")
      if (!requireNamespace("actuar", quietly = TRUE)) install.packages("actuar")
      library(actuar)
      fit_pareto <- tryCatch(
        fitdist(claim_sev_data, "pareto", start = list(shape = 1, scale = min(claim_sev_data))),
        silent = TRUE)
      if (!inherits(fit_pareto, "try-error")) {
        sev_dist   <- "pareto"
        sev_params <- fit_pareto$estimate
      } else {
        cat("  [SKIP] No distribution fits\n")
        next
      }
    }
  }
  
  # ---- simulation ------------------------------------------------
  sim_claim_losses <- simulate_aggregate(10000, lambda_claim_freq, sev_dist, sev_params)
  
  # ---- summary ---------------------------------------------------
  cat("\n--- Stochastic Model for", ctype, "Claims ---\n")
  cat("Frequency: Poisson λ =", round(lambda_claim_freq, 2), "\n")
  cat("Severity :", sev_dist, " params =", paste(names(sev_params), round(sev_params, 4), collapse = ", "), "\n")
  cat("Mean aggregate loss :", round(mean(sim_claim_losses)), "\n")
  cat("95% VaR :", round(quantile(sim_claim_losses, 0.95)), "\n")
  
  # ---- plot ------------------------------------------------------
  p <- ggplot(data.frame(Loss = sim_claim_losses), aes(x = Loss)) +
    geom_histogram(bins = 50, fill = "steelblue", colour = "black") +
    theme_minimal() +
    ggtitle(paste("Aggregate Claim Losses –", ctype)) +
    xlab("Loss ($)") + ylab("Frequency")
  ggsave(paste0("claim_losses_", gsub("/", "_", ctype), ".png"), p, width = 7, height = 5)
  print(p)
}

# For Wildfire claims proxy: Since NFIP is flood, use SWCR adjusted costs as proxy for major wildfire losses
wildfire_swcr <- annual_swcr_costs %>% filter(disasterType == "Wildfire")

if (nrow(wildfire_swcr) == 0) {
  cat("  No wildfire rows in SWCR → skip\n")
} else {
  # ---- frequency -------------------------------------------------
  unique_years      <- length(unique(wildfire_swcr$Year))
  total_major_events <- nrow(wildfire_swcr)
  lambda_major_wild  <- total_major_events / unique_years
  cat("  Years with data :", unique_years,
      "|  Major events :", total_major_events,
      "|  λ =", round(lambda_major_wild, 3), "\n")
  
  # ---- severity --------------------------------------------------
  major_sev_data <- wildfire_swcr$totalAdjustedCost[
    wildfire_swcr$totalAdjustedCost > 0 & 
      !is.na(wildfire_swcr$totalAdjustedCost)]
  
  cat("  Positive severity obs :", length(major_sev_data), "\n")
  if (length(major_sev_data) < 5) {
    cat("  Not enough positive costs → skip severity modelling\n")
  } else {
    # 1. Try log-normal (most flexible)
    fit_lnorm <- fit_severity_safe(major_sev_data, "lnorm")
    if (!is.null(fit_lnorm)) {
      sev_dist   <- "lnorm"
      sev_params <- fit_lnorm$estimate
    } else {
      # 2. Try gamma
      fit_gamma <- fit_severity_safe(major_sev_data, "gamma")
      if (!is.null(fit_gamma)) {
        sev_dist   <- "gamma"
        sev_params <- fit_gamma$estimate
      } else {
        # 3. Fallback to Pareto (heavy tail)
        cat("  [FALLBACK] Using Pareto (actuar)\n")
        fit_pareto <- fit_severity_safe(major_sev_data, "pareto")
        if (!is.null(fit_pareto)) {
          sev_dist   <- "pareto"
          sev_params <- fit_pareto$estimate
        } else {
          cat("  [SKIP] No distribution could be fitted\n")
          sev_dist <- sev_params <- NULL
        }
      }
    }
    
    if (is.null(sev_dist)) next   # safety net
    
    # ---- simulation ------------------------------------------------
    sim_major_wild <- simulate_aggregate(10000,
                                         lambda_major_wild,
                                         sev_dist,
                                         sev_params)
    
    # ---- summary ---------------------------------------------------
    cat("\n--- Stochastic Model for Major Wildfire Costs (SWCR Proxy) ---\n")
    cat("Frequency: Poisson λ =", round(lambda_major_wild, 3), "\n")
    cat("Severity :", sev_dist,
        " params =", paste(names(sev_params), round(sev_params, 4), collapse = ", "), "\n")
    cat("Mean aggregate loss :", round(mean(sim_major_wild)), "\n")
    cat("95% VaR :", round(quantile(sim_major_wild, 0.95)), "\n")
    
    # ---- plot ------------------------------------------------------
    p <- ggplot(data.frame(Loss = sim_major_wild), aes(x = Loss)) +
      geom_histogram(bins = 50, fill = "#E69F00", colour = "black") +
      theme_minimal() +
      ggtitle("Simulated Aggregate Major Wildfire Losses (SWCR Proxy)") +
      xlab("Loss ($)") + ylab("Frequency")
    ggsave("aggregate_major_losses_wildfires.png", p, width = 7, height = 5)
    print(p)
  }
}

# Output aggregated tables to console for verification (align with project tables like 1.1-1.6)
# Table proxy for Cost of Insurance Claims / Payouts / Underwriting Losses: Use annual_claims$totalClaimCost and annual_events$totalDamage
cat("\nAnnual Claims Summary (Proxy for Table 1.1, 1.2, 1.3):\n")
print(annual_claims)

cat("\nAnnual Event Frequency and Damage (Proxy for Table 1.5, Frequency):\n")
print(annual_events)

cat("\nAnnual Geographical Impact Proxy (Proxy for Table 1.6):\n")
print(annual_geo_Impact)

cat("\nAnnual Major Costs from SWCR (Proxy for Reinsurance Costs Table 1.4):\n")
print(annual_swcr_costs)


