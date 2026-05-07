# =============================================================================
# DYNAMIC FINANCIAL ANALYSIS (DFA) – NON-LIFE INSURANCE WITH CRAMÉR-LUNDBERG RUIN
# Full Stochastic Framework + MC Ruin Path Simulation
# Data: NFIP Claims, NOAA Storm Events, SWCR Disaster Costs (2000–2025)
# =============================================================================

# -------------------------------
# 1. SETUP & LIBRARIES
# -------------------------------
suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(lubridate)
  library(ggplot2)
  library(fitdistrplus)
  library(actuar)
  library(scales)
  library(purrr)
  library(cowplot)  # For plot_grid
})
set.seed(123)

# -------------------------------
# 2. DATA LOADING
# -------------------------------
fima_nfip_claims <- read.csv("fima_nfip_claims_2000_2025.csv", stringsAsFactors = FALSE)
storm_events     <- read.csv("storm_events_2000_2025_all.csv", stringsAsFactors = FALSE)
events_SWCR      <- read.csv("events-SWCR-1980-2024.csv", skip = 2, stringsAsFactors = FALSE)

# -------------------------------
# 3. DATA PREPROCESSING
# -------------------------------
# 3.1 NFIP Claims
fima_nfip_claims <- fima_nfip_claims %>%
  mutate(
    dateOfLoss = ymd_hms(dateOfLoss),
    yearOfLoss = year(dateOfLoss),
    totalPaid = rowSums(dplyr::select(., amountPaidOnBuildingClaim,
                                      amountPaidOnContentsClaim,
                                      amountPaidOnIncreasedCostOfComplianceClaim), na.rm = TRUE)
  ) %>%
  filter(yearOfLoss >= 2000 & yearOfLoss <= 2025) %>%
  mutate(
    disasterType = case_when(
      grepl("Hurricane", floodEvent, ignore.case = TRUE) | causeOfDamage == 1 ~ "Hurricane",
      causeOfDamage %in% c(0, 4) ~ "Tornado/Storm Flood",
      grepl("Wildfire|Fire", floodEvent, ignore.case = TRUE) ~ "Wildfire",
      TRUE ~ "Other"
    )
  )

# 3.2 Storm Events – Damage Parser (Pure R)
parse_damage <- function(d) {
  d <- as.character(d)
  if (is.na(d) || d == "" || d == "0" || d == "0.00K") {
    return(0)
  }
  d <- gsub("[\\$,]", "", d)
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

storm_events$damage_parsed <- sapply(storm_events$DAMAGE_PROPERTY, parse_damage, USE.NAMES = FALSE)
storm_events <- storm_events %>%
  filter(YEAR >= 2000 & YEAR <= 2025)
storm_relevant <- storm_events %>%
  filter(EVENT_TYPE %in% c("Tornado", "Hurricane (Typhoon)", "Wildfire"))

# 3.3 SWCR Disaster Costs
events_SWCR <- events_SWCR %>%
  mutate(
    Begin.Date = ymd(Begin.Date),
    End.Date = ymd(End.Date),
    Year = year(Begin.Date),
    disasterType = case_when(
      grepl("Tornado", Name, ignore.case = TRUE) ~ "Tornado",
      grepl("Hurricane|Flood|Storm", Name, ignore.case = TRUE) ~ "Hurricane",
      grepl("Wildfire|Fire", Name, ignore.case = TRUE) ~ "Wildfire",
      TRUE ~ "Other"
    )
  ) %>%
  filter(Year >= 2000 & Year <= 2025)

# -------------------------------
# 4. DESCRIPTIVE STATISTICS
# -------------------------------
annual_claims <- fima_nfip_claims %>%
  group_by(yearOfLoss, disasterType) %>%
  summarise(
    claimFrequency = n(),
    totalClaimCost = sum(totalPaid, na.rm = TRUE),
    avgClaimSeverity = mean(totalPaid[totalPaid > 0], na.rm = TRUE),
    .groups = "drop"
  )
annual_events <- storm_relevant %>%
  group_by(YEAR, EVENT_TYPE) %>%
  summarise(
    eventFrequency = n(),
    totalDamage = sum(damage_parsed, na.rm = TRUE),
    avgEventSeverity = mean(damage_parsed[damage_parsed > 0], na.rm = TRUE),
    .groups = "drop"
  )
annual_geo_impact <- storm_relevant %>%
  group_by(YEAR, EVENT_TYPE) %>%
  summarise(
    totalSpanMiles = sum(TOR_LENGTH, na.rm = TRUE),
    totalWidthYards = sum(TOR_WIDTH, na.rm = TRUE),
    approxAreaSqMiles = sum(TOR_LENGTH * (TOR_WIDTH / 1760), na.rm = TRUE),
    .groups = "drop"
  )
annual_swcr <- events_SWCR %>%
  group_by(Year, disasterType) %>%
  summarise(
    totalAdjustedCost = sum(CPI.Adjusted.Cost, na.rm = TRUE),
    totalDeaths = sum(Deaths, na.rm = TRUE),
    .groups = "drop"
  )

# -------------------------------
# 5. STOCHASTIC MODELING: FITTING DISTRIBUTIONS
# -------------------------------
fit_distribution <- function(data, type = "frequency") {
  data <- data[!is.na(data) & data > 0]
  if (length(data) < 5) return(NULL)
  
  fits <- list()
  
  if (type == "frequency") {
    fit_pois <- try(fitdist(data, "pois"), silent = TRUE)
    if (!inherits(fit_pois, "try-error")) fits$pois <- fit_pois
    
    if (var(data) > mean(data) * 1.1) {
      fit_nbinom <- try(fitdist(data, "nbinom"), silent = TRUE)
      if (!inherits(fit_nbinom, "try-error")) fits$nbinom <- fit_nbinom
    }
  }
  
  if (type == "severity") {
    fit_lnorm <- try(fitdist(data, "lnorm"), silent = TRUE)
    if (!inherits(fit_lnorm, "try-error")) fits$lnorm <- fit_lnorm
    
    fit_weibull <- try(fitdist(data, "weibull"), silent = TRUE)
    if (!inherits(fit_weibull, "try-error")) fits$weibull <- fit_weibull
    
    if (requireNamespace("actuar", quietly = TRUE)) {
      fit_pareto <- try(fitdist(data, "pareto", start = list(shape = 1, scale = min(data))), silent = TRUE)
      if (!inherits(fit_pareto, "try-error")) fits$pareto <- fit_pareto
    }
  }
  
  if (length(fits) == 0) return(NULL)
  
  aic_vals <- sapply(fits, function(x) x$aic)
  best_fit <- fits[[which.min(aic_vals)]]
  list(dist = names(which.min(aic_vals)), fit = best_fit, aic = min(aic_vals))
}

# -------------------------------
# 6. SINGLE-YEAR AGGREGATE LOSS SIM (Original DFA)
# -------------------------------
simulate_dfa_aggregate <- function(n_sim = 10000, lambda, severity_dist, severity_params,
                                   reinsurance = NULL, deductible = 0, limit = Inf) {
  replicate(n_sim, {
    N <- if (severity_dist %in% c("pois", "nbinom")) {
      if (severity_dist == "pois") rpois(1, lambda)
      else rnbinom(1, size = severity_params["size"], mu = severity_params["mu"])
    } else rpois(1, lambda)
    
    if (N == 0) return(0)
    
    severity <- switch(severity_dist,
                       lnorm = rlnorm(N, severity_params["meanlog"], severity_params["sdlog"]),
                       weibull = rweibull(N, shape = severity_params["shape"], scale = severity_params["scale"]),
                       pareto = rpareto(N, shape = severity_params["shape"], scale = severity_params["scale"]),
                       stop("Unsupported severity distribution")
    )
    
    severity <- pmax(severity - deductible, 0)
    severity <- pmin(severity, limit)
    
    total_loss <- sum(severity)
    
    if (!is.null(reinsurance)) {
      retention <- reinsurance$retention
      xs_limit <- reinsurance$xs_limit
      reinsured <- pmax(total_loss - retention, 0)
      reinsured <- pmin(reinsured, xs_limit)
      total_loss <- total_loss - reinsured
    }
    
    total_loss
  })
}

# -------------------------------
# NEW: CRAMÉR-LUNDBERG MC RUIN SIMULATION (Multi-Year Paths)
# -------------------------------
# Single path function (from theory)
simulate_ruin_path <- function(u0, lambda, c_rate, severity_dist, severity_params, T_max = 10) {
  t <- 0
  u <- u0
  while (t < T_max && u >= 0) {
    # Inter-claim time (Exp(lambda))
    wait_time <- rexp(1, lambda)
    t <- t + wait_time
    if (t >= T_max) break
    
    # Premium accrual
    u <- u + c_rate * wait_time
    
    # Claim (using fitted severity dist)
    claim <- switch(severity_dist,
                    lnorm = rlnorm(1, severity_params["meanlog"], severity_params["sdlog"]),
                    weibull = rweibull(1, shape = severity_params["shape"], scale = severity_params["scale"]),
                    pareto = rpareto(1, shape = severity_params["shape"], scale = severity_params["scale"]),
                    stop("Unsupported severity")
    )
    
    # Apply deductible/limit (per claim, as in DFA)
    claim <- max(claim - 1000, 0)  # deductible
    claim <- min(claim, 1e7)       # limit
    
    u <- u - claim
  }
  return(ifelse(u < 0, 1, 0))  # 1 if ruined
}

# Estimate psi(u) via MC paths
estimate_ruin_prob_cl <- function(u0, n_paths = 1000, lambda, c_rate, severity_dist, severity_params, T_max = 10) {
  ruined <- replicate(n_paths, simulate_ruin_path(u0, lambda, c_rate, severity_dist, severity_params, T_max))
  mean(ruined)
}

# -------------------------------
# 7. DFA MODEL EXECUTION WITH CL RUIN
# -------------------------------
disaster_types <- c("Tornado", "Hurricane (Typhoon)", "Wildfire")
dfa_results <- list()

for (dtype in disaster_types) {
  cat("\n", rep("=", 70), "\n")
  cat("DFA MODELING:", dtype, "\n")
  cat(rep("=", 70), "\n")
  
  # Frequency
  freq_data <- annual_events %>%
    filter(EVENT_TYPE == dtype) %>%
    pull(eventFrequency)
  
  freq_fit <- fit_distribution(freq_data, "frequency")
  if (is.null(freq_fit)) { cat("Skipping: Insufficient frequency data\n"); next }
  
  lambda <- if (freq_fit$dist == "pois") freq_fit$fit$estimate["lambda"]
  else freq_fit$fit$estimate["mu"]
  
  # Severity
  sev_data <- storm_relevant %>%
    filter(EVENT_TYPE == dtype & damage_parsed > 0) %>%
    pull(damage_parsed)
  
  sev_fit <- fit_distribution(sev_data, "severity")
  if (is.null(sev_fit)) { cat("Skipping: Insufficient severity data\n"); next }
  
  params <- sev_fit$fit$estimate
  dist_name <- sev_fit$dist
  
  # Reinsurance
  reinsurance <- list(retention = 1e8, xs_limit = 5e7)
  
  # Single-year aggregate sim (original)
  sim_losses <- simulate_dfa_aggregate(
    n_sim = 10000,
    lambda = lambda,
    severity_dist = dist_name,
    severity_params = params,
    reinsurance = reinsurance,
    deductible = 1000,
    limit = 1e7
  )
  
  # Premium c for CL sim (from mean loss * 1.2 loading)
  el <- mean(sim_losses)
  c_rate <- el * 1.2  # Annual premium rate
  
  # CL Ruin MC: psi(u=500M over 10 years, 1000 paths)
  u0 <- 5e8  # Initial capital $500M
  T_max <- 10  # Years
  n_paths <- 1000
  psi_cl <- estimate_ruin_prob_cl(u0, n_paths, lambda, c_rate, dist_name, params, T_max)
  
  # Metrics (original + CL ruin)
  ruin_threshold <- 5e8
  metrics <- tibble(
    Mean = mean(sim_losses),
    SD = sd(sim_losses),
    VaR_95 = quantile(sim_losses, 0.95),
    VaR_99 = quantile(sim_losses, 0.99),
    Ruin_Prob_SingleYr = mean(sim_losses > ruin_threshold) * 100,  # Original
    Ruin_Prob_CL = psi_cl * 100  # New: Multi-year CL MC
  )
  
  dfa_results[[dtype]] <- list(
    frequency = freq_fit,
    severity = sev_fit,
    simulation = sim_losses,
    metrics = metrics,
    reinsurance = reinsurance,
    cl_ruin_params = list(u0 = u0, c_rate = c_rate, psi_cl = psi_cl)
  )
  
  # Output
  cat("Frequency: ", toupper(freq_fit$dist), " | λ =", round(lambda, 2), "\n")
  cat("Severity: ", toupper(dist_name), " | Params:", 
      paste(names(params), round(params, 4), collapse = ", "), "\n")
  cat("Mean Aggregate Loss: $", round(metrics$Mean / 1e6, 2), "M\n")
  cat("95% VaR: $", round(metrics$VaR_95 / 1e6, 2), "M\n")
  cat("Ruin Prob (Single-Yr > $500M): ", round(metrics$Ruin_Prob_SingleYr, 3), "%\n")
  cat("Ruin Prob (CL MC, 10-Yr ψ($500M)): ", round(metrics$Ruin_Prob_CL, 3), "%\n")
  
  # Plots (severity + aggregate; add CL if desired)
  sev_plot_file <- paste0("Severity_Fit_", gsub(" \\(|\\)", "", dtype), ".png")
  p_density <- denscomp(sev_fit$fit, plotstyle = "ggplot", 
                        main = paste("Severity Density:", dtype),
                        xlab = "Claim Size ($)", fill = "lightblue", col = "black") +
    theme_minimal(base_size = 12) + scale_x_log10(labels = comma)
  p_qq <- qqcomp(sev_fit$fit, plotstyle = "ggplot",
                 main = paste("Severity QQ Plot:", dtype),
                 xlab = "Theoretical Quantiles", ylab = "Sample Quantiles") +
    theme_minimal(base_size = 12)
  p_sev_combined <- cowplot::plot_grid(p_density, p_qq, ncol = 2)
  ggsave(sev_plot_file, p_sev_combined, width = 12, height = 5, dpi = 300)
  print(p_sev_combined)
  
  p_agg <- ggplot(data.frame(Loss = sim_losses / 1e6), aes(x = Loss)) +
    geom_histogram(bins = 60, fill = "steelblue", alpha = 0.8, color = "black") +
    geom_vline(xintercept = metrics$VaR_95 / 1e6, color = "red", linetype = "dashed", size = 1.2) +
    labs(title = paste("Aggregate Loss Distribution:", dtype),
         subtitle = "10,000 Simulations | Reinsurance: $50M xs $100M",
         x = "Aggregate Loss ($M)", y = "Frequency") +
    theme_minimal(base_size = 12) + scale_x_continuous(labels = comma)
  agg_file <- paste0("DFA_Aggregate_", gsub(" \\(|\\)", "", dtype), ".png")
  ggsave(agg_file, p_agg, width = 10, height = 6, dpi = 300)
  print(p_agg)
}

# -------------------------------
# 8. PROFIT-TESTING (Unchanged; c_rate now used in CL sim)
# -------------------------------
target_roe <- 0.12
initial_capital <- 5e8
target_ruin_prob <- 0.005

profit_test_premium <- function(disaster_type, target_roe, capital, n_sim = 10000) {
  res <- dfa_results[[disaster_type]]
  losses <- res$simulation
  
  profit_for_premium <- function(premium) {
    profit <- premium - losses
    final_capital <- capital + profit
    roe <- profit / capital
    ruin <- final_capital <= 0
    roe_score <- mean(roe >= target_roe)
    list(roe_prob = roe_score, ruin_prob = mean(ruin), profit = profit)
  }
  
  el <- mean(losses)
  search_grid <- seq(el * 0.8, el * 2.0, length.out = 50)
  
  results <- sapply(search_grid, function(p) {
    out <- profit_for_premium(p)
    score <- out$roe_prob * 100 - (out$ruin_prob > target_ruin_prob) * 1000
    c(premium = p, score = score, roe_prob = out$roe_prob, ruin_prob = out$ruin_prob)
  }) %>% t() %>% as.data.frame()
  
  best <- results[which.max(results$score), ]
  final <- profit_for_premium(best$premium)
  final$roe <- mean((best$premium - losses) / capital)
  final$roe_95 <- quantile((best$premium - losses) / capital, 0.95)
  
  list(
    optimal_premium = best$premium,
    roe_at_target = final$roe,
    roe_95 = final$roe_95,
    ruin_probability = final$ruin_prob,
    expected_profit = mean(best$premium - losses),
    validation = final$profit
  )
}

profit_test_results <- lapply(disaster_types, function(dtype) {
  if (is.null(dfa_results[[dtype]])) return(NULL)
  cat("\nProfit-Testing:", dtype, "\n")
  result <- profit_test_premium(dtype, target_roe, initial_capital)
  cat("  → Optimal Premium: $", round(result$optimal_premium / 1e6, 2), "M\n")
  cat("  → Expected ROE: ", round(result$roe_at_target * 100, 2), "%\n")
  cat("  → 95th Percentile ROE: ", round(result$roe_95 * 100, 2), "%\n")
  cat("  → Ruin Probability: ", round(result$ruin_probability * 100, 3), "%\n")
  as.data.frame(result) %>% mutate(DisasterType = dtype)
}) %>% bind_rows()

underwriting_results_pt <- profit_test_results %>%
  dplyr::select(DisasterType, optimal_premium, expected_profit, roe_at_target, ruin_probability) %>%
  dplyr::rename(
    Premium = optimal_premium,
    ExpectedProfit = expected_profit,
    ROE = roe_at_target,
    RuinProb = ruin_probability
  )

cat("\n\nPROFIT-TESTED PREMIUM & PROFITABILITY SUMMARY\n")
print(underwriting_results_pt)

# -------------------------------
# 9. OUTPUT TABLES
# -------------------------------
cat("\n=== TABLE 1.1: Annual Claims Frequency & Payouts (NFIP) ===\n")
print(annual_claims %>% dplyr::select(yearOfLoss, disasterType, claimFrequency, totalClaimCost))

cat("\n=== TABLE 1.5: Event Frequency & Damage (NOAA) ===\n")
print(annual_events)

cat("\n=== TABLE 1.6: Geographical Impact Proxy ===\n")
print(annual_geo_impact)

cat("\n=== REINSURANCE COST PROXY (SWCR) ===\n")
print(annual_swcr)

# -------------------------------
# 10. FINAL RISK REPORT (With CL Ruin)
# -------------------------------
risk_report <- map_dfr(dfa_results, ~.x$metrics, .id = "DisasterType") %>%
  mutate(Disaster = DisasterType)

cat("\n\n=== DFA RISK METRICS SUMMARY (With CL Ruin) ===\n")
print(risk_report)

# -------------------------------
# 11. SAVE RESULTS
# -------------------------------
saveRDS(list(
  data = list(claims = annual_claims, events = annual_events, geo = annual_geo_impact, swcr = annual_swcr),
  models = dfa_results,
  underwriting = underwriting_results_pt,
  risk_report = risk_report
), "DFA_Complete_Analysis_Results.rds")

cat("\n\nDFA WITH CRAMÉR-LUNDBERG RUIN COMPLETE. All outputs saved.\n")