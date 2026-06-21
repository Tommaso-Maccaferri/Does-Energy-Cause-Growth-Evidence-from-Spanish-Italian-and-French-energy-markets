################################################################################
#                                                                              #
#   BVAR ESTIMATION PIPELINE: ENERGY SHOCKS & MACROECONOMIC TRANSMISSION       #
#   Countries: France (FR), Spain (ES), Italy (IT)                             #
#   Sample: January 2007 – December 2024 (T = 216 monthly observations)        #
#                                                                              #
#   Phases:                                                                    #
#     1. Structural Transformations & Kalman Imputation                        #
#     2. Automated Seasonality                                                 #
#     3. Stationarity Testing & Johansen Cointegration test                    #
#     4. Lag Test & Dataset Segmentation                                       #
#     5. High-Dimensional BVAR Estimation                                      #
#     6. Structural Inference (IRFs & FEVD)                                    #
#     7. TVP-BVAR preparation and Estimation                                   #  
#     8. Time-Varying IRFs                                                     #
#                                                                              #
################################################################################

# ==============================================================================
# SETUP
# ==============================================================================

library(tidyverse)
library(readxl)
library(imputeTS)
library(seasonal)
library(urca)
library(BVAR)
library(dplyr)
library(forecast)
library(bvarsv)
library(vars)
library(coda)
library(patchwork)
library(ggplot2)

filter <- dplyr::filter
select <- dplyr::select
set.seed(001)

# Load the master dataset
df_raw <- read_xlsx("Final Macro Energy Dataset.xlsx")
df_raw <- df_raw %>%
  mutate(across(-country, ~ suppressWarnings(as.numeric(.))))

# Filter to the estimation window: Jan 2007 – Dec 2024
df <- df_raw %>%
  filter(year >= 2007, year <= 2024) %>%
  arrange(country, year, month)


# ==============================================================================
# PHASE 1: STRUCTURAL TRANSFORMATIONS & KALMAN IMPUTATION
# ==============================================================================
# --- Step 1.1: Natural log transformation ---
log_cols <- c(
  "en_price", "en_price_grm", "en_ret_price", "en_ret_pricehh",
  "tff", "hicp", "ppi", "eurostoxx", "eer",

  "nuclear", "fossil_total", "renew_total", "hydro",
  "wind", "solar", "biomass", "gas", "geothermal", "renew_other",
  
  "industryprod", "retail",
  
  "loans_nfc", "loans_hh" 
)


no_log_cols <- c(
  "unemployment",   
  "Shadow Rate",    
  "bond",           
  "euribor",       
  "vstoxx",         
  "exg_saldo",      
  "bop"            
)

# Apply log transformation
for (col in log_cols) {
  if (col %in% names(df)) {
    n_nonpos <- sum(df[[col]] <= 0, na.rm = TRUE)
    if (n_nonpos > 0) {
      cat("  WARNING:", col, "has", n_nonpos,
          "non-positive values — these will become NA after log\n")
    }
    df[[col]] <- ifelse(df[[col]] > 0, log(df[[col]]), NA_real_)
  }
}


# --- Step 1.2 & 1.3: Kalman Imputation of French Wholesale Electricity Price ---

# 1. Isolate the target variables for France
df_fr_subset <- df %>%
  filter(country == "FR") %>%
  dplyr::select(month, year, en_price, en_price_grm, en_ret_pricehh, en_ret_price, industryprod, nuclear) %>%
  mutate(
    en_ret_pricehh = na_locf(na_interpolation(en_ret_pricehh, option = "linear")),
    en_ret_price = na_locf(na_interpolation(en_ret_price, option = "linear")),
    en_price_grm   = na_locf(na_interpolation(en_price_grm, option = "linear")),
    industryprod   = na_locf(na_interpolation(industryprod, option = "linear")),
    nuclear        = na_locf(na_interpolation(nuclear, option = "linear"))
  )

# 2. Fit the structural model strictly on the observed 2015-2024 period
structural_model <- lm(en_price ~ en_price_grm + en_ret_pricehh + en_ret_price + industryprod + nuclear, 
                       data = filter(df_fr_subset, !is.na(en_price)))

# 3. Project the structural baseline across the ENTIRE 2007-2024 timeline
structural_baseline <- predict(structural_model, newdata = df_fr_subset)

# 4. Isolate the stochastic residuals
stochastic_residuals <- df_fr_subset$en_price - structural_baseline

# 5. Apply the Kalman Smoother strictly to the residuals
imputed_residuals <- na_kalman(stochastic_residuals, model = "auto.arima")

# 6. Recombine to form the final probabilistic series
df_fr_subset$en_price_imputed <- structural_baseline + imputed_residuals

# 7. Merge back to the master dataframe
df$en_price[df$country == "FR"] <- df_fr_subset$en_price_imputed

# ==============================================================================
# PHASE 2: AUTOMATED SEASONALITY
# ==============================================================================
# --- Step 2.1: X-13 ARIMA-SEATS Seasonal Adjustment ---
seas_cols <- c("industryprod", "industryprod_manif", "industryprod_elect",
               "retail", "bop",
               "hydro", "nuclear", "fossil_total", "wind", "solar",
               "biomass", "gas", "renew_total", "geothermal", "renew_other")

for (cntry in c("FR", "ES", "IT")) {
  idx <- which(df$country == cntry)
  for (col in seas_cols) {
    if (!(col %in% names(df))) next
    series_vec <- df[[col]][idx]
    if (sum(!is.na(series_vec)) < 36) next
    series_ts <- ts(series_vec, start = c(2007, 1), frequency = 12)
    tryCatch({
      # Interpolate NAs before X-13 
      series_ts_clean <- na_interpolation(series_ts, option = "linear")
      seas_result <- seas(series_ts_clean)
      df[[col]][idx] <- as.numeric(final(seas_result))
      cat("  [", cntry, "] ", col, ": SEASONALITY DETECTED -> adjusted\n", sep = "")
    }, error = function(e) {
      cat("  [", cntry, "] ", col, ": no seasonality or X-13 failed -> kept original\n",
          sep = "")
    })
  }
}


# ==============================================================================
# PHASE 3 — STATIONARY TESTING & JOHANSEN COINTEGRATION TEST
# ==============================================================================
all_18_vars <- c(
  "tff", "vstoxx", "Shadow Rate", "euribor",          
  "nuclear", "renew_total", "fossil_total",             
  "en_price", "exg_saldo",                             
  "industryprod", "hicp", "unemployment",               
  "retail", "bond", "ppi", "eer",                      
  "loans_nfc", "eurostoxx"                          
)

# "drift" for variables with non-zero mean,
# "trend" for variables with a deterministic time trend in levels,
# "none" only for zero-mean demeaned series
adf_type <- c(
  tff          = "drift",
  vstoxx       = "drift",
  "Shadow Rate" = "trend",   
  euribor      = "trend",    
  nuclear      = "drift",
  renew_total  = "trend",    
  fossil_total = "drift",
  en_price     = "drift",
  exg_saldo    = "none",    
  industryprod = "trend",    
  hicp         = "trend",    
  unemployment = "drift",
  retail       = "trend",
  bond         = "trend",   
  ppi          = "drift",
  eer          = "drift",
  loans_nfc    = "trend",   
  eurostoxx    = "drift"
)

# Use France as representative country
fr_idx <- df$country == "FR"

adf_results <- data.frame(
  Variable   = character(),
  TestType   = character(),
  Statistic  = numeric(),
  Lags_AIC   = integer(),
  CV_1pct    = numeric(),
  CV_5pct    = numeric(),
  CV_10pct   = numeric(),
  Conclusion = character(),
  stringsAsFactors = FALSE
)
for (var in all_18_vars) {
  
  if (!(var %in% names(df))) {
    cat("  SKIP:", var, "— not found in df\n")
    next
  }
  
  series <- df[[var]][fr_idx]
  series_clean <- na.omit(ts(
    na_interpolation(series, option = "linear"),
    start = c(2007, 1), frequency = 12
  ))
  
  if (length(series_clean) < 24) {
    cat("  SKIP:", var, "— insufficient observations\n")
    next
  }
  
  test_type <- adf_type[var]
  
  adf_res <- tryCatch(
    ur.df(series_clean, type = test_type, lags = 12, selectlags = "AIC"),
    error = function(e) {
      cat("  ERROR:", var, ":", conditionMessage(e), "\n")
      NULL
    }
  )
  
  if (is.null(adf_res)) next
  
  stat   <- round(adf_res@teststat[1, 1], 3)
  cv     <- round(adf_res@cval[1, ], 3)
  n_lags <- length(adf_res@testreg$coefficients[, 1]) - 
    ifelse(test_type == "trend", 3,
           ifelse(test_type == "drift", 2, 1))
  
 
  conclusion <- ifelse(stat < cv["5pct"], "STATIONARY (I(0))",
                       ifelse(stat < cv["10pct"], "BORDERLINE (10%)", "I(1)"))
  
  cat(sprintf("  %-20s | stat: %7.3f | CV 5%%: %6.3f | %s\n",
              var, stat, cv["5pct"], conclusion))
  
  adf_results <- rbind(adf_results, data.frame(
    Variable   = var,
    TestType   = test_type,
    Statistic  = stat,
    Lags_AIC   = n_lags,
    CV_1pct    = cv["1pct"],
    CV_5pct    = cv["5pct"],
    CV_10pct   = cv["10pct"],
    Conclusion = conclusion,
    stringsAsFactors = FALSE
  ))
}
print(adf_results, row.names = FALSE)

# Count outcomes
n_i1     <- sum(adf_results$Conclusion == "I(1)")
n_i0     <- sum(adf_results$Conclusion == "STATIONARY (I(0))")
n_border <- sum(adf_results$Conclusion == "BORDERLINE (10%)")
cat(sprintf("\n  I(1): %d | I(0): %d | Borderline: %d\n\n",
            n_i1, n_i0, n_border))

# ---------------------- Johansen Cointegration Test ---------------------------

# Use Italian Retail Sales and Harmonized Core Infaltion to prove cointegrated time series
it_idx <- df$country == "IT"
coint_data <- na.omit(data.frame(
  retail = df$retail[it_idx],
  hicp = df$hicp[it_idx]
))
johansen <- ca.jo(coint_data, type = "trace", ecdet = "const", K = 4)

print(summary(johansen)@teststat)
cat("  Critical values (10%, 5%, 1%):\n")
print(summary(johansen)@cval)

df_coint <- df %>% 
  filter(country == "IT") %>% 
  select(year, month, retail, hicp) %>%
  mutate(date = as.Date(paste(year, month, "01", sep = "-"))) %>%
  pivot_longer(cols = c(retail, hicp), 
               names_to = "variable", 
               values_to = "value")

# Build the plot 
p_coint <- ggplot(df_coint, aes(x = date, y = value, color = variable)) +
  geom_line(linewidth = 0.8) +
  scale_color_manual(
    values = c("retail" = "#4d94ff", "hicp" = "red"),
    labels = c("retail" = "Retail Sales Index", "hicp" = "HICP (Inflation)")
  ) +
  scale_x_date(date_breaks = "2 years", date_labels = "%Y") +
  labs(
    title = "Cointegration Dynamics: Italian Retail Sales vs. HICP",
    subtitle = "Log-transformed monthly observations (2007 - 2024)",
    x = "Year", 
    y = "Log Index Level", 
    color = NULL
  ) +
  theme_minimal(base_size = 8) +
  theme(
    plot.title       = element_text(size = 9, face = "bold", margin = margin(b = 2)),
    plot.subtitle    = element_text(size = 7, colour = "grey30", margin = margin(b = 6)),
    panel.grid.minor = element_blank(),
    panel.grid.major = element_line(colour = "grey92"),
    legend.position  = "bottom",
    legend.text      = element_text(size = 7),
    axis.text        = element_text(size = 7),
    plot.margin      = margin(5, 5, 5, 5)
  )


# ==============================================================================
# PHASE 4: LAG TEST  &  DATA SEGMENTATION
# ==============================================================================
# Use  France as representative country
Y_ic <- df %>%
  filter(country == "FR") %>%
  dplyr::select(any_of(all_18_vars)) %>%
  mutate(across(everything(),
                ~ na_interpolation(., option = "linear"))) %>%
  as.matrix()

ic_results <- VARselect(Y_ic, lag.max = 8, type = "const")

print(round(ic_results$criteria, 2))
cat("\nSelected lags:\n")
print(ic_results$selection)


# Dropping: euribor, eurostoxx, eer,
#           loans_nfc, loans_hh, bop,
#           fossil_total, renew_total.

global_vars <- c("tff", "vstoxx", "Shadow Rate", "euribor", "eurostoxx")
energy_vars <- c("nuclear", "renew_total", "fossil_total", "en_price", "exg_saldo")
macro_vars  <- c("industryprod", "hicp", "unemployment", "retail",
                 "bond", "ppi", "eer", "loans_nfc")
all_vars    <- c(global_vars, energy_vars, macro_vars)

build_country_matrix <- function(df, cntry, vars) {
    mat <- df %>%
      filter(country == cntry, year >= 2007, year <= 2024) %>%
      dplyr::select(any_of(vars)) %>%
      dplyr::select(where(~ sum(!is.na(.)) > 0)) %>%
      mutate(across(everything(),
                    ~ na_interpolation(., option = "linear")))
  return(mat)
}

df_FR <- build_country_matrix(df, "FR", all_vars)
df_ES <- build_country_matrix(df, "ES", all_vars)
df_IT <- build_country_matrix(df, "IT", all_vars)


# ==============================================================================
# PHASE 5: HIGH-DIMENSIONAL BVAR ESTIMATION
# ==============================================================================
# Minnesota Prior hyperparameters:
#   lambda_1 = 0.1  
#   lambda_2 = 0.05 
#   lambda_3 = 2  
#   Lags p = 4

# Configure the Minnesota Prior
mn_prior <- bv_priors(
  hyper = c("lambda"),
  mn = bv_mn(
    lambda = bv_lambda(mode = 0.1, sd = 0.05, min = 0.001, max = 5),
    alpha  = bv_alpha(mode = 2),
    var    = 1e06
  )
)

# MCMC settings: 12,000 draws, 6,000 burn-in
mcmc_settings <- c(n_draw = 12000L, n_burn = 6000L)

country_list <- list(FR = df_FR, ES = df_ES, IT = df_IT)
bvar_models <- list()

for (cntry in names(country_list)) {
  cat("--- Estimating BVAR for", cntry, "---\n")
  
  Y <- as.matrix(country_list[[cntry]])
  
  # Manually compute psi: residual variance from univariate AR on first differences
  K <- ncol(Y)
  psi_vals <- numeric(K)
  for (j in seq_len(K)) {
    dY <- diff(Y[, j])
    ar_fit <- tryCatch(
      arima(dY, order = c(4, 0, 0), method = "CSS"),
      error = function(e) NULL
    )
    if (!is.null(ar_fit) && !is.na(ar_fit$sigma2) && ar_fit$sigma2 > 0) {
      psi_vals[j] <- ar_fit$sigma2
    } else {
      psi_vals[j] <- var(dY, na.rm = TRUE)
    }
  }
  psi_vals <- pmax(psi_vals, 1e-12)
  psi_mode <- sqrt(psi_vals)

  # Build prior with manual psi
  mn_prior_manual <- bv_priors(
    hyper = c("lambda"),
    mn = bv_mn(
      lambda = bv_lambda(mode = 0.1, sd = 0.05, min = 0.001, max = 5),
      alpha  = bv_alpha(mode = 2),
      psi    = bv_psi(mode = psi_mode,
                      min = psi_mode / 100,
                      max = psi_mode * 100),
      var    = 1e06
    )
  )
  bvar_fit <- bvar(
    data  = Y,
    lags  = 4,
    priors = mn_prior_manual,
    n_draw = mcmc_settings["n_draw"],
    n_burn = mcmc_settings["n_burn"],
    verbose = FALSE
  )
  
  bvar_models[[cntry]] <- bvar_fit
}


# ------------------------- Geweke Diagnostics----------------------------------
geweke_bvar_results <- data.frame(Country = character(), Failure_Rate_Pct = numeric())

for (cntry in names(bvar_models)) {
  # Extract the raw posterior draws for the VAR coefficients
  beta_draws <- bvar_models[[cntry]]$beta

  n_draws <- dim(beta_draws)[1]
  beta_flat <- matrix(beta_draws, nrow = n_draws)
  
  mcmc_beta <- as.mcmc(beta_flat)

  gew_diag <- suppressWarnings(geweke.diag(mcmc_beta))
  z_scores <- gew_diag$z
  
  # Calculate what percentage of parameters fail the test
  fail_rate <- sum(abs(z_scores) > 1.96, na.rm = TRUE) / length(z_scores) * 100
  
  cat(sprintf("  %s | Parameters failing Geweke test: %.2f%%\n", cntry, fail_rate))
  geweke_bvar_results <- rbind(geweke_bvar_results, 
                               data.frame(Country = cntry, Failure_Rate_Pct = fail_rate))
}

# ==============================================================================
# PHASE 6.1: STRUCTURAL IRFs — TWO-CHANNEL ANALYSIS
# Direct: energy mix -> en_price -> [PPI -> IP] and [HICP -> retail]
# Inverse: [IP -> PPI] and [retail -> HICP] -> en_price -> energy mix
# ==============================================================================
fig_path <- ""
irf_horizon <- 24
countries   <- c("FR", "ES", "IT")

# Shared Plot Function
plot_irf_panel <- function(irf_obj, shock_idx, resp_idx, title_str, var_names) {
  q    <- irf_obj$quants  # [3, K, horizon, K] — 1=16%, 2=50%, 3=84%
  med  <- q[2, resp_idx, , shock_idx]
  lo68 <- q[1, resp_idx, , shock_idx]
  hi68 <- q[3, resp_idx, , shock_idx]
  h    <- seq_len(dim(q)[3])
  
  df_plot <- data.frame(h = h, med = med, lo = lo68, hi = hi68)
  
  ggplot(df_plot, aes(x = h)) +
    geom_ribbon(aes(ymin = lo, ymax = hi),
                fill = "#4d94ff", alpha = 0.30) +
    geom_line(aes(y = med), colour = "black", linewidth = 0.7) +
    geom_hline(yintercept = 0, linetype = "dashed",
               colour = "red", linewidth = 0.5) +
    scale_x_continuous(breaks = c(1, 6, 12, 18, 24)) +
    labs(title = title_str, x = "Months", y = NULL) +
    theme_minimal(base_size = 8) +
    theme(
      plot.title       = element_text(size = 7, face = "bold",
                                      margin = margin(b = 2)),
      panel.grid.minor = element_blank(),
      panel.grid.major = element_line(colour = "grey92"),
      axis.text        = element_text(size = 6),
      plot.margin      = margin(3, 3, 3, 3)
    )
}

# Helper to extract irf object once per country and cache it
irf_cache[[cntry]] <- irf(bvar_models[[cntry]],
                           horizon = irf_horizon,
                           identification = TRUE,
                           conf_bands = c(0.16, 0.84))

# Helper to build grid panel of graphs
save_grid <- function(panels_list, ncol, filename, fig_title) {
  combined <- wrap_plots(panels_list, ncol = ncol) +
    plot_annotation(
      title   = fig_title,
      caption = "Median with 68% and 90% posterior credible bands. Dashed red line = zero.",
      theme   = theme(
        plot.title   = element_text(size = 10, face = "bold"),
        plot.caption = element_text(size = 6, colour = "grey40")
      )
    )
}

# ------------------------------------------------------------------------------
# DIRECT BVAR — energy mix shocks
# Channel 1 terminal: energy mix -> industryprod
# Channel 2 terminal: energy mix -> retail
# Intermediate Ch1:   energy mix -> en_price -> ppi -> industryprod
# Intermediate Ch2:   energy mix -> en_price -> hicp -> retail
# ------------------------------------------------------------------------------
mix_shocks <- c("renew_total", "fossil_total", "exg_saldo", "en_price")
# nuclear treated separately below for FR only

# --- Figure 1: Channel 1 terminal — energy mix -> industryprod (3 col x 4 row)
panels_f1 <- list()
for (shock in mix_shocks) {
  for (cntry in countries) {
    vn  <- names(country_list[[cntry]])
    si  <- which(vn == shock)
    ri  <- which(vn == "industryprod")
    if (length(si) == 0 || length(ri) == 0) {
      panels_f1[[length(panels_f1) + 1]] <- ggplot() + theme_void()
      next
    }
    panels_f1[[length(panels_f1) + 1]] <- plot_irf_panel(
      irf_cache[[cntry]], si, ri,
      paste0(cntry, ": IP \u2190 ", shock), vn)
  }
}


# --- Figure 2: Channel 2 terminal — energy mix -> retail (3 col x 4 row)
panels_f2 <- list()
for (shock in mix_shocks) {
  for (cntry in countries) {
    vn  <- names(country_list[[cntry]])
    si  <- which(vn == shock)
    ri  <- which(vn == "retail")
    if (length(si) == 0 || length(ri) == 0) {
      panels_f2[[length(panels_f2) + 1]] <- ggplot() + theme_void()
      next
    }
    panels_f2[[length(panels_f2) + 1]] <- plot_irf_panel(
      irf_cache[[cntry]], si, ri,
      paste0(cntry, ": Retail \u2190 ", shock), vn)
  }
}

# --- Figure C.1: Complete Channel 1 chain
ch1_pairs <- list(
  list(shock = "renew_total",  resp = "en_price",    label = "en\\_price \u2190 Renew"),
  list(shock = "fossil_total", resp = "en_price",    label = "en\\_price \u2190 Fossil"),
  list(shock = "exg_saldo",    resp = "en_price",    label = "en\\_price \u2190 Exg"),
  list(shock = "en_price",     resp = "ppi",         label = "PPI \u2190 en\\_price"),
  list(shock = "ppi",          resp = "industryprod",label = "IP \u2190 PPI")
)
panels_f3a <- list()
for (pair in ch1_pairs) {
  for (cntry in countries) {
    vn <- names(country_list[[cntry]])
    si <- which(vn == pair$shock)
    ri <- which(vn == pair$resp)
    if (length(si) == 0 || length(ri) == 0) {
      panels_f3a[[length(panels_f3a) + 1]] <- ggplot() + theme_void()
      next
    }
    panels_f3a[[length(panels_f3a) + 1]] <- plot_irf_panel(
      irf_cache[[cntry]], si, ri,
      paste0(cntry, ": ", pair$label), vn)
  }
}

# --- Figure C.2: Complete Channel 2 chain
ch2_pairs <- list(
  list(shock = "renew_total",  resp = "en_price", label = "en\\_price \u2190 Renew"),
  list(shock = "fossil_total", resp = "en_price", label = "en\\_price \u2190 Fossil"),
  list(shock = "exg_saldo",    resp = "en_price", label = "en\\_price \u2190 Exg"),
  list(shock = "en_price",     resp = "hicp",     label = "HICP \u2190 en\\_price"),
  list(shock = "hicp",         resp = "retail",   label = "Retail \u2190 HICP")
)
panels_f3b <- list()
for (pair in ch2_pairs) {
  for (cntry in countries) {
    vn <- names(country_list[[cntry]])
    si <- which(vn == pair$shock)
    ri <- which(vn == pair$resp)
    if (length(si) == 0 || length(ri) == 0) {
      panels_f3b[[length(panels_f3b) + 1]] <- ggplot() + theme_void()
      next
    }
    panels_f3b[[length(panels_f3b) + 1]] <- plot_irf_panel(
      irf_cache[[cntry]], si, ri,
      paste0(cntry, ": ", pair$label), vn)
  }
}

# --- Figure 3: France nuclear supplement (separate figure) 
panels_nuc <- list()
for (resp in c("industryprod", "retail")) {
  vn <- names(country_list[["FR"]])
  si <- which(vn == "nuclear")
  ri <- which(vn == resp)
  if (length(si) > 0 && length(ri) > 0) {
    panels_nuc[[length(panels_nuc) + 1]] <- plot_irf_panel(
      irf_cache[["FR"]], si, ri,
      paste0("FR: ", resp, " \u2190 nuclear"), vn)
  }
}

#-----------------------Standard Deviation Extraction---------------------------
countries <- c("FR", "ES", "IT")
shocks    <- c("renew_total", "fossil_total", "exg_saldo", "en_price")
shock_matrix <- matrix(NA, nrow = length(shocks), ncol = length(countries), 
                       dimnames = list(shocks, countries))

for (cntry in countries) {
  resids <- residuals(bvar_models[[cntry]])
  colnames(resids) <- names(country_list[[cntry]])
  raw_sds <- apply(resids[, shocks], 2, sd)
  scaled_sds <- raw_sds
  logged_vars <- c("renew_total", "fossil_total", "en_price")
  scaled_sds[logged_vars] <- scaled_sds[logged_vars] * 100
  shock_matrix[, cntry] <- scaled_sds
}

# ------------------------------------------------------------------------------
# INVERTED BVAR — estimate with reversed ordering
# ------------------------------------------------------------------------------
all_vars_inv <- c("tff", "vstoxx", "Shadow Rate", "euribor",
                  "industryprod", "ppi", "hicp", "retail",
                  "en_price",
                  "renew_total", "fossil_total", "exg_saldo")

country_list_inv <- list(
  FR = build_country_matrix(df, "FR", all_vars_inv),
  ES = build_country_matrix(df, "ES", all_vars_inv),
  IT = build_country_matrix(df, "IT", all_vars_inv)
)

bvar_models_inv <- list()
for (cntry in countries) {
  Y_inv <- as.matrix(country_list_inv[[cntry]])
  K_inv <- ncol(Y_inv)
  psi_v <- numeric(K_inv)
  for (j in seq_len(K_inv)) {
    dY <- diff(Y_inv[, j])
    af <- tryCatch(arima(dY, order = c(4,0,0), method = "CSS"),
                   error = function(e) NULL)
    psi_v[j] <- if (!is.null(af) && !is.na(af$sigma2) && af$sigma2 > 0)
      af$sigma2 else var(dY, na.rm = TRUE)
  }
  psi_v  <- pmax(psi_v, 1e-12)
  pm_inv <- sqrt(psi_v)
  pr_inv <- bv_priors(
    hyper = "lambda",
    mn    = bv_mn(
      lambda = bv_lambda(mode = 0.1, sd = 0.05, min = 0.001, max = 5),
      alpha  = bv_alpha(mode = 2),
      psi    = bv_psi(mode = pm_inv, min = pm_inv/100, max = pm_inv*100),
      var    = 1e06))
  bvar_models_inv[[cntry]] <- bvar(
    data = Y_inv, lags = 4, priors = pr_inv,
    n_draw = mcmc_settings["n_draw"],
    n_burn = mcmc_settings["n_burn"],
    verbose = FALSE)
  cat("  Inverted BVAR done:", cntry, "\n")
}

irf_cache_inv <- list()
for (cntry in countries) {
  irf_cache_inv[[cntry]] <- irf(bvar_models_inv[[cntry]],
                                horizon = irf_horizon,
                                identification = TRUE)
}

# --- Figure 4: Inverse Channel 1 — IP shock -> energy mix 
direct_inv_ch1 <- list(
  list(shock = "industryprod", resp = "renew_total",  label = "Renew \u2190 IP"),
  list(shock = "industryprod", resp = "fossil_total", label = "Fossil \u2190 IP"),
  list(shock = "industryprod", resp = "exg_saldo",    label = "Exg \u2190 IP"),
  list(shock = "industryprod", resp = "en_price",     label = "en\\_price \u2190 IP")
)
panels_f4b <- list()
for (pair in direct_inv_ch1) {
  for (cntry in countries) {
    vn <- names(country_list_inv[[cntry]])
    si <- which(vn == pair$shock)
    ri <- which(vn == pair$resp)
    if (length(si) == 0 || length(ri) == 0) {
      panels_f4b[[length(panels_f4b) + 1]] <- ggplot() + theme_void()
      next
    }
    panels_f4b[[length(panels_f4b) + 1]] <- plot_irf_panel(
      irf_cache_inv[[cntry]], si, ri,
      paste0(cntry, " [INV]: ", pair$label), vn)
  }
}

# --- Figure 5: Inverse Channel 2 — retail shock -> energy mix 
direct_inv_ch2 <- list(
  list(shock = "retail", resp = "renew_total",  label = "Renew \u2190 Retail"),
  list(shock = "retail", resp = "fossil_total", label = "Fossil \u2190 Retail"),
  list(shock = "retail", resp = "exg_saldo",    label = "Exg \u2190 Retail"),
  list(shock = "retail", resp = "en_price",     label = "en\\_price \u2190 Retail")
)
panels_f5b <- list()
for (pair in direct_inv_ch2) {
  for (cntry in countries) {
    vn <- names(country_list_inv[[cntry]])
    si <- which(vn == pair$shock)
    ri <- which(vn == pair$resp)
    if (length(si) == 0 || length(ri) == 0) {
      panels_f5b[[length(panels_f5b) + 1]] <- ggplot() + theme_void()
      next
    }
    panels_f5b[[length(panels_f5b) + 1]] <- plot_irf_panel(
      irf_cache_inv[[cntry]], si, ri,
      paste0(cntry, " [INV]: ", pair$label), vn)
  }
}

# --- Figure C.3: Inverted Chain Decomposition 1 — IP shock -> ppi -> en_price -> energy mix
inv_ch1_pairs <- list(
  list(shock = "industryprod", resp = "ppi",          label = "PPI \u2190 IP"),
  list(shock = "ppi",          resp = "en_price",     label = "en\\_price \u2190 PPI"),
  list(shock = "en_price",     resp = "renew_total",  label = "Renew \u2190 en\\_price"),
  list(shock = "en_price",     resp = "fossil_total", label = "Fossil \u2190 en\\_price")
)
panels_f4 <- list()
for (pair in inv_ch1_pairs) {
  for (cntry in countries) {
    vn <- names(country_list_inv[[cntry]])
    si <- which(vn == pair$shock)
    ri <- which(vn == pair$resp)
    if (length(si) == 0 || length(ri) == 0) {
      panels_f4[[length(panels_f4) + 1]] <- ggplot() + theme_void()
      next
    }
    panels_f4[[length(panels_f4) + 1]] <- plot_irf_panel(
      irf_cache_inv[[cntry]], si, ri,
      paste0(cntry, " [INV]: ", pair$label), vn)
  }
}

# --- Figure C.4: Inverted Chain Decomposition 2 — retail shock -> hicp -> en_pric -> energy mix
inv_ch2_pairs <- list(
  list(shock = "retail",   resp = "hicp",         label = "HICP \u2190 Retail"),
  list(shock = "hicp",     resp = "en_price",     label = "en\\_price \u2190 HICP"),
  list(shock = "en_price", resp = "renew_total",  label = "Renew \u2190 en\\_price"),
  list(shock = "en_price", resp = "fossil_total", label = "Fossil \u2190 en\\_price")
)
panels_f5 <- list()
for (pair in inv_ch2_pairs) {
  for (cntry in countries) {
    vn <- names(country_list_inv[[cntry]])
    si <- which(vn == pair$shock)
    ri <- which(vn == pair$resp)
    if (length(si) == 0 || length(ri) == 0) {
      panels_f5[[length(panels_f5) + 1]] <- ggplot() + theme_void()
      next
    }
    panels_f5[[length(panels_f5) + 1]] <- plot_irf_panel(
      irf_cache_inv[[cntry]], si, ri,
      paste0(cntry, " [INV]: ", pair$label), vn)
  }
}

#-----------------------Standard Deviation Extraction---------------------------
countries <- c("FR", "ES", "IT")
macro_shocks <- c("industryprod", "retail")
macro_shock_matrix <- matrix(NA, nrow = length(macro_shocks), ncol = length(countries), 
                             dimnames = list(macro_shocks, countries))

for (cntry in countries) {
  resids <- residuals(bvar_models[[cntry]])
  colnames(resids) <- names(country_list[[cntry]])
  macro_shock_matrix[, cntry] <- apply(resids[, macro_shocks], 2, sd) * 100
}



# ==============================================================================
# PHASE 6.2: FEVD — Two-Channel Structure
# Response variables: industryprod, retail, en_price, renew_total, fossil_total
# ==============================================================================
h_vals      <- c(1, 12, 24)
h_labels    <- c("h=1", "h=12", "h=24")
resp_targets <- c("industryprod", "retail", "en_price", "renew_total", "fossil_total")

h_colours <- c("h=1"  = "#4d94ff",
               "h=12" = "red",
               "h=24" = "grey40")

#Shared FEVD Plot Function
plot_fevd_panel <- function(fevd_quants, resp_idx, var_names,
                            h_vals, h_labels, h_colours, title_str) {
  nq      <- dim(fevd_quants)[1]
  med_idx <- ceiling(nq / 2)
  K       <- length(var_names)
  
  rows <- list()
  for (i in seq_along(h_vals)) {
    h <- h_vals[i]
    if (h > dim(fevd_quants)[3]) next
    vals <- fevd_quants[med_idx, resp_idx, h, ] * 100
    rows[[i]] <- data.frame(
      variable = var_names,
      value    = vals,
      horizon  = h_labels[i],
      stringsAsFactors = FALSE
    )
  }
  df_fevd <- do.call(rbind, rows)
  df_fevd$horizon  <- factor(df_fevd$horizon, levels = h_labels)
  df_fevd$variable <- factor(df_fevd$variable, levels = var_names)
  
  ggplot(df_fevd, aes(x = variable, y = value, fill = horizon)) +
    geom_col(position = "dodge", width = 0.7) +
    scale_fill_manual(values = h_colours, name = NULL) +
    scale_y_continuous(limits = c(0, NA), expand = expansion(mult = c(0, 0.05))) +
    labs(title = title_str, x = NULL, y = "% FEV") +
    theme_minimal(base_size = 8) +
    theme(
      plot.title       = element_text(size = 7, face = "bold",
                                      margin = margin(b = 2)),
      axis.text.x      = element_text(angle = 45, hjust = 1, size = 6),
      axis.text.y      = element_text(size = 6),
      panel.grid.minor = element_blank(),
      panel.grid.major.x = element_blank(),
      panel.grid.major.y = element_line(colour = "grey92"),
      legend.position  = "bottom",
      legend.text      = element_text(size = 6),
      plot.margin      = margin(3, 3, 3, 3)
    )
}

# Recompute FEVD once per country and cache
fevd_cache <- list()
for (cntry in names(bvar_models)) {
  cat("Computing FEVD for", cntry, "...\n")
  fevd_cache[[cntry]] <- fevd(bvar_models[[cntry]],
                              horizon     = max(h_vals),
                              identification = TRUE)
}

for (resp_var in resp_targets) {
  panels <- list()
  
  for (cntry in names(bvar_models)) {
    var_names   <- names(country_list[[cntry]])
    fevd_quants <- fevd_cache[[cntry]]$quants
    resp_idx    <- which(var_names == resp_var)
    
    if (length(resp_idx) == 0) {
      panels[[cntry]] <- ggplot() +
        annotate("text", x = 0.5, y = 0.5,
                 label = paste(resp_var, "not in", cntry),
                 size = 3, colour = "grey50") +
        theme_void()
      next
    }
    
    panels[[cntry]] <- plot_fevd_panel(
      fevd_quants = fevd_quants,
      resp_idx    = resp_idx,
      var_names   = var_names,
      h_vals      = h_vals,
      h_labels    = h_labels,
      h_colours   = h_colours,
      title_str   = paste0(cntry, ": FEVD of ", resp_var)
    )
  }
  
  combined <- wrap_plots(panels, ncol = 3) +
    plot_annotation(
      title   = paste0("Forecast Error Variance Decomposition — ", resp_var),
      caption = "Posterior median. Bars show % of forecast error variance at h=1, h=12, h=24.",
      theme   = theme(
        plot.title   = element_text(size = 10, face = "bold"),
        plot.caption = element_text(size = 6, colour = "grey40")
      )
    )
}



# ==============================================================================
# PHASE 7: TVP-VAR — TIME-VARYING PARAMETER ESTIMATION
# Two systems per country aligned with the two transmission channels:
#   System A: fossil/nuclear, renew, en_price, ppi, industryprod
#   System B: fossil/nuclear, renew, en_price, hicp, retail
# ==============================================================================
# Configuration 
tvp_lags   <- 2L
tvp_draws  <- 2000L
tvp_burnin <- 1000L   
irf_horizon <- 24

fig_path <- ""
rds_path <- ""
dir.create(rds_path, showWarnings = FALSE)

# System definitions
tvp_systems <- list(
  A = c("fossil_total", "renew_total", "en_price", "ppi", "industryprod"),
  B = c("fossil_total", "renew_total", "en_price", "hicp", "retail")
)

tvp_systems_FR_nuc <- list(
  A_nuc = c("nuclear", "renew_total", "en_price", "ppi",  "industryprod"),
  B_nuc = c("nuclear", "renew_total", "en_price", "hicp", "retail")
)

prepare_tvp_matrix <- function(df, cntry, vars, lags) {
  Y <- df %>%
    dplyr::filter(country == cntry, year >= 2007, year <= 2024) %>%
    dplyr::select(any_of(vars)) %>%
    dplyr::select(where(~ sum(!is.na(.)) > 0)) %>%
    mutate(across(everything(),
                  ~ imputeTS::na_locf(na_interpolation(., option = "linear")))) %>%
    as.matrix()
  
  # Force trim to exactly 216 rows (Jan 2007 - Dec 2024)
  if (nrow(Y) > 216) {
    Y <- tail(Y, 216)
    cat("  Trimmed to 216 rows\n")
  }
  
  # Winsorise en_price at 97th percentile
  if ("en_price" %in% colnames(Y)) {
    cap <- quantile(Y[, "en_price"], 0.97, na.rm = TRUE)
    Y[, "en_price"] <- pmin(Y[, "en_price"], cap)
    cat("  en_price winsorised at 97th pct:", round(cap, 4), "\n")
  }
  
  Y_scaled <- scale(Y)
  
  jitter_sd <- if (cntry == "FR") 5e-4 else 1e-4
  set.seed(0002) 
  Y_scaled <- Y_scaled +
    matrix(rnorm(prod(dim(Y_scaled)), 0, jitter_sd),
           nrow = nrow(Y_scaled), ncol = ncol(Y_scaled))
}



# Estimation loop ---
tvp_models   <- list()
tvp_varnames <- list()

for (cntry in c("FR", "ES", "IT")) {
  systems <- tvp_systems
  
  for (sys_name in names(systems)) {
    vars    <- systems[[sys_name]]
    run_key <- paste0(cntry, "_", sys_name)
    
    cat("================================================================\n")
    cat("  TVP-VAR:", run_key, "\n")
    cat("  Variables:", paste(vars, collapse = ", "), "\n")
    cat("================================================================\n")
    
    Y_tvp <- prepare_tvp_matrix(df, cntry, vars, tvp_lags)
    cat("  Seed state check — first value:", rnorm(1), "\n")
    if (any(is.na(Y_tvp)) || ncol(Y_tvp) < 3) {
      cat("  SKIP", run_key, "— matrix invalid\n\n"); next
    }
    
    cond_num <- kappa(cor(Y_tvp), exact = FALSE)
    cat("  Condition number:", round(cond_num, 1), "\n")
    cat("  Dimensions:", nrow(Y_tvp), "x", ncol(Y_tvp), "\n")
    cat("  START at", format(Sys.time(), "%H:%M:%S"), "\n")
    
    nrep_use  <- tvp_draws
    nburn_use <- tvp_burnin
    
    tvp_fit <- tryCatch(
      bvar.sv.tvp(Y_tvp, p = tvp_lags,
                  tau = 20,
                  nrep = nrep_use, nburn = nburn_use,
                  itprint = 1000),
      error = function(e) { cat("  ERROR:", conditionMessage(e), "\n"); NULL }
    )
    
    if (is.null(tvp_fit)) {
      cat("  SKIP", run_key, "— estimation failed\n\n"); next
    }
    
    cat("  DONE at", format(Sys.time(), "%H:%M:%S"), "\n\n")
    
    tvp_models[[run_key]]   <- tvp_fit
    tvp_varnames[[run_key]] <- colnames(Y_tvp)
  }
}

# --- French nuclear supplement ---
for (sys_name in names(tvp_systems_FR_nuc)) {
  vars    <- tvp_systems_FR_nuc[[sys_name]]
  run_key <- paste0("FR_", sys_name)
  
  cat("  Run key:", run_key, "\n")
  cat("  Variables:", paste(vars, collapse = ", "), "\n")
  
  Y_tvp <- prepare_tvp_matrix(df, "FR", vars, tvp_lags)
  
  if (any(is.na(Y_tvp)) || ncol(Y_tvp) < 3) {
    cat("  SKIP", run_key, "— matrix invalid\n\n"); next
  }
  
  cond_num <- kappa(cor(Y_tvp), exact = FALSE)
  cat("  Condition number:", round(cond_num, 1), "\n")
  cat("  Dimensions:", nrow(Y_tvp), "x", ncol(Y_tvp), "\n")
  cat("  START at", format(Sys.time(), "%H:%M:%S"), "\n")
  
  tvp_fit <- tryCatch(
    bvar.sv.tvp(Y_tvp, p = tvp_lags,
                tau = 20,
                nrep = tvp_draws, nburn = tvp_burnin,
                itprint = 1000),
    error = function(e) { cat("  ERROR:", conditionMessage(e), "\n"); NULL }
  )
  
  if (is.null(tvp_fit)) {
    cat("  SKIP", run_key, "— estimation failed\n\n"); next
  }
  
  cat("  DONE at", format(Sys.time(), "%H:%M:%S"), "\n\n")
  
  tvp_models[[run_key]]   <- tvp_fit
  tvp_varnames[[run_key]] <- colnames(Y_tvp)
}

# Dimension check
for (rk in names(tvp_models)) {
  d <- dim(tvp_models[[rk]]$Beta.draws)
  cat(rk, "| T_eff:", d[2], "| draws:", d[3], "\n")
}

#Saving
for (rk in c("FR_A", "FR_B", "ES_A", "ES_B", "IT_A", "IT_B",
             "FR_A_nuc", "FR_B_nuc")) {
  if (rk %in% names(tvp_models)) {
    saveRDS(tvp_models[[rk]],
            paste0(rds_path, "tvp_", rk, ".rds"))
    cat("  Saved:", rk, "\n")
  } else {
    cat("  SKIP (not estimated):", rk, "\n")
  }
}




# ==============================================================================
# PHASE 8: TVP-BVAR IRF COMPUTATIONS
# ==============================================================================
reload_only <- TRUE

if (reload_only) {
  tvp_varnames <- readRDS(paste0(rds_path, "tvp_varnames.rds"))
  tvp_models <- list()
  for (rk in c("FR_A", "FR_B", "ES_A", "ES_B", "IT_A", "IT_B",
               "FR_A_nuc", "FR_B_nuc")) {
    f <- paste0(rds_path, "tvp_", rk, ".rds")
    if (file.exists(f)) {
      tvp_models[[rk]] <- readRDS(f)
      cat("  Loaded:", rk, "\n")
    } else {
      cat("  MISSING:", rk, "\n")
    }
  }
}

# Date mapping ---
date_targets <- list(
  Jul2012 = c(2012, 7),   
  Jan2019 = c(2019, 1),   
  Apr2020 = c(2020, 4),   
  Aug2022 = c(2022, 8), 
  Aug2023 = c(2023, 8)  
)

get_row_index <- function(target_yr, target_mo, t_eff) {
  t_idx <- (target_yr - 2007) * 12 + target_mo - tvp_lags
  if (t_idx < 1 || t_idx > t_eff) return(NA_integer_)
  as.integer(t_idx)
}

# TVP-IRF plot function
plot_tvp_panel <- function(irf_result, title_str, date_label) {
  q <- apply(irf_result$irf, 2, quantile, probs = c(0.16, 0.50, 0.84))
  med <- q[2, ]
  lo  <- q[1, ]
  hi  <- q[3, ]
  h   <- seq_len(ncol(q))
  
  df_p <- data.frame(h = h, med = med, lo = lo, hi = hi)
  
  ggplot(df_p, aes(x = h)) +
    geom_ribbon(aes(ymin = lo, ymax = hi),
                fill = "#4d94ff", alpha = 0.30) +
    geom_line(aes(y = med), colour = "black", linewidth = 0.7) +
    geom_hline(yintercept = 0, linetype = "dashed",
               colour = "red", linewidth = 0.5) +
    scale_x_continuous(breaks = c(1, 6, 12, 18, 24)) +
    labs(title = paste0(date_label, ": ", title_str),
         x = "Months", y = "Response (SD)") +
    theme_minimal(base_size = 8) +
    theme(
      plot.title        = element_text(size = 7, face = "bold",
                                       margin = margin(b = 2)),
      panel.grid.minor  = element_blank(),
      panel.grid.major  = element_line(colour = "grey92"),
      axis.text         = element_text(size = 6),
      plot.margin       = margin(3, 3, 3, 3)
    )
}

# Grid assembly
save_tvp_grid <- function(panels, ncol, filename, fig_title) {
  combined <- wrap_plots(panels, ncol = ncol,
                         heights = rep(1, ceiling(length(panels) / ncol))) +
    plot_annotation(
      title   = fig_title,
      caption = paste("TVP-VAR | Primiceri (2005) | Median with 68% posterior",
                      "credible bands | SD units | Dashed red = zero"),
      theme   = theme(
        plot.title   = element_text(size = 9, face = "bold"),
        plot.caption = element_text(size = 5, colour = "grey40")
      )
    )
}

# Main IRF loop
system_pairs <- list(
  A = list(
    list(shock = "fossil_total", resp = "industryprod",
         label = "IP \u2190 Fossil"),
    list(shock = "renew_total",  resp = "industryprod",
         label = "IP \u2190 Renew"),
    list(shock = "industryprod", resp = "fossil_total",
         label = "Fossil \u2190 IP"),
    list(shock = "industryprod", resp = "renew_total",
         label = "Renew \u2190 IP")
  ),
  B = list(
    list(shock = "fossil_total", resp = "retail",
         label = "Retail \u2190 Fossil"),
    list(shock = "renew_total",  resp = "retail",
         label = "Retail \u2190 Renew"),
    list(shock = "retail",       resp = "fossil_total",
         label = "Fossil \u2190 Retail"),
    list(shock = "retail",       resp = "renew_total",
         label = "Renew \u2190 Retail")
  )
)

# Nuclear supplement pairs: FR only
nuclear_pairs <- list(
  list(shock = "nuclear", resp = "industryprod", sys = "A_nuc",
       label = "IP \u2190 Nuclear"),
  list(shock = "industryprod", resp = "nuclear", sys = "A_nuc",
       label = "Nuclear \u2190 IP"),
  list(shock = "nuclear", resp = "retail", sys = "B_nuc",
       label = "Retail \u2190 Nuclear"),
  list(shock = "retail", resp = "nuclear", sys = "B_nuc",
       label = "Nuclear \u2190 Retail")
)

build_tvp_panel <- function(tvp_fit, var_names, shock_var, resp_var,
                            t_idx, irf_horizon, date_name, cntry, pair_label) {
  si <- which(var_names == shock_var)
  ri <- which(var_names == resp_var)
  
  if (length(si) == 0 || length(ri) == 0) return(ggplot() + theme_void())
  
  irf_res <- tryCatch(
    impulse.responses(tvp_fit,
                      impulse.variable  = si,
                      response.variable = ri,
                      t                 = t_idx,
                      nhor              = irf_horizon,
                      scenario          = 2,
                      draw.plot         = FALSE),
    error = function(e) {
      cat("  ERROR:", cntry, date_name, conditionMessage(e), "\n")
      NULL
    }
  )
  
  if (is.null(irf_res)) return(ggplot() + theme_void())
  
  plot_tvp_panel(irf_res, paste0(cntry, ": ", pair_label), date_name)
}

#  3-country grids
for (sys_name in c("A", "B")) {
  pairs <- system_pairs[[sys_name]]
  
  for (pair in pairs) {
    shock_var  <- pair$shock
    resp_var   <- pair$resp
    pair_label <- pair$label
    
    cat("Processing:", sys_name, "|", shock_var, "->", resp_var, "\n")
    
    all_panels <- list()
    
    for (date_name in names(date_targets)) {
      tgt <- date_targets[[date_name]]
      
      for (cntry in c("FR", "ES", "IT")) {
        run_key <- paste0(cntry, "_", sys_name)
        
        if (!(run_key %in% names(tvp_models))) {
          all_panels[[length(all_panels) + 1]] <-
            ggplot() +
            annotate("text", x = 0.5, y = 0.5,
                     label = paste(run_key, "not estimated"),
                     size = 2.5, colour = "grey50") +
            theme_void()
          next
        }
        
        tvp_fit   <- tvp_models[[run_key]]
        var_names <- tvp_varnames[[run_key]]
        T_eff     <- dim(tvp_fit$Beta.postmean)[3]
        t_idx     <- get_row_index(tgt[1], tgt[2], T_eff)
        
        if (is.na(t_idx)) {
          all_panels[[length(all_panels) + 1]] <-
            ggplot() +
            annotate("text", x = 0.5, y = 0.5,
                     label = paste(date_name, "outside sample"),
                     size = 2.5, colour = "grey50") +
            theme_void()
          next
        }
        
        all_panels[[length(all_panels) + 1]] <-
          build_tvp_panel(tvp_fit, var_names, shock_var, resp_var,
                          t_idx, irf_horizon, date_name, cntry, pair_label)
      }
    }
    
    fname <- paste0(fig_path, "TVP_SYS", sys_name, "_",
                    resp_var, "_to_", shock_var)
    save_tvp_grid(
      all_panels, ncol = 3,
      filename  = fname,
      fig_title = paste0("TVP-VAR System ", sys_name, ": ", pair_label,
                         " | Five Regimes x Three Countries")
    )
  }
}

# Nuclear supplement: FR only
for (np in nuclear_pairs) {
  sys_name   <- np$sys
  shock_var  <- np$shock
  resp_var   <- np$resp
  pair_label <- np$label
  run_key    <- paste0("FR_", sys_name)
  
  cat("Processing nuclear:", sys_name, "|", shock_var, "->", resp_var, "\n")
  
  if (!(run_key %in% names(tvp_models))) {
    cat("  SKIP — FR_", sys_name, "not in tvp_models\n"); next
  }
  
  tvp_fit   <- tvp_models[[run_key]]
  var_names <- tvp_varnames[[run_key]]
  T_eff     <- dim(tvp_fit$Beta.postmean)[3]
  
  nuc_panels <- list()
  
  for (date_name in names(date_targets)) {
    tgt   <- date_targets[[date_name]]
    t_idx <- get_row_index(tgt[1], tgt[2], T_eff)
    
    if (is.na(t_idx)) {
      nuc_panels[[length(nuc_panels) + 1]] <-
        ggplot() +
        annotate("text", x = 0.5, y = 0.5,
                 label = paste(date_name, "outside sample"),
                 size = 2.5, colour = "grey50") +
        theme_void()
      next
    }
    
    nuc_panels[[length(nuc_panels) + 1]] <-
      build_tvp_panel(tvp_fit, var_names, shock_var, resp_var,
                      t_idx, irf_horizon, date_name, "FR", pair_label)
  }
}