# ============================================================================
# ACCOMMODATION PAPER: COMPLETE REPLICATION SCRIPT
# State-dependent effects of monetary tightening under high supply pressure
# ============================================================================

# ----------------------------------------------------------------------------
# 0. PACKAGES, PATHS, AND SETTINGS
# ----------------------------------------------------------------------------

required_pkgs <- c(
  "tidyverse",
  "quantmod",
  "lubridate",
  "readxl",
  "janitor",
  "sandwich",
  "broom",
  "knitr",
  "kableExtra"
)

missing_pkgs <- setdiff(required_pkgs, rownames(installed.packages()))
if (length(missing_pkgs) > 0) {
  install.packages(missing_pkgs)
}

invisible(lapply(required_pkgs, library, character.only = TRUE))

options(stringsAsFactors = FALSE, scipen = 999)

# ---- REPOSITORY PATHS ----
# Run this script from the repository root, for example:
# Rscript code/replication.R
repo_root <- normalizePath(getwd(), winslash = "/", mustWork = TRUE)

if (!dir.exists(file.path(repo_root, "code"))) {
  stop(
    paste0(
      "Run the replication script from the repository root. Current working directory: ",
      repo_root
    )
  )
}

gscpi_path <- file.path(repo_root, "data", "raw", "gscpi_data_clean.xlsx")
mp_path    <- file.path(repo_root, "data", "raw", "mp_shocks.xlsx")

# Output folders
output_dir  <- file.path(repo_root, "output")
table_dir   <- file.path(output_dir, "tables")
figure_dir  <- file.path(output_dir, "figures")
data_dir    <- file.path(output_dir, "data")

dir.create(output_dir, showWarnings = FALSE, recursive = TRUE)
dir.create(table_dir,  showWarnings = FALSE, recursive = TRUE)
dir.create(figure_dir, showWarnings = FALSE, recursive = TRUE)
dir.create(data_dir,   showWarnings = FALSE, recursive = TRUE)

# Estimation settings
max_horizon      <- 36
selected_horizons <- c(6, 12, 24, 36)
baseline_cutoff   <- 0.75

# ----------------------------------------------------------------------------
# 1. HELPERS
# ----------------------------------------------------------------------------

# Robust date parser for Excel Date, POSIX date-time, Excel serial, or text date.
parse_any_date <- function(x) {
  if (inherits(x, "Date")) {
    return(as.Date(x))
  }

  if (inherits(x, "POSIXt")) {
    return(as.Date(x))
  }

  if (is.numeric(x)) {
    return(as.Date(x, origin = "1899-12-30"))
  }

  parsed <- suppressWarnings(
    lubridate::parse_date_time(
      as.character(x),
      orders = c(
        "ymd", "mdy", "dmy",
        "d-b-Y", "d-b-y",
        "b d Y", "Y-m-d"
      )
    )
  )

  as.Date(parsed)
}

safe_mean <- function(x) {
  if (all(is.na(x))) return(NA_real_)
  mean(x, na.rm = TRUE)
}

safe_sd <- function(x) {
  if (sum(!is.na(x)) < 2) return(NA_real_)
  sd(x, na.rm = TRUE)
}

safe_median <- function(x) {
  if (all(is.na(x))) return(NA_real_)
  median(x, na.rm = TRUE)
}

safe_min <- function(x) {
  if (all(is.na(x))) return(NA_real_)
  min(x, na.rm = TRUE)
}

safe_max <- function(x) {
  if (all(is.na(x))) return(NA_real_)
  max(x, na.rm = TRUE)
}

# 12-month log change in percent. Values <= 0 are set to NA before logging.
yoy_log_change <- function(x) {
  x_pos <- ifelse(x > 0, x, NA_real_)
  100 * (log(x_pos) - dplyr::lag(log(x_pos), 12))
}

assert_unique_months <- function(data, data_name) {
  dup <- data %>% count(date) %>% filter(n > 1)
  if (nrow(dup) > 0) {
    stop(paste0(data_name, " contains duplicate monthly dates."))
  }
}

add_stars <- function(p) {
  dplyr::case_when(
    is.na(p)  ~ "",
    p < 0.01  ~ "***",
    p < 0.05  ~ "**",
    p < 0.10  ~ "*",
    TRUE      ~ ""
  )
}

# ----------------------------------------------------------------------------
# 2. DOWNLOAD MONTHLY FRED DATA
# ----------------------------------------------------------------------------

fred_ids <- c(
  core_pce     = "PCEPILFE",
  headline_pce = "PCEPI",
  ip           = "INDPRO",
  unemp        = "UNRATE",
  real_pce     = "PCEC96",
  fedfunds     = "FEDFUNDS",
  import_price = "IR"
)

get_fred <- function(series_id, variable_name) {
  x <- quantmod::getSymbols(
    series_id,
    src = "FRED",
    auto.assign = FALSE
  )

  out <- tibble(
    date = as.Date(index(x)),
    value = as.numeric(x[, 1])
  )

  names(out)[2] <- variable_name
  out
}

macro_list <- Map(
  get_fred,
  series_id = fred_ids,
  variable_name = names(fred_ids)
)

macro <- reduce(macro_list, full_join, by = "date") %>%
  mutate(date = floor_date(as.Date(date), "month")) %>%
  arrange(date)

assert_unique_months(macro, "FRED macro data")

# ----------------------------------------------------------------------------
# 3. WTI OIL PRICE: DAILY TO MONTHLY
# ----------------------------------------------------------------------------

oil_daily_xts <- quantmod::getSymbols(
  "DCOILWTICO",
  src = "FRED",
  auto.assign = FALSE
)

oil_monthly <- tibble(
  date = as.Date(index(oil_daily_xts)),
  oil = as.numeric(oil_daily_xts[, 1])
) %>%
  mutate(date = floor_date(date, "month")) %>%
  group_by(date) %>%
  summarise(
    oil = safe_mean(oil),
    .groups = "drop"
  ) %>%
  arrange(date)

assert_unique_months(oil_monthly, "Monthly oil data")

# ----------------------------------------------------------------------------
# 4. GSCPI
# ----------------------------------------------------------------------------

if (!file.exists(gscpi_path)) {
  stop(paste0(
    "GSCPI input file not found: ", gscpi_path,
    "\nSee data/README.md for download and preparation instructions."
  ))
}

gscpi_raw <- readxl::read_xlsx(
  gscpi_path,
  sheet = "GSCPI Monthly Data"
) %>%
  janitor::clean_names()

if (!all(c("date", "gscpi") %in% names(gscpi_raw))) {
  stop(
    paste0(
      "The GSCPI sheet must contain columns named Date and GSCPI. Found: ",
      paste(names(gscpi_raw), collapse = ", ")
    )
  )
}

gscpi <- gscpi_raw %>%
  transmute(
    date = floor_date(parse_any_date(date), "month"),
    gscpi = as.numeric(gscpi)
  ) %>%
  filter(!is.na(date), !is.na(gscpi)) %>%
  arrange(date) %>%
  mutate(gscpi_l1 = lag(gscpi, 1))

assert_unique_months(gscpi, "GSCPI data")

# ----------------------------------------------------------------------------
# 5. HIGH-FREQUENCY MONETARY POLICY SHOCKS
# ----------------------------------------------------------------------------

if (!file.exists(mp_path)) {
  stop(paste0(
    "Monetary-policy shock input file not found: ", mp_path,
    "\nSee data/README.md for source and placement instructions."
  ))
}

mp_raw <- readxl::read_excel(
  mp_path,
  sheet = "data"
) %>%
  janitor::clean_names()

required_mp_cols <- c(
  "country",
  "market_date",
  "orig_date",
  "emergency_meeting",
  "mps"
)

if (!all(required_mp_cols %in% names(mp_raw))) {
  stop(
    paste0(
      "Monetary-policy sheet is missing required columns. Found: ",
      paste(names(mp_raw), collapse = ", ")
    )
  )
}

mp_us <- mp_raw %>%
  filter(country == "United States") %>%
  transmute(
    market_date = parse_any_date(market_date),
    orig_date   = parse_any_date(orig_date),
    emergency   = as.integer(emergency_meeting),
    mps         = as.numeric(mps)
  ) %>%
  filter(!is.na(market_date), !is.na(mps)) %>%
  arrange(market_date) %>%
  mutate(date = floor_date(market_date, "month"))

if (nrow(mp_us) == 0) {
  stop("No United States monetary-policy observations were found.")
}

mp_start <- min(mp_us$date, na.rm = TRUE)
mp_end   <- max(mp_us$date, na.rm = TRUE)

# Convert event-level surprises to one monthly shock series.
# Summing is appropriate because multiple identified policy surprises can occur
# in a single month. Missing event months inside the shock-coverage window are 0.
make_monthly_shock <- function(events, start_date, end_date) {
  events %>%
    group_by(date) %>%
    summarise(
      mp_shock_bp   = sum(mps, na.rm = TRUE),
      n_policy_events = n(),
      n_emergency   = sum(emergency, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    tidyr::complete(
      date = seq(start_date, end_date, by = "month"),
      fill = list(
        mp_shock_bp = 0,
        n_policy_events = 0,
        n_emergency = 0
      )
    ) %>%
    mutate(mp_shock_25 = mp_shock_bp / 25) %>%
    arrange(date)
}

mp_monthly <- make_monthly_shock(
  mp_us,
  start_date = mp_start,
  end_date = mp_end
)

# Robustness: reconstruct the shock series excluding emergency meetings.
mp_monthly_noemerg <- make_monthly_shock(
  mp_us %>% filter(emergency == 0),
  start_date = mp_start,
  end_date = mp_end
) %>%
  transmute(
    date,
    mp_shock_bp_noemerg = mp_shock_bp,
    mp_shock_25_noemerg = mp_shock_25,
    n_policy_events_noemerg = n_policy_events
  )

assert_unique_months(mp_monthly, "Monthly monetary-policy shock data")
assert_unique_months(mp_monthly_noemerg, "No-emergency shock data")

# Basic event-level checks
message("Monetary-shock coverage: ", mp_start, " to ", mp_end)
message("Number of U.S. policy events: ", nrow(mp_us))
message("Number of emergency events: ", sum(mp_us$emergency, na.rm = TRUE))

# ----------------------------------------------------------------------------
# 6. BUILD FULL MONTHLY MACRO PANEL BEFORE RESTRICTING THE SHOCK SAMPLE
# ----------------------------------------------------------------------------

# Important: transformations are created before the monetary-shock sample is
# restricted. This preserves pre-sample lags and allows future outcomes to be
# used for horizons up to 36 months after the final identified shock.
base_monthly <- macro %>%
  left_join(oil_monthly, by = "date") %>%
  left_join(gscpi, by = "date") %>%
  arrange(date) %>%
  mutate(
    # Inflation rates: 12-month log changes
    core_inf     = yoy_log_change(core_pce),
    headline_inf = yoy_log_change(headline_pce),

    # Real activity growth rates
    ip_growth       = yoy_log_change(ip),
    real_pce_growth = yoy_log_change(real_pce),

    # Cost-pressure controls
    oil_inf    = yoy_log_change(oil),
    import_inf = yoy_log_change(import_price),

    # One-month lagged controls
    core_inf_l1   = lag(core_inf, 1),
    ip_growth_l1  = lag(ip_growth, 1),
    unemp_l1      = lag(unemp, 1),
    fedfunds_l1   = lag(fedfunds, 1),
    oil_inf_l1    = lag(oil_inf, 1),
    import_inf_l1 = lag(import_inf, 1)
  )

assert_unique_months(base_monthly, "Base monthly panel")

# Keep one pre-sample month for Y_{t-1}, and keep up to 36 months after the last
# monetary shock so late shock observations can still have future outcomes.
panel_start <- mp_start %m-% months(1)
desired_panel_end <- mp_end %m+% months(max_horizon)
available_panel_end <- max(base_monthly$date, na.rm = TRUE)
panel_end <- min(desired_panel_end, available_panel_end)

if (panel_end < desired_panel_end) {
  warning(
    paste0(
      "Macro data end at ", panel_end,
      ", before the full ", max_horizon,
      "-month post-shock window for the last policy observation."
    )
  )
}

df <- base_monthly %>%
  filter(date >= panel_start, date <= panel_end) %>%
  left_join(mp_monthly, by = "date") %>%
  left_join(mp_monthly_noemerg, by = "date") %>%
  arrange(date) %>%
  mutate(
    baseline_sample = date >= mp_start & date <= mp_end,

    # Never assume months after the shock dataset ends are zero-shock months.
    # They are retained only to provide Y_{t+h} for local projections.
    mp_shock_bp = if_else(baseline_sample, mp_shock_bp, NA_real_),
    mp_shock_25 = if_else(baseline_sample, mp_shock_25, NA_real_),
    n_policy_events = if_else(
      baseline_sample,
      as.numeric(n_policy_events),
      NA_real_
    ),
    n_emergency = if_else(
      baseline_sample,
      as.numeric(n_emergency),
      NA_real_
    ),

    mp_shock_bp_noemerg = if_else(
      baseline_sample,
      mp_shock_bp_noemerg,
      NA_real_
    ),
    mp_shock_25_noemerg = if_else(
      baseline_sample,
      mp_shock_25_noemerg,
      NA_real_
    )
  )

assert_unique_months(df, "Final analysis panel")

# ----------------------------------------------------------------------------
# 7. DEFINE SUPPLY-PRESSURE STATES AND SAMPLE FLAGS
# ----------------------------------------------------------------------------

# Baseline and alternative percentile cutoffs use only the shock-estimation window.
get_gscpi_cutoff <- function(data, percentile) {
  quantile(
    data$gscpi_l1[data$baseline_sample],
    probs = percentile,
    na.rm = TRUE,
    names = FALSE
  )
}

cutoff_70 <- get_gscpi_cutoff(df, 0.70)
cutoff_75 <- get_gscpi_cutoff(df, 0.75)
cutoff_80 <- get_gscpi_cutoff(df, 0.80)

gscpi_mean <- mean(df$gscpi_l1[df$baseline_sample], na.rm = TRUE)
gscpi_sd   <- sd(df$gscpi_l1[df$baseline_sample], na.rm = TRUE)

if (!is.finite(gscpi_sd) || gscpi_sd <= 0) {
  stop("GSCPI standard deviation is zero or undefined in the estimation sample.")
}

df <- df %>%
  mutate(
    high_supply_70 = if_else(
      is.na(gscpi_l1), NA_integer_, as.integer(gscpi_l1 > cutoff_70)
    ),
    high_supply_l1 = if_else(
      is.na(gscpi_l1), NA_integer_, as.integer(gscpi_l1 > cutoff_75)
    ),
    high_supply_80 = if_else(
      is.na(gscpi_l1), NA_integer_, as.integer(gscpi_l1 > cutoff_80)
    ),
    gscpi_z = (gscpi_l1 - gscpi_mean) / gscpi_sd,

    # Robustness sample flags. Rows are not removed from the panel because
    # lead(Y, h) must preserve actual calendar horizons.
    no_covid_sample = baseline_sample & !(
      date >= as.Date("2020-03-01") & date <= as.Date("2021-12-01")
    ),
    no_gfc_sample = baseline_sample & !(
      date >= as.Date("2007-12-01") & date <= as.Date("2009-06-01")
    )
  )

# ----------------------------------------------------------------------------
# 8. CREATE SHOCK LAGS
# ----------------------------------------------------------------------------

for (L in 1:4) {
  df[[paste0("mp_l", L)]] <- dplyr::lag(df$mp_shock_25, L)
  df[[paste0("mp_noemerg_l", L)]] <- dplyr::lag(df$mp_shock_25_noemerg, L)
}

# ----------------------------------------------------------------------------
# 9. DIAGNOSTICS
# ----------------------------------------------------------------------------

expected_shock_months <- length(seq(mp_start, mp_end, by = "month"))
actual_shock_months <- sum(df$baseline_sample, na.rm = TRUE)

if (actual_shock_months != expected_shock_months) {
  stop(
    paste0(
      "Expected ", expected_shock_months,
      " shock-sample months but found ", actual_shock_months, "."
    )
  )
}

baseline_controls <- c(
  "core_inf_l1",
  "ip_growth_l1",
  "unemp_l1",
  "fedfunds_l1",
  "oil_inf_l1",
  "import_inf_l1",
  "mp_l1",
  "mp_l2",
  "mp_l3",
  "mp_l4"
)

noemerg_controls <- c(
  "core_inf_l1",
  "ip_growth_l1",
  "unemp_l1",
  "fedfunds_l1",
  "oil_inf_l1",
  "import_inf_l1",
  "mp_noemerg_l1",
  "mp_noemerg_l2",
  "mp_noemerg_l3",
  "mp_noemerg_l4"
)

reg_vars <- c(
  "core_inf",
  "mp_shock_25",
  "high_supply_l1",
  baseline_controls
)

baseline_cc <- sum(
  complete.cases(
    df[df$baseline_sample, reg_vars, drop = FALSE]
  )
)

message("Baseline shock-sample months: ", actual_shock_months)
message("Complete baseline regression rows before horizon losses: ", baseline_cc)
message("75th-percentile GSCPI cutoff: ", round(cutoff_75, 4))
message(
  "High-supply share: ",
  round(mean(df$high_supply_l1[df$baseline_sample], na.rm = TRUE), 3)
)

if (baseline_cc == 0) {
  stop(
    "There are zero complete baseline regression rows. Inspect missingness before estimation."
  )
}

# Save a missingness diagnostic
missingness_table <- tibble(
  variable = reg_vars,
  missing = sapply(
    df[df$baseline_sample, reg_vars, drop = FALSE],
    function(x) sum(is.na(x))
  ),
  nonmissing = sapply(
    df[df$baseline_sample, reg_vars, drop = FALSE],
    function(x) sum(!is.na(x))
  )
)

readr::write_csv(
  missingness_table,
  file.path(data_dir, "missingness_baseline.csv")
)

# ----------------------------------------------------------------------------
# 10. LOCAL-PROJECTION FUNCTIONS
# ----------------------------------------------------------------------------

make_lp_outcome <- function(data, variable, h, type) {
  x <- data[[variable]]
  future <- dplyr::lead(x, h)
  base   <- dplyr::lag(x, 1)

  if (type == "level_change") {
    return(future - base)
  }

  if (type == "log_level") {
    future_pos <- ifelse(future > 0, future, NA_real_)
    base_pos   <- ifelse(base > 0, base, NA_real_)
    return(100 * (log(future_pos) - log(base_pos)))
  }

  stop("type must be either 'level_change' or 'log_level'.")
}

# General state-dependent LP estimator.
# state0/state1 allow the same function to handle binary states and a
# standardized continuous GSCPI interaction.
estimate_lp_state <- function(
    data,
    variable,
    type,
    horizons = 0:36,
    shock_var = "mp_shock_25",
    state_var = "high_supply_l1",
    sample_var = "baseline_sample",
    controls = baseline_controls,
    state0 = 0,
    state1 = 1,
    label0 = "Normal supply pressure",
    label1 = "High supply pressure",
    difference_label = "Difference"
) {

  needed <- unique(c(variable, shock_var, state_var, sample_var, controls))
  missing_cols <- setdiff(needed, names(data))
  if (length(missing_cols) > 0) {
    stop(
      paste0(
        "estimate_lp_state is missing columns: ",
        paste(missing_cols, collapse = ", ")
      )
    )
  }

  results <- vector("list", length(horizons))

  rhs <- paste(
    c(
      paste0(shock_var, " * ", state_var),
      controls
    ),
    collapse = " + "
  )

  interaction_candidates <- c(
    paste0(shock_var, ":", state_var),
    paste0(state_var, ":", shock_var)
  )

  for (i in seq_along(horizons)) {
    h <- horizons[i]

    d <- data
    d$y_h <- make_lp_outcome(d, variable, h, type)
    d <- d[d[[sample_var]] %in% TRUE, , drop = FALSE]

    formula_h <- as.formula(paste("y_h ~", rhs))

    model <- tryCatch(
      lm(formula_h, data = d, na.action = na.omit),
      error = function(e) NULL
    )

    empty_result <- function() {
      tibble(
        h = h,
        effect = c("state0", "state1", "difference"),
        regime = c(label0, label1, difference_label),
        estimate = NA_real_,
        se = NA_real_,
        nobs = if (is.null(model)) 0L else nobs(model),
        t_stat = NA_real_,
        p_value = NA_real_,
        lower90 = NA_real_,
        upper90 = NA_real_,
        lower95 = NA_real_,
        upper95 = NA_real_
      )
    }

    if (is.null(model) || nobs(model) <= length(coef(model)) + 2) {
      results[[i]] <- empty_result()
      next
    }

    b <- coef(model)
    interaction_name <- intersect(interaction_candidates, names(b))[1]

    if (
      !(shock_var %in% names(b)) ||
      is.na(interaction_name) ||
      is.na(b[shock_var]) ||
      is.na(b[interaction_name])
    ) {
      results[[i]] <- empty_result()
      next
    }

    nw_lag <- min(max(h + 1, 4), nobs(model) - 1)

    V <- tryCatch(
      sandwich::NeweyWest(
        model,
        lag = nw_lag,
        prewhite = FALSE,
        adjust = TRUE
      ),
      error = function(e) NULL
    )

    if (is.null(V)) {
      results[[i]] <- empty_result()
      next
    }

    beta_shock <- unname(b[shock_var])
    beta_int   <- unname(b[interaction_name])

    # Effect of shock evaluated at state s:
    # beta_shock + s * beta_interaction
    calc_effect <- function(s) {
      est <- beta_shock + s * beta_int
      var_est <-
        V[shock_var, shock_var] +
        (s^2) * V[interaction_name, interaction_name] +
        2 * s * V[shock_var, interaction_name]

      se_est <- sqrt(max(var_est, 0))
      c(est = est, se = se_est)
    }

    e0 <- calc_effect(state0)
    e1 <- calc_effect(state1)

    diff_scale <- state1 - state0
    diff_est <- diff_scale * beta_int
    diff_se <- abs(diff_scale) * sqrt(
      max(V[interaction_name, interaction_name], 0)
    )

    estimates <- c(e0["est"], e1["est"], diff_est)
    ses       <- c(e0["se"],  e1["se"],  diff_se)
    tstats    <- estimates / ses
    pvals     <- 2 * pnorm(-abs(tstats))

    results[[i]] <- tibble(
      h = h,
      effect = c("state0", "state1", "difference"),
      regime = c(label0, label1, difference_label),
      estimate = as.numeric(estimates),
      se = as.numeric(ses),
      nobs = nobs(model),
      t_stat = as.numeric(tstats),
      p_value = as.numeric(pvals),
      lower90 = estimate - 1.645 * se,
      upper90 = estimate + 1.645 * se,
      lower95 = estimate - 1.96 * se,
      upper95 = estimate + 1.96 * se
    )
  }

  bind_rows(results)
}

# ----------------------------------------------------------------------------
# 11. BASELINE ESTIMATION
# ----------------------------------------------------------------------------

irf_core <- estimate_lp_state(
  data = df,
  variable = "core_inf",
  type = "level_change",
  horizons = 0:max_horizon
)

irf_ip <- estimate_lp_state(
  data = df,
  variable = "ip",
  type = "log_level",
  horizons = 0:max_horizon
)

irf_unemp <- estimate_lp_state(
  data = df,
  variable = "unemp",
  type = "level_change",
  horizons = 0:max_horizon
)

irf_all <- bind_rows(
  irf_core  %>% mutate(outcome = "Core PCE inflation"),
  irf_ip    %>% mutate(outcome = "Industrial production"),
  irf_unemp %>% mutate(outcome = "Unemployment rate")
)

# ----------------------------------------------------------------------------
# 12. BASELINE FIGURES
# ----------------------------------------------------------------------------

plot_lp <- function(results, title_text, y_text) {
  results %>%
    filter(effect != "difference") %>%
    ggplot(
      aes(
        x = h,
        y = estimate,
        linetype = regime,
        fill = regime,
        group = regime
      )
    ) +
    geom_hline(yintercept = 0, linetype = "dashed") +
    geom_ribbon(
      aes(ymin = lower90, ymax = upper90),
      alpha = 0.15,
      linetype = 0
    ) +
    geom_line(linewidth = 0.9) +
    labs(
      title = title_text,
      subtitle = "Response to a 25-basis-point contractionary monetary-policy surprise",
      x = "Months after shock",
      y = y_text,
      linetype = NULL
    ) +
    guides(fill = "none") +
    theme_minimal()
}

p_core <- plot_lp(
  irf_core,
  "Response of Core PCE Inflation",
  "Percentage points"
)

p_ip <- plot_lp(
  irf_ip,
  "Response of Industrial Production",
  "Percent"
)

p_unemp <- plot_lp(
  irf_unemp,
  "Response of Unemployment",
  "Percentage points"
)

# GSCPI diagnostic plot
gscpi_plot_df <- df %>% filter(baseline_sample)

p_gscpi <- ggplot(gscpi_plot_df, aes(x = date, y = gscpi)) +
  geom_line() +
  geom_hline(yintercept = cutoff_75, linetype = "dashed") +
  labs(
    title = "Global Supply Chain Pressure Index",
    subtitle = "Dashed line = 75th percentile of the monetary-shock estimation sample",
    x = NULL,
    y = "GSCPI"
  ) +
  theme_minimal()

# Monetary-shock plot
p_mp <- mp_monthly %>%
  ggplot(aes(x = date, y = mp_shock_bp)) +
  geom_hline(yintercept = 0, linetype = "dashed") +
  geom_col() +
  labs(
    title = "U.S. High-Frequency Monetary Policy Shocks",
    subtitle = "Positive values represent contractionary surprises",
    x = NULL,
    y = "Basis points"
  ) +
  theme_minimal()

# Save figures
ggsave(file.path(figure_dir, "figure_gscpi.pdf"), p_gscpi, width = 8, height = 4.5)
ggsave(file.path(figure_dir, "figure_mp_shocks.pdf"), p_mp, width = 8, height = 4.5)
ggsave(file.path(figure_dir, "figure_irf_core.pdf"), p_core, width = 8, height = 5)
ggsave(file.path(figure_dir, "figure_irf_ip.pdf"), p_ip, width = 8, height = 5)
ggsave(file.path(figure_dir, "figure_irf_unemployment.pdf"), p_unemp, width = 8, height = 5)

# ----------------------------------------------------------------------------
# 13. DESCRIPTIVE STATISTICS
# ----------------------------------------------------------------------------

desc_labels <- c(
  core_inf       = "Core PCE inflation",
  headline_inf   = "Headline PCE inflation",
  ip_growth      = "Industrial production growth",
  unemp          = "Unemployment rate",
  real_pce_growth = "Real PCE growth",
  fedfunds       = "Effective federal funds rate",
  gscpi          = "Global Supply Chain Pressure Index",
  mp_shock_bp    = "Monetary policy surprise (bp)",
  oil_inf        = "WTI oil price inflation",
  import_inf     = "Import price inflation"
)

desc_vars <- names(desc_labels)

desc_table <- df %>%
  filter(baseline_sample) %>%
  select(all_of(desc_vars)) %>%
  pivot_longer(
    cols = everything(),
    names_to = "variable",
    values_to = "value"
  ) %>%
  group_by(variable) %>%
  summarise(
    N = sum(!is.na(value)),
    Mean = safe_mean(value),
    SD = safe_sd(value),
    Median = safe_median(value),
    Min = safe_min(value),
    Max = safe_max(value),
    .groups = "drop"
  ) %>%
  mutate(Variable = unname(desc_labels[variable])) %>%
  select(Variable, N, Mean, SD, Median, Min, Max)

regime_desc <- df %>%
  filter(baseline_sample, !is.na(high_supply_l1)) %>%
  mutate(
    Regime = if_else(
      high_supply_l1 == 1,
      "High supply",
      "Normal supply"
    )
  ) %>%
  select(Regime, all_of(desc_vars)) %>%
  pivot_longer(
    cols = -Regime,
    names_to = "variable",
    values_to = "value"
  ) %>%
  group_by(variable, Regime) %>%
  summarise(
    N = sum(!is.na(value)),
    Mean = safe_mean(value),
    SD = safe_sd(value),
    .groups = "drop"
  ) %>%
  pivot_wider(
    names_from = Regime,
    values_from = c(N, Mean, SD),
    names_glue = "{.value}_{Regime}"
  ) %>%
  mutate(
    Difference = `Mean_High supply` - `Mean_Normal supply`,
    Variable = unname(desc_labels[variable])
  ) %>%
  select(
    Variable,
    `N_Normal supply`,
    `Mean_Normal supply`,
    `SD_Normal supply`,
    `N_High supply`,
    `Mean_High supply`,
    `SD_High supply`,
    Difference
  )

# ----------------------------------------------------------------------------
# 14. MAIN RESULTS TABLES
# ----------------------------------------------------------------------------

format_est_se <- function(estimate, se, p_value) {
  stars <- add_stars(p_value)
  ifelse(
    is.na(estimate) | is.na(se),
    "",
    paste0(
      sprintf("%.3f", estimate),
      stars,
      " (",
      sprintf("%.3f", se),
      ")"
    )
  )
}

main_results <- irf_all %>%
  filter(h %in% selected_horizons) %>%
  mutate(
    result = format_est_se(estimate, se, p_value),
    regime = factor(
      regime,
      levels = c(
        "Normal supply pressure",
        "High supply pressure",
        "Difference"
      )
    )
  ) %>%
  select(outcome, h, regime, result, nobs) %>%
  pivot_wider(
    names_from = regime,
    values_from = result
  ) %>%
  group_by(outcome, h) %>%
  summarise(
    `Normal supply` = first(`Normal supply pressure`),
    `High supply` = first(`High supply pressure`),
    Difference = first(Difference),
    N = first(nobs),
    .groups = "drop"
  ) %>%
  rename(
    Outcome = outcome,
    Horizon = h
  )

difference_table <- irf_all %>%
  filter(effect == "difference", h %in% selected_horizons) %>%
  transmute(
    Outcome = outcome,
    Horizon = h,
    Difference = estimate,
    `HAC SE` = se,
    `p-value` = p_value,
    `95% lower` = lower95,
    `95% upper` = upper95,
    N = nobs
  )

# ----------------------------------------------------------------------------
# 15. ACTIVITY-COST / DISINFLATION TABLE
# ----------------------------------------------------------------------------

make_cost_table <- function(inflation_irf, ip_irf, regime_name) {
  inflation_irf %>%
    filter(regime == regime_name) %>%
    select(h, inflation_response = estimate) %>%
    left_join(
      ip_irf %>%
        filter(regime == regime_name) %>%
        select(h, ip_response = estimate),
      by = "h"
    ) %>%
    arrange(h) %>%
    mutate(
      # IP response is a percent level deviation from t-1. Summing monthly level
      # deviations and dividing by 12 gives an approximate percentage-year loss.
      monthly_ip_shortfall = pmax(-ip_response, 0),
      cumulative_ip_shortfall = cumsum(monthly_ip_shortfall) / 12,
      inflation_reduction = pmax(-inflation_response, 0),
      activity_cost_ratio = if_else(
        inflation_reduction > 0,
        cumulative_ip_shortfall / inflation_reduction,
        NA_real_
      ),
      Regime = regime_name
    )
}

cost_normal <- make_cost_table(
  irf_core,
  irf_ip,
  "Normal supply pressure"
)

cost_high <- make_cost_table(
  irf_core,
  irf_ip,
  "High supply pressure"
)

cost_table <- bind_rows(cost_normal, cost_high) %>%
  filter(h %in% c(12, 24, 36)) %>%
  transmute(
    Regime,
    Horizon = h,
    `Cumulative IP shortfall` = cumulative_ip_shortfall,
    `Inflation reduction` = inflation_reduction,
    `Activity-cost ratio` = activity_cost_ratio
  )

# ----------------------------------------------------------------------------
# 16. ROBUSTNESS CHECKS
# ----------------------------------------------------------------------------

# 16A. 70th-percentile supply-pressure threshold
irf_core_p70 <- estimate_lp_state(
  df, "core_inf", "level_change",
  horizons = 0:max_horizon,
  state_var = "high_supply_70"
)

irf_ip_p70 <- estimate_lp_state(
  df, "ip", "log_level",
  horizons = 0:max_horizon,
  state_var = "high_supply_70"
)

irf_unemp_p70 <- estimate_lp_state(
  df, "unemp", "level_change",
  horizons = 0:max_horizon,
  state_var = "high_supply_70"
)

# 16B. 80th-percentile supply-pressure threshold
irf_core_p80 <- estimate_lp_state(
  df, "core_inf", "level_change",
  horizons = 0:max_horizon,
  state_var = "high_supply_80"
)

irf_ip_p80 <- estimate_lp_state(
  df, "ip", "log_level",
  horizons = 0:max_horizon,
  state_var = "high_supply_80"
)

irf_unemp_p80 <- estimate_lp_state(
  df, "unemp", "level_change",
  horizons = 0:max_horizon,
  state_var = "high_supply_80"
)

# 16C. Continuous GSCPI interaction. gscpi_z is standardized using the baseline
# shock-estimation sample, so "Difference" here is the change in the monetary
# response when lagged GSCPI rises by one standard deviation from its mean.
irf_core_cont <- estimate_lp_state(
  df, "core_inf", "level_change",
  horizons = 0:max_horizon,
  state_var = "gscpi_z",
  state0 = 0,
  state1 = 1,
  label0 = "GSCPI at mean",
  label1 = "GSCPI +1 SD",
  difference_label = "Interaction: +1 SD"
)

irf_ip_cont <- estimate_lp_state(
  df, "ip", "log_level",
  horizons = 0:max_horizon,
  state_var = "gscpi_z",
  state0 = 0,
  state1 = 1,
  label0 = "GSCPI at mean",
  label1 = "GSCPI +1 SD",
  difference_label = "Interaction: +1 SD"
)

irf_unemp_cont <- estimate_lp_state(
  df, "unemp", "level_change",
  horizons = 0:max_horizon,
  state_var = "gscpi_z",
  state0 = 0,
  state1 = 1,
  label0 = "GSCPI at mean",
  label1 = "GSCPI +1 SD",
  difference_label = "Interaction: +1 SD"
)

# 16D. Exclude COVID-era shock dates while preserving the full monthly panel
# for calendar-correct future outcomes.
irf_core_no_covid <- estimate_lp_state(
  df, "core_inf", "level_change",
  horizons = 0:max_horizon,
  sample_var = "no_covid_sample"
)

irf_ip_no_covid <- estimate_lp_state(
  df, "ip", "log_level",
  horizons = 0:max_horizon,
  sample_var = "no_covid_sample"
)

irf_unemp_no_covid <- estimate_lp_state(
  df, "unemp", "level_change",
  horizons = 0:max_horizon,
  sample_var = "no_covid_sample"
)

# 16E. Exclude Global Financial Crisis shock dates
irf_core_no_gfc <- estimate_lp_state(
  df, "core_inf", "level_change",
  horizons = 0:max_horizon,
  sample_var = "no_gfc_sample"
)

irf_ip_no_gfc <- estimate_lp_state(
  df, "ip", "log_level",
  horizons = 0:max_horizon,
  sample_var = "no_gfc_sample"
)

irf_unemp_no_gfc <- estimate_lp_state(
  df, "unemp", "level_change",
  horizons = 0:max_horizon,
  sample_var = "no_gfc_sample"
)

# 16F. Headline PCE instead of core PCE
irf_headline <- estimate_lp_state(
  df, "headline_inf", "level_change",
  horizons = 0:max_horizon
)

# 16G. Exclude emergency monetary-policy surprises from the shock measure
irf_core_noemerg <- estimate_lp_state(
  df, "core_inf", "level_change",
  horizons = 0:max_horizon,
  shock_var = "mp_shock_25_noemerg",
  controls = noemerg_controls
)

irf_ip_noemerg <- estimate_lp_state(
  df, "ip", "log_level",
  horizons = 0:max_horizon,
  shock_var = "mp_shock_25_noemerg",
  controls = noemerg_controls
)

irf_unemp_noemerg <- estimate_lp_state(
  df, "unemp", "level_change",
  horizons = 0:max_horizon,
  shock_var = "mp_shock_25_noemerg",
  controls = noemerg_controls
)

# 16H. Alternative real-activity outcome: Real PCE
irf_real_pce <- estimate_lp_state(
  df, "real_pce", "log_level",
  horizons = 0:max_horizon
)

# ----------------------------------------------------------------------------
# 17. ROBUSTNESS SUMMARY TABLE
# ----------------------------------------------------------------------------

robustness_results <- bind_rows(
  irf_core %>%
    mutate(specification = "Baseline: 75th percentile", outcome = "Core PCE inflation"),
  irf_ip %>%
    mutate(specification = "Baseline: 75th percentile", outcome = "Industrial production"),
  irf_unemp %>%
    mutate(specification = "Baseline: 75th percentile", outcome = "Unemployment rate"),

  irf_core_p70 %>%
    mutate(specification = "70th-percentile threshold", outcome = "Core PCE inflation"),
  irf_ip_p70 %>%
    mutate(specification = "70th-percentile threshold", outcome = "Industrial production"),
  irf_unemp_p70 %>%
    mutate(specification = "70th-percentile threshold", outcome = "Unemployment rate"),

  irf_core_p80 %>%
    mutate(specification = "80th-percentile threshold", outcome = "Core PCE inflation"),
  irf_ip_p80 %>%
    mutate(specification = "80th-percentile threshold", outcome = "Industrial production"),
  irf_unemp_p80 %>%
    mutate(specification = "80th-percentile threshold", outcome = "Unemployment rate"),

  irf_core_cont %>%
    mutate(specification = "Continuous GSCPI (+1 SD)", outcome = "Core PCE inflation"),
  irf_ip_cont %>%
    mutate(specification = "Continuous GSCPI (+1 SD)", outcome = "Industrial production"),
  irf_unemp_cont %>%
    mutate(specification = "Continuous GSCPI (+1 SD)", outcome = "Unemployment rate"),

  irf_core_no_covid %>%
    mutate(specification = "Exclude Mar 2020-Dec 2021", outcome = "Core PCE inflation"),
  irf_ip_no_covid %>%
    mutate(specification = "Exclude Mar 2020-Dec 2021", outcome = "Industrial production"),
  irf_unemp_no_covid %>%
    mutate(specification = "Exclude Mar 2020-Dec 2021", outcome = "Unemployment rate"),

  irf_core_no_gfc %>%
    mutate(specification = "Exclude Dec 2007-Jun 2009", outcome = "Core PCE inflation"),
  irf_ip_no_gfc %>%
    mutate(specification = "Exclude Dec 2007-Jun 2009", outcome = "Industrial production"),
  irf_unemp_no_gfc %>%
    mutate(specification = "Exclude Dec 2007-Jun 2009", outcome = "Unemployment rate"),

  irf_headline %>%
    mutate(specification = "Headline PCE outcome", outcome = "Headline PCE inflation"),

  irf_core_noemerg %>%
    mutate(specification = "Exclude emergency surprises", outcome = "Core PCE inflation"),
  irf_ip_noemerg %>%
    mutate(specification = "Exclude emergency surprises", outcome = "Industrial production"),
  irf_unemp_noemerg %>%
    mutate(specification = "Exclude emergency surprises", outcome = "Unemployment rate"),

  irf_real_pce %>%
    mutate(specification = "Alternative activity outcome", outcome = "Real PCE")
)

robustness_table <- robustness_results %>%
  filter(effect == "difference", h %in% c(12, 24, 36)) %>%
  mutate(
    Estimate = format_est_se(estimate, se, p_value)
  ) %>%
  transmute(
    Specification = specification,
    Outcome = outcome,
    Horizon = h,
    `Difference / interaction` = Estimate,
    `p-value` = p_value,
    N = nobs
  )

# ----------------------------------------------------------------------------
# 18. APPENDIX TABLES: ALL BASELINE HORIZONS
# ----------------------------------------------------------------------------

appendix_core <- irf_core %>%
  transmute(
    Horizon = h,
    Effect = regime,
    Estimate = estimate,
    `HAC SE` = se,
    `p-value` = p_value,
    `95% lower` = lower95,
    `95% upper` = upper95,
    N = nobs
  )

appendix_ip <- irf_ip %>%
  transmute(
    Horizon = h,
    Effect = regime,
    Estimate = estimate,
    `HAC SE` = se,
    `p-value` = p_value,
    `95% lower` = lower95,
    `95% upper` = upper95,
    N = nobs
  )

appendix_unemp <- irf_unemp %>%
  transmute(
    Horizon = h,
    Effect = regime,
    Estimate = estimate,
    `HAC SE` = se,
    `p-value` = p_value,
    `95% lower` = lower95,
    `95% upper` = upper95,
    N = nobs
  )

# ----------------------------------------------------------------------------
# 19. LATEX TABLE EXPORTER
# ----------------------------------------------------------------------------

save_latex_table <- function(
    data,
    filename,
    caption,
    label,
    digits = 3
) {
  is_long <- nrow(data) > 35

  tab <- knitr::kable(
    data,
    format = "latex",
    booktabs = TRUE,
    longtable = is_long,
    digits = digits,
    caption = caption,
    label = label,
    escape = TRUE
  )

  if (is_long) {
    tab <- kableExtra::kable_styling(
      tab,
      latex_options = c("repeat_header"),
      font_size = 8
    )
  } else {
    tab <- kableExtra::kable_styling(
      tab,
      latex_options = c("hold_position", "scale_down"),
      font_size = 9
    )
  }

  writeLines(as.character(tab), filename)
}

# ----------------------------------------------------------------------------
# 20. EXPORT TABLES TO LATEX AND CSV
# ----------------------------------------------------------------------------

save_latex_table(
  desc_table,
  file.path(table_dir, "table1_descriptive.tex"),
  caption = "Descriptive Statistics",
  label = "descriptive",
  digits = 2
)

save_latex_table(
  regime_desc,
  file.path(table_dir, "table2_regime_descriptive.tex"),
  caption = "Descriptive Statistics by Supply-Pressure Regime",
  label = "regime-descriptive",
  digits = 2
)

save_latex_table(
  main_results,
  file.path(table_dir, "table3_main_results.tex"),
  caption = "State-Dependent Effects of Contractionary Monetary Policy",
  label = "main-results",
  digits = 3
)

save_latex_table(
  difference_table,
  file.path(table_dir, "table4_difference_tests.tex"),
  caption = "Tests of Differences Between High- and Normal-Supply Regimes",
  label = "difference-tests",
  digits = 3
)

save_latex_table(
  cost_table,
  file.path(table_dir, "table5_activity_cost.tex"),
  caption = "Real-Activity Cost of Disinflation",
  label = "activity-cost",
  digits = 3
)

save_latex_table(
  robustness_table,
  file.path(table_dir, "table6_robustness.tex"),
  caption = "Robustness of State-Dependent Monetary-Policy Effects",
  label = "robustness",
  digits = 3
)

save_latex_table(
  appendix_core,
  file.path(table_dir, "appendix_core_all_horizons.tex"),
  caption = "Core PCE Inflation Responses at All Horizons",
  label = "app-core",
  digits = 3
)

save_latex_table(
  appendix_ip,
  file.path(table_dir, "appendix_ip_all_horizons.tex"),
  caption = "Industrial Production Responses at All Horizons",
  label = "app-ip",
  digits = 3
)

save_latex_table(
  appendix_unemp,
  file.path(table_dir, "appendix_unemp_all_horizons.tex"),
  caption = "Unemployment Responses at All Horizons",
  label = "app-unemp",
  digits = 3
)

# CSV copies for checking and replication
readr::write_csv(desc_table, file.path(table_dir, "table1_descriptive.csv"))
readr::write_csv(regime_desc, file.path(table_dir, "table2_regime_descriptive.csv"))
readr::write_csv(main_results, file.path(table_dir, "table3_main_results.csv"))
readr::write_csv(difference_table, file.path(table_dir, "table4_difference_tests.csv"))
readr::write_csv(cost_table, file.path(table_dir, "table5_activity_cost.csv"))
readr::write_csv(robustness_table, file.path(table_dir, "table6_robustness.csv"))

# Save cleaned monthly analysis data and raw LP results
readr::write_csv(df, file.path(data_dir, "analysis_monthly.csv"))
readr::write_csv(irf_all, file.path(data_dir, "baseline_irf_results.csv"))
readr::write_csv(robustness_results, file.path(data_dir, "robustness_irf_results.csv"))

# ----------------------------------------------------------------------------
# 21. CONSOLE SUMMARY
# ----------------------------------------------------------------------------

cat("\n============================================================\n")
cat("ACCOMMODATION PAPER ANALYSIS COMPLETED\n")
cat("============================================================\n")
cat("Shock sample: ", as.character(mp_start), " to ", as.character(mp_end), "\n", sep = "")
cat("Panel retained through: ", as.character(panel_end), "\n", sep = "")
cat("Shock-sample months: ", actual_shock_months, "\n", sep = "")
cat("Complete baseline rows before horizon losses: ", baseline_cc, "\n", sep = "")
cat("GSCPI 70th percentile cutoff: ", round(cutoff_70, 4), "\n", sep = "")
cat("GSCPI 75th percentile cutoff: ", round(cutoff_75, 4), "\n", sep = "")
cat("GSCPI 80th percentile cutoff: ", round(cutoff_80, 4), "\n", sep = "")
cat("\nTables saved to: ", table_dir, "\n", sep = "")
cat("Figures saved to: ", figure_dir, "\n", sep = "")
cat("Data/results saved to: ", data_dir, "\n", sep = "")
cat("============================================================\n\n")

# Save the R session information used for this run.
capture.output(
  sessionInfo(),
  file = file.path(output_dir, "sessionInfo.txt")
)

# Print key paper tables to the console
print(desc_table)
print(main_results)
print(difference_table)
print(cost_table)
print(robustness_table)
