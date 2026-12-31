# =============================================================================
# Marketing Analytics 201 - Final project: GreenLeaf
# Part A - Forecasting revenue (time series)
#
# Data:    GreenLeaf_monthly_revenue.csv (in ./Data or in the script folder)
# Outputs: figures_partA/ (PNG, 300 dpi) and tables_partA/ (CSV)
# Packages: forecast, tseries, ggplot2
# =============================================================================


# -----------------------------------------------------------------------------
# 0. Setup
# -----------------------------------------------------------------------------
pkgs <- c("forecast", "tseries", "ggplot2")
for (p in pkgs) if (!requireNamespace(p, quietly = TRUE)) install.packages(p)
library(forecast); library(tseries); library(ggplot2)

# Working directory = folder of this script (RStudio)
try(setwd(dirname(rstudioapi::getSourceEditorContext()$path)), silent = TRUE)

# Locate the data file (fallback: choose it manually)
candidates <- c("Data/GreenLeaf_monthly_revenue.csv",
                "GreenLeaf_monthly_revenue.csv",
                "../Data/GreenLeaf_monthly_revenue.csv")
data_file <- candidates[file.exists(candidates)][1]
if (is.na(data_file)) data_file <- file.choose()
df <- read.csv(data_file)   # month, revenue (k EUR), spring_sale, lockdown_boom

dir.create("figures_partA", showWarnings = FALSE)
dir.create("tables_partA",  showWarnings = FALSE)

# Helpers: display + save ggplot figures, save tables as CSV
save_plot <- function(p, file, width = 8, height = 4.5) {
  print(p)
  ggsave(file.path("figures_partA", file), p, width = width, height = height,
         dpi = 300, bg = "white")
}
save_table <- function(x, file) write.csv(x, file.path("tables_partA", file), row.names = FALSE)
pct <- function(x) round(100 * (exp(x) - 1), 1)   # log coefficient -> % effect

# Group colour guide (all charts use only these colours)
col_primary  <- "#397A59"   # primary green: main analytical element, tslm model
col_light    <- "#A8CDB7"   # light green: 80% intervals, ETS model, histogram fill
col_dark     <- "#17563B"   # dark green: chosen model, 2026 forecast, spring-sale markers
col_negative <- "#D87868"   # red: negative values only
col_grey     <- "#EAEAEA"   # neutral grey: gridlines, lockdown shading, 95% intervals
col_text     <- "#2B2B2B"   # charcoal (added): text, axes, observed revenue
col_midgrey  <- "#8C8C8C"   # mid grey (added): benchmark model, reference lines, notes
col_years    <- colorRampPalette(c(col_light, col_primary, col_dark))(7)  # 2019 -> 2025

theme_set(theme_minimal(base_size = 11) +
            theme(text = element_text(colour = col_text),
                  axis.text = element_text(colour = col_text),
                  plot.subtitle = element_text(colour = col_midgrey),
                  strip.text = element_text(colour = col_text, face = "bold"),
                  panel.grid.major = element_line(colour = col_grey),
                  panel.grid.minor = element_blank(),
                  legend.position = "bottom", legend.title = element_blank()))
col_models <- c("Seasonal naive" = col_midgrey, "ETS" = col_light,
                "Regression (tslm)" = col_primary, "ARIMA + indicators" = col_dark)
lty_models <- c("Seasonal naive" = "dotted", "ETS" = "solid",
                "Regression (tslm)" = "dashed", "ARIMA + indicators" = "solid")

# ACF as a ggplot: positive bars green, negative bars red, 95% bounds in mid grey
acf_plot <- function(x, lag_max, title) {
  a <- acf(as.numeric(x), lag.max = lag_max, plot = FALSE)
  d <- data.frame(lag = as.numeric(a$lag)[-1], acf = as.numeric(a$acf)[-1])
  bound <- qnorm(0.975) / sqrt(length(x))
  ggplot(d, aes(x = lag, xend = lag, y = 0, yend = acf, colour = acf < 0)) +
    geom_segment(linewidth = 0.9) +
    geom_hline(yintercept = 0, colour = col_text, linewidth = 0.3) +
    geom_hline(yintercept = c(-bound, bound), colour = col_midgrey, linetype = "dashed") +
    scale_colour_manual(values = c(`FALSE` = col_primary, `TRUE` = col_negative), guide = "none") +
    scale_x_continuous(breaks = seq(12, lag_max, 12)) +
    labs(title = title, x = "Lag (months)", y = "ACF")
}

# Residual diagnostics (time plot, ACF, histogram) drawn in the group colours
residual_panel <- function(fit, title) {
  r <- as.numeric(residuals(fit))
  t <- as.numeric(time(residuals(fit)))
  p_time <- ggplot(data.frame(t = t, r = r), aes(t, r)) +
    geom_hline(yintercept = 0, colour = col_midgrey) +
    geom_line(colour = col_primary) +
    labs(title = title, x = NULL, y = "Residual (log scale)")
  p_acf <- acf_plot(r, 24, NULL)
  p_hist <- ggplot(data.frame(r = r), aes(r)) +
    geom_histogram(aes(y = after_stat(density)), bins = 15,
                   fill = col_light, colour = col_primary) +
    stat_function(fun = dnorm, args = list(mean = mean(r), sd = sd(r)),
                  colour = col_dark, linewidth = 0.8) +
    labs(x = "Residual", y = "Density")
  grid::grid.newpage()
  grid::pushViewport(grid::viewport(layout = grid::grid.layout(2, 2)))
  print(p_time, vp = grid::viewport(layout.pos.row = 1, layout.pos.col = 1:2))
  print(p_acf,  vp = grid::viewport(layout.pos.row = 2, layout.pos.col = 1))
  print(p_hist, vp = grid::viewport(layout.pos.row = 2, layout.pos.col = 2))
}
save_residual_panel <- function(fit, title, file) {
  png(file.path("figures_partA", file), width = 8, height = 5, units = "in", res = 300)
  residual_panel(fit, title); invisible(dev.off())
  residual_panel(fit, title)   # also show in RStudio
}

set.seed(2026)   # reproducible simulations (A3)

# Monthly time series, January 2019 - December 2025
revenue  <- ts(df$revenue,       start = c(2019, 1), frequency = 12)
spring   <- ts(df$spring_sale,   start = c(2019, 1), frequency = 12)
lockdown <- ts(df$lockdown_boom, start = c(2019, 1), frequency = 12)

# Spring sale calendar: the sale moves between March, April and May
sale_calendar <- df$month[df$spring_sale == 1]
print(sale_calendar)


# =============================================================================
# A1. Description: trend, seasonality, autocorrelation, stationarity
# =============================================================================

# --- Time plot (lockdown period shaded, spring-sale months marked)
sale_months <- data.frame(t = as.numeric(time(revenue))[df$spring_sale == 1],
                          y = df$revenue[df$spring_sale == 1])
p1 <- ggplot() +
  annotate("rect", xmin = 2020 + 3/12, xmax = 2021 + 3/12, ymin = -Inf, ymax = Inf,
           fill = col_grey) +
  annotate("text", x = 2020 + 9/12, y = max(revenue) * 1.04,
           label = "Lockdown boom\n(Apr 2020 - Mar 2021)", size = 3, colour = col_midgrey) +
  geom_line(data = data.frame(t = as.numeric(time(revenue)), y = as.numeric(revenue)),
            aes(t, y), colour = col_text) +
  geom_point(data = sale_months, aes(x = t, y = y), colour = col_dark, size = 2.5) +
  labs(title = "GreenLeaf monthly revenue, 2019-2025",
       subtitle = "Dark green dots = month of the spring sale; grey band = lockdown boom",
       x = NULL, y = "Revenue (thousand EUR)")
save_plot(p1, "A1_fig1_time_plot.png")

# --- Trend: yearly totals and growth
# 2020 and 2021 growth rates are distorted by the lockdown boom (Apr 2020 - Mar 2021),
# so they do not reflect the underlying trend.
annual   <- aggregate(revenue, FUN = sum)
annual_v <- as.numeric(annual)
annual_tab <- data.frame(year = as.numeric(time(annual)),
                         revenue_k_eur = round(annual_v, 1),
                         growth_pct = round(c(NA, 100 * diff(annual_v) / head(annual_v, -1)), 1),
                         lockdown_months = as.numeric(aggregate(lockdown, FUN = sum)),
                         sale_month = month.abb[as.integer(substr(sale_calendar, 6, 7))])
print(annual_tab)
save_table(annual_tab, "A1_annual_totals.csv")

# --- Seasonal plot (one line per year)
p2 <- ggseasonplot(revenue, year.labels = TRUE, year.labels.left = FALSE) +
  scale_colour_manual(values = col_years) +   # older years lighter, recent years darker
  labs(title = "Seasonal plot: revenue by month, one line per year",
       x = NULL, y = "Revenue (thousand EUR)") +
  theme(legend.position = "none")
save_plot(p2, "A1_fig2_seasonal_plot.png")

# --- STL decomposition of log revenue
decomp <- stl(log(revenue), s.window = "periodic")
comp_names <- c("Data: log(revenue)", "Trend", "Seasonal", "Remainder")
stl_df <- data.frame(t = rep(as.numeric(time(revenue)), 4),
                     value = c(as.numeric(log(revenue)),
                               as.numeric(decomp$time.series[, "trend"]),
                               as.numeric(decomp$time.series[, "seasonal"]),
                               as.numeric(decomp$time.series[, "remainder"])),
                     component = factor(rep(comp_names, each = length(revenue)), levels = comp_names))
p3 <- ggplot(stl_df, aes(t, value)) +
  geom_line(data = subset(stl_df, component == comp_names[1]), colour = col_text) +
  geom_line(data = subset(stl_df, component %in% comp_names[2:3]), colour = col_primary) +
  geom_col(data = subset(stl_df, component == comp_names[4]),
           aes(fill = value < 0), width = 1 / 12) +
  scale_fill_manual(values = c(`FALSE` = col_primary, `TRUE` = col_negative), guide = "none") +
  facet_grid(component ~ ., scales = "free_y") +
  labs(title = "STL decomposition of log(revenue)",
       subtitle = "Remainder: green = above the fitted pattern, red = below", x = NULL, y = NULL)
save_plot(p3, "A1_fig3_stl_decomposition.png", height = 6)

# STL seasonal effects in % vs an average month.
# Caveat: the sale always falls in Mar-May, so STL absorbs part of the sale effect
# into the seasonal component of those months. The regression in A2 separates
# "normal" seasonality from the sale effect (see season_tab below).
seasonal_stl <- round(100 * (exp(decomp$time.series[1:12, "seasonal"]) - 1), 1)

# --- Autocorrelation: peaks at lags 12, 24, 36 = yearly seasonality
p4 <- acf_plot(revenue, 36, "Autocorrelation of monthly revenue (ACF)") +
  labs(subtitle = "Red = negative correlation; dashed lines = 95% significance bounds")
save_plot(p4, "A1_fig4_acf.png")

# --- Stationarity: ADF test on log revenue
# H0: unit root. p < 0.05 -> reject: trend-stationary series (deterministic trend + seasonality)
adf_log <- adf.test(log(revenue))
print(adf_log)


# =============================================================================
# A2. Model comparison: train 2019-2024, test 2025
# =============================================================================
train <- window(revenue, end = c(2024, 12));  test <- window(revenue, start = c(2025, 1))
spring_train   <- window(spring,   end = c(2024, 12)); spring_test   <- window(spring,   start = c(2025, 1))
lockdown_train <- window(lockdown, end = c(2024, 12)); lockdown_test <- window(lockdown, start = c(2025, 1))

# 1) Seasonal naive (benchmark).
#    It copies 2024, when the sale was in May, while the 2025 sale was in March:
#    part of its error comes from the moving sale, not from the method itself.
fc_snaive <- snaive(train, h = 12)

# 2) ETS, model chosen by AICc.
#    Cannot use the sale/lockdown indicators: the lockdown spike and the moving sale
#    are partly learned as level/seasonal changes.
fit_ets <- ets(train)
fc_ets  <- forecast(fit_ets, h = 12)

# 3) Regression of log revenue on trend, month dummies, spring_sale, lockdown_boom
fit_reg <- tslm(train ~ trend + season + spring_train + lockdown_train, lambda = 0)
fc_reg  <- forecast(fit_reg, newdata = data.frame(spring_train   = as.numeric(spring_test),
                                                  lockdown_train = as.numeric(lockdown_test)))

# 4) Regression with ARIMA errors (auto.arima + the two indicators)
xreg_train <- cbind(spring = spring_train, lockdown = lockdown_train)
xreg_test  <- cbind(spring = spring_test,  lockdown = lockdown_test)
fit_dyn <- auto.arima(train, xreg = xreg_train, lambda = 0)
fc_dyn  <- forecast(fit_dyn, xreg = xreg_test, h = 12)

cat("\nETS model:  ", fit_ets$method, "\n")
cat("ARIMA model:", as.character(fit_dyn), "\n\n")

# --- Test-set accuracy (2025)
models <- list(`Seasonal naive` = fc_snaive, ETS = fc_ets,
               `Regression (tslm)` = fc_reg, `ARIMA + indicators` = fc_dyn)
acc <- t(sapply(models, function(f) accuracy(f, test)["Test set", c("MAE", "RMSE", "MAPE")]))

# --- Residual autocorrelation tests (Ljung-Box; Breusch-Godfrey for tslm)
# p > 0.05 -> residuals look like white noise
fits <- list(`Seasonal naive` = fc_snaive, ETS = fit_ets,
             `Regression (tslm)` = fit_reg, `ARIMA + indicators` = fit_dyn)
resid_p <- sapply(fits, function(m) checkresiduals(m, plot = FALSE)$p.value)

acc_tab <- data.frame(model = rownames(acc),
                      MAE  = round(acc[, "MAE"], 1),
                      RMSE = round(acc[, "RMSE"], 1),
                      MAPE_pct = round(acc[, "MAPE"], 2),
                      residual_test_p = round(resid_p[rownames(acc)], 3))
acc_tab <- acc_tab[order(acc_tab$RMSE), ]
print(acc_tab, row.names = FALSE)
save_table(acc_tab, "A2_accuracy_2025.csv")

# --- Are the two best models really different? Diebold-Mariano test on 2025 errors.
# Only 12 test months: a 0.1-point MAPE gap is not meaningful on its own.
# H0: equal accuracy.
dm_reg_vs_dyn <- dm.test(test - fc_reg$mean, test - fc_dyn$mean, h = 1, power = 2)
print(dm_reg_vs_dyn)

# Model choice: regression with ARIMA errors.
# Same accuracy as tslm (DM test), but the only model with white-noise residuals,
# so its prediction intervals are more reliable. tslm kept as a cross-check
# and for the interpretation of the effects.

# --- Plot: 2025 forecasts vs actual
fc_lines <- do.call(rbind, lapply(names(models), function(m)
  data.frame(t = as.numeric(time(models[[m]]$mean)), y = as.numeric(models[[m]]$mean), model = m)))
fc_lines$model <- factor(fc_lines$model, levels = names(col_models))
actual_df <- data.frame(t = as.numeric(time(window(revenue, start = c(2023, 1)))),
                        y = as.numeric(window(revenue, start = c(2023, 1))))
p5 <- ggplot() +
  geom_line(data = actual_df, aes(t, y), colour = col_text, linewidth = 0.8) +
  geom_line(data = fc_lines, aes(t, y, colour = model, linetype = model), linewidth = 0.9) +
  scale_colour_manual(values = col_models) +
  scale_linetype_manual(values = lty_models) +
  geom_vline(xintercept = 2025, linetype = "dashed", colour = col_midgrey) +
  annotate("text", x = 2023.05, y = max(actual_df$y), label = "Actual (charcoal)",
           hjust = 0, size = 3, colour = col_text) +
  labs(title = "Test period: 2025 forecasts (trained on 2019-2024) vs actual revenue",
       subtitle = "Regression and ARIMA forecasts almost overlap",
       x = NULL, y = "Revenue (thousand EUR)")
save_plot(p5, "A2_fig5_test_forecasts_2025.png")

test_tab <- data.frame(month = df$month[df$month >= "2025-01"],
                       actual = as.numeric(test),
                       seasonal_naive = round(as.numeric(fc_snaive$mean), 1),
                       ets = round(as.numeric(fc_ets$mean), 1),
                       regression = round(as.numeric(fc_reg$mean), 1),
                       arima = round(as.numeric(fc_dyn$mean), 1))
save_table(test_tab, "A2_test_2025_by_month.csv")

# --- Residual diagnostics of the two best models
save_residual_panel(fit_dyn, paste("Residuals from", as.character(fit_dyn)),
                    "A2_fig6_residuals_arima.png")
save_residual_panel(fit_reg, "Residuals from the regression (tslm)",
                    "A2_fig7_residuals_regression.png")

# --- Effects in % (log model: exp(b) - 1)
summary(fit_reg)
b  <- coef(fit_reg)
pv <- summary(fit_reg)$coefficients[, "Pr(>|t|)"]

effects_tab <- data.frame(
  term = c("Trend (per month)", "Trend (per year)", "Spring sale month", "Lockdown boom",
           paste(month.abb[2:12], "vs January")),
  coefficient = round(c(b["trend"], 12 * b["trend"], b["spring_train"], b["lockdown_train"],
                        b[paste0("season", 2:12)]), 4),
  effect_pct  = c(pct(b["trend"]), pct(12 * b["trend"]), pct(b["spring_train"]),
                  pct(b["lockdown_train"]), pct(b[paste0("season", 2:12)])),
  p_value = signif(c(pv["trend"], pv["trend"], pv["spring_train"], pv["lockdown_train"],
                     pv[paste0("season", 2:12)]), 3))
print(effects_tab, row.names = FALSE)
save_table(effects_tab, "A2_effects_regression.csv")
# Note: the sale effect is a revenue effect, not a profit effect (discount depth unknown).

# Same effects in the ARIMA model
b_dyn <- coef(fit_dyn)
cat("\nARIMA model: spring sale", pct(b_dyn["spring"]), "%, lockdown boom",
    pct(b_dyn["lockdown"]), "%\n")

# --- Seasonal pattern month by month: STL (sale partly inside) vs regression (sale removed)
season_tab <- data.frame(month = month.abb,
                         stl_effect_vs_average_pct = as.numeric(seasonal_stl),
                         regression_effect_vs_january_pct = c(0, pct(b[paste0("season", 2:12)])))
# Regression month effects re-expressed vs an average month, comparable with STL
reg_season_log <- c(0, b[paste0("season", 2:12)])
season_tab$regression_effect_vs_average_pct <- pct(reg_season_log - mean(reg_season_log))
print(season_tab, row.names = FALSE)
save_table(season_tab, "A1_seasonal_effects_by_month.csv")


# -----------------------------------------------------------------------------
# A2 (robustness). Checks on the spring sale and the lockdown boom (full data)
# -----------------------------------------------------------------------------

# (a) Does the sale effect depend on its timing?
# In April/May demand is already at its peak: part of the sale discount goes to
# customers who would have bought anyway. In March the sale may create more extra demand.
sale_march  <- ts(as.numeric(df$spring_sale == 1 & substr(df$month, 6, 7) == "03"),
                  start = c(2019, 1), frequency = 12)
sale_aprmay <- spring - sale_march
fit_timing  <- tslm(revenue ~ trend + season + sale_march + sale_aprmay + lockdown, lambda = 0)
ct <- summary(fit_timing)$coefficients
timing_tab <- data.frame(term = c("Sale in March", "Sale in April or May"),
                         n_sales = c(sum(sale_march), sum(sale_aprmay)),
                         coefficient = round(ct[c("sale_march", "sale_aprmay"), "Estimate"], 4),
                         effect_pct = pct(ct[c("sale_march", "sale_aprmay"), "Estimate"]),
                         p_value = signif(ct[c("sale_march", "sale_aprmay"), "Pr(>|t|)"], 3))
print(timing_tab, row.names = FALSE)
# Only 2 March sales: indicative result, small sample.

# (b) Do customers wait for the sale (dip before) or stock up (dip after)?
sale_before <- ts(c(tail(df$spring_sale, -1), 0), start = c(2019, 1), frequency = 12)
sale_after  <- ts(c(0, head(df$spring_sale, -1)), start = c(2019, 1), frequency = 12)
fit_prepost <- tslm(revenue ~ trend + season + spring + sale_before + sale_after + lockdown,
                    lambda = 0)
cp <- summary(fit_prepost)$coefficients

# (c) Did the lockdown boom leave a lasting effect (hangover / new level)?
post_lockdown <- ts(as.numeric(df$month >= "2021-04" & df$month <= "2022-03"),
                    start = c(2019, 1), frequency = 12)
fit_hang <- tslm(revenue ~ trend + season + spring + lockdown + post_lockdown, lambda = 0)
ch <- summary(fit_hang)$coefficients

# (d) Trend estimated on post-lockdown data only (Apr 2021 - Dec 2025)
rev_post    <- window(revenue, start = c(2021, 4))
spring_post <- window(spring,  start = c(2021, 4))
fit_trend_post <- tslm(rev_post ~ trend + season + spring_post, lambda = 0)
fit_all_check  <- tslm(revenue ~ trend + season + spring + lockdown, lambda = 0)

robust_tab <- data.frame(
  check = c("Month before the sale", "Month after the sale",
            "Year after lockdown (Apr 2021 - Mar 2022)",
            "Trend per year, all data (with lockdown dummy)",
            "Trend per year, post-lockdown data only"),
  effect_pct = c(pct(cp["sale_before", "Estimate"]), pct(cp["sale_after", "Estimate"]),
                 pct(ch["post_lockdown", "Estimate"]),
                 pct(12 * coef(fit_all_check)["trend"]), pct(12 * coef(fit_trend_post)["trend"])),
  p_value = signif(c(cp["sale_before", "Pr(>|t|)"], cp["sale_after", "Pr(>|t|)"],
                     ch["post_lockdown", "Pr(>|t|)"], NA, NA), 3))
print(robust_tab, row.names = FALSE)
save_table(rbind(setNames(timing_tab[, c("term", "effect_pct", "p_value")], c("check", "effect_pct", "p_value")),
                 robust_tab),
           "A2_robustness_checks.csv")
# Reading: no significant hangover and the same trend after lockdown -> the boom was
# temporary and the dummy captures it well. Weak sign of customers waiting for the sale.


# =============================================================================
# A3. Final model on all data (2019-2025) and 2026 forecast
# =============================================================================
# Scenario from the brief: spring sale in April 2026, no lockdown
spring_2026   <- c(0, 0, 0, 1, 0, 0, 0, 0, 0, 0, 0, 0)
lockdown_2026 <- rep(0, 12)
xreg_all  <- cbind(spring = spring, lockdown = lockdown)
xreg_2026 <- cbind(spring = spring_2026, lockdown = lockdown_2026)

fit_final <- auto.arima(revenue, xreg = xreg_all, lambda = 0)
print(fit_final)
fc_2026 <- forecast(fit_final, xreg = xreg_2026, h = 12, level = c(80, 95))

# Cross-check: tslm on all data
fit_reg_all <- tslm(revenue ~ trend + season + spring + lockdown, lambda = 0)
fc_reg_2026 <- forecast(fit_reg_all, newdata = data.frame(spring = spring_2026,
                                                          lockdown = lockdown_2026))

# Underlying (sale-free) comparison with 2025.
# Raw year-on-year changes mix real growth with the sale moving from March (2025)
# to April (2026). Removing the sale effect from both years gives like-for-like growth.
b_sale_final   <- coef(fit_final)["spring"]
fc_2026_nosale <- forecast(fit_final, xreg = cbind(spring = rep(0, 12), lockdown = lockdown_2026), h = 12)
actual_2025_nosale <- as.numeric(test) / exp(b_sale_final * as.numeric(spring_test))

fc_tab <- data.frame(month = paste(month.abb, 2026),
                     forecast  = round(as.numeric(fc_2026$mean), 1),
                     low_80    = round(as.numeric(fc_2026$lower[, "80%"]), 1),
                     high_80   = round(as.numeric(fc_2026$upper[, "80%"]), 1),
                     low_95    = round(as.numeric(fc_2026$lower[, "95%"]), 1),
                     high_95   = round(as.numeric(fc_2026$upper[, "95%"]), 1),
                     actual_2025 = as.numeric(test),
                     raw_change_vs_2025_pct = round(100 * (as.numeric(fc_2026$mean) / as.numeric(test) - 1), 1),
                     underlying_change_vs_2025_pct = round(100 * (as.numeric(fc_2026_nosale$mean) /
                                                                  actual_2025_nosale - 1), 1),
                     tslm_crosscheck = round(as.numeric(fc_reg_2026$mean), 1))
print(fc_tab, row.names = FALSE)
save_table(fc_tab, "A3_forecast_2026_by_month.csv")
# March 2026 (-) and April 2026 (+) raw changes are sale-timing effects.
# January 2026 rebound: January 2025 was unusually low (only January below the previous year).
print(df[substr(df$month, 6, 7) == "01", c("month", "revenue")])

# Annual total. Summing monthly bounds would overstate uncertainty ->
# interval from 5,000 simulated paths.
# Point forecasts of a log model are medians; biasadj = TRUE gives the mean.
sims <- replicate(5000, sum(simulate(fit_final, nsim = 12, xreg = xreg_2026, future = TRUE)))
fc_2026_mean <- forecast(fit_final, xreg = xreg_2026, h = 12, biasadj = TRUE)
total_tab <- data.frame(total_2026_median = round(sum(fc_2026$mean), 1),
                        total_2026_mean   = round(sum(fc_2026_mean$mean), 1),
                        low_80  = round(quantile(sims, 0.10), 1),
                        high_80 = round(quantile(sims, 0.90), 1),
                        low_95  = round(quantile(sims, 0.025), 1),
                        high_95 = round(quantile(sims, 0.975), 1),
                        total_2025_actual  = round(sum(test), 1),
                        growth_vs_2025_pct = round(100 * (sum(fc_2026$mean) / sum(test) - 1), 1),
                        tslm_crosscheck_total = round(sum(fc_reg_2026$mean), 1))
print(total_tab, row.names = FALSE)
save_table(total_tab, "A3_forecast_2026_total.csv")

# --- Forecast plot
hist_df <- data.frame(t = as.numeric(time(revenue)), y = as.numeric(revenue))
hist_df <- hist_df[hist_df$t >= 2022, ]
fc_df <- data.frame(t = as.numeric(time(fc_2026$mean)), y = as.numeric(fc_2026$mean),
                    lo80 = fc_tab$low_80, hi80 = fc_tab$high_80,
                    lo95 = fc_tab$low_95, hi95 = fc_tab$high_95)
p8 <- ggplot() +
  geom_ribbon(data = fc_df, aes(t, ymin = lo95, ymax = hi95), fill = col_grey) +
  geom_ribbon(data = fc_df, aes(t, ymin = lo80, ymax = hi80), fill = col_light) +
  geom_line(data = hist_df, aes(t, y), colour = col_text, linewidth = 0.7) +
  geom_line(data = fc_df, aes(t, y), colour = col_dark, linewidth = 0.9) +
  geom_hline(yintercept = max(revenue), linetype = "dotted", colour = col_midgrey) +
  annotate("text", x = 2022, y = max(revenue) * 1.03, hjust = 0, size = 3, colour = col_midgrey,
           label = "Highest month to date") +
  labs(title = "2026 revenue forecast (spring sale in April, no lockdown)",
       subtitle = "Regression with ARIMA errors on log revenue; light green = 80%, grey = 95% prediction interval",
       x = NULL, y = "Revenue (thousand EUR)")
save_plot(p8, "A3_fig8_forecast_2026.png")

# --- Months that need the most stock and staff (capacity planned on the upper 80% bound)
peak_tab <- fc_tab[order(-fc_tab$forecast), c("month", "forecast", "high_80")]
peak_tab$share_of_year_pct <- round(100 * peak_tab$forecast / sum(fc_tab$forecast), 1)
peak_tab$above_record_month <- peak_tab$high_80 > max(revenue)
print(peak_tab, row.names = FALSE)
save_table(peak_tab, "A3_months_ranked_for_stock_and_staff.csv")
# April 2026 = seasonal peak + sale -> above any month observed so far.


# -----------------------------------------------------------------------------
# A3 (scenarios). When should the 2026 spring sale take place, and does it pay?
# -----------------------------------------------------------------------------
sale_in <- function(m) { s <- rep(0, 12); if (m > 0) s[m] <- 1; s }

# Final ARIMA model: one average sale effect, whatever the month
scen_arima <- t(sapply(c(none = 0, March = 3, April = 4, May = 5), function(m) {
  f <- forecast(fit_final, xreg = cbind(spring = sale_in(m), lockdown = lockdown_2026), h = 12)
  c(total = sum(f$mean), peak_month = max(f$mean))
}))

# Timing model (fit_timing): March sale effect vs April/May sale effect
scen_timing <- t(sapply(c(none = 0, March = 3, April = 4, May = 5), function(m) {
  s <- sale_in(m)
  nd <- data.frame(sale_march = s * (m == 3), sale_aprmay = s * (m %in% c(4, 5)),
                   lockdown = lockdown_2026)
  f <- forecast(fit_timing, newdata = nd)
  c(total = sum(f$mean), peak_month = max(f$mean), sale_month_rev = if (m > 0) f$mean[m] else NA)
}))

scen_tab <- data.frame(sale_month = rownames(scen_arima),
                       arima_total = round(scen_arima[, "total"], 1),
                       arima_peak_month = round(scen_arima[, "peak_month"], 1),
                       timing_model_total = round(scen_timing[, "total"], 1),
                       timing_model_peak_month = round(scen_timing[, "peak_month"], 1))
# Extra revenue created by the sale (vs no sale)
scen_tab$timing_model_extra_vs_no_sale <- round(scen_tab$timing_model_total -
                                                  scen_tab$timing_model_total[1], 1)

# Break-even discount (revenue level): if the discount d applies to all sales of the
# sale month, revenue given away = R * d / (1 - d), with R = revenue in the sale month.
# The sale pays (in revenue terms) only if this is smaller than the extra revenue:
# d < extra / (R + extra). Margins and costs ignored -> upper bound.
scen_tab$break_even_discount_pct <- c(NA, round(100 * scen_tab$timing_model_extra_vs_no_sale[-1] /
                                                  (scen_timing[-1, "sale_month_rev"] +
                                                     scen_tab$timing_model_extra_vs_no_sale[-1]), 1))
print(scen_tab, row.names = FALSE)
save_table(scen_tab, "A3_scenarios_sale_timing.csv")
# Reading: a March sale gives a similar (slightly higher) annual total with a much
# lower peak than an April sale -> easier on stock and staff. The sale is only
# worth it if the average discount stays below the break-even level.

cat("\nDone. Figures in 'figures_partA', tables in 'tables_partA' (", getwd(), ")\n")
