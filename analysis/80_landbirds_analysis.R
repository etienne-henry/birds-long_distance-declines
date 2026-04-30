source("analysis/61_pecbms_compilation.R")


p1 <- plot_pop_condition(
  data = df,
  pop = "Acr_aru_CZE",
  condition = "ndvi")
p1


all_plots <- make_all_plots_flat(df)
save_all_plots(all_plots, out_dir = "figures/80_plots_env_index")


predictors <- c(
  "bd_lcst", "nb_lcst",
  "bd_ndvi", "nb_ndvi",
  "bd_hfp", "nb_hfp",
  "bd_rain", "nb_rain",
  "bd_drought", "nb_drought",
  "bd_tmp90q", "nb_tmp90q"
)

corr_results <- run_corr_tests_all(
  data = df,
  predictors = predictors)


df_heat <- corr_results |>
  dplyr::mutate(
    pred = factor(
      pred,
      levels = c(
        "bd_lcst", "nb_lcst",
        "bd_ndvi", "nb_ndvi",
        "bd_hfp", "nb_hfp",
        "bd_rain", "nb_rain",
        "bd_drought", "nb_drought",
        "bd_tmp90q", "nb_tmp90q"
      )
    ),
    alpha_sig = -log10(pvalue),
    alpha_sig = scales::rescale(alpha_sig, to = c(0.25, 1)),
    alpha_sig = dplyr::if_else(is.finite(alpha_sig), alpha_sig, 0.25)
  )

p_heat <- ggplot(df_heat, aes(x = pred, y = population)) +
  geom_tile(
    aes(fill = rho_s, alpha = alpha_sig),
    color = "white",
    linewidth = 0.35) +
  geom_text(
    aes(label = dplyr::case_when(
      pvalue < 0.001 ~ "***",
      pvalue < 0.01  ~ "**",
      pvalue < 0.05  ~ "*",
      TRUE ~ ""
    )),
    size = 3,
    color = "black") +
  scale_fill_gradient2(
    low = "#3B4CC0",
    mid = "#F7F7F7",
    high = "#B40426",
    midpoint = 0,
    limits = c(-1, 1),
    oob = scales::squish,
    name = expression(rho[s])) +
  scale_alpha(range = c(0.25, 1), guide = "none") +
  labs(
    x = "pred",
    y = "pop") +
  theme_minimal(base_size = 11) +
  theme(
    panel.grid = element_blank(),
    axis.text.x = element_text(
      angle = 45,
      hjust = 1,
      vjust = 1),
    axis.text.y = element_text(size = 9),
    axis.title = element_text(size = 11),
    legend.title = element_text(size = 10),
    legend.text = element_text(size = 9),
    plot.title = element_text(face = "bold", hjust = 0.5),
    plot.margin = margin(8, 12, 8, 8))

p_heat
##########

pop <- "Oen_oen_CHE"

df_test <- df |>
  dplyr::filter(population == "Lus_meg_BGR") |>
  dplyr::select(population, year, index, nb_lcst, bd_lcst) |>
  dplyr::arrange(year) |>
  dplyr::filter(!is.na(nb_lcst) & !is.na(bd_lcst))


# Test stationarity (H0 = non-stationary; p < 0.05 means stationary)
tseries::adf.test(df_test$nb_lcst)
tseries::adf.test(df_test$bd_lcst)
tseries::adf.test(df_test$index)

# If non-stationary, first-difference
nb_lcst_d  <- diff(df_test$nb_lcst)
bd_lcst_d  <- diff(df_test$bd_lcst)
index_d   <- diff(df_test$index)

nb_lcst_d  <- df_test$nb_lcst
bd_lcst_d  <- df_test$bd_lcst
index_d   <-  df_test$index


# Pearson (linear)
cor.test(nb_lcst_d, index_d, method = "pearson")
cor.test(bd_lcst_d, index_d, method = "pearson")


# repeat for grey and pop_index
# Spearman (rank-based, more robust)
test1 <- cor.test(nb_lcst_d, index_d, method = "spearman")

test1$p_value
cor.test(bd_lcst_d, index_d, method = "spearman")

# Check if correlation is stronger at a lag (e.g., pop leads blue by 3 years)
forecast::Ccf(nb_lcst, index, lag.max = 10, main = "nb_lcst_d vs pop index")
forecast::Ccf(bd_lcst, index, lag.max = 10, main = "bd_lcst_d vs pop index")

# Does pop_index help predict blue (and vice versa)?
lmtest::grangertest(nb_lcst_d ~ index_d, order = 2)
lmtest::grangertest(bd_lcst_d ~ index_d, order = 1)

par(mfrow = c(1, 2))
plot(index_d, nb_lcst_d, main = "nb_lcst_d vs pop (diff)",
     xlab = "Pop index", ylab = "nb_lcst_d series")
abline(lm(nb_lcst_d ~ index_d), col = "blue")

plot(index_d, bd_lcst_d, main = "bd_lcst_d vs pop (diff)",
     xlab = "Pop index", ylab = "bd_lcst_d series")
abline(lm(bd_lcst_d ~ index_d), col = "grey40")

# Option A: linear detrending (simple)
trend_bd_lcst <- fitted(lm(bd_lcst ~ year, data = df_test))
anom_bd_lcst  <- df_test$bd_lcst - trend_bd_lcst

trend_nb_lcst <- fitted(lm(nb_lcst ~ year, data = df_test))
anom_nb_lcst  <- df_test$nb_lcst - trend_nb_lcst

trend_pop  <- fitted(lm(index ~ year, data = df_test))
anom_pop   <- df_test$index - trend_pop

# Option B: smoother trend (better for non-linear trends like yours)
trend_bd_lcst <- loess(bd_lcst ~ year, data = df_test, span = 0.5)$fitted
anom_bd_lcst  <- df_test$bd_lcst - trend_bd_lcst

trend_nb_lcst <- loess(nb_lcst ~ year, data = df_test, span = 0.5)$fitted
anom_nb_lcst  <- df_test$nb_lcst - trend_nb_lcst

trend_pop <- loess(index ~ year, data = df_test, span = 0.5)$fitted
anom_pop  <- df_test$index - trend_pop


# Long-term trend correlation
cor.test(trend_bd_lcst, trend_pop, method = "spearman")
cor.test(trend_nb_lcst, trend_pop, method = "spearman")

# Interannual variability correlation
cor.test(trend_bd_lcst, anom_pop, method = "spearman")
cor.test(trend_nb_lcst, anom_pop, method = "spearman")



par(mfrow = c(2, 1))

plot(df_test$year, trend_nb_lcst, type = "l", col = "#00a6ed",
     main = "Trends", ylab = "Trend component")
lines(df_test$year, trend_bd_lcst, col = "#f6511d")
lines(df_test$year, trend_pop / max(trend_pop) * max(trend_nb_lcst),
      col = "black", lty = 2)   # rescaled for visual comparison
legend("topleft", c("nb","bd","pop"),
       col = c("#00a6ed","#f6511d","black"), lty = c(1,1,2))

plot(df_test$year, anom_nb_lcst, type = "l", col = "#00a6ed",
     main = "Interannual anomalies", ylab = "Anomaly")
lines(df_test$year, anom_bd_lcst, col = "#f6511d")
lines(df_test$year, anom_pop / max(anom_pop) * max(anom_nb_lcst),
      col = "black", lty = 2)

dev.off()








# ranges
y1 <- range(df_cze$Index, na.rm = TRUE)
y2 <- range(df_cze$bd_mean_tmp, na.rm = TRUE)

# linear transform parameters: primary = a * secondary + b
a <- diff(y1) / diff(y2)
b <- y1[1] - a * y2[1]

ggplot(df_cze, aes(x = Year)) +
  geom_line(aes(y = Index, color = "Index"), linewidth = 1.2) +
  geom_line(aes(y = a * bd_mean_tmp + b, color= "bd_mean_tmp"), linewidth = 1.2) +
  scale_y_continuous(
    name = "Index",
    sec.axis = sec_axis(
      ~ (. - b) / a,
      name = "bd_med_q90")) +
  scale_color_manual(values = c("Index" = "blue", "nb_lcst_w" = "red")) +
  labs(x = "Year", color = NULL) +
  theme_minimal()
