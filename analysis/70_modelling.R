# Initialization ----

id_cols <- c("n_id_all", "n_id_aut", "n_id_spr", "n_id_wint")

df_all <- read.csv("data/01_derived_data/df_all_new.csv") |>
  dplyr::mutate(
      mass = log(mass),
      med_dist = log(med_dist),
      dplyr::across(all_of(id_cols), as.numeric),
      trend = as.character(short_trend),
      fam = family) |>
  dplyr::filter(trend != "Unknown") |>
  dplyr::select(-short_trend, -family)

df_filt <- df_all |>
  dplyr::filter(n_id_all > 2) |>
  dplyr::mutate(
    trend = dplyr::if_else(trend == "Decreasing", 0, 1)) |>
  na.omit()

df_x <- df_filt |>
  dplyr::mutate(
    group = factor(group),
    sps   = factor(sps),
    trend = as.integer(trend),

    c_med_dist         = as.numeric(scale(med_dist)),
    c_NB_LCST_minmax   = as.numeric(scale(NB_LCST_minmax)),
    c_NB_NDVI_minmax   = as.numeric(scale(NB_NDVI_minmax)),
    c_NB_scPDSI_minmax = as.numeric(scale(NB_scPDSI_minmax)),
    c_NB_hfp_mean      = as.numeric(scale(NB_hfp_mean)),
    c_AM_hfp_mean      = as.numeric(scale(AM_hfp_mean)),
    c_AM_hunt          = as.numeric(scale(AM_hunt)),
    c_AM_NDVI_minmax   = as.numeric(scale(AM_NDVI_minmax)),
    c_SM_hfp_mean      = as.numeric(scale(SM_hfp_mean)),
    c_SM_hunt          = as.numeric(scale(SM_hunt)),
    c_SM_NDVI_minmax   = as.numeric(scale(SM_NDVI_minmax)),
    c_BD_LCST_minmax   = as.numeric(scale(BD_LCST_minmax)),
    c_BD_NDVI_minmax   = as.numeric(scale(BD_NDVI_minmax)),
    c_BD_scPDSI_minmax = as.numeric(scale(BD_scPDSI_minmax)),
    c_BD_hfp_mean      = as.numeric(scale(BD_hfp_mean)))


# Models ----

## Prior definition ----

priors_basic <- c(
  brms::prior(normal(0, 1.5), class = "b"),
  brms::prior(student_t(3, 0, 2.5), class = "Intercept"),
  brms::prior(exponential(1), class = "sd"))

# Run the model





summary(b_full12)
brms::fixef(b_full12)
brms::pp_check(b_full12)

loo_full12 <- loo::loo(b_full12)

draws <- posterior::as_draws_df(b_full12)

#########

b_sps <- brms::brm(
  trend ~ c_BD_LCST_minmax + c_BD_NDVI_minmax + c_BD_hfp_mean + (1 | sps),
  data = df_x,
  family = brms::bernoulli(link = "logit"),
  prior = priors_basic,
  chains = 4, cores = 4, iter = 4000, warmup = 2000,
  seed = 123
)

b_sps_group <- brms::brm(
  trend ~ group + c_BD_LCST_minmax + c_BD_NDVI_minmax + c_BD_hfp_mean + (1 | sps),
  data = df_x,
  family = brms::bernoulli(link = "logit"),
  prior = priors_basic,
  chains = 4, cores = 4, iter = 4000, warmup = 2000,
  seed = 123
)
summary(b_sps_group)



df_x$group <- stats::relevel(df_x$group, ref = "storks")

b_sps_group_inter <- brms::brm(
  trend ~ group*c_BD_LCST_minmax + group*c_BD_NDVI_minmax + group*c_BD_hfp_mean + (1 | sps),
  data = df_x,
  family = brms::bernoulli(link = "logit"),
  prior = priors_basic,
  chains = 4, cores = 4, iter = 4000, warmup = 2000,
  seed = 123
)

b_sps_group_LCST <- brms::brm(
  trend ~ group*c_BD_LCST_minmax + c_BD_NDVI_minmax + c_BD_hfp_mean + (1 | sps),
  data = df_x,
  family = brms::bernoulli(link = "logit"),
  prior = priors_basic,
  chains = 4, cores = 4, iter = 4000, warmup = 2000,
  seed = 123
)

b_sps_group_NDVI <- brms::brm(
  trend ~ c_BD_LCST_minmax + group*c_BD_NDVI_minmax + c_BD_hfp_mean + (1 | sps),
  data = df_x,
  family = brms::bernoulli(link = "logit"),
  prior = priors_basic,
  chains = 4, cores = 4, iter = 4000, warmup = 2000,
  seed = 123
)

b_sps_group_hfp <- brms::brm(
  trend ~ c_BD_LCST_minmax + c_BD_NDVI_minmax + group*c_BD_hfp_mean + (1 | sps),
  data = df_x,
  family = brms::bernoulli(link = "logit"),
  prior = priors_basic,
  chains = 4, cores = 4, iter = 4000, warmup = 2000,
  seed = 123
)


b_iso3 <- brms::brm(
  trend ~ c_BD_LCST_minmax + c_BD_NDVI_minmax + c_BD_hfp_mean + (1 | ISO3),
  data = df_x,
  family = brms::bernoulli(link = "logit"),
  prior = priors_basic,
  chains = 4, cores = 4, iter = 4000, warmup = 2000,
  seed = 123
)

b_sps_iso3_group <- brms::brm(
  trend ~ group + c_BD_LCST_minmax + c_BD_NDVI_minmax + c_BD_hfp_mean + (1 | sps) + (1 | ISO3),
  data = df_x,
  family = brms::bernoulli(link = "logit"),
  prior = priors_basic,
  chains = 4, cores = 4, iter = 4000, warmup = 2000,
  seed = 123
)

loo::loo_compare(
  loo::loo(b_sps_group),
  loo::loo(b0),
  loo::loo(b_sps_group_inter),
  loo::loo(b_sps_group_LCST),
  loo::loo(b_sps_group_NDVI),
  loo::loo(b_sps_group_hfp),
  loo::loo(b_full12))

vars <- brms::variables(b_sps_group_inter)
b_pars <- vars[grepl("^b_", vars)]


bayesplot::mcmc_intervals(
  as.array(b_sps_group_inter),
  pars = b_pars
)
#########


  
write.csv(
    x = posterior,
    file = "./processed_data/60_modelling/brms_priorbnormal005_results_4chain_20000iter_10000warmup_1thin.csv",
    row.names = F
  )


  # Parameter significance & effect sizes
  #  Graphical PPC: Compare simulated data from the posterior to observed data

  brms::pp_check(fit_prior_N005lcst)

  # CI

  # Credible interval: Equal-Tailed Interval 95% & 80%

  res_ETI_95 <- as.data.frame(bayestestR::eti(fit_prior_N005lcst, ci = 0.95)) |>
    dplyr::mutate(
      CI_95 = paste(round(CI_low, 2), round(CI_high, 2), sep = ";")
    ) |>
    dplyr::mutate(CI_95 = paste("[", CI_95, "]", sep = "")) |>
    dplyr::select(Parameter, CI_95)

  res_ETI_80 <- as.data.frame(bayestestR::eti(fit_prior_N005lcst, ci = 0.80)) |>
    dplyr::mutate(
      CI_80 = paste(round(CI_low, 2), round(CI_high, 2), sep = ";")
    ) |>
    dplyr::mutate(CI_80 = paste("[", CI_80, "]", sep = "")) |>
    dplyr::select(Parameter, CI_80)

  # ROPE

  res_rope <- as.data.frame(bayestestR::rope(
    fit_prior_N005lcst,
    range = c(-0.1, 0.1),
    ci = 0.95
  )) |>
    dplyr::mutate(ROPE_Percentage = round(ROPE_Percentage, 3)) |>
    dplyr::select(Parameter, ROPE_Percentage)

  
# p direction

  res_pdirection <- as.data.frame(bayestestR::p_direction(
    posterior,
    null = 0
  )) |>
    dplyr::filter(Parameter %in% predictors_brms) |>
    dplyr::mutate(pd = round(pd, 3))

  # Bayesian factor

  res_BF <- as.data.frame(bayestestR::bayesfactor_parameters(
    fit_prior_N005lcst,
    null = 0
  )) |>
    dplyr::filter(Parameter %in% predictors_brms) |>
    dplyr::mutate(BF = round(exp(log_BF), 3)) |>
    dplyr::select(Parameter, BF)

  
res_df <- purrr::reduce(
    list(res_ETI_95, res_ETI_80, res_rope, res_pdirection, res_BF),
    dplyr::left_join,
    by = 'Parameter'
  )

  
write.xlsx(
    x = res_df,
    file = "./processed_data/60_modelling/table_result_4chain_20000iter_10000warmup_1thin.xlsx",
    rowNames = F
  )

  
########### Figure

# Compute marginal effects
mfx <- brms::conditional_effects(
  b_sps_group,
  effects = c(
    "c_BD_LCST_minmax",
    "c_BD_NDVI_minmax",
    "c_BD_hfp_mean"),
  re_formula = NA  # population-level effects only
)

# Plot
plot(mfx, points = TRUE) +
  theme_bw() +
  labs(
    y = "Predicted probability of positive trend",
    x = "Standardized predictor value"
  )

mfx_group <- brms::conditional_effects(
  b_sps_group,
  effects = "group",
  re_formula = NA
)

plot(mfx_group, points = TRUE) +
  theme_bw() +
  labs(
    y = "Predicted probability of positive trend",
    x = "Bird group"
  )
p1 <- plot(mfx, plot = FALSE)[[1]] +
  theme_classic(base_size = 14) +
  labs(y = "Probability of positive trend")

p2 <- plot(mfx, plot = FALSE)[[2]] +
  theme_classic(base_size = 14)

p3 <- plot(mfx, plot = FALSE)[[3]] +
  theme_classic(base_size = 14)

p_group <- plot(mfx_group, plot = FALSE)[[1]] +
  theme_classic(base_size = 14)

p1
p2
p3
p_group


newdata <- data.frame(
  c_BD_LCST_minmax = seq(-2, 2, length.out = 100),
  c_BD_NDVI_minmax = 0,
  c_BD_hfp_mean = 0,
  group = "landbirds"
)

pred <- tidybayes::add_epred_draws(
  b_sps_group,
  newdata = newdata,
  re_formula = NA
)

ggplot(pred, aes(x = c_BD_LCST_minmax, y = .epred)) +
  ggdist::stat_lineribbon() +
  theme_classic() +
  labs(
    x = "LCST (standardized)",
    y = "Predicted probability"
  )




######


df_land <- df_filt |>
  dplyr::filter(group == "landbirds")
length(unique(df_land$sps))

table(df_land$sps,df_land$trend )


ggplot(df_land, aes(x = sps, y = BD_NDVI_minmax, fill = trend)) +
  geom_boxplot(position = position_dodge(width = 0.8)) +
  labs(
    x = "Species",
    y = "NDVI trend",
    fill = "Population trend") +
  theme_bw()

df_land$trend <- factor(df_land$trend, levels = c(0, 1), labels = c("D","ND"))


ggplot(df_land, aes(x = sps, y = BD_LCST_minmax, fill = trend)) +
  # Boxplots
  geom_boxplot(
    position = position_dodge(width = 0.8),
    width = 0.7,
    outlier.shape = NA) +
  # Jittered points
  geom_jitter(
    aes(color = trend),
    position = position_jitterdodge(
      jitter.width = 0.2,
      dodge.width = 0.8),
    alpha = 0.5,
    size = 1.5,
    show.legend = FALSE) +
  # Custom colors
  scale_fill_manual(values = c("ND" = "#1b9e77", "D" = "#d95f02")) +
  scale_color_manual(values = c("ND" = "#1b9e77", "D" = "#d95f02")) +
  # Labels
  labs(
    x = "",
    y = "BD LSCT trend",
    fill = "Trend") +
  # Theme
  theme_bw() +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1),
    panel.grid.major.x = element_blank())
