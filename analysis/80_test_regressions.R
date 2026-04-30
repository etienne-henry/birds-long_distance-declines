source("analysis/61_pecbms_compilation.R")

df_flt <- df |> 
  tidyr::drop_na() |>
  dplyr::filter(!grepl("Cic_cic",population) & !grepl("Cir_aer",population)) |>
  dplyr::filter(population != "Acr_pal_LTU", 
                population != "Hir_rus_LTU",
                population != "Sax_rub_GBR") |>
  dplyr::filter(!(population == "Lan_col_GRC" & year == 2017)) |>
  dplyr::filter(!(population == "Upu_epo_CZE" & year == 1992)) |>
  dplyr::filter(!(population == "Upu_epo_CZE" & year == 1998)) 
  # dplyr::select(group, fam, sp, population, year, index, index_se, 
  #               nb_lcst, bd_lcst, nb_ndvi, bd_ndvi, nb_drought, bd_drought)



a <- df |>
  dplyr::filter(population == "Sax_rub_GBR")
a$index

coef(lm(a$index ~ a$year))
summary(lm(a$bd_lcst ~ a$year))$coefficients[2, 2]
# extract slop

df_slopes <- df_flt |>
  dplyr::group_by(group, fam, sp, population) |>
  dplyr::summarise(
    slope_index      = coef(lm(index ~ year))[2],
    se_index         = summary(lm(index ~ year))$coefficients[2, 2],
    slope_nb_lcst    = coef(lm(nb_lcst ~ year))[2],
    se_nb_lcst       = summary(lm(nb_lcst ~ year))$coefficients[2, 2],
    slope_bd_lcst    = coef(lm(bd_lcst ~ year))[2],
    se_bd_lcst       = summary(lm(bd_lcst ~ year))$coefficients[2, 2],
    slope_nb_ndvi    = coef(lm(nb_ndvi ~ year))[2],
    se_nb_ndvi       = summary(lm(nb_ndvi ~ year))$coefficients[2, 2],
    slope_bd_ndvi    = coef(lm(bd_ndvi ~ year))[2],
    se_bd_ndvi       = summary(lm(bd_ndvi ~ year))$coefficients[2, 2],
    slope_nb_drought = coef(lm(nb_drought ~ year))[2],
    se_nb_drought    = summary(lm(nb_drought ~ year))$coefficients[2, 2],
    slope_bd_drought = coef(lm(bd_drought ~ year))[2],
    se_bd_drought    = summary(lm(bd_drought ~ year))$coefficients[2, 2],
    slope_bd_tmp     = coef(lm(bd_tmp ~ year))[2],
    se_bd_tmp        = summary(lm(bd_tmp ~ year))$coefficients[2, 2],
    slope_nb_tmp     = coef(lm(nb_tmp ~ year))[2],
    se_nb_tmp        = summary(lm(nb_tmp ~ year))$coefficients[2, 2],
    slope_bd_tmp90q  = coef(lm(bd_tmp90q~ year))[2],
    se_bd_tmp90q     = summary(lm(bd_tmp90q ~ year))$coefficients[2, 2],
    slope_nb_tmp90q  = coef(lm(nb_tmp90q ~ year))[2],
    se_nb_tmp90q     = summary(lm(nb_tmp90q ~ year))$coefficients[2, 2],
    slope_bd_pest    = coef(lm(bd_pest ~ year))[2],
    se_bd_pest       = summary(lm(bd_pest ~ year))$coefficients[2, 2],
    slope_nb_pest    = coef(lm(nb_pest ~ year))[2],
    se_nb_pest       = summary(lm(nb_pest ~ year))$coefficients[2, 2],
    slope_bd_fert    = coef(lm(bd_fert ~ year))[2],
    se_bd_fert       = summary(lm(bd_fert ~ year))$coefficients[2, 2],
    slope_nb_fert    = coef(lm(nb_fert ~ year))[2],
    se_nb_fert       = summary(lm(nb_fert ~ year))$coefficients[2, 2],
    .groups = "drop")


var_scale <- c(
  "slope_index",
  "slope_bd_fert","slope_bd_fert",
  "slope_bd_pest","slope_bd_pest",
  "slope_nb_tmp90q", "slope_bd_tmp90q",
  "slope_nb_lcst", "slope_bd_lcst",
  "slope_nb_ndvi", "slope_bd_ndvi",
  "slope_nb_tmp", "slope_bd_tmp")



# Scale all predictors (z-score: mean=0, sd=1)
df_sc <- df_slopes |>
  dplyr::mutate(across(all_of(var_scale), ~ as.numeric(scale(.))))

#| se(se_index, sigma = TRUE)
model_me <- brms::brm(
  slope_index ~
    slope_nb_tmp + slope_bd_tmp +
    slope_nb_lcst   + slope_bd_lcst   +
    slope_nb_ndvi   + slope_bd_ndvi   +
    (1 | sp),
  data   = df_sc,
  chains = 4, cores = 4)
summary(model_me)

# Horseshoe prior: shrinks irrelevant predictors toward zero
# while allowing truly important ones to have large effects
prior_hs <- c(
  brms::prior(horseshoe(df = 3), class = b)
)

model_hs <- brms::brm(
  slope_index | se(se_index, sigma = TRUE) ~
    slope_nb_drought + slope_bd_drought +
    slope_nb_lcst    + slope_bd_lcst    +
    slope_nb_ndvi    + slope_bd_ndvi    +
    (1 | sp),
  prior  = prior_hs,
  data   = df_sc,
  chains = 4, cores = 4
)
summary(model_hs)

model_lmer <- lmerTest::lmer(slope_index ~
    slope_nb_tmp + slope_bd_tmp +
    slope_nb_fert    + slope_bd_fert    +
    slope_nb_ndvi    + slope_bd_ndvi    +
    (1 | sp),
                      data = df_sc,
                      REML = FALSE,         # needed for AIC-based model selection
                      na.action = na.fail)
summary(model_lmer)
model_lm <- lm(slope_index ~
    slope_nb_tmp + slope_bd_tmp +
    slope_nb_lcst    + slope_bd_lcst    +
    slope_nb_ndvi    + slope_bd_ndvi  ,
                      data = df_sc)
summary(model_lm)


# Initiate PLS
var_pred <- c(
  "slope_nb_lcst", "slope_bd_lcst",
  "slope_nb_ndvi", "slope_bd_ndvi",
  "slope_nb_drought", "slope_bd_drought")

# Prepare matrices
X <- df_sc |>
  dplyr::select(slope_nb_drought, slope_bd_drought,
                slope_nb_lcst,   slope_bd_lcst,
                slope_nb_ndvi,   slope_bd_ndvi) |>
  as.matrix()

Y <- df_sc$slope_index

# PLS with cross-validation to select number of components
model_pls <- pls::plsr(
  Y ~ X,
  ncomp     = 6,
  method    = "kernelpls",
  scale     = TRUE,         # already scaled but safe to keep
  validation = "LOO"        # leave-one-out CV — appropriate for n=52
)

summary(model_pls)
pls::validationplot(model_pls, val.type = "MSEP")  # pick optimal ncomp

# Or use selectNcomp
pls::selectNcomp(model_pls, method = "onesigma")    # conservative
pls::selectNcomp(model_pls, method = "randomization")

pls::validationplot(model_pls, val.type = "MSEP")   # minimise prediction error
pls::validationplot(model_pls, val.type = "R2")     # variance explained

# VIP > 1 = predictor contributes more than average to the model
vip_scores <- function(model) {
  W <- model$loading.weights
  Q <- model$Yloadings
  T <- model$scores
  
  n_comp <- ncol(T)
  SS     <- colSums(T^2) * Q[1,]^2
  
  vip <- sqrt(nrow(W) * rowSums(sweep(W^2, 2, SS / sum(SS), "*")))
  return(vip)
}

vip <- vip_scores(model_pls)
barplot(vip, las = 2, main = "VIP scores",
        col = ifelse(vip > 1, "steelblue", "grey80"))
abline(h = 1, lty = 2, col = "red")

library(boot)

pls_boot <- function(data, indices, ncomp) {
  d <- data[indices, ]
  X <- as.matrix(d[, -1])
  Y <- d[, 1]
  m <- pls::plsr(Y ~ X, ncomp = ncomp, scale = TRUE, method = "kernelpls")
  coef(m, ncomp = ncomp, intercept = FALSE)[,,1]
}

df_boot <- data.frame(Y = df_sc$slope_index, X)

set.seed(42)
boot_res <- boot::boot(
  data    = df_boot,
  statistic = function(d, i) pls_boot(d, i, ncomp = 2),  # use optimal ncomp
  R       = 1000
)

# 95% CI for each predictor
boot_ci <- t(sapply(1:6, function(i)
  boot::boot.ci(boot_res, index = i, type = "perc")$percent[4:5]))

rownames(boot_ci) <- colnames(X)
colnames(boot_ci) <- c("lower", "upper")

# Plot
boot_ci_df <- as.data.frame(boot_ci) |>
  tibble::rownames_to_column("predictor") |>
  dplyr::mutate(
    coef      = colMeans(do.call(rbind, lapply(boot_res$t, identity))),
    sig       = sign(lower) == sign(upper)   # CI doesn't cross zero
  )

ggplot(boot_ci_df,
  aes(x = coef, y = reorder(predictor, coef),
               colour = sig)) +
  geom_vline(xintercept = 0, linetype = "dashed") +
  geom_errorbarh(
    aes(xmin = lower, xmax = upper), height = 0.3) +
  geom_point(size = 3) +
  scale_colour_manual(values = c("grey60", "steelblue"),
                                name   = "CI excludes 0") +
  labs(x = "PLS coefficient", y = NULL,
                title = "PLS bootstrap confidence intervals")

## Accounting for Species Structure

# Remove species mean from each slope before PLS
df_sc_resid <- df_sc |>
  dplyr::group_by(sp) |>
  dplyr::mutate(across(c(slope_index,
                          starts_with("slope_nb"),
                          starts_with("slope_bd")),
                ~ . - mean(.))) |>   # within-species centering
  dplyr::ungroup()

# Then run PLS on residualised data


############# old


all_models_trend <- MuMIn::dredge(model_trend)
print(all_models_trend)           # ranked by AICc
MuMIn::sw(all_models_trend)      # relative importance of each predictor

betas_trend <- lme4::fixef(model_trend1)[-1]

pred_names <- c("slope_nb_drought", "slope_bd_drought",
                     "slope_nb_lcst", "slope_bd_lcst", 
                     "slope_nb_ndvi", "slope_bd_ndvi")

ise_trend <- sapply(pred_names, function(v) {
  sum((betas_trend[v] * df_sc[[v]])^2, na.rm = TRUE)
})
ise_trend_rel <- ise_trend / sum(ise_trend) * 100

# convert named vector to dataframe
df_ise_trend_rel <- data.frame(
  var = names(ise_trend_rel),
  value = as.numeric(ise_trend_rel))  |>
  dplyr::arrange(desc(value))  |>
  dplyr::mutate(category = dplyr::case_when(
    var %in% c("slope_nb_drought", "slope_bd_drought") ~ "drought",
    var %in% c("slope_nb_ndvi","slope_bd_ndvi")    ~ "NDVI",
    var %in% c("slope_nb_lcst","slope_bd_lcst") ~ "land cover"))

# plot
ggplot(df_ise_trend_rel, aes(x = reorder(var, -value), y = value, fill = category)) +
  geom_bar(stat = "identity") +
  scale_fill_manual(values = c(
    "drought" = "steelblue",
    "NDVI" = "seagreen",
    "land cover" = "coral")) +
  labs(
    y = "relative contribution %", x ="",
    title = "integrated squared effect — trends",
    fill = NULL) +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

#  Or extract regression

var_scale <- c("nb_drought", "bd_drought",
               "nb_lcst", "bd_lcst", 
               "nb_ndvi", "bd_ndvi")

detrend <- function(x, year) {
  #trend <- loess(x ~ year, span = 2)$fitted
  trend <- fitted(lm(x ~ year))
  list(trend = trend, anom = x - trend)
}

var <- c("index","nb_drought", "bd_drought",
                "nb_lcst", "bd_lcst", 
                "nb_ndvi", "bd_ndvi")


# Correct version: fit trend PER POPULATION
df_detrends <- df_flt |>
  dplyr::filter(population != "Sax_rub_GBR") |>
  dplyr::group_by(population) |>
  dplyr::mutate(across(all_of(var), 
    ~ fitted(lm(. ~ year)))) |>   # trend fitted within population
  dplyr::ungroup()



#anoms  <- sapply(pred_names, function(v) detrend(df_sc[[v]], df_sc$year)$anom)
#pop_t   <- detrend(df_flt$index, df_flt$year)

df_detrends_sc <- data.frame()
list_pop <- unique(df_detrends$population)

for (pop in list_pop){
  
  one_pop <- df_detrends |>
    dplyr::filter(population == pop)

  one_pop_sc <- one_pop |>
    dplyr::mutate(across(all_of(var), ~ as.numeric(scale(.))))
  
  df_detrends_sc <- dplyr::bind_rows(df_detrends_sc, one_pop_sc)

}

# Then address autocorrelation — add AR(1) in brms or nlme
library(nlme)
model_ar <- nlme::lme(
  index ~ nb_drought + bd_drought + nb_ndvi + bd_ndvi + nb_lcst + bd_lcst,
  random = ~ 1 | sp/population,
  correlation = nlme::corAR1(
    form = ~ year | sp/population   # ← must match random grouping exactly
  ),
  data = df_detrends_sc,
  method = "ML"
)


summary(model_ar)


df_detrends_sc <- df_detrends_sc |>
  dplyr::group_by(population) |>
  dplyr::arrange(year) |>
  dplyr::mutate(across(all_of(var),
    ~ . - dplyr::lag(.),           # year-to-year change, not level
    .names = "d_{.col}")) |>
  dplyr::ungroup() |>
  tidyr::drop_na()                 # removes the first NA year per population

model_fd <- nlme::lme(
  d_index ~ d_nb_drought + d_bd_drought +
            d_nb_ndvi   + d_bd_ndvi   +
            d_nb_lcst   + d_bd_lcst,
  random      = ~ 1 | sp/population,
  correlation = nlme::corAR1(form = ~ year | sp/population),
  data        = df_detrends_sc,
  method      = "ML"
)
summary(model_fd)

phi <- 0.9765817
n   <- 516
ess <- n * (1 - phi) / (1 + phi)
ess  # if << 52, Method 2 is worse than Method 1

plot(model_trend2) 
qqnorm(resid(model_trend2))

all_models_trend <- MuMIn::dredge(model_trend)
print(all_models_trend)           # ranked by AICc
MuMIn::sw(all_models_trend)      # relative importance of each predictor

betas_trend <- lme4::fixef(model_trend1)[-1]

pred_names <- c("slope_nb_drought", "slope_bd_drought",
                     "slope_nb_lcst", "slope_bd_lcst", 
                     "slope_nb_ndvi", "slope_bd_ndvi")

ise_trend <- sapply(pred_names, function(v) {
  sum((betas_trend[v] * df_sc[[v]])^2, na.rm = TRUE)
})
ise_trend_rel <- ise_trend / sum(ise_trend) * 100

# convert named vector to dataframe
df_ise_trend_rel <- data.frame(
  var = names(ise_trend_rel),
  value = as.numeric(ise_trend_rel))  |>
  dplyr::arrange(desc(value))  |>
  dplyr::mutate(category = dplyr::case_when(
    var %in% c("slope_nb_drought", "slope_bd_drought") ~ "drought",
    var %in% c("slope_nb_ndvi","slope_bd_ndvi")    ~ "NDVI",
    var %in% c("slope_nb_lcst","slope_bd_lcst") ~ "land cover"))

# plot
ggplot(df_ise_trend_rel, aes(x = reorder(var, -value), y = value, fill = category)) +
  geom_bar(stat = "identity") +
  scale_fill_manual(values = c(
    "drought" = "steelblue",
    "NDVI" = "seagreen",
    "land cover" = "coral")) +
  labs(
    y = "relative contribution %", x ="",
    title = "integrated squared effect — trends",
    fill = NULL) +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

#############


# Scale all predictors (z-score: mean=0, sd=1)
df_sc <- df_flt |>
  dplyr::mutate(across(all_of(var_scale), ~ as.numeric(scale(.))))

#anoms  <- sapply(pred_names, function(v) detrend(df_sc[[v]], df_sc$year)$anom)
pop_t   <- detrend(df_flt$index, df_sc$year)


df_pop <- df_flt |> dplyr::filter(population == "Lus_meg_BGR")

# Option 1 — Linear detrending (assumes a straight-line trend)

# Fit a linear trend and subtract it
trend_linear <- fitted(lm(index ~ year, data = df_pop))
anom_linear  <- df_pop$index - trend_linear

# Option 2 — loess smoothing (flexible, non-linear trend)

# span controls smoothness: 0.3 = wiggly, 0.75 = smooth
trend_loess <- loess(index ~ year, data = df_pop, span = 0.5)$fitted
anom_loess  <- df_pop$index - trend_loess

# Option 3 — use smooth.spline() as an alternative smoother

sp_fit     <- smooth.spline(df_pop$year, df_pop$index, spar = 0.6)
trend_spline <- predict(sp_fit, df_pop$year)$y
anom_spline  <- df_pop$index - trend_spline

# Option 4 — first differencing (no trend assumption at all)

anom_diff <- diff(df_pop$index)       # year-to-year change
year_diff  <- df_pop$year[-1]       # one year shorter

# This doesn't give you a trend component — it just removes it entirely. 
# Use this only if you care exclusively about interannual variability and not the trend.


# Visualise all three together to choose:

decomp_df <- data.frame(
  year         = df_pop$year,
  observed     = df_pop$index,
  trend_linear = trend_linear,
  trend_loess  = trend_loess,
  trend_splide = trend_spline) |>
  tidyr::pivot_longer(-year, names_to = "method", values_to = "value")

ggplot(decomp_df, aes(x = year, y = value, colour = method)) +
  geom_line(linewidth = 0.8) +
  scale_colour_manual(values = c(
    "observed"     = "black",
    "trend_linear" = "coral",
    "trend_loess"  = "steelblue", 
    "trend_splide" = "seagreen")) +
  labs(x = "Year", y = "Population index",
       title = "Trend extraction comparison",
       colour = NULL) +
  theme_minimal(base_size = 11)

# And plot the resulting anomalies:

anom_df_plot <- data.frame(
  year        = df_pop$year,
  anom_linear = df_pop$index - trend_linear,
  anom_loess  = anom_loess,
  anom_spline = anom_spline)  |>
  tidyr::pivot_longer(-year, names_to = "method", values_to = "anomaly")

ggplot(anom_df_plot, aes(x = year, y = anomaly, colour = method)) +
  geom_line(linewidth = 0.7) +
  geom_hline(yintercept = 0, linetype = "dashed", colour = "grey50") +
  facet_wrap(~ method, ncol = 1) +
  scale_colour_manual(values = c(
    "anom_linear" = "coral",
    "anom_loess"  = "steelblue",
    "anom_spline" = "seagreen")) +
  labs(x = "Year", y = "Anomaly",
       title = "Anomaly comparison by detrending method") +
  theme_minimal(base_size = 11)


