df <- read.csv("df_pecbms.csv") |>
  dplyr::mutate(code = stringr::str_extract(population, "^[^_]+_[^_]+")) |>
  dplyr::mutate(index = as.integer(index), index_se = as.integer(index_se))

pop_to_species <- read.csv2("data/00_raw_data/species/population_to_species.csv") |>
  dplyr::select(group = Group, fam = Family, sp = Latin, code = Code ) |>
  dplyr::mutate(sp = sub(" ", "_", sp))

df_merged <- df |>
  dplyr::left_join(pop_to_species, by = "code") |>
  dplyr::select(group, fam, sp, population, year, index, index_se, 
  nb_lcst, bd_lcst, nb_ndvi, bd_ndvi, nb_drought, bd_drought)



# Stage 1 — look at the structure of your predictors first

predictors <- df_merged[, c("nb_drought", "bd_drought",
                     "nb_lcst", "bd_lcst", 
                     "nb_ndvi", "bd_ndvi")] |> 
  tidyr::drop_na()

corrplot::corrplot(cor(predictors, method = "spearman"), 
         method = "color", type = "upper", 
         addCoef.col = "black", tl.cex = 0.8)

# Stage 2 — separate trend and anomaly components (as before)
## A) Random forest with variable importance — handles collinearity well, non-linear, gives a ranking
# For population and all 6 predictors
detrend <- function(x, year) {
  #trend <- loess(x ~ year, span = 2)$fitted
  trend <- fitted(lm(x ~ year))

  list(trend = trend, anom = x - trend)
}

df_flt <- df_merged |> 
  tidyr::drop_na() |>
  dplyr::filter(!grepl("Cic_cic",population) & !grepl("Cir_aer",population)) |>
  dplyr::filter(population != "Acr_pal_LTU", population != "Hir_rus_LTU")

length(unique(df_flt$population))

ts_pop <- df_flt |>
  dplyr::group_by(population) |>
  dplyr::summarise(n_year = dplyr::n())
hist(ts_pop$n_year)

var_scale <- c("index","nb_drought", "bd_drought",
                     "nb_lcst", "bd_lcst", 
                     "nb_ndvi", "bd_ndvi")

# Scale all predictors (z-score: mean=0, sd=1)
df_sc <- df_flt |>
  dplyr::mutate(across(all_of(var_scale), ~ as.numeric(scale(.))))

pred_names <- c("nb_drought", "bd_drought",
                     "nb_lcst", "bd_lcst", 
                     "nb_ndvi", "bd_ndvi")

res <- resid(full_model_anom)
which.max(res)
df_sc[which.max(res), ]
df_sc_flt <- df_sc[-which.max(res), ]

trends <- sapply(pred_names, function(v) detrend(df_sc_flt[[v]], df_sc_flt$year)$trend)
anoms  <- sapply(pred_names, function(v) detrend(df_sc_flt[[v]], df_sc_flt$year)$anom)
pop_t   <- detrend(df_sc_flt$index, df_sc_flt$year)

#anoms_scaled  <- scale(anoms)
#trends_scaled <- scale(trends)


# For interannual variability
rf_anom <- randomForest::randomForest(
  x = anoms, 
  y = pop_t$anom,
  importance = TRUE, ntree = 1000)
randomForest::varImpPlot(rf_anom, main = "Variable importance — interannual")

# Stage 3 — variable importance: two complementary approaches

# For interannual variability
rf_anom <- randomForest::randomForest(
  x = anoms, 
  y = pop_t$anom,
  importance = TRUE, ntree = 1000
)
randomForest::varImpPlot(rf_anom, main = "Variable importance — interannual")

# For long-term trend
rf_trend <- randomForest::randomForest(
  x = df_detrends_sc, 
  y = pop_t$trend,
  importance = TRUE, ntree = 1000
)
randomForest::varImpPlot(rf_trend, main = "Variable importance — trend")


var_scale <- c("slope_nb_drought", "slope_bd_drought",
               "slope_nb_lcst", "slope_bd_lcst", 
               "slope_nb_ndvi", "slope_bd_ndvi")
rf_trend <- randomForest::randomForest(
  x = df_sc[var_scale], 
  y = df_sc["slope_index"],
  importance = TRUE, ntree = 1000
)
randomForest::varImpPlot(rf_trend, main = "Variable importance — trend")

# B) Multiple linear regression with model selection — more interpretable, gives effect sizes

# Interannual anomalies
anom_df <- as.data.frame(anoms)
anom_df$pop <- pop_t$anom
anom_df$sp <- df_sc_flt$sp
summary(anom_df$pop)
hist(log(anom_df$pop +2))
full_model_anom <- lmerTest::lmer(pop ~ nb_drought + bd_drought + 
                          nb_lcst + bd_lcst + 
                          nb_ndvi + bd_ndvi +
                          (1 | sp),   # random intercept per species
                    data = anom_df,
                    REML = FALSE,         # needed for AIC-based model selection
                    na.action = na.fail)
summary(full_model_anom)

model2 <- lmerTest::lmer(pop ~ nb_drought + bd_drought + nb_lcst + bd_lcst + nb_ndvi + bd_ndvi +
               (1 + nb_lcst + bd_lcst + bd_ndvi | sp),
               data = anom_df)

summary(full_model_anom)
model3 <- lmerTest::lmer(pop ~ nb_drought + bd_drought + nb_ndvi + bd_ndvi + 
  (1 + nb_lcst + bd_lcst || sp), data = anom_df)

summary(model3)

plot(model2)        # residuals vs fitted
qqnorm(resid(model2))
anova(model2, model3)
AIC(model2, model3)
lme4::isSingular(model2)
# All subsets selection
all_models_anom <- MuMIn::dredge(full_model_anom)
print(all_models_anom)           # ranked by AICc
MuMIn::sw(all_models_anom)      # relative importance of each predictor

plot(model2)
qqnorm(resid(model2))

betas_anom <- coef(full_model_anom)[-1]  # drop intercept

# Calculate ISE for each predictor
ise_anom <- sapply(pred_names, function(v) {
  beta_k <- betas_anom[v]
  x_k    <- anom_df[[v]]
  sum((beta_k * x_k)^2, na.rm = TRUE)
})

# Normalise to relative contributions (sum to 100%)
ise_anom_rel <- ise_anom / sum(ise_anom) * 100

# View
sort(ise_anom_rel, decreasing = TRUE)

# convert named vector to dataframe
df_ise_anom_rel <- data.frame(
  var = names(ise_anom_rel),
  value = as.numeric(ise_anom_rel))  |>
  dplyr::arrange(desc(value))  |>
  dplyr::mutate(category = dplyr::case_when(
    var %in% c("nb_drought", "bd_drought") ~ "drought",
    var %in% c("nb_ndvi","bd_ndvi")    ~ "NDVI",
    var %in% c("nb_lcst","bd_lcst") ~ "land cover"))

# plot
ggplot(df_ise_anom_rel, aes(x = reorder(var, -value), y = value, fill = category)) +
  geom_bar(stat = "identity") +
  scale_fill_manual(values = c(
    "drought" = "steelblue",
    "NDVI" = "seagreen",
    "land cover" = "coral")) +
  labs(
    y = "relative contribution %", x ="",
    title = "integrated squared effect — interannual anomalies",
    fill = NULL) +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

# Trends
trends_df <- as.data.frame(trends)
trends_df$pop <- pop_t$trend
trends_df$sp <- df_flt$sp

full_model_trend <- lme4::lmer(pop ~ nb_drought + bd_drought + 
                           nb_lcst + bd_lcst + 
                           nb_ndvi + bd_ndvi +
                           (1 | sp),   # random intercept per species
                      data = trends_df,
                      REML = FALSE,         # needed for AIC-based model selection
                      na.action = na.fail)
full_model_trend2 <- lmerTest::lmer(pop ~ nb_drought + bd_drought + 
                           nb_lcst + bd_lcst + 
                           nb_ndvi + bd_ndvi +
                           (1 | sp),   # random intercept per species
                      data = trends_df,
                      REML = FALSE,         # needed for AIC-based model selection
                      na.action = na.fail)
summary(full_model_trend2)

model_trend2 <- lmerTest::lmer(pop ~ nb_drought + bd_drought + nb_lcst + bd_lcst + nb_ndvi + bd_ndvi +
               (1 + nb_lcst + bd_lcst + bd_ndvi | sp),
               data = trends_df)
summary(model_trend2)

AIC(full_model_trend2, model_trend2)

full_model_trend <- lm(pop ~ nb_drought+bd_drought+nb_lcst+bd_lcst+nb_ndvi+bd_ndvi, 
  data = trends_df, na.action = na.fail)
summary(full_model_trend)
# All subsets selection
all_models_trend <- MuMIn::dredge(full_model_trend)
print(all_models_trend)           # ranked by AICc
MuMIn::sw(all_models_trend)      # relative importance of each predictor

a <- coef(full_model_trend)

betas_trend <- coef(full_model_trend)[-1]

ise_trend <- sapply(pred_names, function(v) {
  sum((betas_trend[v] * trend_df[[v]])^2, na.rm = TRUE)
})
ise_trend_rel <- ise_trend / sum(ise_trend) * 100

# convert named vector to dataframe
df_ise_trend_rel <- data.frame(
  var = names(ise_trend_rel),
  value = as.numeric(ise_trend_rel))  |>
  dplyr::arrange(desc(value))  |>
  dplyr::mutate(category = dplyr::case_when(
    var %in% c("nb_drought", "bd_drought") ~ "drought",
    var %in% c("nb_ndvi","bd_ndvi")    ~ "NDVI",
    var %in% c("nb_lcst","bd_lcst") ~ "land cover"))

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



# Compare side by side
comparison <- rbind(
  anomaly = ise_rel,
  trend   = ise_trend_rel)
print(round(comparison, 1))

#### LAG

# Step 1 — cross-correlation function for each predictor

par(mfrow = c(2, 3))

pop_anom_clean <- pop_t$anom

for (v in pred_names) {
  ccf(anom_df[[v]], pop_anom_clean, 
      lag.max = 5,
      main = v,
      ylab = "Cross-correlation",
      zero.line = TRUE)
}

# Step 2 — extract the optimal lag for each predictor

best_lag <- sapply(pred_names, function(v) {
  cc <- ccf(anom_df[[v]], pop_anom_clean, 
            lag.max = 5, plot = FALSE)
  # find lag with max absolute correlation (negative lags only)
  neg  <- cc$lag <= 0
  best <- which.max(abs(cc$acf[neg]))
  cc$lag[neg][best]
})

print(best_lag)

# Compute CCF for all predictors and collect results
ccf_results <- lapply(pred_names, function(v) {
  cc <- ccf(anom_df[[v]], pop_anom_clean, lag.max = 5, plot = FALSE)
  data.frame(
    predictor = v,
    lag       = as.numeric(cc$lag),
    acf       = as.numeric(cc$acf)
  )
}) |> dplyr::bind_rows()

# Significance threshold
ci <- qnorm(0.975) / sqrt(length(pop_anom_clean))

ggplot(ccf_results, aes(x = lag, y = acf)) +
  geom_col(aes(fill = acf > 0), width = 0.6, show.legend = FALSE) +
  geom_hline(yintercept = c(-ci, ci), linetype = "dashed", colour = "grey50") +
  geom_hline(yintercept = 0, colour = "black", linewidth = 0.3) +
  scale_fill_manual(values = c("steelblue", "coral")) +
  facet_wrap(~ predictor, ncol = 3) +
  labs(x = "Lag (years)", y = "Cross-correlation",
       title = "Predictor → population lag structure",
       subtitle = "Negative lags = predictor leads population") +
  theme_minimal(base_size = 11)

# Step 3 — create lagged versions of each predictor

lag_predictor <- function(x, lag) {
  # lag > 0 means we shift x forward (predictor leads population)
  if (lag == 0) return(x)
  c(rep(NA, abs(lag)), x[1:(length(x) - abs(lag))])
}

# Build a new dataframe with each predictor at its optimal lag
anom_lagged <- mapply(function(v, lag) {
  lag_predictor(anom_df[[v]], abs(lag))}, 
  pred_names, best_lag, SIMPLIFY = FALSE)

anom_lagged_df <- as.data.frame(anom_lagged)
names(anom_lagged_df) <- paste0(pred_names, "_lag", abs(best_lag))
anom_lagged_df$pop <- pop_anom_clean

# Drop NAs introduced by lagging
anom_lagged_df <- na.omit(anom_lagged_df)

# Step 4 — refit model with lagged predictors

full_lagged_anom <- lm(pop ~ ., data = anom_lagged_df, na.action = na.fail)
all_lagged_anom  <- MuMIn::dredge(full_lagged_anom)
MuMIn::sw(all_lagged_anom)
summary(full_lagged_anom)
summary(full_model_anoms)

# And recalculate ISE with lagged betas
betas_lagged <- coef(full_lagged_anom)[-1]
ise_lagged <- sapply(names(anom_lagged_df)[-ncol(anom_lagged_df)], function(v) {
  sum((betas_lagged[v] * anom_lagged_df[[v]])^2, na.rm = TRUE)
})
ise_lagged_rel <- ise_lagged / sum(ise_lagged) * 100
sort(ise_lagged_rel, decreasing = TRUE)

# Step 5 — compare lagged vs unlagged model fit

AIC(full_model_anoms, full_lagged_anom)


# Test just lag 0 vs lag 1 for all predictors simultaneously
anom_lag1_df <- as.data.frame(
  sapply(pred_names, function(v) lag_predictor(anom_df[[v]], 1))
)
names(anom_lag1_df) <- paste0(pred_names, "_lag1")

# Combine lag0 and lag1 versions and let model selection choose
combined_df <- cbind(anom_df[pred_names], anom_lag1_df)
combined_df$pop <- pop_anom_clean
combined_df <- na.omit(combined_df)

full_combined <- lm(pop ~ ., data = combined_df, na.action = na.fail)
all_combined  <- MuMIn::dredge(full_combined)
MuMIn::sw(all_combined)

# ISE comparison plot — trend vs anomaly:
ise_df <- data.frame(
  predictor    = rep(pred_names, 2),
  component    = rep(c("Interannual anomaly", "Long-term trend"), 
                     each = length(pred_names)),
  ise_relative = c(ise_anom_rel, ise_trend_rel)) |>
  dplyr::mutate(
    season = case_when(
      grepl("_b$",  predictor) ~ "Breeding",
      grepl("_nb$", predictor) ~ "Non-breeding"),
    variable = gsub("_b$|_nb$", "", predictor))

ggplot(ise_df, aes(x = reorder(predictor, ise_relative), 
                   y = ise_relative,
                   fill = variable, alpha = season)) +
  geom_col() +
  scale_alpha_manual(values = c("Breeding" = 1, "Non-breeding" = 0.5)) +
  scale_fill_manual(values = c("drought" = "steelblue",
                                "lc"      = "coral",
                                "ndvi"    = "seagreen")) +
  coord_flip() +
  facet_wrap(~ component) +
  labs(x = NULL, y = "Relative contribution (%)",
       title = "Integrated squared effect by predictor",
       fill = "Variable", alpha = "Season") +
  theme_minimal(base_size = 11)

# Model random effects — check species variation:

model_trend_rd <- lme4::lmer(pop ~ nb_drought + bd_drought + 
                           nb_lcst + bd_lcst + 
                           nb_ndvi + bd_ndvi +
                           (1 | sp),   # random intercept per species
                      data = trends_df,
                      REML = FALSE,         # needed for AIC-based model selection
                      na.action = na.fail)

all_models <- MuMIn::dredge(model_trend_rd)
MuMIn::sw(model_trend_rd)

ranef_df <- as.data.frame(lme4::ranef(model_trend_rd)$sp) |>
  tibble::rownames_to_column("species") |>
  dplyr::rename(intercept = `(Intercept)`)

ggplot(ranef_df, aes(x = reorder(species, intercept), y = intercept)) +
  geom_point(size = 3, colour = "steelblue") +
  geom_errorbar(aes(ymin = intercept - 1.96 * attr(lme4::ranef(model_trend_rd)$sp, "postVar")[1,1,]^0.5,
                    ymax = intercept + 1.96 * attr(lme4::ranef(model_trend_rd)$sp, "postVar")[1,1,]^0.5),
                width = 0.2, colour = "grey50") +
  geom_hline(yintercept = 0, linetype = "dashed") +
  coord_flip() +
  labs(x = NULL, y = "Random intercept",
       title = "Species-level random effects",
       subtitle = "Deviation from mean population level") +
  theme_minimal(base_size = 11)
