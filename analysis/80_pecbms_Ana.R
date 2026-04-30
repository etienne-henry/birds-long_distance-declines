source("analysis/61_pecbms_compilation.R")


df_flt <- df |> 
  tidyr::drop_na() |>
  dplyr::filter(!grepl("Cic_cic",population) & !grepl("Cir_aer",population)) |>
  dplyr::filter(population != "Acr_pal_LTU", population != "Hir_rus_LTU") |>
  dplyr::filter(!(population == "Lan_col_GRC" & year == 2017)) |>
  dplyr::filter(!(population == "Upu_epo_CZE" & year == 1992)) |>
  dplyr::filter(!(population == "Upu_epo_CZE" & year == 1998)) 

pop <- c("Emb_hor_SWE","Cuc_can_FRA", "Lus_meg_BGR")


df_pop <- df_flt |>
  dplyr::filter(population %in% pop)

y_index <- range(df_pop$index, na.rm = TRUE)



#### Plot

years <- df_pop$year
breaks_x <- unique(c(
  min(years, na.rm = TRUE),
  seq(
    from = ceiling(min(years, na.rm = TRUE) / 5) * 5,
    to   = floor(max(years, na.rm = TRUE) / 5) * 5,
    by = 5),
  max(years, na.rm = TRUE)))

title_name <- paste(pop, "LM")

ggplot(df_pop, aes(x = time_scaled, y = index, colour = population)) +
    geom_point() +
    geom_hline(yintercept=0, linetype="dashed", color = "grey20")+
    geom_smooth(method='lm', formula= y~x, se = FALSE)+
    theme_minimal() +
    theme(axis.text.x = element_text(angle = 45, hjust = 1),
      plot.title = element_text(hjust = 0.5))


slopes <- df_flt |>
  dplyr::group_by(group, fam, sp, population) |>
  dplyr::summarise(
    slope_index = coef(lm(index ~ year))[2],
    slope_nb_lcst = coef(lm(nb_lcst ~ year))[2],
    slope_bd_lcst = coef(lm(bd_lcst ~ year))[2],
    slope_nb_ndvi = coef(lm(nb_ndvi ~ year))[2],
    slope_bd_ndvi = coef(lm(bd_ndvi ~ year))[2],
    slope_nb_drought = coef(lm(nb_drought ~ year))[2],
    slope_bd_drought = coef(lm(bd_drought ~ year))[2],
    .groups = "drop") |>
  dplyr::mutate(
    slope_index = slope_index / max(abs(slope_index),na.rm = TRUE),
    slope_nb_lcst = slope_nb_lcst / max(abs(slope_nb_lcst),na.rm = TRUE),
    slope_bd_lcst = slope_bd_lcst / max(abs(slope_bd_lcst),na.rm = TRUE),
    slope_nb_ndvi = slope_nb_ndvi / max(abs(slope_nb_ndvi),na.rm = TRUE),
    slope_bd_ndvi = slope_bd_ndvi / max(abs(slope_bd_ndvi),na.rm = TRUE),
    slope_nb_drought = slope_nb_drought / max(abs(slope_nb_drought),na.rm = TRUE),
    slope_bd_drought = slope_bd_drought / max(abs(slope_bd_drought),na.rm = TRUE))


pop <- "Upu_epo_CZE"


# Create normalized fitted lines
lines_norm <- slopes |>
  dplyr::filter(population == pop) |>
  tidyr::crossing(time_scaled = seq(0, 1, length.out = 100)) |>
  dplyr::mutate(index_sc = slope_index * time_scaled,
                nb_lcst_sc = slope_nb_lcst * time_scaled,
                bd_lcst_sc = slope_bd_lcst * time_scaled,
                nb_ndvi_sc = slope_nb_ndvi * time_scaled,
                bd_ndvi_sc = slope_bd_ndvi * time_scaled,
                nb_drought_sc = slope_nb_drought * time_scaled,
                bd_drought_sc = slope_bd_drought * time_scaled)

lines_long <- lines_norm |>
  tidyr::pivot_longer(
    cols = ends_with("_sc"),
    names_to = "variable",
    values_to = "value")  |>
   dplyr::mutate(
    variable = gsub("_sc", "", variable),
    type = dplyr::case_when(
      variable == "index" ~ "index",
        grepl("lcst", variable) ~ "lcst",
        grepl("ndvi", variable) ~ "ndvi",
        grepl("drought", variable) ~ "drought"),
    subtype = dplyr::case_when(
      variable == "index" ~ "index",
        grepl("^nb_", variable) ~ "nb",
        grepl("^bd_", variable) ~ "bd"))

lines_long_flt <- lines_long |>
  dplyr::filter(variable == "index" | 
                variable == "bd_lcst"| 
                variable == "bd_drought"|
                variable == "nb_ndvi")

ggplot(dplyr::filter(lines_long, type != "index"), aes(x = time_scaled, y = value,
                       color = type, linetype = subtype)) +
  geom_hline(yintercept = 0, color = "grey50") +
  geom_line(linewidth = 1.2) +
  geom_line(data = dplyr::filter(lines_long, type == "index"),linetype = "solid",
          linewidth = 1.5, color = "red")+
  scale_x_continuous(limits = c(0, 1), breaks = c(0, 0.5, 1)) +
  scale_y_continuous(limits = c(-1, 1), breaks = seq(-1, 1, 0.5)) +
  labs(
    title = pop, 
    x = "std time",
    y = "trend",
    color = "predictor",
    linetype = "type") +
  scale_color_manual(values = c(
    index = "black",
    lcst = "#E69F00",     # orange
    ndvi = "#009E73",     # green
    drought = "#0072B2" ))+
  theme_minimal()



alpha1 <- (atan(unique(lines_long_flt$slope_bd_drought)) * 180)/ pi
alpha2 <- (atan(unique(lines_long_flt$slope_bd_lcst))* 180)/ pi

alpha1 <- 45
alpha2 <- 0.11


S <- (alpha1 * alpha2) / (max(abs(alpha1), abs(alpha2),na.rm =T)-min(abs(alpha1), abs(alpha2), na.rm =T) )
S

a <- 1
b <- 1

S <- sign(a * b) * sqrt(abs(a * b))
S


slopes_r <- slopes |>
  dplyr::mutate(r_nb_lcst    = sign(slope_index * slope_nb_lcst) * sqrt(abs(slope_index * slope_nb_lcst)),
                r_bd_lcst    = sign(slope_index * slope_bd_lcst) * sqrt(abs(slope_index * slope_bd_lcst)),
                r_nb_ndvi    = sign(slope_index * slope_nb_ndvi) * sqrt(abs(slope_index * slope_nb_ndvi)),
                r_bd_ndvi    = sign(slope_index * slope_bd_ndvi) * sqrt(abs(slope_index * slope_bd_ndvi)),
                r_nb_drought = sign(slope_index * slope_nb_drought) * sqrt(abs(slope_index * slope_nb_drought)),
                r_bd_drought = sign(slope_index * slope_bd_drought) * sqrt(abs(slope_index * slope_bd_drought)))


df_heat <- slopes_r |>
  tidyr::pivot_longer(
    cols = c(r_nb_lcst, r_bd_lcst, r_nb_ndvi, r_bd_ndvi, r_nb_drought, r_bd_drought),
    names_to = "predictor",
    values_to = "r") |>
  dplyr::mutate(
    predictor = factor(
      predictor,
      levels = c(
        "r_nb_lcst", "r_bd_lcst",
        "r_nb_ndvi", "r_bd_ndvi",
        "r_nb_drought", "r_bd_drought"),
      labels = c(
        "NB LCST", "BD LCST",
        "NB NDVI", "BD NDVI",
        "NB drought", "BD drought")))

ggplot(df_heat, aes(x = predictor, y = population, fill = r)) +
  geom_tile(color = "white", linewidth = 0.2) +
  scale_fill_gradient2(
    low = "#582E8B",
    mid = "white",
    high = "#BA5F08",
    midpoint = 0,
    limits = c(-1, 1),
    name = "trends relation") +
  labs(
    x = "predictor",
    y = "population") +
  theme_minimal() +
  theme(
    #axis.text.x = element_text(angle = 45, hjust = 1),
    panel.grid = element_blank())


# Model ---- 

model_trend <- lmerTest::lmer(log(slopes_r$slope_index+1) ~ 
                           slope_nb_drought + slope_bd_drought + 
                           slope_nb_lcst + slope_bd_lcst + 
                           slope_nb_ndvi + slope_bd_ndvi +
                           (1 | sp),
                      data = slopes_r,
                      REML = FALSE,         # needed for AIC-based model selection
                      na.action = na.fail)

lme4::fixef(model_trend)

hist(log(slopes_r$slope_index+1))
summary(model_trend2)
plot(model_trend) 
qqnorm(resid(model_trend))

anova(model_trend, model_trend2)
AIC(model_trend, model_trend2)

# All subsets selection
all_models_trend <- MuMIn::dredge(model_trend)
print(all_models_trend)           # ranked by AICc
MuMIn::sw(all_models_trend)      # relative importance of each predictor

a <- coef(model_trend)

betas_trend <- lme4::fixef(model_trend)[-1]

pred_names <- c("slope_nb_drought", "slope_bd_drought",
                     "slope_nb_lcst", "slope_bd_lcst", 
                     "slope_nb_ndvi", "slope_bd_ndvi")

ise_trend <- sapply(pred_names, function(v) {
  sum((betas_trend[v] * slopes_r[[v]])^2, na.rm = TRUE)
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


df_one_pop <- df_flt |> dplyr::filter(population == "Emb_hor_SWE")    

model <- lm(scale(index) ~ splines::ns(scale(nb_lcst), df = 3), data = df_one_pop)
summary(model)
plot(model)


slopes2 <- df_flt |>
  dplyr::group_by(group, fam, sp, population) |>
  dplyr::summarise(
    slope_nb_lcst      = coef(list(lm(scale(index) ~ scale(nb_lcst)))[[1]])[2],
    p_value_nb_lcst    = summary(list(lm(scale(index) ~ scale(nb_lcst)))[[1]])$coefficients[2, 4],
    slope_nb_ndvi      = coef(list(lm(scale(index) ~ scale(nb_ndvi)))[[1]])[2],
    p_value_nb_ndvi    = summary(list(lm(scale(index) ~ scale(nb_ndvi)))[[1]])$coefficients[2, 4],
    slope_bd_lcst      = coef(list(lm(scale(index) ~ scale(bd_lcst)))[[1]])[2],
    p_value_bd_lcst    = summary(list(lm(scale(index) ~ scale(bd_lcst)))[[1]])$coefficients[2, 4],
    slope_bd_ndvi      = coef(list(lm(scale(index) ~ scale(bd_ndvi)))[[1]])[2],
    p_value_bd_ndvi    = summary(list(lm(scale(index) ~ scale(bd_ndvi)))[[1]])$coefficients[2, 4],
    slope_bd_drought   = coef(list(lm(scale(index) ~ scale(bd_drought)))[[1]])[2],
    p_value_bd_drought = summary(list(lm(scale(index) ~ scale(bd_drought)))[[1]])$coefficients[2, 4],
    slope_nb_drought   = coef(list(lm(scale(index) ~ scale(nb_drought)))[[1]])[2],
    p_value_nb_drought = summary(list(lm(scale(index) ~ scale(nb_drought)))[[1]])$coefficients[2, 4],
    .groups = "drop"
  )

df_long <- slopes2 |>
  tidyr::pivot_longer(
    cols = -population,
    names_to = c(".value", "predictor"),
    names_pattern = "(slope|p_value)_(.*)") |> 
    dplyr::mutate(
      signif = dplyr::case_when(
        p_value < 0.001 ~ "***",
        p_value < 0.01  ~ "**",
        p_value < 0.05  ~ "*",
        TRUE ~ "")) |> 
  tidyr::drop_na()
df_long$predictor <- factor(df_long$predictor,
  levels = c(
    "nb_lcst", "bd_lcst",
    "nb_ndvi", "bd_ndvi",
    "nb_drought", "bd_drought")) 

ggplot(df_long, aes(x = predictor, y = population, fill = slope)) +
  geom_tile(color = "white", linewidth = 0.2) +

  geom_text(aes(label = signif), size = 5, color = "black") +

  scale_fill_gradient2(
    low = "purple",
    mid = "white",
    high = "green",
    midpoint = 0,
    limits = c(-1, 1),
    name = "Slope"
  ) +

  labs(
    x = "Predictor",
    y = "Population"
  ) +

  theme_minimal() +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1),
    panel.grid = element_blank()
  )

ggplot(df_one_pop, aes(nb_lcst, index)) +
  geom_point() +
  geom_smooth(method = "loess")


#
#  Step 2 — Test co-trending (your Q1), → detrended regression ----
df_detrended <- df_pop |>
  dplyr::group_by(population) |>
  dplyr::mutate(
    index_res = resid(lm(index ~ year)),
    nb_lcst_res = resid(lm(nb_lcst ~ year)))

lm(index_res ~ nb_lcst_res, data = df_detrended)


# Step 3 — Test causality (your Q2) ----
# → difference series + Granger test
# ≥ 20–30 observations minimum

df_one <- df_flt |> dplyr::filter(population == "Emb_hor_SWE")

df_one <- df_one |>
  dplyr::mutate(
    d_index = diff(index),
    d_nb_lcst = diff(bd_lcst))

d_index <- diff(df_one$index)
d_bd_lcst <- diff(df_one$bd_lcst)
lmtest::grangertest(df_one$index ~ df_one$bd_lcst, order = 2)


#####

slopes <- df_flt |>
  dplyr::group_by(group, fam, sp, population) |>
  dplyr::summarise(
    slope_index = coef(lm(scale(index) ~ year))[2],
    slope_nb_lcst = coef(lm(scale(nb_lcst) ~ year))[2],
    slope_bd_lcst = coef(lm(scale(bd_lcst) ~ year))[2],
    slope_nb_ndvi = coef(lm(scale(nb_ndvi) ~ year))[2],
    slope_bd_ndvi = coef(lm(scale(bd_ndvi) ~ year))[2],
    slope_nb_drought = coef(lm(scale(nb_drought) ~ year))[2],
    slope_bd_drought = coef(lm(scale(bd_drought) ~ year))[2],
    .groups = "drop")

cv.modpls<-plsRglm::cv.plsRglm( slope_index ~ slope_nb_drought + slope_bd_drought + 
                           slope_nb_lcst + slope_bd_lcst + 
                           slope_nb_ndvi + slope_bd_ndvi,data=slopes)



formula_pecbms <- formula("slope_index ~ slope_nb_drought + slope_bd_drought + 
                           slope_nb_lcst + slope_bd_lcst + 
                           slope_nb_ndvi + slope_bd_ndvi")


cv.modpls<-plsRglm::cv.plsRglm(formula_pecbms,data=slopes,nt=6,K=6)

res.cv.modpls<-cvtable(summary(cv.modpls))

plot(res.cv.modpls)

res6<-plsRglm::plsR(formula_pecbms,data=slopes, nt=6, pvals.expli=TRUE)
colSums(res6$pvalstep)
res6$InfCrit

modpls2 <- plsRglm::plsR(formula_pecbms,data=slopes,6,sparse=TRUE)

bootYX1=plsRglm::bootpls(res6,R=1000,verbose=FALSE)

plsRglm::boxplots.bootpls(bootYX1,indice=2:7)

temp.ci=plsRglm::confints.bootpls(bootYX1,indice=2:7)
plsRglm::plots.confints.bootpls(temp.ci,typeIC="BCa",colIC=c("blue","blue","blue","blue"), legendpos ="topright")

biplot(res6$tt,res6$pp)
plot(bootYX1,index=2,jack=TRUE)
car::dataEllipse(bootYX1$t[,2], bootYX1$t[,3], cex=.3, levels=c(.5, .95, .99), robust=T, xlab="X2", ylab="X3")


bootYT1=plsRglm::bootpls(res6,typeboot="fmodel_np",R=1000)
plsRglm::boxplots.bootpls(bootYT1,indices=2:7)
