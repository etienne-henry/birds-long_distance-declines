{
  library(magrittr)
  library(dplyr)
  library(purrr)
  library(forcats)
  library(tidyr)
  library(modelr)
  library(ggdist)
  library(tidybayes)
  library(ggplot2)
  library(cowplot)
  library(corrplot)
  library(openxlsx)
  library(rstan)
  library(brms)
  library(projpred)
  library(ggrepel)
  library(RColorBrewer)
  library(gganimate)
  library(posterior)
  library(distributional)
  library("projpred")
  library("aida")
  library(priorsense)
  library(lme4)
  library(mice)
  library(ggridges)
  library("xlsx")
  library(plsRglm)
  
  theme_set(theme_tidybayes() + panel_border())
  
  rstan_options(auto_write = TRUE)
  options(mc.cores = parallel::detectCores())
  
}

predictors_brms <- c("b_BD_scPDSI_minmax",
                     "b_BD_NDVI_minmax",
                     "b_BD_hfp_mean",
                     #"b_BD_tree_minmax",
                     "b_BD_LCST_minmax",
                     #"b_BD_pest_minmax",
                     #"b_BD_fert_minmax",
                     
                     "b_AM_NDVI_minmax",
                     "b_AM_hfp_mean",
                     "b_AM_hunt",
                     
                     "b_SM_NDVI_minmax","b_SM_hfp_mean",
                     "b_SM_hunt",
                     
                     "b_NB_scPDSI_minmax",
                     "b_NB_NDVI_minmax",
                     "b_NB_hfp_mean",
                     #"b_NB_tree_minmax",
                     "b_NB_LCST_minmax",
                     
                     "b_med_dist",
                     "b_Intercept")


{
  df_all <- read.csv("./processed_data/df_all_new.csv")
  
  df_all$mass <- log(df_all$mass)
  
  df_all$n_id_all <- as.character(df_all$n_id_all)
  df_all$n_id_aut <- as.character(df_all$n_id_aut)
  df_all$n_id_spr <- as.character(df_all$n_id_spr)
  df_all$n_id_wint <- as.character(df_all$n_id_wint)
  
  df_all$med_dist <- log(df_all$med_dist)
  
  center_scale <- function(x) {
    (x - mean(x,na.rm=T))/sd(x,na.rm=T)
  }
  
  df_all <- df_all |>
    mutate(trend = as.character(short_trend)) |>
    filter(trend != "Unknown") |>
    select(-short_trend) |>
    rename(fam =family)

  df_all <- df_all |> 
    mutate_if(is.numeric, list(center_scale)) |>
    mutate(trend = ifelse(trend == "Decreasing", 0, 1)) #|>
    #mutate(group = ifelse(group == "landbirds", "landbirds", "others"))
  
  
  df_all$n_id_all <- as.numeric(df_all$n_id_all)
  df_all$n_id_aut <- as.numeric(df_all$n_id_aut)
  df_all$n_id_spr <- as.numeric(df_all$n_id_spr)
  df_all$n_id_wint <- as.numeric(df_all$n_id_wint)
  
  df_x <- df_all |> 
    na.omit() |>
    dplyr::filter(n_id_all > 2)  #|> 
    #filter(n_id_aut > 2)  |> 
    #filter(n_id_spr > 2) |> 
    #filter(n_id_wint > 2)
}


# correlation ----


df_corr <- df_x |>
  #select(-trend_pecbms) |>
  dplyr::select_if(is.numeric) 

pred_all <- c("med_dist",
              
              "NB_LCST_minmax","NB_tree_minmax","NB_tree_mean",
              "NB_NDVI_minmax","NB_rain_minmax","NB_scPDSI_minmax",
              "NB_hfp_mean","NB_hunt","NB_fert_minmax","NB_pest_minmax","NB_fert_mean","NB_pest_mean",
              
              "AM_NTL_minmax","AM_NTL_mean","AM_hfp_mean","AM_hunt","AM_power",
              "AM_NDVI_minmax","AM_rain_minmax","AM_scPDSI_minmax",
              
              "SM_NDVI_minmax","SM_rain_minmax","SM_scPDSI_minmax",
              "SM_NTL_minmax","SM_NTL_mean","SM_hfp_2000max","SM_hfp_mean","SM_hunt", "SM_power",
              
              "BD_LCST_minmax","BD_tree_minmax","BD_tree_mean",
              "BD_NDVI_minmax","BD_scPDSI_minmax","BD_rain_minmax",
              "BD_hfp_mean","BD_hunt","BD_power","BD_fert_minmax", "BD_pest_minmax", "BD_fert_mean", "BD_pest_mean")

df_corr <- df_corr[,pred_all]

p1 <- { # Prepare the Corrplot 
  corrplot::corrplot(cor(df_corr),  method = 'square', type = 'lower', diag = FALSE) 
  ;
  # Call the recordPlot() function to record the plot
  recordPlot()
}

corrplot::corrplot(cor(df_corr),  method = 'number', type = 'lower', diag = FALSE,
                   mar = c(0,0,1,0), 
                   number.cex = 0.5, 
                   number.digits = 2)



ggsave(plot=replayPlot(p1), 
       filename= "./plots/res_models/cor_plot.png",
       height = 240,
       width = 150,  
       unit = "mm",
       dpi = 500)


M<-data.frame(cor(df_corr))
names <- colnames(M)
df <- cbind(names, M)

write.xlsx(df, './processed_data/corr_var_6monthsrain.xlsx')


# models ----

# Run the model 

fit_prior_N005lcst <- brms::brm(trend ~ (1 | group)  + med_dist + 
                                  NB_LCST_minmax + #NB_tree_minmax + 
                                  NB_NDVI_minmax + 
                                  NB_scPDSI_minmax + NB_hfp_mean + 
                                  AM_hfp_mean + AM_hunt + AM_NDVI_minmax +
                                  SM_hfp_mean + SM_hunt + SM_NDVI_minmax +
                                  BD_LCST_minmax + #BD_tree_minmax + 
                                  BD_NDVI_minmax + 
                                  #BD_pest_minmax+
                                  #BD_fert_minmax+
                                  BD_scPDSI_minmax + BD_hfp_mean,
                                data = df_x, 
                                family = bernoulli(link = "logit"),
                                prior =  c(prior(normal(0, 0.5), "b"), # set normal prior on regression coefficients (mean of 0, sd of 0.5)
                                           prior(normal(0, 0.5), "Intercept")), # set normal prior on intercept (mean of 0, sd of 0.5)
                                chains = 4, # nb of chains
                                iter = 20000, # nb of iterations, including burnin
                                warmup = 10000, # burnin
                                thin = 1)



write.csv(x = posterior, file= "./processed_data/60_modelling/brms_priorbnormal005_results_4chain_20000iter_10000warmup_1thin.csv", row.names = F)

# Parameter significance & effect sizes 
#  Graphical PPC: Compare simulated data from the posterior to observed data  

brms::pp_check(fit_prior_N005lcst)

# CI 

# Credible interval: Equal-Tailed Interval 95% & 80%

res_ETI_95 <- as.data.frame(bayestestR::eti(fit_prior_N005lcst, ci = 0.95)) |>
  dplyr::mutate(CI_95 = paste(round(CI_low,2),round(CI_high,2),sep=";")) |>
  dplyr::mutate(CI_95 = paste("[",CI_95,"]",sep="")) |>
  dplyr::select(Parameter, CI_95)

res_ETI_80 <- as.data.frame(bayestestR::eti(fit_prior_N005lcst, ci = 0.80)) |>
  dplyr::mutate(CI_80 = paste(round(CI_low,2),round(CI_high,2),sep=";")) |>
  dplyr::mutate(CI_80 = paste("[",CI_80,"]",sep="")) |>
  dplyr::select(Parameter, CI_80)

# ROPE

res_rope <- as.data.frame(bayestestR::rope(fit_prior_N005lcst,range = c(-0.1, 0.1), ci = 0.95)) |>
  dplyr::mutate(ROPE_Percentage = round(ROPE_Percentage,3)) |>
  dplyr::select(Parameter, ROPE_Percentage)


# p direction

res_pdirection <- as.data.frame(bayestestR::p_direction(posterior, null = 0)) |>
  dplyr::filter(Parameter %in% predictors_brms) |>
  dplyr::mutate(pd = round(pd,3))

# Bayesian factor

res_BF <- as.data.frame(bayestestR::bayesfactor_parameters(fit_prior_N005lcst, null = 0)) |>
  dplyr::filter(Parameter %in% predictors_brms) |>
  dplyr::mutate(BF = round(exp(log_BF),3)) |>
  dplyr::select(Parameter, BF) 
  

res_df <- purrr::reduce(list(res_ETI_95, res_ETI_80, res_rope,res_pdirection,res_BF), dplyr::left_join, by = 'Parameter')


write.xlsx(x = res_df, file= "./processed_data/60_modelling/table_result_4chain_20000iter_10000warmup_1thin.xlsx", rowNames = F)



