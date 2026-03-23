library(dplyr)

fun_ETI95 <- function(x) bayestestR::ci(x,method = "ETI",ci = 0.95)

fun_ETI80 <- function(x) bayestestR::ci(x,method = "ETI",ci = 0.80)


fun_df_results <- function(outcome_model, distri_prior){
  
  posterior <- data.frame(outcome_model)
  
  
  CI_95 <- sapply(posterior,fun_ETI95)
  
  CI_95 <-  as.data.frame(CI_95) %>%
    as.data.frame(.) %>%
    dplyr::mutate(limits = row.names(.)) 
  
  CI_low_df_95 <-  CI_95[c("CI_low"),] |>
    tidyr::pivot_longer(cols= !limits,
                        names_to = "pred", values_to = "CI_low_95") |>
    dplyr::select(-limits)
  
  
  CI_high_df_95 <-  CI_95[c("CI_high"),] |>
    tidyr::pivot_longer(cols= !limits,
                        names_to = "pred", values_to = "CI_high_95") |>
    dplyr::select(-limits)
  
  CI_df_95 <- dplyr::left_join(CI_low_df_95,CI_high_df_95)
  
  ###
  
  CI_80 <- sapply(posterior,fun_ETI80) %>%
    as.data.frame(.) %>%
    dplyr::mutate(limits = row.names(.)) 
  
  CI_low_df_80 <-  CI_80[c("CI_low"),] |>
    tidyr::pivot_longer(cols= !limits,
                        names_to = "pred", values_to = "CI_low_80") |>
    dplyr::select(-limits)
  
  
  CI_high_df_80 <-  CI_80[c("CI_high"),] |>
    tidyr::pivot_longer(cols= !limits,
                        names_to = "pred", values_to = "CI_high_80") |>
    dplyr::select(-limits)
  
  CI_df_80 <- dplyr::left_join(CI_low_df_80,CI_high_df_80)
  
  ## Mean
  
  mean_post <- sapply(posterior,mean)  
  
  mean_post_df <- as.data.frame(mean_post)
  mean_post_df <- mean_post_df |> 
    dplyr::mutate(pred = row.names(mean_post_df)) 
  rownames(mean_post_df) <- NULL
  
  mean_post_df <- mean_post_df |>
    dplyr::select(pred, mean = mean_post)
  
  df_res <- purrr::reduce(list(mean_post_df, CI_df_80, CI_df_95), dplyr::left_join) |>
    dplyr::mutate(prior = as.character(distri_prior))
  
  return(df_res)
  
}


# Data ----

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

# Random ----

## Group ----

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
                                thin = 5)

df_res_N005 <- fun_df_results(fit_prior_N005lcst, "group")

## Sensor ----

fit_prior_sensor <- brms::brm(trend ~ (1 | sensor)  + med_dist + 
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
                                thin = 5)

df_res_sensor <- fun_df_results(fit_prior_sensor, "sensor")

## Species ----

fit_prior_sps <- brms::brm(trend ~ (1 | sps)  + med_dist + 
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
                              thin = 5)

df_res_sps <- fun_df_results(fit_prior_sps, "sps")

## Variable*Group ----

fit_random <- brms::brm(trend ~ med_dist + 
                          med_dist + 
                          NB_LCST_minmax +
                          NB_NDVI_minmax + 
                          NB_scPDSI_minmax + 
                          NB_hfp_mean + 
                          AM_hfp_mean + 
                          AM_hunt + 
                          AM_NDVI_minmax +
                          SM_hfp_mean + 
                          SM_hunt + 
                          SM_NDVI_minmax +
                          BD_LCST_minmax + 
                          BD_NDVI_minmax + 
                          BD_scPDSI_minmax + 
                          BD_hfp_mean + (med_dist +              
                                           NB_LCST_minmax +    
                                           NB_NDVI_minmax + 
                                           NB_scPDSI_minmax + 
                                           NB_hfp_mean +      
                                           AM_hfp_mean + 
                                           AM_hunt + 
                                           AM_NDVI_minmax +
                                           SM_hfp_mean + 
                                           SM_hunt + 
                                           SM_NDVI_minmax +  
                                           BD_LCST_minmax + 
                                           BD_NDVI_minmax + 
                                           BD_scPDSI_minmax + 
                                           BD_hfp_mean | group),
                        data = df_x, 
                        family = bernoulli(link = "logit"),
                        prior =  c(prior(normal(0, 0.5), "b"), 
                                   prior(normal(0, 0.5), "Intercept")),
                        chains = 4, # nb of chains
                        iter = 20000, # nb of iterations, including burnin
                        warmup = 10000, # burnin
                        thin = 5)

loo_random <- loo(fit_random,method = "loo",moment_match = TRUE)


loo_0 <- loo(fit0,method = "loo")
loo_sps <- loo(fit_prior_sps ,method = "loo")
loo_sensor <- loo(fit_prior_sensor,method = "loo")

loo_N005 <- loo(fit_prior_N005lcst,method = "loo")


loo_compare(loo_0, loo_sensor,loo_random, loo_sps,loo_N005) 


## plots ----

df_res_all <- bind_rows(list(df_res_sensor, df_res_N005, df_res_sps))

#list_prior <- c("no_prior","prior_N005","prior_N01", "prior_N0505","prior_N051")

list_sensor <- c("group", "sensor","sps")



{
  # Prior 
  
  df_res_all$prior <- factor(df_res_all$prior,
                             levels = rev(list_sensor))
  
  # Period
  
  df_res_all$period_p <- NA
  
  df_res_all$period_p[grepl("BD", df_res_all$pred)] <- "Breeding"
  df_res_all$period_p[grepl("NB", df_res_all$pred)] <- "Non-Breeding\nstay"
  df_res_all$period_p[grepl("SM", df_res_all$pred)] <- "North\nmigration"
  df_res_all$period_p[grepl("AM", df_res_all$pred)] <- "South\nmigration"
  df_res_all$period_p[grepl("med", df_res_all$pred)] <- "Migration"
  df_res_all$period_p[grepl("Intercept", df_res_all$pred)] <- "Intercept"
  
  df_res_all$period_p <- factor(df_res_all$period_p,
                                levels = c("Intercept","Migration","Non-Breeding\nstay",
                                           "North\nmigration","South\nmigration","Breeding"))
  
  # Group
  df_res_all$group <- NA
  
  df_res_all$group[grepl("landbirds", df_res_all$pred)] <- "Landbirds"
  df_res_all$group[grepl("raptors", df_res_all$pred)] <- "Raptors"
  df_res_all$group[grepl("storks", df_res_all$pred)] <- "Storks"
  df_res_all$group[grepl("b_", df_res_all$pred)] <- "Estimate"
  df_res_all$group[df_res_all$pred == "Intercept"] <- "Estimate"
  
  df_res_all$group <- factor(df_res_all$group, 
                             levels = rev(c("Estimate","Landbirds","Raptors","Storks")))  
  
  # Predictor
  
  df_res_all$predictor <- NA
  
  df_res_all$predictor[grepl("med_dist", df_res_all$pred)] <- "Migration\ndistance"
  df_res_all$predictor[grepl("hunt", df_res_all$pred)] <- "Hunting risk"
  df_res_all$predictor[grepl("scPDSI", df_res_all$pred)] <- "Drought trend"
  df_res_all$predictor[grepl("hfp", df_res_all$pred)] <- "Human footprint"
  df_res_all$predictor[grepl("LCST", df_res_all$pred)] <- "Land cover\nchange"
  #df_res_all$predictor[grepl("tree", df_res_all$pred)] <- "Tree trends"
  df_res_all$predictor[grepl("NDVI", df_res_all$pred)] <- "NDVI trend"
  df_res_all$predictor[grepl("Intercept", df_res_all$pred)] <- "Intercept"
  
  df_res_all$predictor <- factor(df_res_all$predictor,
                                 levels = rev(c("Intercept","Migration\ndistance","Hunting risk","Drought trend","NDVI trend", "Human footprint","Land cover\nchange")))
  
  df_res_all$mean <- as.numeric(df_res_all$mean)
  df_res_all$CI_low_80 <- as.numeric(df_res_all$CI_low_80)
  df_res_all$CI_high_80 <- as.numeric(df_res_all$CI_high_80)
  df_res_all$CI_low_95 <- as.numeric(df_res_all$CI_low_95)
  df_res_all$CI_high_95 <- as.numeric(df_res_all$CI_high_95)
  
  df_res_plot <- df_res_all |>
    dplyr::filter(!is.na(predictor) & predictor != "Intercept")
  
}




p <- ggplot(df_res_plot) + 
  #specify position her
  geom_point(aes(x=mean, y=predictor, color = prior),
             position=position_dodge(width = .8), 
             shape=19, size=2) +
  geom_linerange(aes(y=predictor, x=mean,xmin=CI_low_80, xmax=CI_high_80, color = prior),
                 position=position_dodge(width = .8),
                 linewidth = 1)+
  geom_errorbar(aes(y=predictor, x=mean,xmin = CI_low_95, xmax = CI_high_95,width = 0.15,  color = prior),
                position=position_dodge(width = .8)) + # Add horizontal error bars
  #xlim(-1, 1)+
  coord_cartesian(xlim = c(-2, 2))+
  
  geom_vline(xintercept=0, lty=2) +
  
  facet_grid(vars(period_p), scales = "free"
             , switch = "both", space = "free")+
  labs(x="Effect size")+
  theme_classic()+
  theme(strip.placement = "outside",
        strip.background = element_rect(fill=NA,colour=NA),
        axis.title.y = element_blank(),
        axis.text.y = element_text(face = c(rep('plain',12),rep('bold',4))))+
  scale_color_manual(name = "Random",
                     
                     breaks=c('group','sensor',"sps"),
                     values = c("group" =  alpha(c("#1b9e77"), 1),
                                "sensor" =  alpha(c("#d95f02"), 1),
                                "sps" =  alpha(c("#7570b3"), 1)
                     ),
                     
                     labels = c("Group", 
                                "Sensor",
                                "Species"
                     )
  )

p
ggsave(plot=p, 
       filename= "./plots/res_models/prior_sens_4chain_20000iter_10000warmup_5thin.png",
       height = 240,
       width = 150,  
       unit = "mm",
       dpi = 500)




# Prior ---- 

## Nul models ----

fit0 <- brms::brm(trend ~ (1|group),
                  data = df_x, 
                  family = bernoulli(link = "logit"),
                  #prior = prior(normal(0, 0.5), class = "b"),
                  chains = 4, # nb of chains
                  iter = 20000, # nb of iterations, including burnin
                  warmup = 10000, # burnin
                  thin = 5)


fit_prior_nomignoclim_intergroup <- brms::brm(trend ~ (1 | group) +
                                  NB_LCST_minmax +  
                                  NB_hfp_mean*group + 
                                  NB_NDVI_minmax +
                                  BD_LCST_minmax + 
                                  BD_NDVI_minmax + 
                                  BD_scPDSI_minmax + 
                                  BD_hfp_mean,
                                data = df_x, 
                                family = bernoulli(link = "logit"),
                                prior =  c(prior(normal(0, 0.5), "b"), # set normal prior on regression coefficients (mean of 0, sd of 0.5)
                                           prior(normal(0, 0.5), "Intercept")), # set normal prior on intercept (mean of 0, sd of 0.5)
                                chains = 4, # nb of chains
                                iter = 20000, # nb of iterations, including burnin
                                warmup = 10000, # burnin
                                thin = 5)


## no prior ----


fit_prior_noprior <- brms::brm(trend ~ (1 | group)  + med_dist + 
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
                                chains = 4, # nb of chains
                                iter = 20000, # nb of iterations, including burnin
                                warmup = 10000, # burnin
                                thin = 5)



df_res_noprior <- fun_df_results(fit_prior_noprior, "no_prior")


## prior NORMAL 0 05 ----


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
                                thin = 5)





df_res_N005 <- fun_df_results(fit_prior_N005lcst, "prior_N005")



## prior NORMAL 0 1 ----


fit_prior_N01  <- brms::brm(trend ~ (1 | group)  + med_dist + 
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
                                prior =  c(prior(normal(0, 1), "b"), # set normal prior on regression coefficients (mean of 0, sd of 0.5)
                                           prior(normal(0, 1), "Intercept")), # set normal prior on intercept (mean of 0, sd of 0.5)
                                chains = 4, # nb of chains
                                iter = 20000, # nb of iterations, including burnin
                                warmup = 10000, # burnin
                                thin = 5)


df_res_N01 <- fun_df_results(fit_prior_N01, "prior_N01")


## prior NORMAL 0 10 ----


fit_prior_N010  <- brms::brm(trend ~ (1 | group)  + med_dist + 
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
                            prior =  c(prior(normal(0, 10), "b"), # set normal prior on regression coefficients (mean of 0, sd of 0.5)
                                       prior(normal(0, 10), "Intercept")), # set normal prior on intercept (mean of 0, sd of 0.5)
                            chains = 4, # nb of chains
                            iter = 20000, # nb of iterations, including burnin
                            warmup = 10000, # burnin
                            thin = 5)


df_res_N010 <- fun_df_results(fit_prior_N010, "prior_N010")




## prior NORMAL 0.5 0.5 ----


fit_prior_N0505 <- brms::brm(trend ~ (1 | group) + med_dist + 
                               NB_LCST_minmax  + NB_scPDSI_minmax + 
                               NB_NDVI_minmax + NB_hfp_mean + 
                               
                               AM_hfp_mean + AM_hunt + AM_NDVI_minmax +
                               
                               SM_NDVI_minmax + SM_hfp_mean + SM_hunt +
                               
                               BD_LCST_minmax + BD_NDVI_minmax + 
                               BD_scPDSI_minmax + BD_hfp_mean,
                             data = df_x, 
                             family = bernoulli(link = "logit"),
                             prior =  c(prior(normal(0, 0.5), "Intercept"),
                                        prior(normal(-0.5, 0.5), class = "b", coef = "med_dist"), # set normal prior on regression coefficients (mean of 0, sd of 0.5)
                                        prior(normal(0.5, 0.5), class = "b", coef = "NB_LCST_minmax"), 
                                        #prior(normal(0.5, 0.5), class = "b", coef = "NB_tree_minmax"),
                                        prior(normal(0.5, 0.5), class = "b", coef = "NB_NDVI_minmax"), 
                                        prior(normal(0.5, 0.5), class = "b", coef = "NB_scPDSI_minmax"),
                                        prior(normal(-0.5, 0.5), class = "b", coef = "NB_hfp_mean"),
                                        prior(normal(-0.5, 0.5), class = "b", coef = "AM_hfp_mean"),
                                        prior(normal(-0.5, 0.5), class = "b", coef = "AM_hunt"),
                                        prior(normal(0.5, 0.5), class = "b", coef = "AM_NDVI_minmax"),
                                        prior(normal(0.5, 0.5), class = "b", coef = "SM_NDVI_minmax"),
                                        prior(normal(-0.5, 0.5), class = "b", coef = "SM_hfp_mean"),
                                        prior(normal(-0.5, 0.5), class = "b", coef = "SM_hunt"),
                                        prior(normal(0.5, 0.5), class = "b", coef = "BD_LCST_minmax"),
                                        #prior(normal(0.5, 0.5), class = "b", coef = "BD_tree_minmax"),
                                        prior(normal(0.5, 0.5), class = "b", coef = "BD_NDVI_minmax"),
                                        prior(normal(0.5, 0.5), class = "b", coef = "BD_scPDSI_minmax"),
                                        prior(normal(-0.5, 0.5), class = "b", coef = "BD_hfp_mean")), # set normal prior on intercept (mean of 0, sd of 0.5)
                             chains = 4, # nb of chains
                             iter = 20000, # nb of iterations, including burnin
                             warmup = 10000, # burnin
                             #save_all_pars = TRUE,
                             thin = 5)


df_res_N0505 <- fun_df_results(fit_prior_N0505, "prior_N0505")



loo_0 <- loo(fit0,method = "loo")
loo_nomig <- loo(fit_prior_nomignoclim_intergroup ,method = "loo")
#loo_nomignoclimate <- loo(fit_prior_nomignoclim,method = "loo")
#loo_00 <- loo(fit00,method = "loo")
loo_np <- loo(fit_prior_noprior,method = "loo")
#loo_N005tree <- loo(fit_prior_N005tree,method = "loo")

loo_N005 <- loo(fit_prior_N005lcst,method = "loo")
loo_N01 <- loo(fit_prior_N01,method = "loo")
loo_N010 <- loo(fit_prior_N010,method = "loo")

loo_0505 <- loo(fit_prior_N0505,method = "loo")
#loo_051 <- loo(fit_prior_N051,method = "loo")
#loo_random <- loo(fit_random,method = "loo")

loo_compare(loo_0, loo_nomig, loo_np,loo_N005,loo_N01,loo_N010,loo_0505) 



## plots ----

df_res_all <- bind_rows(list(df_res_noprior, df_res_N005, df_res_N01, df_res_N010,df_res_N0505))

list_prior <- c("no_prior","prior_N005","prior_N01", "prior_N010", "prior_N0505")



{
  # Prior 
  
  df_res_all$prior <- factor(df_res_all$prior,
                                levels = rev(list_prior))
  
  # Period
  
  df_res_all$period_p <- NA
  
  df_res_all$period_p[grepl("BD", df_res_all$pred)] <- "Breeding"
  df_res_all$period_p[grepl("NB", df_res_all$pred)] <- "Non-Breeding\nstay"
  df_res_all$period_p[grepl("SM", df_res_all$pred)] <- "North\nmigration"
  df_res_all$period_p[grepl("AM", df_res_all$pred)] <- "South\nmigration"
  df_res_all$period_p[grepl("med", df_res_all$pred)] <- "Migration"
  df_res_all$period_p[grepl("Intercept", df_res_all$pred)] <- "Intercept"
  
  df_res_all$period_p <- factor(df_res_all$period_p,
                              levels = c("Intercept","Migration","Non-Breeding\nstay",
                                         "North\nmigration","South\nmigration","Breeding"))
  
  # Group
  df_res_all$group <- NA
  
  df_res_all$group[grepl("landbirds", df_res_all$pred)] <- "Landbirds"
  df_res_all$group[grepl("raptors", df_res_all$pred)] <- "Raptors"
  df_res_all$group[grepl("storks", df_res_all$pred)] <- "Storks"
  df_res_all$group[grepl("b_", df_res_all$pred)] <- "Estimate"
  df_res_all$group[df_res_all$pred == "Intercept"] <- "Estimate"
  
  df_res_all$group <- factor(df_res_all$group, 
                           levels = rev(c("Estimate","Landbirds","Raptors","Storks")))  
  
  # Predictor
  
  df_res_all$predictor <- NA
  
  df_res_all$predictor[grepl("med_dist", df_res_all$pred)] <- "Migration\ndistance"
  df_res_all$predictor[grepl("hunt", df_res_all$pred)] <- "Hunting risk"
  df_res_all$predictor[grepl("scPDSI", df_res_all$pred)] <- "Drought trend"
  df_res_all$predictor[grepl("hfp", df_res_all$pred)] <- "Human footprint"
  df_res_all$predictor[grepl("LCST", df_res_all$pred)] <- "Land cover\nchange"
  #df_res_all$predictor[grepl("tree", df_res_all$pred)] <- "Tree trends"
  df_res_all$predictor[grepl("NDVI", df_res_all$pred)] <- "NDVI trend"
  df_res_all$predictor[grepl("Intercept", df_res_all$pred)] <- "Intercept"
  
  df_res_all$predictor <- factor(df_res_all$predictor,
                               levels = rev(c("Intercept","Migration\ndistance","Hunting risk","Drought trend","NDVI trend", "Human footprint","Land cover\nchange")))
  
  df_res_all$mean <- as.numeric(df_res_all$mean)
  df_res_all$CI_low_80 <- as.numeric(df_res_all$CI_low_80)
  df_res_all$CI_high_80 <- as.numeric(df_res_all$CI_high_80)
  df_res_all$CI_low_95 <- as.numeric(df_res_all$CI_low_95)
  df_res_all$CI_high_95 <- as.numeric(df_res_all$CI_high_95)
  
  df_res_plot <- df_res_all |>
    dplyr::filter(!is.na(predictor) & predictor != "Intercept")
  
}




p <- ggplot(df_res_plot) + 
  #specify position her
  geom_point(aes(x=mean, y=predictor, color = prior),
             position=position_dodge(width = .8), 
             shape=19, size=2) +
  geom_linerange(aes(y=predictor, x=mean,xmin=CI_low_80, xmax=CI_high_80, color = prior),
                 position=position_dodge(width = .8),
                 linewidth = 1)+
  geom_errorbar(aes(y=predictor, x=mean,xmin = CI_low_95, xmax = CI_high_95,width = 0.15,  color = prior),
                position=position_dodge(width = .8)) + # Add horizontal error bars
  #xlim(-1, 1)+
  coord_cartesian(xlim = c(-2, 2))+
  
  geom_vline(xintercept=0, lty=2) +
  
  facet_grid(vars(period_p), scales = "free"
             , switch = "both", space = "free")+
  labs(x="Effect size")+
  theme_classic()+
  theme(strip.placement = "outside",
        strip.background = element_rect(fill=NA,colour=NA),
        axis.title.y = element_blank(),
        axis.text.y = element_text(face = c(rep('plain',12),rep('bold',4))))+
  scale_color_manual(name = "Prior",
                     
                     breaks=c('no_prior','prior_N005',"prior_N01", 'prior_N010','prior_N0505'),
                     #breaks=c('no_prior','prior_N005',"prior_N01", 'prior_N0505', 'prior_N051'),
                     
                     values = c("no_prior" =  alpha(c("#1b9e77"), 1),
                                "prior_N005" =  alpha(c("#d95f02"), 1),
                                "prior_N01" =  alpha(c("#7570b3"), 1),
                                "prior_N010" =  alpha(c("#e7298a"),1),
                                "prior_N0505" =  alpha(c("#e6ab02"), 1)
                                ),

                       labels = c("Flat prior", 
                                  expression(italic(N)(0, 0.5)),
                                  expression(italic(N)(0, 1)),
                                  expression(italic(N)(0, 10)),
                                  expression(italic(N)("+/- 0.5",1))
                                  )
                     )

p
ggsave(plot=p, 
       filename= "./plots/res_models/prior_sens_4chain_20000iter_10000warmup_5thin.png",
       height = 240,
       width = 150,  
       unit = "mm",
       dpi = 500)


# Number individuals ----

## n = 3 ----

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
                                thin = 5)

df_res_n3 <- fun_df_results(fit_prior_N005lcst, "n_3")

## n = 2 ----

fit_prior_n2 <- brms::brm(trend ~ (1 | group)  + med_dist + 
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
                                data = df_x2, 
                                family = bernoulli(link = "logit"),
                                prior =  c(prior(normal(0, 0.5), "b"), # set normal prior on regression coefficients (mean of 0, sd of 0.5)
                                           prior(normal(0, 0.5), "Intercept")), # set normal prior on intercept (mean of 0, sd of 0.5)
                                chains = 4, # nb of chains
                                iter = 20000, # nb of iterations, including burnin
                                warmup = 10000, # burnin
                                thin = 5)

df_res_n2 <- fun_df_results(fit_prior_n2, "n_2")


## n = 4 ----

fit_prior_n4 <- brms::brm(trend ~ (1 | group)  + med_dist + 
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
                          data = df_x4, 
                          family = bernoulli(link = "logit"),
                          prior =  c(prior(normal(0, 0.5), "b"), # set normal prior on regression coefficients (mean of 0, sd of 0.5)
                                     prior(normal(0, 0.5), "Intercept")), # set normal prior on intercept (mean of 0, sd of 0.5)
                          chains = 4, # nb of chains
                          iter = 20000, # nb of iterations, including burnin
                          warmup = 10000, # burnin
                          thin = 5)

df_res_n4 <- fun_df_results(fit_prior_n4, "n_4")





df_res_ind <- bind_rows(list(df_res_n2, df_res_n3, df_res_n4))

## plots ----

{
  # Prior 
  
  df_res_ind$prior <- factor(df_res_ind$prior,
                             levels = rev(c("n_2","n_3","n_4")))
  
  # Period
  
  df_res_ind$period_p <- NA
  
  df_res_ind$period_p[grepl("BD", df_res_ind$pred)] <- "Breeding"
  df_res_ind$period_p[grepl("NB", df_res_ind$pred)] <- "Non-Breeding\nstay"
  df_res_ind$period_p[grepl("SM", df_res_ind$pred)] <- "North\nmigration"
  df_res_ind$period_p[grepl("AM", df_res_ind$pred)] <- "South\nmigration"
  df_res_ind$period_p[grepl("med", df_res_ind$pred)] <- "Migration"
  df_res_ind$period_p[grepl("Intercept", df_res_ind$pred)] <- "Intercept"
  
  df_res_ind$period_p <- factor(df_res_ind$period_p,
                                levels = c("Intercept","Migration","Non-Breeding\nstay",
                                           "North\nmigration","South\nmigration","Breeding"))
  
  # Group
  df_res_ind$group <- NA
  
  df_res_ind$group[grepl("landbirds", df_res_ind$pred)] <- "Landbirds"
  df_res_ind$group[grepl("raptors", df_res_ind$pred)] <- "Raptors"
  df_res_ind$group[grepl("storks", df_res_ind$pred)] <- "Storks"
  df_res_ind$group[grepl("b_", df_res_ind$pred)] <- "Estimate"
  df_res_ind$group[df_res_ind$pred == "Intercept"] <- "Estimate"
  
  df_res_ind$group <- factor(df_res_ind$group, 
                             levels = rev(c("Estimate","Landbirds","Raptors","Storks")))  
  
  # Predictor
  
  df_res_ind$predictor <- NA
  
  df_res_ind$predictor[grepl("med_dist", df_res_ind$pred)] <- "Migration\ndistance"
  df_res_ind$predictor[grepl("hunt", df_res_ind$pred)] <- "Hunting risk"
  df_res_ind$predictor[grepl("scPDSI", df_res_ind$pred)] <- "Drought trend"
  df_res_ind$predictor[grepl("hfp", df_res_ind$pred)] <- "Human footprint"
  df_res_ind$predictor[grepl("LCST", df_res_ind$pred)] <- "Land cover\nchange"
  #df_res_ind$predictor[grepl("tree", df_res_ind$pred)] <- "Tree trends"
  df_res_ind$predictor[grepl("NDVI", df_res_ind$pred)] <- "NDVI trend"
  df_res_ind$predictor[grepl("Intercept", df_res_ind$pred)] <- "Intercept"
  
  df_res_ind$predictor <- factor(df_res_ind$predictor,
                                 levels = rev(c("Intercept","Migration\ndistance","Hunting risk","Drought trend","NDVI trend", "Human footprint","Land cover\nchange")))
  
  
}

df_res_ind$mean <- as.numeric(df_res_ind$mean)
df_res_ind$CI_low_80 <- as.numeric(df_res_ind$CI_low_80)
df_res_ind$CI_high_80 <- as.numeric(df_res_ind$CI_high_80)
df_res_ind$CI_low_95 <- as.numeric(df_res_ind$CI_low_95)
df_res_ind$CI_high_95 <- as.numeric(df_res_ind$CI_high_95)

df_res_plot <- df_res_ind |>
  dplyr::filter(!is.na(predictor) & predictor != "Intercept")



p <- ggplot(df_res_plot) + 
  #specify position her
  geom_point(aes(x=mean, y=predictor, color = prior),
             position=position_dodge(width = .8), 
             shape=19, size=2) +
  geom_linerange(aes(y=predictor, x=mean,xmin=CI_low_80, xmax=CI_high_80, color = prior),
                 position=position_dodge(width = .8),
                 linewidth = 1)+
  geom_errorbar(aes(y=predictor, x=mean,xmin = CI_low_95, xmax = CI_high_95,width = 0.15,  color = prior),
                position=position_dodge(width = .8)) + # Add horizontal error bars
  #xlim(-1, 1)+
  coord_cartesian(xlim = c(-1.5, 1.5))+
  
  geom_vline(xintercept=0, lty=2) +
  
  facet_grid(vars(period_p), scales = "free"
             , switch = "both", space = "free")+
  labs(x="Effect size")+
  theme_classic()+
  theme(strip.placement = "outside",
        strip.background = element_rect(fill=NA,colour=NA),
        axis.title.y = element_blank(),
        axis.text.y = element_text(face = c(rep('plain',12),rep('bold',4))))+
  scale_color_manual(name = "Minimum number\nof individuals",
                     
                     breaks=c('n_2','n_3',"n_4"),
                     
                     values = c("n_2" =  alpha(c("#1b9e77"), 1),
                                "n_3" =  alpha(c("#d95f02"), 1),
                                "n_4" =  alpha(c("#7570b3"), 1)),
                     
                     labels = c(expression(italic(N) > 1),
                                expression(italic(N) > 2),
                                expression(italic(N) > 3)
                     )
  )

p
ggsave(plot=p, 
       filename= "./plots/res_models/ind_sens_4chain_20000iter_10000warmup_5thin.png",
       height = 240,
       width = 150,  
       unit = "mm",
       dpi = 500)


# Partial migration ----

# confidence intervals for glm
param_CI <- function(column, var_name, factor) {
  sample.mean <- mean(column)
  sample.n <- length(column)
  sample.sd <- sd(column)
  sample.se <- sample.sd / sqrt(sample.n)
  
  alpha <- 0.2
  degrees.freedom <- sample.n - 1
  t.score <- qt(p = alpha/2, df = degrees.freedom, lower.tail = FALSE)
  
  margin.error <- t.score * sample.se
  lower.bound <- sample.mean - margin.error
  upper.bound <- sample.mean + margin.error
  
  df_CI_var <- data.frame(
    factor = factor,
    predictor = var_name,
    low_CI = lower.bound,
    mean_var = sample.mean,
    up_CI = upper.bound
  )
  
  return(df_CI_var)
}


part_mig <- readxl::read_excel("./data/pop_list.xlsx") |> 
  dplyr::select(population, part_mig = weight) |>
  dplyr::mutate(part_mig = as.numeric(part_mig))

df_x <- dplyr::left_join(df_x, part_mig)

## non weighted ----

n_boot <- 500

res_boot <- tibble()

non_cv <- 0

for (n in seq(1:n_boot)){
  
  cat("\n",n,round(n * 100 / n_boot, 1), "%\n")
  
  skip_to_next <- FALSE
  
  df_sample <- df_x |> 
    dplyr::sample_n(replace = TRUE, size = nrow(df_x))
  
  tryCatch({
    model_boot <- lme4::glmer(formula = (1 | group)  + med_dist + 
                                NB_LCST_minmax +
                                NB_NDVI_minmax + 
                                NB_scPDSI_minmax + NB_hfp_mean + 
                                AM_hfp_mean + AM_hunt + AM_NDVI_minmax +
                                SM_hfp_mean + SM_hunt + SM_NDVI_minmax +
                                BD_LCST_minmax +
                                BD_NDVI_minmax + 
                                BD_scPDSI_minmax + BD_hfp_mean,
                              family = binomial(link = "logit"), 
                              data = df_sample)
    
    list_fixef <- list(fixef(model_boot))
    res_boot <- bind_rows(res_boot,list_fixef)
    
  }, error=function(e){non_cv <<- non_cv + 1
  cat("ERROR : n =", n ,conditionMessage(e), "\n")
  })
}

res_boot_df <- as.data.frame(res_boot) |>
  dplyr::filter(predictor != "(Intercept)")

res_df <- fun_df_results(res_boot_df, "non_w")

## weighted ----

n_boot <- 500

res_boot_w <- tibble()

non_cv <- 0

for (n in seq(1:n_boot)){
  
  cat("\n",n,round(n * 100 / n_boot, 1), "%\n")
  
  skip_to_next <- FALSE
  
  df_sample <- df_x |> 
    dplyr::sample_n(replace = TRUE, size = nrow(df_x))
  
  tryCatch({
    model_boot <- glmer(formula = (1 | group)  + med_dist + 
                          NB_LCST_minmax +
                          NB_NDVI_minmax + 
                          NB_scPDSI_minmax + NB_hfp_mean + 
                          AM_hfp_mean + AM_hunt + AM_NDVI_minmax +
                          SM_hfp_mean + SM_hunt + SM_NDVI_minmax +
                          BD_LCST_minmax +
                          BD_NDVI_minmax + 
                          BD_scPDSI_minmax + BD_hfp_mean,
                        family = binomial(link = "logit"), 
                        weights= part_mig,
                        
                        data = df_sample)
    
    list_fixef <- list(fixef(model_boot))
    #list_fixef <- list(model_boot$coefficient)
    
    res_boot_w <- bind_rows(res_boot,list_fixef)
    
  }, error=function(e){non_cv <<- non_cv + 1
  cat("ERROR : n =", n ,conditionMessage(e), "\n")
  })
}


res_boot_w_df <- as.data.frame(res_boot_w) |>
  dplyr::filter(predictor != "(Intercept)")

res_w_df <- fun_df_results(res_boot_w_df, "w")
  
### plot ----

res_glmer <- rbind(res_df,res_w_df) 


{
  res_glmer$prior <- factor(res_glmer$prior, levels=c("w","non_w"))

  # Period
  
  res_glmer$period_p <- NA
  
  res_glmer$period_p[grepl("BD", res_glmer$pred)] <- "Breeding"
  res_glmer$period_p[grepl("NB", res_glmer$pred)] <- "Non-Breeding\nstay"
  res_glmer$period_p[grepl("SM", res_glmer$pred)] <- "North\nmigration"
  res_glmer$period_p[grepl("AM", res_glmer$pred)] <- "South\nmigration"
  res_glmer$period_p[grepl("med", res_glmer$pred)] <- "Migration"
  res_glmer$period_p[grepl("Intercept", res_glmer$pred)] <- "Intercept"
  
  res_glmer$period_p <- factor(res_glmer$period_p,
                                levels = c("Intercept","Migration","Non-Breeding\nstay",
                                           "North\nmigration","South\nmigration","Breeding"))
  
  # Predictor
  
  res_glmer$predictor <- NA
  
  res_glmer$predictor[grepl("med_dist", res_glmer$pred)] <- "Migration\ndistance"
  res_glmer$predictor[grepl("hunt", res_glmer$pred)] <- "Hunting risk"
  res_glmer$predictor[grepl("scPDSI", res_glmer$pred)] <- "Drought trend"
  res_glmer$predictor[grepl("hfp", res_glmer$pred)] <- "Human footprint"
  res_glmer$predictor[grepl("LCST", res_glmer$pred)] <- "Land cover\nchange"
  #res_glmer$predictor[grepl("tree", res_glmer$pred)] <- "Tree trends"
  res_glmer$predictor[grepl("NDVI", res_glmer$pred)] <- "NDVI trend"
  res_glmer$predictor[grepl("Intercept", res_glmer$pred)] <- "Intercept"
  
  res_glmer$predictor <- factor(res_glmer$predictor,
                                 levels = rev(c("Intercept","Migration\ndistance","Hunting risk","Drought trend","NDVI trend", "Human footprint","Land cover\nchange")))
  

  res_glmer$mean <- as.numeric(res_glmer$mean)
  res_glmer$CI_low_80 <- as.numeric(res_glmer$CI_low_80)
  res_glmer$CI_high_80 <- as.numeric(res_glmer$CI_high_80)
  res_glmer$CI_low_95 <- as.numeric(res_glmer$CI_low_95)
  res_glmer$CI_high_95 <- as.numeric(res_glmer$CI_high_95)
  
  df_res_plot <- res_glmer |>
    dplyr::filter(!is.na(predictor) & predictor != "Intercept")
}



p <- ggplot(df_res_plot) + 
  geom_point(aes(x=mean, y=predictor, color = prior),
             position=position_dodge(width = .8), 
             shape=19, size=2) +
  geom_linerange(aes(y=predictor, x=mean,xmin=CI_low_80, xmax=CI_high_80, color = prior),
                 position=position_dodge(width = .8),
                 linewidth = 1)+
  geom_errorbar(aes(y=predictor, x=mean,xmin = CI_low_95, xmax = CI_high_95,width = 0.15,  color = prior),
                position=position_dodge(width = .8)) + 
  coord_cartesian(xlim = c(-2.5, 2.5))+
  geom_vline(xintercept=0, lty=2) +
  facet_grid(vars(period_p), scales = "free"
             , switch = "both", space = "free")+
  labs(x="Effect size")+
  theme_classic()+
  theme(strip.placement = "outside",
        strip.background = element_rect(fill=NA,colour=NA),
        axis.title.y = element_blank(),
        axis.text.y = element_text(face = c(rep('plain',12),rep('bold',4))))+
  scale_color_manual(name = "Weight",
                     breaks=c('non_w','w'),
                     values = c("non_w" =  alpha(c("#6699CC"), 1),
                                "w" =  alpha(c("#882255"), 1)),
                     labels = c("None",
                                "Partial Migration"))

ggsave(plot=p, 
       filename= "./plots/res_models/part_mig_glmer.png",
       height = 240,
       width = 150,  
       unit = "mm",
       dpi = 500)





