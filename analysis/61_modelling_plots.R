require(bayesplot)
require(dplyr)
library(ggplot2)

predictors <- c("BD_LCST_minmax",
                "BD_hfp_mean",
                "BD_NDVI_minmax",
                "BD_scPDSI_minmax",
                
                "AM_hfp_mean",
                "AM_hunt",
                "AM_rain_minmax",
                
                "SM_hfp_mean",
                "SM_hunt",
                "SM_rain_minmax",
                
                "NB_LCST_minmax",
                "NB_hfp_mean",
                "NB_NDVI_minmax",
                "NB_scPDSI_minmax",
                "med_dist")

predictors_names <- c("Drought",
                      "NDVI",
                      "Human footprint",
                      #"Tree_canopy",
                      "Land cover\nchange",
                      #"Pesticides trends",
                      #"Fert trends",
                    
                      "NDVI",
                      "Human footprint",
                      "Hunting risk",
                      
                      "NDVI",
                      "Human footprint",
                      "Hunting risk",

                      "Drought","NDVI",
                      "Human footprint",
                      #"Tree canopy",
                      "Land cover\nchange",
                      
                      "Distance")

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
                     
                     "b_med_dist")


param_CI <- function(df, var, group){
  sample.mean <- mean(df[,c(var)])
  
  sample.n <- length(df[,c(var)])
  sample.sd <- sd(df[,c(var)])
  sample.se <- sample.sd/sqrt(sample.n)
  print(sample.se)
  
  alpha = 0.2
  degrees.freedom = sample.n - 1
  t.score = qt(p=alpha/2, df=degrees.freedom,lower.tail=F)
  
  
  margin.error <- t.score * sample.se
  lower.bound <- sample.mean - margin.error
  upper.bound <- sample.mean + margin.error
  
  df_CI_var <- data.frame(group = group, 
                          predictor = var,
                          low_CI = lower.bound,
                          mean_var = sample.mean,
                          up_CI = upper.bound)
  
  return(df_CI_var)
  
}





# 1. glmer ----

glmer_boot <- res_boot

glmer_res <- bayesplot::mcmc_intervals_data(glmer_boot,
                                            pars = predictors,
                                            prob = 0.8,
                                            point_est = "mean") |>
  as.data.frame(.) |>
  select(predictor = parameter,
         low_CI = l,
         mean_var = m,
         up_CI = h) |>
  mutate(model="glmer")


glmer_res$predictor <- factor(glmer_res$predictor,
                              levels = rev(predictors),
                              labels = rev(predictors_names))

ggplot(glmer_res, aes(x=predictor, y=mean_var, ymin=low_CI, ymax=up_CI,col= model, fill=model)) + 
  #specify position here
  geom_linerange(size=3,position=position_dodge(width = 0.5)) +
  geom_hline(yintercept=0, lty=2) +
  #specify position here too
  geom_point(size=3, shape=21, colour="white", stroke = 0.5,position=position_dodge(width = 0.5)) +
  
  scale_x_discrete(name="Predictors of decline") +
  scale_y_continuous(name="80% probability mass", limits = c(-3.5, 3.5)) +
  coord_flip() +
  theme_minimal()

t.test(glmer_boot$dist)
t.test(glmer_boot$BD_LCST_minmax)
t.test(glmer_boot$BD_tree_minmax~1)
t.test(glmer_boot$BD_hfp_mean~1)
t.test(glmer_boot$BD_NDVI_minmax~1)
t.test(glmer_boot$BD_scPDSI_minmax~1)

t.test(glmer_boot$AM_hfp_mean~1)
t.test(glmer_boot$AM_hunt~1)
t.test(glmer_boot$AM_rain_minmax~1)

t.test(glmer_boot$NB_LCST_minmax~1)
t.test(glmer_boot$NB_tree_minmax~1)
t.test(glmer_boot$NB_hfp_mean~1)
t.test(glmer_boot$NB_NDVI_minmax~1)
t.test(glmer_boot$NB_scPDSI_minmax~1)

t.test(glmer_boot$SM_hfp_mean~1)
t.test(glmer_boot$SM_hunt~1)
t.test(glmer_boot$SM_rain_minmax~1)

# 2. brms ----

posterior <- read.csv("./processed_data/60_modelling/brms_priorbnormal005_results_4chain_20000iter_10000warmup_1thin.csv")
names(posterior)

ci_ETI95 <- function(x) bayestestR::ci(x,method = "ETI",ci = 0.95)

CI_95 <- sapply(posterior,ci_ETI95)

CI_95 <-  as.data.frame(CI_95) |>
  dplyr::mutate(limits = row.names(CI_95)) 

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

ci_ETI80 <- function(x) bayestestR::ci(x,method = "ETI",ci = 0.80)

CI_80 <- sapply(posterior,ci_ETI80) %>%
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



mean_post <- sapply(posterior,mean)  

mean_post_df <- as.data.frame(mean_post)
mean_post_df <- mean_post_df |> 
  dplyr::mutate(pred = row.names(mean_post_df)) 
rownames(mean_post_df) <- NULL

mean_post_df <- mean_post_df |>
  dplyr::select(pred, mean = mean_post)


df_res <- dplyr::left_join(mean_post_df, CI_df_80)
df_res <- dplyr::left_join(df_res, CI_df_95)

df_res <- df_res |> 
  dplyr::filter(pred %in% predictors_brms)

df_res$pred
# Period

df_res$period_p <- NA

df_res$period_p[grepl("BD", df_res$pred)] <- "Breeding"
df_res$period_p[grepl("NB", df_res$pred)] <- "Non-Breeding\nstay"
df_res$period_p[grepl("SM", df_res$pred)] <- "North\nmigration"
df_res$period_p[grepl("AM", df_res$pred)] <- "South\nmigration"
df_res$period_p[grepl("med", df_res$pred)] <- "Migration"
df_res$period_p[grepl("Intercept", df_res$pred)] <- "Intercept"

df_res$period_p <- factor(df_res$period_p,
                              levels = c("Intercept","Migration","Non-Breeding\nstay",
                                         "North\nmigration","South\nmigration","Breeding"))

# Group
df_res$group <- NA

df_res$group[grepl("landbirds", df_res$pred)] <- "Landbirds"
df_res$group[grepl("raptors", df_res$pred)] <- "Raptors"
df_res$group[grepl("storks", df_res$pred)] <- "Storks"
df_res$group[grepl("b_", df_res$pred)] <- "Estimate"
df_res$group[df_res$pred == "Intercept"] <- "Estimate"

df_res$group <- factor(df_res$group, 
                           levels = rev(c("Estimate","Landbirds","Raptors","Storks")))  

# Predictor

df_res$predictor <- NA

df_res$predictor[grepl("med_dist", df_res$pred)] <- "Migration\ndistance"
df_res$predictor[grepl("hunt", df_res$pred)] <- "Hunting risk"
df_res$predictor[grepl("scPDSI", df_res$pred)] <- "Drought trend"
df_res$predictor[grepl("hfp", df_res$pred)] <- "Human footprint"
df_res$predictor[grepl("LCST", df_res$pred)] <- "Land cover\nchange"
#df_res$predictor[grepl("tree", df_res$pred)] <- "Tree trends"
df_res$predictor[grepl("NDVI", df_res$pred)] <- "NDVI trend"
df_res$predictor[grepl("Intercept", df_res$pred)] <- "Intercept"

df_res$predictor <- factor(df_res$predictor,
                               levels = rev(c("Intercept","Migration\ndistance","Hunting risk","Drought trend","NDVI trend", "Human footprint","Land cover\nchange")))



df_res$mean <- as.numeric(df_res$mean)
df_res$CI_low_80 <- as.numeric(df_res$CI_low_80)
df_res$CI_high_80 <- as.numeric(df_res$CI_high_80)
df_res$CI_low_95 <- as.numeric(df_res$CI_low_95)
df_res$CI_high_95 <- as.numeric(df_res$CI_high_95)


p <- ggplot(df_res) + 
  #specify position her
  geom_point(aes(x=mean, y=predictor),
             position=position_dodge(width = .5), 
             shape=19, size=2) +
  geom_linerange(aes(y=predictor, x=mean,xmin=CI_low_80, xmax=CI_high_80),
                 position=position_dodge(width = .5),
                 linewidth = 1)+
  geom_errorbar(aes(y=predictor, x=mean,xmin = CI_low_95, xmax = CI_high_95,width = 0.15),
                position=position_dodge(width = 1)) + # Add horizontal error bars
  xlim(-1, 1)+
  geom_vline(xintercept=0, lty=2) +
  
  facet_grid(vars(period_p), scales = "free"
                 , switch = "both", space = "free")+
  labs(x="Effect size")+
  theme_classic()+
  theme(strip.placement = "outside",
        strip.background = element_rect(fill=NA,colour=NA),
        axis.title.y = element_blank(),
        axis.text.y = element_text(face = c(rep('plain',12),rep('bold',3))))

p




ggsave(plot=p, 
       filename= "./plots/res_models/res_models_LCST_005_4chain_20000iter_10000warmup_1thin.png",
       height = 170,
       width = 130,  
       unit = "mm",
       dpi = 500)

# 3. plsRglm ----

plsRglm_boot <- read.csv("./105plsrglm_boot.csv")



plsRglm_res <- bayesplot::mcmc_intervals_data(plsRglm_boot,
                                              pars = predictors,
                                              prob = 0.8,
                                              point_est = "mean") |>
  as.data.frame(.) |>
  
  mutate( low_CI = l,
          mean_var = m,
          up_CI = h,
          model = "plsRglm") |>
  select(predictor = parameter,
         low_CI,
         mean_var,
         up_CI,
         model)


plsRglm_res$predictor <- factor(plsRglm_res$predictor,
                                levels = rev(predictors),
                                labels = rev(predictors_names))


# plot ----

dotCOLS = c("#a6d8f0","#f9b282", "palegreen")
barCOLS = c("#008fd5","#de6b35", "darkgreen")

df_models <- rbind(glmer_res, brms_res, plsRglm_res)

ggplot(glmer_res, aes(x=predictor, y=mean_var, ymin=low_CI, ymax=up_CI,col= model, fill=model)) + 
  #specify position here
  geom_linerange(size=3,position=position_dodge(width = 0.5)) +
  geom_hline(yintercept=0, lty=2) +
  #specify position here too
  geom_point(size=3, shape=21, colour="white", stroke = 0.5,position=position_dodge(width = 0.5)) +
  scale_fill_manual(values=barCOLS)+
  scale_color_manual(values=dotCOLS)+
  scale_x_discrete(name="Predictors of decline") +
  scale_y_continuous(name="80% probability mass", limits = c(-3.5, 3.5)) +
  coord_flip() +
  theme_minimal()



# CI
df_CI_brms <- data.frame()
for(p in predictors_brms){
  
  df <- param_CI(posterior, p, "brms")
  
  df_CI_brms <- rbind(df_CI_brms, df)
}


df_CI_brms$predictor <- factor(df_CI_brms$predictor,
                               levels = rev(predictors_brms),
                               labels = rev(predictors_names))



df_CI_plsrglm <- data.frame()
for(p in predictors){
  
  df <- param_CI(plsRglm_boot, p, "plsRglm")
  
  df_CI_plsrglm <- rbind(df_CI_plsrglm, df)
}


df_CI_glmer <- data.frame()
for(p in predictors){
  
  df <- param_CI(glmer_boot, p, "glmer")
  
  df_CI_glmer <- rbind(df_CI_glmer, df)
}


df_CI_glmer$predictor <- factor(df_CI_glmer$predictor,
                                levels = rev(predictors),
                                labels = rev(predictors_names))



df_CI_plsrglm$predictor <- factor(df_CI_plsrglm$predictor,
                                  levels = rev(predictors),
                                  labels = rev(predictors_names))


df_CI_plsrglm <- df_CI_plsrglm |>
  mutate(low_CI = low_CI*10,
         mean_var = mean_var*10,
         up_CI = up_CI*10)

df_models <- rbind(df_CI_glmer, df_CI_brms, df_CI_plsrglm)

ggplot(df_models, aes(x=predictor, y=mean_var, ymin=low_CI, ymax=up_CI,col= group , fill= group)) + 
  #specify position here
  geom_linerange(size=3,position=position_dodge(width = 0.5)) +
  geom_hline(yintercept=0, lty=2) +
  #specify position here too
  geom_point(size=3, shape=21, colour="white", stroke = 0.5,position=position_dodge(width = 0.5)) +
  scale_fill_manual(values=barCOLS)+
  scale_color_manual(values=dotCOLS)+
  scale_x_discrete(name="Predictors of decline") +
  scale_y_continuous(name="80% probability mass", limits = c(-2, 2)) +
  coord_flip() +
  theme_minimal()


