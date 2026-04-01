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
