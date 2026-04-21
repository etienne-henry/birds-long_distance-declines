
#' Plot grouped boxplots with statistical comparison
#'
#' Generates a boxplot of a selected numeric variable across trend categories
#' ("Decreasing" vs "Not-Decreasing"), colored by group, and overlays statistical
#' test results. The function applies a two-sample t-test comparing trend levels
#' and displays adjusted p-values on the plot.
#'
#' @param df A data frame containing at least the variables `trend`, `group`,
#'   and the variable specified in `var`. Note: currently the function uses
#'   `df_plot` internally instead of this argument.
#' @param var A character string specifying the name of the numeric variable
#'   to plot and test.
#' @param main_title A character string used as the plot title.
#' @param y_line A numeric value indicating the horizontal reference line
#'   (e.g., 0).
#' @param limit_plot A numeric value defining the half-range around `y_line`
#'   used to set y-axis limits.
#'
#' @details
#' The function:
#' \itemize{
#'   \item Filters missing values for the selected variable.
#'   \item Compares "Decreasing" vs "Not-Decreasing" trends using a t-test.
#'   \item Adjusts p-values for multiple testing using the Benjamini–Hochberg method.
#'   \item Displays adjusted p-values on the plot using \code{ggpubr}.
#'   \item Uses fixed y-axis limits centered around \code{y_line}.
#' }
#'
#' @return A \code{ggplot2} object representing the boxplot with jittered points
#'   and annotated p-values.
#'
#' @importFrom dplyr select filter group_by
#' @importFrom ggplot2 ggplot aes geom_boxplot geom_point geom_hline labs
#'   scale_color_manual scale_y_continuous theme_classic theme element_text
#' @importFrom ggpubr stat_pvalue_manual compare_means
#' @importFrom rstatix t_test adjust_pvalue add_significance add_xy_position
#' @export
#' 
plot_boxplot <- function(df,var, main_title,y_line, limit_plot){
  
  cols <- c("trend", var ,"group")
    
  df <- df |>
    dplyr::select(all_of(cols)) |>
    dplyr::filter(!is.na(var))
  
  
  title <-  main_title
  
  my_comparisons <- list(c("D", "ND"))
  
  # Perform t-tests grouped by the 'trend' variable
  stat.test <- df |>
    dplyr::group_by(trend) |>
    rstatix::t_test(formula(paste(var, "~ 1"))) |>
    rstatix::adjust_pvalue(method = "holm") |>
    rstatix::add_significance("p.adj") |>
    rstatix::add_xy_position(x = "trend")
  
  stat_test_m <- ggpubr::compare_means(
    formula(paste(var, "~ trend")), data = df,
    method = "t.test"
  )
  
  #y_line <- 0
  #limit_plot <- 0.015
  
  max_var <- y_line + limit_plot
  min_var <- y_line - limit_plot
  
  # Create the boxplot
  p <- ggplot(df, aes(x = trend, y = .data[[var]], color = group)) +
    geom_hline(yintercept = y_line, linetype = 3, color = "grey20") +  
    geom_boxplot(outliers = FALSE, width=0.6,position=position_dodge(0.7))+
    geom_point(position=position_jitterdodge(dodge.width = 0.7),size = 1.2,alpha=0.6)+
    labs(title = main_title,x = "",y= " ") +
    scale_color_manual(values=c("#FF9900", "#006666","#990066"))+
    scale_y_continuous(limits = c(min_var,max_var))+
    scale_x_discrete(breaks = NULL)+
    theme_classic() + 
    theme(axis.text.y = element_text(size = 10),
          axis.text.x = element_text(size = 11, color = "black", face = "bold"),
          legend.position = "none",
          plot.title = element_text(hjust = 0)) +
    
    ggpubr::stat_pvalue_manual(stat_test_m, label = "p.adj",y.position = max_var,tip.length = 0)

  return(p)
  
}

df_plot <- read.csv("data/01_derived_data/df_all_new.csv") |>
  dplyr::mutate(
      trend = as.character(short_trend),
      fam = family) |>
  dplyr::filter(trend != "Unknown") |>
    dplyr::mutate(
    trend = dplyr::if_else(trend == "Decreasing", "D", "ND")) |>
  dplyr::select(-short_trend, -family) |>
  dplyr::filter(n_id_all > 2) |>
  tidyr::drop_na() |>
  dplyr::mutate(
    group = factor(group,
                   levels = c("landbirds","raptors","storks"),
                   labels = c("Landbirds","Raptors","Storks")),
    sps   = factor(sps),
    trend = factor(trend),
    med_dist         = as.numeric(med_dist),
    NB_LCST_minmax   = as.numeric(NB_LCST_minmax),
    NB_NDVI_minmax   = as.numeric(NB_NDVI_minmax),
    NB_drought_minmax = as.numeric(-NB_scPDSI_minmax),
    NB_hfp_mean      = as.numeric(NB_hfp_mean),
    AM_hfp_mean      = as.numeric(AM_hfp_mean),
    AM_hunt          = as.numeric(AM_hunt),
    AM_NDVI_minmax   = as.numeric(AM_NDVI_minmax),
    AM_drought_minmax = as.numeric(-AM_scPDSI_minmax),
    SM_hfp_mean      = as.numeric(SM_hfp_mean),
    SM_hunt          = as.numeric(SM_hunt),
    SM_NDVI_minmax   = as.numeric(SM_NDVI_minmax),
    SM_drought_minmax = as.numeric(-SM_scPDSI_minmax),
    BD_LCST_minmax   = as.numeric(BD_LCST_minmax),
    BD_NDVI_minmax   = as.numeric(BD_NDVI_minmax),
    BD_drought_minmax = as.numeric(-BD_scPDSI_minmax),
    BD_hfp_mean      = as.numeric(BD_hfp_mean))

## I. Migration distance ----

mig_dist_p <- plot_boxplot(df = df_plot, 
                          var = "med_dist",
                          main_title = "Migration distance",
                          y_line = mean(df_plot$med_dist),
                          limit_plot = 30000)

mig_dist_p

# II. Non breeding period ----

## 1. LCST ---- 

NB_lcst_p <- plot_boxplot(df = df_plot, 
                           var = "NB_LCST_minmax",
                           main_title = "LCST",
                           y_line = 0,
                           limit_plot = 0.02)

NB_lcst_p

## 2. Tree trends ----

NB_tree_p <- plot_boxplot(df = df_plot, 
                           var = "NB_tree_minmax",
                           main_title = "NB tree trend",
                           y_line = 0,
                           limit_plot = 0.015)

NB_tree_p

## 3. HFP mean ----

NB_hfp_p <- plot_boxplot(df = df_NBhfp, 
                          var = "NB_hfp_mean",
                          main_title = "HFP",
                          y_line = mean(df_plot$NB_hfp_mean),
                          limit_plot = 7)

NB_hfp_p

## 4. HFP trends ----

NB_hfpt_p <- plot_boxplot(df = df_plot, 
                          var = "NB_hfp_minmax",
                          main_title = "NB HFP trend",
                          y_line = 0,
                          limit_plot = 0.075)

NB_hfpt_p


## 5. Hunting exposure ----

NB_hunt_p <- plot_boxplot(df = df_plot, 
                          var = "NB_hunt",
                          main_title = "NB hunting risk",
                          y_line = mean(df_plot$NB_hunt),
                          limit_plot = 0.7)

NB_hunt_p

## 6. Fertilisers trend ----

NB_fert_p <- plot_boxplot(df = df_plot, 
                          var = "NB_fert_minmax",
                          main_title = "NB fertilisers trend",
                          y_line = 0,
                          limit_plot = 2)

NB_fert_p


## 7.Pesticides trend ----

NB_pest_p <- plot_boxplot(df = df_plot, 
                          var = "NB_pest_minmax",
                          main_title = "NB pesticides trend",
                          y_line = 0,
                          limit_plot = 0.08)

NB_pest_p


## 8. NDVI trends ----

NB_NDVI_p <- plot_boxplot(df = df_plot, 
                          var = "NB_NDVI_minmax",
                          main_title = "NDVI",
                          y_line = 0,
                          limit_plot = 5)

NB_NDVI_p

## 9. scPDSI trends ----

NB_scpdsi_p <- plot_boxplot(df = df_plot, 
                            var = "NB_drought_minmax",
                            main_title = "drought",
                            y_line = 0,
                            limit_plot = 0.3)

NB_scpdsi_p


## 10. Rainfall trends ----

NB_rain_p <- plot_boxplot(df = df_plot, 
                         var = "NB_rain_minmax",
                         main_title = "NB rainfall trend",
                         y_line = 0,
                         limit_plot = 15)

NB_rain_p

## NB Plot ----

# box plot 4 predictors

boxplot_NB <- ggpubr::ggarrange(NB_lcst_p ,
                                NB_hfp_p, 
                                NB_NDVI_p ,
                                NB_scpdsi_p, ncol = 2, nrow = 2,
                                labels = c("a.", "b.", "c.","d.") )
boxplot_NB <- ggpubr::annotate_figure(boxplot_NB, top = ggpubr::text_grob("Non-breeding", size = 20))

ggsave(plot=boxplot_NB, 
       filename= "figures/99_figure3/boxplot_4_NB.png",
       height = 200,
       width = 200,  
       unit = "mm",
       dpi = 500)


# boxplot all predictors 

boxplot_NB_all <- ggpubr::ggarrange(NB_lcst_p ,
                                NB_tree_p,
                                NB_hfp_p, 
                                NB_hfpt_p,
                                NB_fert_p,
                                NB_pest_p,
                                NB_hunt_p,
                                NB_NDVI_p ,
                                NB_scpdsi_p,
                                NB_rain_p, ncol = 2, nrow = 5 )


ggsave(plot=boxplot_NB_all, 
       filename= "figures/99_figure3/supp_predictors/boxplot_all_NB.png",
       height = 500,
       width = 300,  
       unit = "mm",
       dpi = 500)

# III. Autumn migration ----

## 1. HFP mean ----

AM_hfp_p <- plot_boxplot(df = df_plot, 
                          var = "AM_hfp_mean",
                          main_title = "AM hfp mean",
                          y_line = mean(df_plot$AM_hfp_mean),
                          limit_plot = 10)

AM_hfp_p


## 2. HFP trend ----

AM_hfpt_p <- plot_boxplot(df = df_plot, 
                         var = "AM_hfp_2000max",
                         main_title = "AM hfp trend",
                         y_line = 0,
                         limit_plot = 0.05)

AM_hfpt_p

## 3. Hunting trends ----

AM_hunt_p <- plot_boxplot(df = df_plot, 
                          var = "AM_hunt",
                          main_title = "AM hunting risk",
                          y_line = mean(df_plot$AM_hunt),
                          limit_plot = 0.4)

AM_hunt_p


## 4. Powerlines ----

AM_power_p <- plot_boxplot(df = df_plot, 
                          var = "AM_power",
                          main_title = "AM powerlines exposure",
                          y_line = mean(df_plot$AM_power),
                          limit_plot = 50000000)

AM_power_p


## 5. NDVI trends ----

AM_ndvi_p <- plot_boxplot(df = df_plot, 
                          var = "AM_NDVI_minmax",
                          main_title = "AM NDVI trend",
                          y_line = 0,
                          limit_plot = 4)

AM_ndvi_p

## 6. Rainfall trends ----

AM_rain_p <- plot_boxplot(df = df_plot, 
                           var = "AM_rain_minmax",
                           main_title = "AM rainfall trend",
                           y_line = 0,
                           limit_plot = 7)

AM_rain_p


## 7. scPDSI trends ----

AM_scpdsi_p <- plot_boxplot(df = df_plot, 
                          var = "AM_drought_minmax",
                          main_title = "AM drought trend",
                          y_line = 0,
                          limit_plot = 0.4)

AM_scpdsi_p

## AM plot ----

# plot all

boxplot_AM <- ggpubr::ggarrange(AM_hfp_p, 
                                AM_hfpt_p,
                                AM_hunt_p,
                                AM_power_p, 
                                AM_ndvi_p,
                                AM_rain_p,
                                AM_scpdsi_p,
                                ncol = 2, nrow = 4, 
                                labels = c("a.","b.","c.","d.","e.","f."))


ggsave(plot=boxplot_AM, 
       filename= "figures/99_figure3/supp_predictors/boxplot_all_AM.png",
       height = 500,
       width = 300,  
       unit = "mm",
       dpi = 500)


# IV. Spring migration ----

## 1. HFP mean ----

SM_hfp_p <- plot_boxplot(df = df_plot, 
                         var = "SM_hfp_mean",
                         main_title = "SM hfp mean",
                         y_line = mean(df_plot$SM_hfp_mean),
                         limit_plot = 10)

SM_hfp_p

## 2. HFP trend ----

SM_hfpt_p <- plot_boxplot(df = df_plot, 
                         var = "SM_hfp_2000max",
                         main_title = "SM hfp trend",
                         y_line = 0,
                         limit_plot = 0.2)

SM_hfpt_p


## 3. Hunting exposure ----

SM_hunt_p <- plot_boxplot(df = df_plot, 
                          var = "SM_hunt",
                          main_title = "SM hunting risk",
                          y_line = mean(df_plot$SM_hunt),
                          limit_plot = 0.4)

SM_hunt_p

## 4. Powerlines  exposure----

SM_power_p <- plot_boxplot(df = df_plot, 
                          var = "SM_power",
                          main_title = "SM powerlines exposure",
                          y_line = mean(df_plot$SM_power),
                          limit_plot = 50000000)

SM_power_p

## 5. NDVI trends ----

SM_ndvi_p <- plot_boxplot(df = df_plot, 
                            var = "SM_NDVI_minmax",
                            main_title = "SM ndvi trend",
                            y_line = 0,
                            limit_plot = 5)

SM_ndvi_p

## 6. scPDSI trends ----

SM_scpdsi_p <- plot_boxplot(df = df_plot, 
                            var = "SM_drought_minmax",
                            main_title = "SM drought trend",
                            y_line = 0,
                            limit_plot = 0.35)

SM_scpdsi_p

## 7. Rainfall trends ----

SM_rain_p <- plot_boxplot(df = df_plot, 
                          var = "SM_rain_minmax",
                          main_title = "SM rain trend",
                          y_line = 0,
                          limit_plot = 11)

SM_rain_p


## SM plot ----

boxplot_SM <- ggpubr::ggarrange(SM_hfp_p, 
                                SM_hfpt_p,
                                SM_hunt_p,
                                SM_power_p, 
                                SM_ndvi_p,
                                SM_rain_p,
                                SM_scpdsi_p,
                                ncol = 2, nrow = 4)


ggsave(plot=boxplot_SM, 
       filename= "figures/99_figure3/supp_predictors/boxplot_all_SM.png",
       height = 500,
       width = 300,  
       unit = "mm",
       dpi = 500)


# IV. Breeding ----

## 1. LCST ---- 



BD_lcst_p <- plot_boxplot(df = df_plot, 
                          var = "BD_LCST_minmax",
                          main_title = "LCST",
                          y_line = 0,
                          limit_plot = 0.013)

BD_lcst_p

## 2. Tree trends ----

BD_tree_p <- plot_boxplot(df = df_plot, 
                          var = "BD_tree_minmax",
                          main_title = "BD tree trend",
                          y_line = 0,
                          limit_plot = 0.02)

BD_tree_p

## 6. HFP mean ----

BD_hfp_p <- plot_boxplot(df = df_plot, 
                         var = "BD_hfp_mean",
                         main_title = "HFP",
                         y_line = mean(df_plot$BD_hfp_mean),
                         limit_plot = 15)

BD_hfp_p


## 6. HFP trend ----

BD_hfpt_p <- plot_boxplot(df = df_plot, 
                         var = "BD_hfp_2000max",
                         main_title = "BD hfp trend",
                         y_line = 0,
                         limit_plot = 0.15)

BD_hfpt_p

## 6. Hunting exposure ----

BD_hunt_p <- plot_boxplot(df = df_plot, 
                         var = "BD_hunt",
                         main_title = "BD hunting risk",
                         y_line = mean(df_plot$BD_hunt),
                         limit_plot = 1.3)

BD_hunt_p

## 6. Fertilisers trend ----

BD_fert_p <- plot_boxplot(df = df_plot, 
                          var = "BD_fert_minmax",
                          main_title = "BD fertilisers trend",
                          y_line = 0,
                          limit_plot = 10)


BD_fert_p

## 6. Fertilisers trend ----

BD_pest_p <- plot_boxplot(df = df_plot, 
                          var = "BD_pest_minmax",
                          main_title = "BD pesticides trend",
                          y_line = 0,
                          limit_plot = 0.5)


BD_pest_p

## i. Powerlines ----

BD_power_p <- plot_boxplot(df = df_plot, 
                          var = "BD_power",
                          main_title = "BD powerlines exposure",
                          y_line = mean(df_plot$BD_power),
                          limit_plot = 50000000)


BD_power_p


## 4. NDVI trends ----

BD_ndvi_p <- plot_boxplot(df = df_plot, 
                          var = "BD_NDVI_minmax",
                          main_title = "NDVI",
                          y_line = 0,
                          limit_plot = 5)

BD_ndvi_p


## 7. Rainfall trends ----

BD_rain_p <- plot_boxplot(df = df_plot, 
                            var = "BD_rain_minmax",
                            main_title = "BD rainfall trend",
                            y_line = 0,
                            limit_plot = 15)

BD_rain_p

## 8. scPDSI trends ----

BD_scpdsi_p <- plot_boxplot(df = df_plot, 
                          var = "BD_drought_minmax",
                          main_title = "Drought",
                          y_line = 0,
                          limit_plot = 0.4)

BD_scpdsi_p

## BD plot ----

# box plot 4 predictors

boxplot_BD <- ggpubr::ggarrange(BD_lcst_p ,
                                BD_hfp_p, 
                                BD_ndvi_p ,
                                BD_scpdsi_p, ncol = 2, nrow = 2,
                                labels = c("a.", "b.", "c.","d."))

boxplot_BD <- ggpubr::annotate_figure(boxplot_BD, top = ggpubr::text_grob("Breeding", size = 20))

ggsave(plot=boxplot_BD, 
       filename= "figures/99_figure3/boxplot_4_BD.png",
       height = 200,
       width = 200,  
       unit = "mm",
       dpi = 500)


# Final fig

boxplot_fig <- ggpubr::ggarrange(boxplot_BD ,
                                 boxplot_NB, 
                                 ncol = 1, 
                                 nrow = 2)

ggsave(plot=boxplot_fig, 
       filename= "figures/99_figure3/boxplot_fig.png",
       height = 400,
       width = 200,  
       unit = "mm",
       dpi = 1000)





# boxplot all predictors 

boxplot_BD_all <- ggpubr::ggarrange(BD_lcst_p ,
                                    BD_tree_p,
                                    BD_hfp_p, 
                                    BD_hfpt_p,
                                    BD_fert_p,
                                    BD_pest_p,
                                    BD_hunt_p,
                                    BD_ndvi_p,
                                    BD_scpdsi_p,
                                    BD_rain_p, ncol = 2, nrow = 5 )

ggsave(plot=boxplot_BD_all, 
       filename= "figures/99_figure3/supp_predictors/boxplot_all_BD.png",
       height = 500,
       width = 300,  
       unit = "mm",
       dpi = 500)
