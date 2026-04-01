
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


