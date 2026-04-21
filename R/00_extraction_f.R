#' This function counts the number of points (days of presence) within each hexagons for one population. 
#' To take into account spatial autocorrelation for individuals that have several tracks over the years, 
#' number of days of presence per hexagons is averaged.
#' This function take as entry:
#' - one population spatial points 
#' - hexagons 
#' Mollweid projection
#' This function returns:
#' - spatial hexagons with attributes = averaged day of presence 

isolate_pop_space_units <- function(one_pop_moll, spaceunits_moll) {
  
  #one_pop_moll <- one_pop
  #spaceunits_moll <- su_moll
  
  ind_list <- unique(one_pop_moll$id)
  
  # create empty df
  d_sf <- data.frame()
  
  for (i in ind_list ){
    
    #i = "a80421"
    #cat("\n",i,"\n")
    
    one_pop_id <- one_pop_moll |>
      dplyr::filter(id == i)
    
    # To take into account spatial correlation resulting from same ind over multiple year, we weighted the day of presence by the number of cycle (year)
    nb_year <- length(unique(one_pop_id$f_bio_yr))
    
    # Reset spaceunits 
    spaceunits <- spaceunits_moll
    
    # St intersects to get number of day
    spaceunits$day_presence <- lengths(sf::st_intersects(spaceunits, one_pop_id))
    
    spaceunits <- spaceunits |>
      dplyr::filter(day_presence > 0) |>
      dplyr::mutate(day_presence_w = as.numeric(day_presence /nb_year ),) |>
      dplyr::select(-day_presence)
    
    d_sf <- rbind(d_sf,spaceunits) |>
      dplyr::group_by(seqnum) |> 
      dplyr::summarise(day_presence_w = sum(day_presence_w))
    
  }
  
  return(d_sf)
}


#' Title
#'
#' @param list_pop
#' @param erlob_trend
#' @param trend
#' @param spatial_units_year_var
#'
#' @returns
#'
#' @export
#' @examples

select_minmax_trend <- function(
  list_pop,
  erlob_trend_df,
  trend, 
  spatial_units_year_var){
  
  spatial_units_minmax <- data.frame()
  
  for (l in list_pop){
    
    #l  <- "Fal_nau_ESP"
    erlob_pop <- erlob_trend |>
      dplyr::filter(population == l)

    min <- as.numeric(erlob_pop[paste(as.character(trend), "min", sep="_")])
    max <- as.numeric(erlob_pop[paste(as.character(trend), "max", sep="_")])

    # Determine the trend period based on the 'min' argument
    trend_period <- as.numeric(seq(min, max))
    
    one_pop_minmax <- spatial_units_year_var |>
      dplyr::filter(population == l & as.numeric(year) %in% trend_period) 
    
    spatial_units_minmax <- dplyr::bind_rows(spatial_units_minmax,one_pop_minmax)
    
  }
  
  return(spatial_units_minmax)
  
}

#' Title: Boxplot
#' This function allows to visualise and statistically compare the distributions of a variable (var) according 
#' to different trend categories within a dataset.
#'
#' @param df dataframe containing the data
#' @param main_title main title of the plot
#' @param y_axis label for the y-axis
#' @param test_y y position for the ANOVA test label
#' @param fp file path where the plot will be saved
#'
#' @returns
#'
#' @export
#' @examples

plot_boxplot <- function(df, main_title, y_axis, test_y, fp) {
  
  # Filter out rows where 'var' column has NA values
  df <- df |> dplyr::filter(!is.na(var))
  
  # Get the number of rows in the filtered data frame
  n <- nrow(df)
  
  # Define pairwise comparisons for statistical testing
  my_comparisons <- list(
    c("Increasing", "Stable"),
    c("Stable", "Decreasing"),
    c("Increasing", "Decreasing"))
  
  # Perform t-tests grouped by the 'trend' variable
  stat.test <- df |>
    dplyr::group_by(trend) |>
    rstatix::t_test(var ~ 1) |>
    rstatix::adjust_pvalue() |>
    rstatix::add_significance("p.adj") |>
    rstatix::add_xy_position(x = "trend")

  trend_colors <- c(
  "Increasing" = "#1a9641",
  "Stable"     = "#a6d96a",
  "Fluctuating" = "#f4a582",
  "Decreasing" = "#ca0020",
  "Unknown"    = "#999999")
  
  # Create the boxplot
  p <- ggplot(df, aes(x = trend, y = var)) +
    geom_hline(yintercept = 0, linetype = 3, color = "grey20") +  # Add a horizontal line at y = 0
    geom_boxplot(aes(fill = factor(trend))) +  # Create the boxplot with color fill based on 'trend'
    labs(
      title = paste0(main_title, " (N= ", as.character(n), ")"),  # Main title with sample size
      x = "",  # No label for x-axis
      y = y_axis)+  # Label for y-axis
    scale_fill_manual(values = trend_colors) +    
    theme_bw() +  # Use the bw theme
    theme(
      axis.text.y = element_text(size = 10),
      axis.text.x = element_text(size = 11, color = "black", face = "bold"),
      legend.position = "none",
      plot.title = element_text(hjust = 0.5)) +
    ggpubr::stat_compare_means(
      comparison = my_comparisons, 
      label = "p.format", 
      method = "t.test") +  # Add pairwise comparison results
    ggpubr::stat_compare_means(
      method = "anova", 
      label.x = 2.8, 
      label.y = test_y) +  # Add ANOVA results
    ggpubr::stat_pvalue_manual(stat.test, x = "trend", label = "p.adj.signif") +  # Add adjusted p-values
    EnvStats::stat_n_text()  # Add sample size text
  
  # Save the plot as a PNG file
  ggsave(plot = p, filename = fp, device = "png")
  
  # Return the plot object
  return(p)
}

plot_boxplot2 <- function(df,var, main_title,y_line, limit_plot){

  cols <- c("trend", var, "group")

  df <- df |>
    dplyr::select(all_of(cols)) |>
    dplyr::filter(!is.na(.data[[var]])) |>
    dplyr::filter(!is.na(trend), !is.na(group))

  title <- main_title

  max_var <- y_line + limit_plot
  min_var <- y_line - limit_plot
  
  # one test per group: Decreasing vs Not-Decreasing
  stat_test_m <- df |>
    dplyr::group_by(group) |>
    rstatix::wilcox_test(as.formula(paste(var, "~ trend"))) |>
    dplyr::ungroup() |>
    rstatix::adjust_pvalue(method = "BH") |>
    rstatix::add_significance("p") |>
    dplyr::mutate(y.position = max_var)

  count_lab <- df |>
    dplyr::count(group, trend) |>
    dplyr::mutate(
      label = paste0("n = ", n),
      y = min_var + 0 * (max_var - min_var))

  p <- ggplot(df, aes(x = as.factor(trend), y = .data[[var]], color = group)) +
    geom_hline(yintercept = y_line, linetype = 3, color = "grey20") +
    geom_boxplot(outlier.shape = NA, width = 0.6) +
    geom_point(
      position = position_jitter(width = 0.15),
      size = 1.2,
      alpha = 0.6) +
    facet_wrap(~ group) +
    # geom_text(
    #   data = count_lab,
    #   aes(x = trend, y = y, label = label),
    #   inherit.aes = FALSE,
    #   color = "black",
    #   size = 3) +
    labs(title = main_title, x = "", y = " ") +
    scale_color_manual(values = c("#FF9900", "#006666", "#990066")) +
    #scale_y_continuous(limits = c(min_var, max_var)) +
    theme_classic() +
    theme(
      axis.text.y = element_text(size = 10),
      axis.text.x = element_text(size = 11, color = "black", face = "bold"),
      legend.position = "none",
      plot.title = element_text(hjust = 0)
    ) +
    ggpubr::stat_pvalue_manual(
      stat_test_m,
      label = "p",
      xmin = "group1",
      xmax = "group2",
      y.position = "y.position",
      tip.length = 0)

  return(p)
}
