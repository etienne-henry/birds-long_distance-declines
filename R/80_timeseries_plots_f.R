plot_pop_condition <- function(data, pop, condition,
                               center = TRUE,
                               ref_line = 100) {
  
  bd_var <- paste0("bd_", condition)
  nb_var <- paste0("nb_", condition)
  
  if (!all(c("population", "year", "index", bd_var, nb_var) %in% names(data))) {
    stop("Missing required columns for condition: ", condition)
  }
  
  df_test <- data |>
    dplyr::filter(population == pop) |>
    dplyr::select(
      population,
      year,
      index,
      dplyr::all_of(nb_var),
      dplyr::all_of(bd_var)
    ) |>
    dplyr::arrange(year) |>
    dplyr::filter(
      !is.na(.data[[nb_var]]) &
      !is.na(.data[[bd_var]]) &
      !is.na(index))
  
  if (nrow(df_test) < 2) {
    warning("Not enough data for population = ", pop, ", condition = ", condition)
    return(NULL)
  }
  
  bd_plot_var <- paste0("bd_", condition, "_plot")
  nb_plot_var <- paste0("nb_", condition, "_plot")
  
  if (center) {
    df_plot <- df_test |>
      dplyr::mutate(
        !!bd_plot_var := .data[[bd_var]] - mean(.data[[bd_var]], na.rm = TRUE),
        !!nb_plot_var := .data[[nb_var]] - mean(.data[[nb_var]], na.rm = TRUE))
    y_name <- "centered"
  } else {
    df_plot <- df_test |>
      dplyr::mutate(
        !!bd_plot_var := .data[[bd_var]],
        !!nb_plot_var := .data[[nb_var]])
    y_name <- condition
  }
  
  y_index <- range(df_plot$index, na.rm = TRUE)
  y_env <- range(
    c(df_plot[[bd_plot_var]], df_plot[[nb_plot_var]]),
    na.rm = TRUE
  )
  
  if (diff(y_env) == 0) {
    warning("No variation in condition = ", condition, " for population = ", pop)
    return(NULL)
  }
  
  a <- diff(y_index) / diff(y_env)
  b <- y_index[1] - a * y_env[1]
  
  years <- df_plot$year
  breaks_x <- unique(c(
    min(years, na.rm = TRUE),
    seq(
      from = ceiling(min(years, na.rm = TRUE) / 5) * 5,
      to   = floor(max(years, na.rm = TRUE) / 5) * 5,
      by = 5),
    max(years, na.rm = TRUE)))
  
  title_name <- paste(pop, condition)
  
  ggplot(df_plot, aes(x = year)) +
    geom_line(
      aes(y = index, color = "index"),
      linewidth = 1.2,
      linetype = "solid") +
    geom_line(
      aes(y = a * .data[[bd_plot_var]] + b, color = "breeding"),
      linewidth = 0.8,
      linetype = "solid") +
    geom_line(
      aes(y = ref_line),
      color = "grey50",
      linewidth = 1.0,
      linetype = "dotted") +
    geom_line(
      aes(y = a * .data[[nb_plot_var]] + b, color = "non-breeding"),
      linewidth = 0.8,
      linetype = "solid") +
    scale_y_continuous(
      name = "index",
      sec.axis = sec_axis(
        ~ (. - b) / a,
        name = y_name)) +
    scale_color_manual(
      values = c(
        "index" = "#393e41",
        "breeding" = scales::alpha("#f6511d", 0.8),
        "non-breeding" = scales::alpha("#00a6ed", 0.8)),
      name = "series") +
    scale_x_continuous(breaks = breaks_x) +
    labs(
      title = title_name,
      x = "") +
    theme_minimal() +
    theme(
      axis.text.x = element_text(angle = 45, hjust = 1),
      plot.title = element_text(hjust = 0.5))
}

make_all_plots_flat <- function(data,
                                conditions = c("lcst", "tree", "ndvi", "hfp",
                                               "rain", "drought", "tmp", "tmp90q"),
                                center = TRUE,
                                ref_line = 100) {
  
  pops <- data |>
    dplyr::distinct(population) |>
    dplyr::pull(population) |>
    sort()
  
  out <- list()
  
  for (pop in pops) {
    for (cond in conditions) {
      nm <- paste(pop, cond, sep = "_")
      out[[nm]] <- plot_pop_condition(
        data = data,
        pop = pop,
        condition = cond,
        center = center,
        ref_line = ref_line)
    }
  }
  out
}


save_all_plots <- function(plot_list, out_dir = "plots") {
  dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)
  
  for (nm in names(plot_list)) {
    p <- plot_list[[nm]]
    
    if (!is.null(p)) {
      ggplot2::ggsave(
        filename = file.path(out_dir, paste0(nm, ".pdf")),
        plot = p,
        width = 8,
        height = 5)
    }
  }
}



