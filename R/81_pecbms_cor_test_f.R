# 1. Function to run one test for one population and one predictor

run_corr_test_one <- function(data, pop, pred) {
  
  df_test <- data |>
    dplyr::filter(population == pop) |>
    dplyr::select(population, year, index, dplyr::all_of(pred)) |>
    dplyr::arrange(year) |>
    dplyr::filter(!is.na(index) & !is.na(.data[[pred]]))
  
  if (nrow(df_test) < 3) {
    return(data.frame(
      population = pop,
      pred = pred,
      adf_index_p = NA_real_,
      adf_pred_p = NA_real_,
      rho_s = NA_real_,
      pvalue = NA_real_,
      n = nrow(df_test)
    ))
  }
  
  adf_pred_p <- tryCatch(
    tseries::adf.test(df_test[[pred]])$p.value,
    error = function(e) NA_real_
  )
  
  adf_index_p <- tryCatch(
    tseries::adf.test(df_test$index)$p.value,
    error = function(e) NA_real_
  )
  
  pred_d <- diff(df_test[[pred]])
  index_d <- diff(df_test$index)
  
  keep <- stats::complete.cases(index_d, pred_d)
  index_d <- index_d[keep]
  pred_d <- pred_d[keep]
  
  if (length(index_d) < 3) {
    return(data.frame(
      population = pop,
      pred = pred,
      adf_index_p = adf_index_p,
      adf_pred_p = adf_pred_p,
      rho_s = NA_real_,
      pvalue = NA_real_,
      n = length(index_d)
    ))
  }
  
  test <- stats::cor.test(index_d, pred_d, method = "spearman")
  
  data.frame(
    population = pop,
    pred = pred,
    adf_index_p = adf_index_p,
    adf_pred_p = adf_pred_p,
    rho_s = as.numeric(test$estimate),
    pvalue = as.numeric(test$p.value),
    n = length(index_d)
  )
}

# 2. Function to run all tests for all populations

run_corr_tests_all <- function(data, predictors) {
  
  pops <- data |>
    dplyr::distinct(population) |>
    dplyr::pull(population) |>
    sort()
  
  res <- lapply(pops, function(pop) {
    lapply(predictors, function(pred) {
      run_corr_test_one(data = data, pop = pop, pred = pred)
    }) |>
      dplyr::bind_rows()
  }) |>
    dplyr::bind_rows()
  
  res
}

# 5. Function to prepare differenced data for one panel

make_diff_data_one <- function(data, pop, pred) {
  
  df_test <- data |>
    dplyr::filter(population == pop) |>
    dplyr::select(population, year, index, dplyr::all_of(pred)) |>
    dplyr::arrange(year) |>
    dplyr::filter(!is.na(index) & !is.na(.data[[pred]]))
  
  if (nrow(df_test) < 3) {
    return(NULL)
  }
  
  out <- data.frame(
    population = pop,
    pred = pred,
    year = df_test$year[-1],
    index_d = diff(df_test$index),
    pred_d = diff(df_test[[pred]])
  ) |>
    dplyr::filter(!is.na(index_d) & !is.na(pred_d))
  
  if (nrow(out) < 2) {
    return(NULL)
  }
  
  out
}

# 6. Function to make the 12-panel plot for one population

plot_corr_panels_one_pop <- function(data, pop, predictors) {
  
  old_par <- graphics::par(no.readonly = TRUE)
  on.exit(graphics::par(old_par))
  
  graphics::par(
    mfrow = c(3, 4),
    mar = c(4, 4, 3, 1),
    oma = c(0, 0, 2, 0)
  )
  
  for (pred in predictors) {
    
    df_plot <- make_diff_data_one(data = data, pop = pop, pred = pred)
    
    if (is.null(df_plot) || nrow(df_plot) < 2) {
      graphics::plot.new()
      graphics::title(main = pred)
      graphics::text(0.5, 0.5, "Not enough data")
      next
    }
    
    test <- stats::cor.test(df_plot$index_d, df_plot$pred_d, method = "spearman")
    
    graphics::plot(
      df_plot$index_d,
      df_plot$pred_d,
      xlab = "Index diff",
      ylab = "Predictor diff",
      main = pred,
      pch = 16,
      col = "grey30"
    )
    
    graphics::abline(
      stats::lm(pred_d ~ index_d, data = df_plot),
      col = "grey40",
      lwd = 1.5
    )
    
    graphics::legend(
      "topleft",
      bty = "n",
      cex = 0.9,
      legend = c(
        paste0("rho = ", round(as.numeric(test$estimate), 2)),
        paste0("p = ", signif(test$p.value, 3))
      )
    )
  }
  
  graphics::mtext(pop, outer = TRUE, cex = 1.3)
}

plot_corr_panels_one_pop(
  data = df,
  pop = "Oen_oen_CHE",
  predictors = predictors
)

save_corr_panels_all_pops <- function(data, predictors, out_dir = "figures/corr_panels") {
  
  dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)
  
  pops <- data |>
    dplyr::distinct(population) |>
    dplyr::pull(population) |>
    sort()
  
  for (pop in pops) {
    grDevices::pdf(
      file = file.path(out_dir, paste0(pop, "_corr_panels.pdf")),
      width = 12,
      height = 9
    )
    
    plot_corr_panels_one_pop(
      data = data,
      pop = pop,
      predictors = predictors
    )
    
    grDevices::dev.off()
  }
}

save_corr_panels_all_pops(
  data = df,
  predictors = predictors)
