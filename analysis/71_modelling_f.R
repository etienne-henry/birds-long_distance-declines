backward_glmer <- function(model, alpha = 0.05, verbose = TRUE) {
  if (!inherits(model, "glmerMod")) {
    stop("`model` must be a fitted lme4::glmer model.")
  }

  current_model <- model
  step_results <- list()
  step_num <- 0

  if (verbose) {
    cat("\nStarting backward selection\n")
    cat("---------------------------\n")
    print(stats::formula(current_model))
    cat("Initial AIC:", stats::AIC(current_model), "\n\n")
  }

  repeat {
    step_num <- step_num + 1

    d1 <- stats::drop1(current_model, test = "Chisq")
    d1_df <- as.data.frame(d1)
    d1_df$term <- rownames(d1_df)
    rownames(d1_df) <- NULL

    # Detect p-value column safely
    p_col <- grep("^Pr\\(", names(d1_df), value = TRUE)
    if (length(p_col) == 0) {
      stop("Could not find a p-value column in drop1() output.")
    }
    p_col <- p_col[1]

    # Check AIC column
    if (!"AIC" %in% names(d1_df)) {
      stop("Could not find an AIC column in drop1() output.")
    }

    # Split current vs candidate rows
    none_row <- d1_df[d1_df$term == "<none>", , drop = FALSE]
    cand_df  <- d1_df[d1_df$term != "<none>", , drop = FALSE]

    if (nrow(none_row) != 1) {
      stop("Could not identify the <none> row in drop1() output.")
    }

    current_aic <- none_row$AIC[1]
    cand_df$delta_AIC <- cand_df$AIC - current_aic
    cand_df$p_value <- cand_df[[p_col]]

    eligible <- cand_df[
      !is.na(cand_df$p_value) &
        cand_df$p_value > alpha &
        cand_df$delta_AIC < 0,
      ,
      drop = FALSE
    ]

    if (verbose) {
      cat("Step", step_num, "\n")

      display_cols <- c("term")
      for (nm in c("Df", "npar", "AIC", "LRT", p_col, "delta_AIC")) {
        if (nm %in% names(cand_df)) {
          display_cols <- c(display_cols, nm)
        }
      }

      print(cand_df[, unique(display_cols), drop = FALSE], row.names = FALSE)
      cat("\n")
    }

    if (nrow(eligible) == 0) {
      if (verbose) {
        cat("No term satisfies both criteria:\n")
        cat("  - p >", alpha, "\n")
        cat("  - lower AIC after removal\n")
        cat("Selection stopped.\n\n")
      }
      break
    }

    # Choose best term to drop:
    # lowest reduced-model AIC, tie-break by largest p-value
    eligible <- eligible[order(eligible$AIC, -eligible$p_value), , drop = FALSE]
    drop_term <- eligible$term[1]

    new_formula <- stats::update(stats::formula(current_model), paste(". ~ . -", drop_term))
    new_model <- stats::update(current_model, formula = new_formula)

    step_results[[step_num]] <- data.frame(
      step = step_num,
      dropped_term = drop_term,
      old_aic = stats::AIC(current_model),
      new_aic = stats::AIC(new_model),
      p_value = eligible$p_value[1],
      delta_AIC = eligible$delta_AIC[1],
      stringsAsFactors = FALSE
    )

    if (verbose) {
      cat("Dropped term:", drop_term, "\n")
      cat("Old AIC:", stats::AIC(current_model), "\n")
      cat("New AIC:", stats::AIC(new_model), "\n")
      cat("\n---------------------------\n\n")
    }

    current_model <- new_model
  }

  summary_table <- if (length(step_results) > 0) {
    do.call(rbind, step_results)
  } else {
    data.frame(
      step = integer(0),
      dropped_term = character(0),
      old_aic = numeric(0),
      new_aic = numeric(0),
      p_value = numeric(0),
      delta_AIC = numeric(0),
      stringsAsFactors = FALSE
    )
  }

  list(
    final_model = current_model,
    summary = summary_table
  )
}