# ============================================
# BATCH 6: MODEL COMPARISON ENGINE
# ============================================

library(data.table)
library(ggplot2)
library(scales)

ModelComparison <- list(

  load_all_metrics = function() {
    cls <- fread("models/classification/metrics_summary.csv")
    cls$engine <- "Classification"

    # Rebuild regression metrics from saved models
    reg_files <- list.files("models/regression", pattern = "_xgb_reg\\.model$", full.names = TRUE)
    reg_rows <- lapply(reg_files, function(f) {
      sym <- gsub("_xgb_reg\\.model$", "", basename(f))
      # Load engineered data and recompute quickly
      eng_file <- sprintf("data/features/%s_engineered.csv", sym)
      if (!file.exists(eng_file)) return(NULL)
      dt <- fread(eng_file)
      source("R/regression_engine.R", local = TRUE)
      df <- RegressionEngine$prepare_data(dt)
      sp <- RegressionEngine$split(df)
      r  <- RegressionEngine$train_xgb_reg(sp$train, sp$test)
      data.table(Symbol = sym, Model = "XGBoost Regression",
                 Accuracy = NA_real_, Precision = NA_real_,
                 Recall = NA_real_, F1 = NA_real_,
                 AUC = NA_real_, RMSE = r$rmse, R2 = r$r2,
                 engine = "Regression")
    })
    reg <- rbindlist(Filter(Negate(is.null), reg_rows), fill = TRUE)

    cls[, RMSE := NA_real_]
    cls[, R2   := NA_real_]

    rbindlist(list(cls, reg), fill = TRUE)
  },

  best_per_symbol = function(metrics) {
    cls_only <- metrics[engine == "Classification"]
    cls_only[, .SD[which.max(AUC)], by = Symbol]
  },

  dark_theme = function() {
    theme_minimal(base_size = 12) +
      theme(
        plot.background   = element_rect(fill = "#0d1117", color = NA),
        panel.background  = element_rect(fill = "#161b22", color = NA),
        panel.grid.major  = element_line(color = "#30363d", linewidth = 0.4),
        panel.grid.minor  = element_line(color = "#21262d", linewidth = 0.2),
        axis.text         = element_text(color = "#8b949e"),
        axis.title        = element_text(color = "#c9d1d9", face = "bold"),
        plot.title        = element_text(color = "#f0f6fc", face = "bold", size = 14),
        plot.subtitle     = element_text(color = "#8b949e", size = 11),
        legend.background = element_rect(fill = "#161b22", color = NA),
        legend.text       = element_text(color = "#c9d1d9"),
        legend.title      = element_text(color = "#f0f6fc", face = "bold"),
        strip.background  = element_rect(fill = "#21262d"),
        strip.text        = element_text(color = "#c9d1d9", face = "bold")
      )
  }
)

cat("✓ Model Comparison Engine loaded\n")
