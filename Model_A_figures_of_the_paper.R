##
## ---- Results of Model A (fixed cutpoints + compound symmetry), the chosen model, for Overleaf: plots and tables -----------------------
##
## Rscript results_of_Model_A_for_Overleaf.R <AAD | GAD>
## Klaus_et_al_AAD_plots.R's own lines (the methods of the saved object updated from MetaOrdDTA's R6 class; the sROC and
## accuracy-vs-threshold plots and their ggsave lines, the endpoint in the file names), and v3's Se/Sp table (lines 2183-2218)
## and AUC table (lines 2232-2308), on the full-data fit of Model A of the endpoint.
##
{

      target_condition <-  commandArgs(trailingOnly = TRUE)[1]
      stopifnot(target_condition %in% c("AAD", "GAD"))
      setwd("/home/enzocerullo/Documents/Work/PhD_work/R_packages/MetaOrdDTA")
      suppressPackageStartupMessages({
            library(MetaOrdDTA)
            library(ggplot2)
            library(dplyr)
      })
      folder_of_the_Klaus_work <-  "/home/enzocerullo/Documents/Work/PhD_work/Klaus_collab_NMA_work"
      file_of_the_fit <-  file.path("/mnt/wwn-0x5000cca2edc4e380-part1/Klaus_Model_A_fits_copied_from_ALICE_2_Dec",
                                    paste0("seed_1_dummy_data_0n_tests_8tar_cond_", target_condition,
                                           "intercept_only_1N_covs_1param_ord_bivariaterand_thr_FALSECS_TRUEhet_sigma_0",
                                           "_applied_results.RDS"))
      stopifnot(file.exists(file_of_the_fit))
      cat("fit:", file_of_the_fit, "\n")
      Baseline_Model_best <-  readRDS(file_of_the_fit)

}
##
## ---- The methods of the saved object, updated from MetaOrdDTA's R6 class (Klaus_et_al_AAD_plots.R lines 8-40) ----------------------
##
{
      MetaOrd_model <- NULL
      source(file.path("R", "R_R6_class_aaa_init_and_sample.R"))
      ##
      ## Get the object's environment:
      ##
      updated_methods <- c("extract_AUC",
                           "extract_NMA_performance",
                           "extract_NMA_comparisons",
                           "plot_sROC",
                           "plot_threshold",
                           "run_k_fold_CV")
      ##
      ## Get the object's environment:
      ##
      obj_env <- environment(Baseline_Model_best$model_summary_and_trace_obj$initialize)
      obj_as_env <- as.environment(Baseline_Model_best$model_summary_and_trace_obj)
      ##
      for (method in updated_methods) {

            # Get the new method
            new_method <- MetaOrd_model$public_methods[[method]]

            # Bind it to the object's environment
            environment(new_method) <- obj_env

            # Unlock and assign using the object as environment
            unlockBinding(method, obj_as_env)
            assign(method, new_method, envir = obj_as_env)

      }
}
##
## ---- Convergence of the fit: Se and Sp, divergences --------------------------------------------------------------------------------------
##
{

      model_summary_and_trace_obj <-  Baseline_Model_best$model_summary_and_trace_obj
      Se <-  model_summary_and_trace_obj$extract_params(params = c("Se_baseline"))
      Sp <-  model_summary_and_trace_obj$extract_params(params = c("Sp_baseline"))
      cat("min ESS (Se, Sp):", min(c(Se$n_eff, Sp$n_eff), na.rm = TRUE),
          "| max R-hat (Se, Sp):", round(max(c(Se$Rhat, Sp$Rhat), na.rm = TRUE), 3), "\n")
      print(model_summary_and_trace_obj$get_divergences())

}
##
## ---- sROC plots (Klaus_et_al_AAD_plots.R lines 52-106) -------------------------------------------------------------------------------------
##
{
relevant_thresholds = list( "GAD-2" = c(1:6),
                            "GAD-7" = c(3:18),
                            "HADS"  = c(3:18),
                            ##
                            "BAI"    = c(3:45),
                            "OASIS"  = c(3:18),
                            "STAI-S" = c(3:45),
                            "STAI-T" = c(3:45),
                            "PROMIS" = c(1:32))
##
test_names <- c("GAD-2", "GAD-7", "HADS", "BAI",
                "OASIS", "STAI-S", "STAI-T", "PROMIS")
names(test_names) <- test_names
n_thr <- Baseline_Model_best$model_summary_and_trace_obj$internal_obj$outs_data$stan_data_list$n_thr
##
by_scenario_sROC_settings <- list()
by_scenario_sROC_settings$base_size  <- 20
by_scenario_sROC_settings$point_size <- 4
##
by_scenario_grid_separate_sROC_settings <- list()
by_scenario_grid_separate_sROC_settings$base_size  <- 20
by_scenario_grid_separate_sROC_settings$point_size <- 4
##
outs_plots_sROC <-  Baseline_Model_best$model_summary_and_trace_obj$plot_sROC(
                    test_names = test_names,
                    relevant_thresholds = relevant_thresholds,
                    by_scenario_sROC_settings = by_scenario_sROC_settings,
                    by_scenario_grid_separate_sROC_settings = by_scenario_grid_separate_sROC_settings)
##
## Save plots:
##
ggsave(file.path(folder_of_the_Klaus_work, "figures", paste0(target_condition, "_REAL_Application_baseline_sROC.png")),
       outs_plots_sROC$all_tests,
       width = 16*0.75, height = 9*0.75, dpi = 200)
##
##
## ---- recommended + Youden-optimal cut-offs of each test (threshold index of the data), marked on each panel:
##
shift_to_the_score <- c(0, 0, 0, 0, 0, 20, 20, 8)
recommended_score  <- c(3, 10, 8, 16, 8, 40, 44, 22)
recommended_index  <- recommended_score - shift_to_the_score
Youden_index <- as.integer(readRDS(file.path(folder_of_the_Klaus_work,
                                             paste0("protocol_outcomes_of_Model_A_", target_condition, ".rds")))$Youden$threshold)
print(Youden_index)
##
for (i in seq_along(test_names)) {

      rows_of_the_two_cut_offs <- c(recommended_index[i], Youden_index[i])
      Se_of_the_two <- Se$`50%`[match(paste0("Se_baseline[", i, ",", rows_of_the_two_cut_offs, "]"), Se$parameter)]
      Sp_of_the_two <- Sp$`50%`[match(paste0("Sp_baseline[", i, ",", rows_of_the_two_cut_offs, "]"), Sp$parameter)]
      print(c(test_names[i], Se_of_the_two, Sp_of_the_two))
      ##
      the_two_cut_offs <- data.frame(Fp = 1 - Sp_of_the_two,
                                     Se = Se_of_the_two,
                                     cut_off = c("Recommended", "Youden-optimal"),
                                     label = paste0("≥", rows_of_the_two_cut_offs + shift_to_the_score[i]),
                                     h = c(-0.3, -0.3),
                                     v = c(1.3, 1.3))
      ##
      ## ---- each label on the side away from the other point (the right-hand point below-right, the left-hand point above-left);
      ## ---- one label "(both)" when the recommended and the Youden-optimal cut-offs are the same:
      ##
      if (recommended_index[i] == Youden_index[i]) {
        the_two_cut_offs$label <- c(paste0("≥", recommended_index[i] + shift_to_the_score[i], " (both)"), "")
      } else {
        left_one <- which.min(the_two_cut_offs$Fp)
        the_two_cut_offs$h[left_one] <- 1.3
        the_two_cut_offs$v[left_one] <- -0.5
      }
      ##
      outs_plots_sROC$panels_with_regions[[i]] <- outs_plots_sROC$panels_with_regions[[i]] +
            geom_point(data = the_two_cut_offs, aes(x = Fp, y = Se, shape = cut_off),
                       inherit.aes = FALSE, size = 4, colour = "black", fill = "white", stroke = 1.1) +
            geom_text(data = the_two_cut_offs, aes(x = Fp, y = Se, label = label, hjust = h, vjust = v),
                      inherit.aes = FALSE, size = 4.5) +
            scale_shape_manual(values = c("Recommended" = 24, "Youden-optimal" = 22), name = "Cut-off") +
            labs(x = "1 - specificity", y = "Sensitivity") +
            theme(axis.title.x = element_text(size = 13), axis.title.y = element_text(size = 13),
                  axis.text.x = element_text(size = 11), axis.text.y = element_text(size = 11),
                  legend.position = "none")

}
##
outs_plots_sROC$panels_with_regions <- outs_plots_sROC$panels_with_regions +
      plot_annotation(title = NULL,
                      caption = "Triangle = recommended cut-off; square = Youden-optimal cut-off; \"(both)\" = the two are the same cut-off")
##
ggsave(file.path(folder_of_the_Klaus_work, "figures", paste0(target_condition, "_REAL_Application_baseline_sROC_panel_w_CrI_PrI.png")),
       outs_plots_sROC$panels_with_regions,
       width = 16*0.75, height = 16*0.75, dpi = 200)
}
##
## ---- Accuracy vs. threshold plots (Klaus_et_al_AAD_plots.R lines 116-200) ----------------------------------------------------------------
##
{
by_scenario_threshold_settings <- list()
by_scenario_threshold_settings$base_size  <- 20
by_scenario_threshold_settings$point_size <- 4
by_scenario_threshold_settings$show_conf <- F ## not recommended (too muh overlapping unless 2-3 tests maybe...)
by_scenario_threshold_settings$show_pred <- F ## not recommended (too muh overlapping unless 2-3 tests maybe...)
by_scenario_threshold_settings$conf_region_alpha  <- 0.5 ## not recommended (too muh overlapping unless 2-3 tests maybe...)
by_scenario_threshold_settings$conf_region_colour <- NULL ## not recommended (too muh overlapping unless 2-3 tests maybe...)
##
by_scenario_grid_separate_threshold_settings <- list()
by_scenario_grid_separate_threshold_settings$base_size  <- 20
by_scenario_grid_separate_threshold_settings$point_size <- 4
##
outs_plots_thr <- Baseline_Model_best$model_summary_and_trace_obj$plot_threshold(
                  test_names = test_names,
                  ##
                  plot_type = "both",
                  show_actual_thresholds = TRUE,
                  ##
                  relevant_thresholds = relevant_thresholds,
                  ##
                  by_scenario_threshold_settings = by_scenario_threshold_settings,
                  by_scenario_grid_separate_threshold_settings = by_scenario_grid_separate_threshold_settings)
##
ggsave(file.path(folder_of_the_Klaus_work, "figures", paste0(target_condition, "_REAL_Application_baseline_Se_vs_thr.png")),
       outs_plots_thr$all_tests_combined_Se,
       width = 16*0.75, height = 11*0.75, dpi = 200)
##
ggsave(file.path(folder_of_the_Klaus_work, "figures", paste0(target_condition, "_REAL_Application_baseline_Sp_vs_thr.png")),
       outs_plots_thr$all_tests_combined_Sp,
       width = 16*0.75, height = 11*0.75, dpi = 200)
##
##
## ---- axis labels (x on the questionnaire score) + recommended (dashed) and Youden-optimal (dotted) cut-offs on each panel:
##
for (i in seq_along(test_names)) {

      breaks_on_the_score <- pretty(c(1, n_thr[i]) + shift_to_the_score[i], n = 3)
      breaks_of_the_x_axis <- breaks_on_the_score - shift_to_the_score[i]
      breaks_of_the_x_axis <- breaks_of_the_x_axis[breaks_of_the_x_axis >= 0 & breaks_of_the_x_axis <= n_thr[i] + 1]
      ##
      outs_plots_thr$panels_with_regions_Se_and_Sp[[i]] <- outs_plots_thr$panels_with_regions_Se_and_Sp[[i]] +
            geom_vline(xintercept = recommended_index[i],
                       linetype = if (recommended_index[i] == Youden_index[i]) "dotdash" else "dashed", size = 0.9) +
            geom_vline(xintercept = Youden_index[i],
                       linetype = if (recommended_index[i] == Youden_index[i]) "dotdash" else "dotted", size = 0.9) +
            scale_x_continuous(breaks = breaks_of_the_x_axis, labels = breaks_of_the_x_axis + shift_to_the_score[i]) +
            labs(x = "Cut-off", y = "Se / Sp") +
            theme(axis.title.x = element_text(size = 13), axis.title.y = element_text(size = 13),
                  axis.text.x = element_text(size = 11), axis.text.y = element_text(size = 11))

}
##
outs_plots_thr$panels_with_regions_Se_and_Sp <- outs_plots_thr$panels_with_regions_Se_and_Sp +
      plot_annotation(title = NULL,
                      caption = "Dashed line = recommended cut-off; dotted line = Youden-optimal cut-off; dot-dash line = both (the same cut-off)")
##
ggsave(file.path(folder_of_the_Klaus_work, "figures", paste0(target_condition, "_REAL_Application_baseline_Se_Sp_vs_thr_panel_w_CrI_PrI.png")),
       outs_plots_thr$panels_with_regions_Se_and_Sp,
       width = 16*0.75, height = 12*0.75, dpi = 200)
}
##
## ---- Se/Sp table (v3 lines 2183-2218) and AUC table (v3 lines 2232-2308) -------------------------------------------------------------------
##
{
model_list <- list(Baseline_Model_best)
##
thr_screening_reference_tests <- list(
  "GAD-2"  = c(1, 2, 3),
  "GAD-7"  = c(4, 5, 6, 7),
  "HADS"   = c(5, 6, 7, 8),
  "BAI"    = c(2, 4, 6, 8, 10, 12),
  "OASIS"  = c(1, 2, 3, 4, 5, 6),
  "STAI_S" = c(52, 54, 56, 58, 60, 62, 64, 66, 68) - 20,
  "STAI_T" = c(52, 54, 56, 58, 60, 62, 64, 66, 68) - 20,
  "PROMIS" = c(12, 14, 16, 18, 20, 22)
)
##
thr_labels <- list(
  "GAD-2"  = c("", "", ""),
  "GAD-7"  = c("", "", "", ""),
  "HADS"   = c("", "", "", ""),
  "BAI"    = c("", "", "", "", "", ""),
  "OASIS"  = c("", "", "", "", "", ""),
  "STAI_S" = c("", "", "", "", "", ""),
  "STAI_T" = c("", "", "", "", "", ""),
  "PROMIS" = c("", "", "", "", "", "")
)
##
latex_table <-  MetaOrdDTA:::create_se_sp_table_compact(
                model_list = model_list,
                thresholds_list = thr_screening_reference_tests,
                threshold_labels = thr_labels,
                digits = 2,
                n_tests = length(test_names),
                max_n_thr = max(n_thr),
                caption = paste0("Sensitivity and specificity estimates from baseline NMA-DTA model (Model A), ", target_condition),
                label = paste0("tab:se_sp_baseline_", target_condition))
##
AUC_outs_REAL <- MetaOrdDTA:::R_fn_extract_NMA_AUC_summary( tibble_gq = Baseline_Model_best$model_summary_and_trace_obj$get_summary_generated_quantities(),
                                                            n_thr = n_thr,
                                                            test_names = test_names,
                                                            network = TRUE
                                                            )
print(AUC_outs_REAL$auc)
print(AUC_outs_REAL$auc_diff, n = 100)
print(AUC_outs_REAL$auc_pred)
##
AUC_latex_table_REAL <- MetaOrdDTA:::create_AUC_latex_table( auc_outs = AUC_outs_REAL,
                                                             digits = 3)
##
writeLines(c(latex_table, "", AUC_latex_table_REAL),
           file.path(folder_of_the_Klaus_work, paste0("results_of_Model_A_for_Overleaf_", target_condition, ".tex")))
saveRDS(list(Se = Se, Sp = Sp, AUC = AUC_outs_REAL),
        file.path(folder_of_the_Klaus_work, paste0("results_of_Model_A_", target_condition, ".rds")))
cat("done:", target_condition, "\n")
}
##
## ---- Check of R_fn_weighted_summary_accuracy: one intercept row of weight 1 must give Se_baseline / Sp_baseline -----------------------
##
{

      source(file.path("R", "R_fn_weighted_summary_accuracy.R"))
      rows_of_the_intercept <-  rep(list(matrix(1, nrow = 1, ncol = 1)), length(test_names))
      for (use_probit_link in c(TRUE, FALSE)) {

            weighted_summary <-  R_fn_weighted_summary_accuracy(model_summary_and_trace_obj = model_summary_and_trace_obj,
                                                                network = TRUE,
                                                                random_thresholds = FALSE,
                                                                use_probit_link = use_probit_link,
                                                                n_thr = n_thr,
                                                                n_covariates_nd = rep(1, length(test_names)),
                                                                n_covariates_d = rep(1, length(test_names)),
                                                                X_nd = rows_of_the_intercept,
                                                                X_d = rows_of_the_intercept,
                                                                weighting = "user",
                                                                weights = rep(list(1), length(test_names)))
            Se_of_the_fit <-  Se$`50%`[match(paste0("Se_baseline[", weighted_summary$test, ",", weighted_summary$threshold, "]"),
                                             Se$parameter)]
            Sp_of_the_fit <-  Sp$`50%`[match(paste0("Sp_baseline[", weighted_summary$test, ",", weighted_summary$threshold, "]"),
                                             Sp$parameter)]
            cat("use_probit_link", use_probit_link, "| largest gap of the median Se:",
                signif(max(abs(weighted_summary$Se_median - Se_of_the_fit), na.rm = TRUE), 3),
                "| of the median Sp:", signif(max(abs(weighted_summary$Sp_median - Sp_of_the_fit), na.rm = TRUE), 3),
                "| values compared:", sum(!is.na(Se_of_the_fit)), "\n")

      }

}
