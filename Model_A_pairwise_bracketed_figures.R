##
## ---- The bracketed pairwise-difference figures of the supplement, re-made from the saved Model A fits (no re-fit),
## ---- with the code of Klaus_collab_NMA_work/code/Klaus_et_al_AAD_plots_diffs.R (lines 245-451), for AAD and GAD.
## ---- Only change: STAI and PROMIS cut-offs shown on the original scales (+20 / +8), and STAI-S / STAI-T with hyphens.
##
setwd("/home/enzocerullo/Documents/Work/PhD_work/R_packages/MetaOrdDTA")
require(MetaOrdDTA)
require(ggplot2)
require(dplyr)
require(tibble)
##
folder_of_the_fits <- "/mnt/wwn-0x5000cca2edc4e380-part1/Klaus_Model_A_fits_copied_from_ALICE_2_Dec"
folder_of_the_figures <- "/home/enzocerullo/Documents/Work/PhD_work/Klaus_collab_NMA_work/figures"
##
test_names <- c("GAD-2", "GAD-7", "HADS", "BAI", "OASIS", "STAI_S", "STAI_T", "PROMIS")
test_names_printed <- c("GAD-2", "GAD-7", "HADS", "BAI", "OASIS", "STAI-S", "STAI-T", "PROMIS")
shift_of_each_test <- c("GAD-2" = 0, "GAD-7" = 0, "HADS" = 0, "BAI" = 0, "OASIS" = 0, "STAI_S" = 20, "STAI_T" = 20, "PROMIS" = 8)
##
thr_screening_all_tests = list(
  "GAD-2" = c(2),
  "GAD-7" = c(4, 5, 6, 7),
  "HADS"  = c(5, 6, 7, 8),
  "BAI"    = c(2, 4, 6, 8, 10, 12),
  "OASIS"  = c(1, 2, 3, 4, 5, 6),
  "STAI_S" = c(52, 54, 56, 58, 60, 62, 64, 66, 68) - 20,
  "STAI_T" = c(52, 54, 56, 58, 60, 62, 64, 66, 68) - 20,
  "PROMIS" = c(12, 14, 16, 18, 20, 22)
)
reference_tests <- c("GAD-2", "GAD-7", "HADS", "BAI", "OASIS", "STAI_S", "STAI_T")
thr_screening_reference_tests <- thr_screening_all_tests[reference_tests]
##
baseline_plot_settings <- list()
baseline_plot_settings$show_values <- TRUE ## shows posterior medians and 95% CrI's for pairwise diffs
scale_factor <- 0.80
heights <- c("GAD-2" = 10, "GAD-7" = 16, "HADS" = 16, "BAI" = 20, "OASIS" = 16, "STAI_S" = 12, "STAI_T" = 8)
##
## ---- Run GAD and AAD in parallel, calling MetaOrdDTA:::Rcpp_fn_compute_NMA_comparisons() ONLY on the
## ---- 45 thresholds in thr_screening_all_tests (bit-for-bit identical summaries, ~100x faster):
##
outs_of_the_two <- parallel::mclapply(c("GAD", "AAD"), mc.cores = 2, FUN = function(target_condition) {
  ##
  Baseline_Model_best <-  readRDS(file.path(folder_of_the_fits,
                                            paste0("seed_1_dummy_data_0n_tests_8tar_cond_", target_condition,
                                                   "intercept_only_1N_covs_1param_ord_bivariaterand_thr_FALSECS_TRUEhet_sigma_0_applied_results.RDS")))
  ##
  trace_gq <- Baseline_Model_best$model_summary_and_trace_obj$internal_obj$traces$traces_as_arrays$trace_gq
  param_names <- dimnames(trace_gq)[[3]]
  n_tests <- length(test_names)
  n_thr_sub <- as.integer(lengths(thr_screening_all_tests[test_names]))
  ##
  keep_params <- character(0)
  for (t in seq_len(n_tests)) {
    ks <- thr_screening_all_tests[[test_names[t]]]
    keep_params <- c(keep_params,
                     paste0("Se_baseline[", t, ",", ks, "]"),
                     paste0("Sp_baseline[", t, ",", ks, "]"))
  }
  keep_idx <- match(keep_params, param_names)
  if (any(is.na(keep_idx))) {
    stop("Missing params in trace_gq: ", paste(keep_params[is.na(keep_idx)], collapse = ", "))
  }
  ##
  trace_gq_sub <- trace_gq[, , keep_idx, drop = FALSE]
  rm(Baseline_Model_best, trace_gq)
  gc()
  ##
  sub_names <- dimnames(trace_gq_sub)[[3]]
  Se_indices_list <- vector("list", n_tests)
  Sp_indices_list <- vector("list", n_tests)
  for (t in seq_len(n_tests)) {
    ks <- thr_screening_all_tests[[test_names[t]]]
    Se_indices_list[[t]] <- as.list(match(paste0("Se_baseline[", t, ",", ks, "]"), sub_names))
    Sp_indices_list[[t]] <- as.list(match(paste0("Sp_baseline[", t, ",", ks, "]"), sub_names))
  }
  ##
  result <- MetaOrdDTA:::Rcpp_fn_compute_NMA_comparisons( trace_gq_vec = as.vector(trace_gq_sub),
                                                          trace_dims = dim(trace_gq_sub),
                                                          Se_indices_list = Se_indices_list,
                                                          Sp_indices_list = Sp_indices_list,
                                                          n_thr = n_thr_sub)
  ##
  meta_chunks <- list()
  idx_chunk <- 0L
  for (t1 in 1:(n_tests - 1)) {
    ks1 <- thr_screening_all_tests[[test_names[t1]]]
    for (t2 in (t1 + 1):n_tests) {
      ks2 <- thr_screening_all_tests[[test_names[t2]]]
      idx_chunk <- idx_chunk + 1L
      grid <- expand.grid(k2 = ks2, k1 = ks1, KEEP.OUT.ATTRS = FALSE)
      meta_chunks[[idx_chunk]] <- tibble( test1 = t1,
                                          test2 = t2,
                                          test1_name = test_names[t1],
                                          test2_name = test_names[t2],
                                          threshold1 = grid$k1,
                                          threshold2 = grid$k2,
                                          comparison = paste0(test_names[t1], "_vs_", test_names[t2]),
                                          threshold_pair = paste0("thr", grid$k1, "_vs_thr", grid$k2))
    }
  }
  comp_metadata <- bind_rows(meta_chunks)
  tibble_comp <- as_tibble(cbind(comp_metadata, result$summaries))
  tibble_comp$scenario <- "Baseline (no covariates)"
  ##
  tibble_comp_filtered <- filter_clinically_relevant_comparisons( tibble_comp = tibble_comp,
                                                                  relevant_thresholds = thr_screening_all_tests)
  ##
  subset_comp <- list()
  for (ref_test in reference_tests) {
    subset_comp[[ref_test]] <- tibble_comp_filtered %>% filter(test1_name == ref_test)
  }
  subset_comp_bracketed <- MetaOrdDTA:::subset_to_bracketing_thresholds( subset_comp = subset_comp,
                                                                         thr_screening_reference_tests = thr_screening_reference_tests)
  ##
  ## ---- original scales and hyphenated names (labels only):
  ##
  for (ref_test in names(subset_comp_bracketed)) {
    subset_comp_bracketed[[ref_test]] <- subset_comp_bracketed[[ref_test]] %>%
                                         mutate(threshold1 = threshold1 + shift_of_each_test[test1_name],
                                                threshold2 = threshold2 + shift_of_each_test[test2_name],
                                                test1_name = gsub("STAI_S", "STAI-S", gsub("STAI_T", "STAI-T", test1_name)),
                                                test2_name = gsub("STAI_S", "STAI-S", gsub("STAI_T", "STAI-T", test2_name)),
                                                comparison_label = paste0(test1_name, " (≥", threshold1, ") vs ",
                                                                          test2_name, " (≥", threshold2, ")"))
  }
  ##
  for (ref_test in names(subset_comp_bracketed)) {
    if (nrow(subset_comp_bracketed[[ref_test]]) > 0) {
      plots_bracketed <-  plot_pairwise_differences( tibble_comp = subset_comp_bracketed[[ref_test]],
                                                     comparison_type = "both",
                                                     test_names = test_names_printed,
                                                     relevant_thresholds = NULL,
                                                     baseline_plot_settings = baseline_plot_settings)
      ggsave( filename = file.path(folder_of_the_figures, paste0(target_condition, "_pairwise_bracketed_", gsub("-", "", ref_test), ".png")),
              plot = plots_bracketed$combined,
              width = 16*scale_factor, height = heights[[ref_test]]*scale_factor,
              dpi = 200)
      print(paste("saved", target_condition, ref_test))
    }
  }
  return(target_condition)
})
print(outs_of_the_two)
