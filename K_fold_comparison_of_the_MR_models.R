##
## ---- K-fold comparison of the MR models (MR 1-15 against intercept only), Models C and A, AAD and GAD -------------------------------
##
{

      options(width = 200)
      results_dir <- "/home/enzocerullo/Documents/Work/PhD_work/Klaus_collab_NMA_work/application_results_real_data"
      model_names <- c(A = "rand_thr_FALSECS_TRUE",
                       C = "rand_thr_TRUECS_TRUE")
      ## (the covariates of each MR model, make_Klaus_data_NMA_Stan_v3.R lines 948-1160)
      covariates_of_each_MR_model <- c(MR_model_1  = "logit_prev_GAD",
                                       MR_model_2  = "ref_test",
                                       MR_model_3  = "study_setting",
                                       MR_model_4  = "RoB",
                                       MR_model_5  = "logit_prev_GAD + ref_test + study_setting + RoB",
                                       MR_model_6  = "logit_prev_GAD + ref_test",
                                       MR_model_7  = "logit_prev_GAD + study_setting",
                                       MR_model_8  = "logit_prev_GAD + RoB",
                                       MR_model_9  = "ref_test + study_setting",
                                       MR_model_10 = "ref_test + RoB",
                                       MR_model_11 = "study_setting + RoB",
                                       MR_model_12 = "logit_prev_GAD + ref_test + study_setting",
                                       MR_model_13 = "logit_prev_GAD + ref_test + RoB",
                                       MR_model_14 = "logit_prev_GAD + study_setting + RoB",
                                       MR_model_15 = "ref_test + study_setting + RoB")
      tables_list <- list()

}
##
## ---- The min ESS over the folds of one K-fold (min of the bulk, tail and theta-squared ESS, each fold's own summary) --------------
##
fn_min_ESS_over_the_folds <- function(outs_kfold,
                                      pattern) {

      min_ESS_of_each_fold <- sapply(outs_kfold$fold_results, function(fold_result) {

            t <- fold_result$tibble_all
            t <- t[which(grepl(pattern, t$parameter) * (t$sd > 0) == 1), ]
            return(min(t$n_eff, t$n_eff_tail, t$n_eff_sd, na.rm = TRUE))

      })
      return(round(min(min_ESS_of_each_fold, na.rm = TRUE)))

}
##
## ---- One table per target condition and model ----------------------------------------------------------------------------------------
##
for (target_condition in c("AAD", "GAD")) {

      for (model_letter in names(model_names)) {

            files <- list.files(file.path(results_dir, target_condition),
                                pattern = paste0("K_fold_.*", model_names[[model_letter]], ".*applied_results[.]RDS$"),
                                full.names = TRUE)
            ## (the intercept-only K-fold of the same model: the reference of every paired difference)
            file_of_the_base <- files[grepl("intercept_only_1", files, fixed = TRUE)]
            if (length(file_of_the_base) != 1) next
            outs_of_the_base <- readRDS(file_of_the_base)$outs_kfold
            rows <- list()
            for (MR_model in c("intercept_only", names(covariates_of_each_MR_model))) {

                  if (MR_model == "intercept_only") {
                        outs_kfold <- outs_of_the_base
                  } else {
                        file <- files[grepl(paste0("_", MR_model, "_applied_results"), files, fixed = TRUE)]
                        if (length(file) != 1) next
                        outs_kfold <- readRDS(file)$outs_kfold
                  }
                  d <- outs_kfold$pointwise_elpd - outs_of_the_base$pointwise_elpd
                  rows[[MR_model]] <- data.frame(MR_model = MR_model,
                                                 covariates = if (MR_model == "intercept_only") "none" else
                                                                    covariates_of_each_MR_model[[MR_model]],
                                                 elpd_kfold = round(outs_kfold$elpd_kfold, 2),
                                                 se_elpd = round(outs_kfold$se_elpd, 2),
                                                 elpd_diff_vs_intercept_only = round(sum(d), 2),
                                                 se_of_diff = round(sqrt(length(d) * stats::var(d)), 2),
                                                 min_ESS_Se = fn_min_ESS_over_the_folds(outs_kfold, "^Se_baseline\\["),
                                                 min_ESS_Sp = fn_min_ESS_over_the_folds(outs_kfold, "^Sp_baseline\\["),
                                                 min_ESS_log_lik_study = fn_min_ESS_over_the_folds(outs_kfold,
                                                                                                   "^log_lik_study\\["),
                                                 max_R_hat = round(max(outs_kfold$max_rhat_vec, na.rm = TRUE), 4))

            }
            table_of_models <- do.call(rbind, rows)
            cat("\n####", target_condition, "Model", model_letter, "\n")
            print(table_of_models, row.names = FALSE)
            tables_list[[paste0(target_condition, "_", model_letter)]] <- table_of_models

      }

}
saveRDS(tables_list, "/home/enzocerullo/Documents/Work/PhD_work/Klaus_collab_NMA_work/K_fold_comparison_of_the_MR_models.rds")
