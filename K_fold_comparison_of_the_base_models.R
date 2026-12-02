##
## ---- K-fold comparison of the base models (A-D, intercept only), AAD and GAD ------------------------------------------------------
##
{

      options(width = 200)
      results_dir <- "/home/enzocerullo/Documents/Work/PhD_work/Klaus_collab_NMA_work/application_results_real_data"
      model_names <- c(A = "rand_thr_FALSECS_TRUE",
                       B = "rand_thr_FALSECS_FALSE",
                       C = "rand_thr_TRUECS_TRUE",
                       D = "rand_thr_TRUECS_FALSE")
      tables_list <- list()

}
##
## ---- One table per target condition --------------------------------------------------------------------------------------------------
##
for (target_condition in c("AAD", "GAD")) {

      files <- list.files(file.path(results_dir, target_condition),
                          pattern = "K_fold_.*intercept_only_1.*applied_results[.]RDS$",
                          full.names = TRUE)
      rows <- list()
      pointwise_list <- list()
      for (model_letter in names(model_names)) {

            file <- files[grepl(model_names[[model_letter]], files, fixed = TRUE)]
            if (length(file) != 1) next
            outs_kfold <- readRDS(file)$outs_kfold
            pointwise_list[[model_letter]] <- outs_kfold$pointwise_elpd
            ## (min ESS = min of the bulk, tail and theta-squared ESS over every fold, from each fold's own summary)
            fn_min_ESS_over_the_folds <- function(pattern) {

                  min_ESS_of_each_fold <- sapply(outs_kfold$fold_results, function(fold_result) {

                        t <- fold_result$tibble_all
                        t <- t[which(grepl(pattern, t$parameter) * (t$sd > 0) == 1), ]
                        return(min(t$n_eff, t$n_eff_tail, t$n_eff_sd, na.rm = TRUE))

                  })
                  return(round(min(min_ESS_of_each_fold, na.rm = TRUE)))

            }
            rows[[model_letter]] <- data.frame(model = model_letter,
                                               elpd_kfold = round(outs_kfold$elpd_kfold, 2),
                                               se_elpd = round(outs_kfold$se_elpd, 2),
                                               min_ESS_Se = fn_min_ESS_over_the_folds("^Se_baseline\\["),
                                               min_ESS_Sp = fn_min_ESS_over_the_folds("^Sp_baseline\\["),
                                               min_ESS_log_lik_study = fn_min_ESS_over_the_folds("^log_lik_study\\["),
                                               max_R_hat = round(max(outs_kfold$max_rhat_vec, na.rm = TRUE), 4))
            rows[[model_letter]]$min_ESS <- min(rows[[model_letter]]$min_ESS_Se,
                                                rows[[model_letter]]$min_ESS_Sp,
                                                rows[[model_letter]]$min_ESS_log_lik_study)

      }
      if (length(rows) == 0) next
      table_of_models <- do.call(rbind, rows)
      best <- table_of_models$model[which.max(table_of_models$elpd_kfold)]
      table_of_models$elpd_diff_vs_best <- NA_real_
      table_of_models$se_of_diff <- NA_real_
      for (m in table_of_models$model) {

            d <- pointwise_list[[m]] - pointwise_list[[best]]
            table_of_models$elpd_diff_vs_best[table_of_models$model == m] <- round(sum(d), 2)
            table_of_models$se_of_diff[table_of_models$model == m] <- round(sqrt(length(d) * stats::var(d)), 2)

      }
      cat("\n####", target_condition, " (best: Model", best, ")\n")
      print(table_of_models, row.names = FALSE)
      tables_list[[target_condition]] <- table_of_models

}
saveRDS(tables_list, "/home/enzocerullo/Documents/Work/PhD_work/Klaus_collab_NMA_work/K_fold_comparison_of_the_base_models.rds")
