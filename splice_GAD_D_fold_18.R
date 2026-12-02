##
## ---- GAD Model D K-fold: fold 18 replaced by its re-run (same fold, settings and seed; ALICE) -----------------------------------------
##
## The saved fold 18 had min ESS 18 and R-hat 1.50. Its re-run is put in its place, and the K-fold's pointwise elpd,
## elpd, SE, min ESS and max R-hat are made again with MetaOrdDTA's own functions (R_fn_K_fold_CV.R lines 787-797
## and 890-891), so that the file reads as if fold 18 had been the re-run.
##
{

      folder_of_the_results <-  "/home/enzocerullo/Documents/Work/PhD_work/Klaus_collab_NMA_work/application_results_real_data/GAD"
      file_of_the_K_fold <-  list.files(folder_of_the_results,
                                        pattern = "^seed_1_K_fold_.*intercept_only_1.*rand_thr_TRUECS_FALSE.*applied_results[.]RDS$",
                                        full.names = TRUE)
      if (!(length(file_of_the_K_fold) == 1)) stop("length(file_of_the_K_fold) == 1 is not TRUE")
      file_of_the_re_run <-  file.path(folder_of_the_results, "fold_18_of_GAD_D_re_run_on_ALICE.rds")
      fold <-  18
      ##
      saved <-  readRDS(file_of_the_K_fold)
      outs_kfold <-  saved$outs_kfold
      outs_of_the_fold <-  readRDS(file_of_the_re_run)
      fold_result <-  outs_kfold$fold_results[[fold]]
      cat("fold 18 before: elpd", fold_result$elpd, "; min ESS", fold_result$min_ESS,
          "; max R-hat", fold_result$max_rhat, "\n")

}
##
## ---- The re-run in place of fold 18 (as the worker fills a fold's result) ------------------------------------------------------------
##
{

      metrics <-  MetaOrdDTA:::kfold_fold_metrics(outs_of_the_fold$log_lik_study_array,
                                                  fold_result$holdout_studies)
      fold_result$status <-  "completed"
      fold_result$elpd <-  metrics$elpd
      fold_result$pointwise_elpd <-  metrics$pointwise_elpd
      fold_result$tibble_all <-  outs_of_the_fold$tibble_all
      fold_result$beta_mu <-  outs_of_the_fold$beta_mu
      fold_result$beta_sigma <-  outs_of_the_fold$beta_sigma
      fold_result$beta_tau <-  outs_of_the_fold$beta_tau
      fold_result$log_lik_study_array <-  outs_of_the_fold$log_lik_study_array
      fold_result$min_ESS <-  outs_of_the_fold$min_ESS
      fold_result$max_rhat <-  outs_of_the_fold$max_rhat
      fold_result$divergences <-  outs_of_the_fold$divergences
      fold_result$seconds_of_the_fit <-  outs_of_the_fold$seconds_of_the_fit
      fold_result$so_file <-  outs_of_the_fold$so_file
      outs_kfold$fold_results[[fold]] <-  fold_result
      cat("fold 18 after:  elpd", fold_result$elpd, "; min ESS", fold_result$min_ESS,
          "; max R-hat", fold_result$max_rhat, "\n")

}
##
## ---- The K-fold's elpd, SE, min ESS and max R-hat made again -------------------------------------------------------------------------
##
{

      n_studies <-  length(outs_kfold$pointwise_elpd)
      cat("before: elpd_kfold", outs_kfold$elpd_kfold, "; SE", outs_kfold$se_elpd, "\n")
      outs_kfold$pointwise_elpd <-  MetaOrdDTA:::kfold_pointwise_from_results(outs_kfold$fold_results, n_studies)
      elpd_summary <-  MetaOrdDTA:::kfold_elpd_summary(outs_kfold$pointwise_elpd)
      outs_kfold$elpd_kfold <-  elpd_summary$elpd_kfold
      outs_kfold$se_elpd <-  elpd_summary$se_elpd
      outs_kfold$min_ESS_vec[fold] <-  fold_result$min_ESS
      outs_kfold$max_rhat_vec[fold] <-  fold_result$max_rhat
      cat("after:  elpd_kfold", outs_kfold$elpd_kfold, "; SE", outs_kfold$se_elpd, "\n")
      saved$outs_kfold <-  outs_kfold
      saveRDS(saved, file_of_the_K_fold)
      cat("saved:", file_of_the_K_fold, "\n")

}
