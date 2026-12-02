##
## ---- K-fold tables for Overleaf: base Models A-D, the MR models of Model A and (exploratory) of Model C, AAD and GAD ----------
##
## make_Klaus_data_NMA_Stan_v3.R's own lines (2792-2867: base models; 2922-3242: MR models) with MetaOrdDTA's
## compare_models_k_fold_CV() and make_latex_table_k_fold_CV(). Only the file names change, to the ones of the runs:
## inform_dir FALSE; the MR models on Model A (fixed cutpoints, compound symmetry, as v3's lines) and on Model C (random
## cutpoints, compound symmetry). MR models not yet saved are left out of their table. The tables go to
## K_fold_tables_for_Overleaf.tex, with the labels of the Overleaf document.
##
{

      lines_of_v3 <-  readLines("/home/enzocerullo/Documents/Work/PhD_work/Klaus_collab_NMA_work/code/make_Klaus_data_NMA_Stan_v3.R")
      if (!all(substr(lines_of_v3[2792], 1, 25) == "kfold_Model_A <- readRDS(")) stop("substr(lines_of_v3[2792], 1, 25) == \"kfold_Model_A <- readRDS(\" is not TRUE")
      if (!all(substr(lines_of_v3[2863], 1, 39) == "comparison <- compare_models_k_fold_CV(")) stop("substr(lines_of_v3[2863], 1, 39) == \"comparison <- compare_models_k_fold_CV(\" is not TRUE")
      if (!all(substr(lines_of_v3[2926], 1, 14) == "prior_1 <- 0.5")) stop("substr(lines_of_v3[2926], 1, 14) == \"prior_1 <- 0.5\" is not TRUE")
      if (!all(lines_of_v3[3093] == "")) stop("lines_of_v3[3093] == \"\" is not TRUE")
      if (!all(substr(lines_of_v3[3155], 1, 27) == "kfold_results_list <- list(")) stop("substr(lines_of_v3[3155], 1, 27) == \"kfold_results_list <- list(\" is not TRUE")
      if (!all(substr(lines_of_v3[3234], 1, 52) == "comparison <- MetaOrdDTA:::compare_models_k_fold_CV(")) stop("substr(lines_of_v3[3234], 1, 52) == \"comparison <- MetaOrdDTA:::compare_models_k_fold_CV(\" is not TRUE")
      compare_models_k_fold_CV <-  MetaOrdDTA:::compare_models_k_fold_CV
      ## (a K-fold not yet saved: NULL, left out of the table)
      fn_readRDS_if_saved <-  function(file) {

            if (file.exists(file)) return(readRDS(file))
            return(NULL)

      }
      fn_lines_of_the_runs <-  function(lines,
                                        MR_on_Model_C) {

            lines <-  gsub("inform_dir_TRUE", "inform_dir_FALSE", lines, fixed = TRUE)
            lines <-  gsub("readRDS(", "fn_readRDS_if_saved(", lines, fixed = TRUE)
            if (MR_on_Model_C) {
                  lines <-  gsub("rand_thr_FALSECS_", "rand_thr_TRUECS_", lines, fixed = TRUE)
                  lines <-  gsub("all MR models using FIXED-C + CS", "all MR models using RAND-C + CS", lines, fixed = TRUE)
            }
            return(lines)

      }
      ## (the K-folds that are saved, and their names)
      fn_drop_the_ones_not_saved <-  function() {

            saved <-  !sapply(kfold_results_list, is.null)
            assign("kfold_results_list", kfold_results_list[saved], envir = .GlobalEnv)
            assign("model_names", model_names[saved], envir = .GlobalEnv)

      }
      latex_of_every_table <-  character(0)

}
##
## ---- Each endpoint: the base models (v3 lines 2792-2862), then the MR models (v3 lines 2922-3233) of Model A and of Model C ----
##
for (target_condition in c("AAD", "GAD")) {

      eval(parse(text = fn_lines_of_the_runs(lines_of_v3[2792:2862], MR_on_Model_C = FALSE)), envir = globalenv())
      fn_drop_the_ones_not_saved()
      comparison <-  compare_models_k_fold_CV(kfold_results_list = kfold_results_list,
                                              model_names = model_names,
                                              min_ess_threshold = 100)
      latex_of_every_table <-  c(latex_of_every_table, "",
            MetaOrdDTA:::make_latex_table_k_fold_CV(
                  comparison_results = comparison,
                  caption = paste0("K-fold cross-validation (CV) results comparing intercept-only models ($K = 12$), ",
                                   target_condition),
                  label = paste0("table_", target_condition, "_K_fold_CV")))
      ## (lines 3094-3154 only print fold assignments and K of single models, some of them not run)
      for (MR_on_Model_C in c(FALSE, TRUE)) {

            eval(parse(text = fn_lines_of_the_runs(lines_of_v3[c(2922:3093, 3155:3233)], MR_on_Model_C = MR_on_Model_C)),
                 envir = globalenv())
            fn_drop_the_ones_not_saved()
            ## (a table needs at least two K-folds: the intercept-only one and one MR model)
            if (length(kfold_results_list) < 2) next
            comparison <-  compare_models_k_fold_CV(kfold_results_list = kfold_results_list,
                                                    model_names = model_names,
                                                    min_ess_threshold = 100)
            name_of_the_model <-  if (MR_on_Model_C) {
                  "Model C: random cutpoints, compound symmetry; exploratory"
            } else {
                  "Model A: fixed cutpoints, compound symmetry"
            }
            latex_of_every_table <-  c(latex_of_every_table, "",
                  MetaOrdDTA:::make_latex_table_k_fold_CV(
                        comparison_results = comparison,
                        caption = paste0("K-fold CV ($K = 12$) of the meta-regression models (", name_of_the_model,
                                         "), ", target_condition, "; ", length(model_names) - 1,
                                         " of 15 MR models done"),
                        label = paste0("table_application_", target_condition, "_Meta_reg_kfold_cv",
                                       if (MR_on_Model_C) "_Model_C" else "")))

      }

}
writeLines(latex_of_every_table,
           "/home/enzocerullo/Documents/Work/PhD_work/Klaus_collab_NMA_work/K_fold_tables_for_Overleaf.tex")
cat(latex_of_every_table, sep = "\n")
