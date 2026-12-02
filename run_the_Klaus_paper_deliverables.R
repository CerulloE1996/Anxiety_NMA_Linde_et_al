##
## ---- Makes the paper deliverables: study overview table, Table 1, network plots, dense summary, AUC matrix -------------------------
##
##
## ---- Controls ----------------------------------------------------------------------------------------------------------------------
##
Klaus_dir <- "/home/enzocerullo/Documents/Work/PhD_work/Klaus_collab_NMA_work"
database_stem <- "DIAQANDI NWMA database updated 2026_05_11"
tex_file <- file.path(Klaus_dir, "Klaus_Overleaf_Main_tex_with_the_MR_re_fit_tables.tex")
out_dir <- file.path(Klaus_dir, "paper_deliverables_for_Klaus")
##
## the thresholds recommended for screening, on the questionnaire score
## (Klaus Linde's table of recommended cut-offs, "What we need for the main paper and appedices_2026_11_05.docx":
##  HADS-A >= 8, GAD-7 >= 10, GAD-2 >= 3, BAI >= 16, STAI-S >= 40, STAI-T >= 44, PROMIS raw score >= 22 (t-score >= 60), OASIS >= 8)
##
recommended_thresholds <- list("GAD-7" = 10,
                               "GAD-2" = 3,
                               "HADS-A" = 8,
                               "BAI" = 16,
                               "STAI-S" = 40,
                               "STAI-T" = 44,
                               "PROMIS-ASF8" = 22,
                               "OASIS" = 8)
##
source(file.path(Klaus_dir, "code", "Klaus_paper_deliverables_fns.R"))
dir.create(out_dir, showWarnings = FALSE)
##
##
## ---- Data --------------------------------------------------------------------------------------------------------------------------
##
data <- Klaus_fn_read_the_database(Klaus_dir = Klaus_dir,
                                   database_stem = database_stem)
##
##
## ---- Per-study overview table (appendix) -------------------------------------------------------------------------------------------
##
overview <- Klaus_fn_study_overview_table(data = data)
write.csv(overview, file.path(out_dir, "overview_of_the_included_studies.csv"), row.names = FALSE)
Klaus_fn_write_the_study_overview_table_tex(overview = overview,
                                            file = file.path(out_dir, "overview_of_the_included_studies.tex"),
                                            caption = paste0("Overview of the included studies ($N_{studies} = ",
                                                             nrow(overview), "$)"),
                                            label = "table_overview_of_the_included_studies",
                                            test_names_style = "paper")
Klaus_fn_write_the_study_overview_table_tex(overview = overview,
                                            file = file.path(out_dir,
                                                             "overview_of_the_included_studies_Overleaf.tex"),
                                            caption = paste0("Overview of the included studies ($N_{studies} = ",
                                                             nrow(overview), "$)"),
                                            label = "table_overview_of_the_included_studies",
                                            test_names_style = "Overleaf")
##
##
## ---- Table 1 (characteristics of the included studies) -----------------------------------------------------------------------------
##
table_1 <- Klaus_fn_table_1_counts(data = data)
write.csv(table_1, file.path(out_dir, "table_1_characteristics_of_the_included_studies.csv"), row.names = FALSE)
Klaus_fn_write_table_1_tex(table_1 = table_1,
                           file = file.path(out_dir, "table_1_characteristics_of_the_included_studies.tex"),
                           caption = "Characteristics of the included studies",
                           label = "table_1_characteristics",
                           test_names_style = "paper")
Klaus_fn_write_table_1_tex(table_1 = table_1,
                           file = file.path(out_dir,
                                            "table_1_characteristics_of_the_included_studies_Overleaf.tex"),
                           caption = "Characteristics of the included studies",
                           label = "table_1_characteristics",
                           test_names_style = "Overleaf")
print(table_1, right = FALSE)
##
##
## ---- Network plots -----------------------------------------------------------------------------------------------------------------
##
network <- Klaus_fn_network_plots(two_by_two = data$two_by_two,
                                  out_dir = out_dir,
                                  file_stem = "network_plot")
for (dx in c("AAD", "GAD")) {
      cat("\n", dx, ": N_studies and N (participants) per test\n")
      print(data.frame(test = network[[dx]]$tests, N_studies = network[[dx]]$N_studies, N = network[[dx]]$N))
      cat("direct comparisons (studies with both tests):\n")
      print(network[[dx]]$edges)
}
##
##
## ---- Dense summary of the main results, and the matrix of pairwise AUC differences -------------------------------------------------
##
dense <- Klaus_fn_dense_summary(tex_file = tex_file,
                                recommended_thresholds = recommended_thresholds)
write.csv(dense, file.path(out_dir, "dense_summary_of_the_main_results.csv"), row.names = FALSE)
Klaus_fn_write_the_dense_summary_tex(dense = dense,
                                     file = file.path(out_dir, "dense_summary_of_the_main_results.tex"),
                                     caption = paste0("Summary of the main results (both target conditions): ",
                                                      "AUC and rank of each test (primary outcome), and ",
                                                      "sensitivity (Se) and specificity (Sp) at the usual and ",
                                                      "at the Youden-optimal thresholds, Model A"),
                                     label = "table_dense_summary_of_the_main_results",
                                     test_names_style = "paper")
Klaus_fn_write_the_dense_summary_tex(dense = dense,
                                     file = file.path(out_dir,
                                                      "dense_summary_of_the_main_results_Overleaf.tex"),
                                     caption = paste0("Summary of the main results (both target conditions): ",
                                                      "AUC and rank of each test (primary outcome), and ",
                                                      "sensitivity (Se) and specificity (Sp) at the usual and ",
                                                      "at the Youden-optimal thresholds, Model A"),
                                     label = "table_dense_summary_of_the_main_results",
                                     test_names_style = "Overleaf")
print(dense, right = FALSE)
##
for (dx in c("AAD", "GAD")) {
      AUC_matrix <- Klaus_fn_pairwise_AUC_matrix(tex_file = tex_file,
                                                 dx = dx)
      write.csv(AUC_matrix, file.path(out_dir, paste0("pairwise_AUC_differences_matrix_", dx, ".csv")))
      Klaus_fn_write_the_pairwise_AUC_matrix_tex(M = AUC_matrix,
                                                 file = file.path(out_dir,
                                                                  paste0("pairwise_AUC_differences_matrix_", dx,
                                                                         ".tex")),
                                                 caption = paste0("Pairwise differences in AUC (percentage ",
                                                                  "points) between every pair of tests (row ",
                                                                  "test minus column test), Model A, ", dx),
                                                 label = paste0("table_pairwise_AUC_differences_matrix_", dx),
                                                 test_names_style = "paper")
      Klaus_fn_write_the_pairwise_AUC_matrix_tex(M = AUC_matrix,
                                                 file = file.path(out_dir,
                                                                  paste0("pairwise_AUC_differences_matrix_", dx,
                                                                         "_Overleaf.tex")),
                                                 caption = paste0("Pairwise differences in AUC (percentage ",
                                                                  "points) between every pair of tests (row ",
                                                                  "test minus column test), Model A, ", dx),
                                                 label = paste0("table_pairwise_AUC_differences_matrix_", dx),
                                                 test_names_style = "Overleaf")
      cat("\n", dx, ": pairwise AUC differences (row minus column)\n")
      print(AUC_matrix, quote = FALSE)
}
##
##
## ---- The three blocks for the Overleaf document ------------------------------------------------------------------------------------
##
Klaus_fn_write_the_Overleaf_insertions(out_dir = out_dir,
                                       file = file.path(out_dir,
                                                        "Overleaf_insertions_for_the_Klaus_document.tex"))
##
cat("\nwritten to", out_dir, "\n")
print(list.files(out_dir))
