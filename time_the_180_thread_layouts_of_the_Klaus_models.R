##
## ---- 180-thread layout timings of the Klaus NMA models (AAD), with NicoStan's ground-truth timing function --------------------------
##
## The timing function, its settings and its grid values are those of the E5 runner
## (time_burnin_and_sampling_layouts_of_each_model_on_each_math_backend_ground_truth_and_AVX_benchmark.R);
## only the 180-thread layouts: 180 chains x 1 thread, 4 x 44, 8 x 22, 16 x 11 (threads per chain > 1 only for a
## cell with nico_reduce_sum). The libraries are the ones the Klaus fits load (frozen library of the MetaOrdDTA sim).
## Usage: Rscript time_the_180_thread_layouts_of_the_Klaus_models.R <cell> <sampling | burnin> [dry_run]
##        <cell>: A_neither, A_auto, A_nico_reduce_sum, A_both, D_neither, D_auto, D_nico_reduce_sum, D_both
##
{

      .libPaths(c("/home/enzocerullo/R/frozen_library_of_the_MetaOrdDTA_sim", .libPaths()))
      loadNamespace("NicoStan")
      ## (the current timing function, read from NicoStan's source, run inside the frozen NicoStan's namespace)
      environment_of_the_timing_function <-  list2env(list(), parent = getNamespace("NicoStan"))
      source(file.path("/home/enzocerullo/Documents/Work/PhD_work/R_packages/NicoStan/inst/NicoStan/R",
                           "R_fn_time_burnin_and_sampling_layouts_of_Stan_model_on_each_math_backend.R"), local = environment_of_the_timing_function)
      fn_time_layouts <-  get("fn_time_burnin_and_sampling_layouts_of_Stan_model_on_each_math_backend",
                              envir = environment_of_the_timing_function)
      ## (the AUTO-CHUNKING library check of the live converter: the AUTO-on libraries are built by it)
      folder_of_the_live_R <-  "/home/enzocerullo/Documents/Work/PhD_work/R_packages/NicoStan/inst/NicoStan/R"
      live_check_of_AUTO_CHUNKING <-  list2env(list(), parent = getNamespace("NicoStan"))
      for (file_name in c("R_fn_auto_chunk_the_sums_over_rows_in_generated_Stan_cpp.R",
                          "R_fn_prepare_auto_chunked_BridgeStan_build.R")) {

            source(file.path(folder_of_the_live_R, file_name), local = live_check_of_AUTO_CHUNKING)

      }
      utils::assignInNamespace("R_fn_check_auto_chunked_BridgeStan_library",
                               live_check_of_AUTO_CHUNKING$R_fn_check_auto_chunked_BridgeStan_library,
                               ns = "NicoStan")
      arguments <-  commandArgs(trailingOnly = TRUE)
      cell <-  arguments[1]
      phase <-  arguments[2]
      dry_run <-  ("dry_run" %in% arguments)
      if (!all(phase %in% c("sampling", "burnin"))) stop("phase %in% c(\"sampling\", \"burnin\") is not TRUE")
      Klaus_dir <-  "/home/enzocerullo/Documents/Work/PhD_work/Klaus_collab_NMA_work"
      cache_folder <-  "/home/enzocerullo/.cache/R/MetaOrdDTA/NicoStan_fused_AVX/library"
      output_folder <-  file.path(Klaus_dir, "timings_of_the_180_thread_layouts")
      dir.create(output_folder, showWarnings = FALSE, recursive = TRUE)

}
##
## ---- The build arguments of the libraries (as MetaOrdDTA's NicoStan route builds them) ----------------------------------------------
##
{

      compiler_flags <-  paste("-O3 -march=native -mtune=native -mfma -mavx2 -mavx512f -mavx512vl -mavx512dq",
                               "-DNICOSIMD_SIMD_LUB_CONSTRAIN")
      make_args <-  c("STAN_THREADS=true", "PRECOMPILED_HEADERS=false",
                      paste0("CXXFLAGS_OPTIM=", shQuote(compiler_flags)))
      stanc_args <-  c(paste0("--include-paths=", file.path(cache_folder, "stan_functions")), "--allow-undefined")
      user_header <-  system.file("include", "NicoSIMD", "stan_external_functions_of_NicoSIMD.hpp",
                                  package = "NicoSIMD")
      model_letter <-  substr(cell, 1, 1)
      name_of_the_model <-  if (model_letter == "A") "DTA_NMA_Nyaga_ord_biv_FIXEDthr" else
                                  "DTA_NMA_Nyaga_ord_biv_RANDthr_kappa"
      nuisance_blocks <-  if (model_letter == "A") c("beta_eta_z", "beta_delta_z_vec") else
                                c("beta_eta_z", "beta_delta_z_vec", "C_raw_vec")
      with_nico_reduce_sum <-  grepl("nico_reduce_sum|both", cell)
      with_auto_chunking <-  grepl("auto|both", cell)
      if (with_nico_reduce_sum) stop(paste0(cell, ": the nico_reduce_sum libraries are added once built and checked"))
      arguments_of_build <-  list(Stan_model_file_path           = file.path(cache_folder,
                                                                             paste0(name_of_the_model,
                                                                                    "_NicoStan_fused_AVX512_",
                                                                                    "nuisance_first.stan")),
                                  Stan_cpp_user_header           = user_header,
                                  stanc_args                     = stanc_args,
                                  make_args                      = make_args,
                                  auto_chunking                  = with_auto_chunking,
                                  auto_chunking_with_reduce_sum  = FALSE)

}
##
## ---- The AAD data of the model (99 studies; N = the studies, the units of the chunks) -------------------------------------------------
##
{

      data_file <-  file.path(Klaus_dir, "derived_data", "data_of_the_layout_timings",
                              paste0("Stan_data_list_AAD_model_", model_letter, ".rds"))
      Stan_data_list <-  readRDS(data_file)
      if (!is.null(Stan_data_list$stan_data_list)) Stan_data_list <-  Stan_data_list$stan_data_list
      if (!all(Stan_data_list$n_studies == 99)) stop("Stan_data_list$n_studies == 99 is not TRUE")
      if (!all(Stan_data_list$compound_symmetry == (if (model_letter == "A") 1 else 0))) stop("Stan_data_list$compound_symmetry == (if (model_letter == \"A\") 1 else 0) is not TRUE")
      Stan_data_list$N <-  as.integer(Stan_data_list$n_studies)
      Stan_data_list$chunk_size <-  as.integer(Stan_data_list$n_studies)

}
##
## ---- The 180-thread layouts of the E5 grid, one timing call per number of chains -------------------------------------------------------
##
{

      layouts <-  if (with_nico_reduce_sum) list("180" = 1, "4" = 44, "8" = 22, "16" = 11) else list("180" = 1)
      num_chunks_of_each_listed_N <-  if (with_nico_reduce_sum || with_auto_chunking) {
            list("500"   = c(1, 2, 4, 8),
                 "2500"  = c(1, 4, 8, 32, 64, 128, 256),
                 "10000" = c(1, 4, 8, 32, 64, 128, 256, 512, 1024),
                 "50000" = c(1, 8, 32, 64, 128, 256, 512, 1024, 2048, 4096))
      } else {
            list("500" = 1, "2500" = 1, "10000" = 1, "50000" = 1)
      }
      output_file <-  file.path(output_folder, paste0("layouts_of_Klaus_AAD_model_", cell, ".csv"))
      for (n_chains_name in names(layouts)) {

            n_chains_of_this_call <-  as.numeric(n_chains_name)
            threads_per_chain_of_this_call <-  layouts[[n_chains_name]]
            result <-  fn_time_layouts(
                  n_chains_burnin                          = n_chains_of_this_call,
                  arguments_of_build_of_each_math_backend  = list(AVX512 = arguments_of_build),
                  Stan_data_list_of_each_N                 = list("99" = Stan_data_list),
                  output_file                              = output_file,
                  n_CPUs                                   = 180,
                  phases_to_time                           = phase,
                  threads_per_chain_of_burnin_grid         = threads_per_chain_of_this_call,
                  threads_per_chain_of_sampling_grid       = threads_per_chain_of_this_call,
                  num_chunks_of_each_listed_N              = num_chunks_of_each_listed_N,
                  fewest_num_chunks_of_grid                = 1,
                  target_seconds_of_timed_call             = 1.5,
                  L_may_be_lowered_when_the_fewest_iterations_last_longer_than_the_target  = TRUE,
                  minimum_seconds_of_timed_call            = 0.5,
                  fn_snapshot_hardware_counters            = NULL,
                  dry_run                                  = dry_run,
                  initial_values_of_the_chains_of_each_N   = NULL,
                  n_nuisance_owned_by_NicoStan_of_each_N   = NULL,
                  names_of_the_nuisance_blocks_of_a_regular_library  = nuisance_blocks,
                  nuisance_metric_of_the_sampling_timings  = "identity",
                  mode_of_the_timings                      = "ground_truth",
                  n_chains_sampling                        = n_chains_of_this_call,
                  most_num_chunks_of_grid                  = Inf,
                  L_preferred                              = 10,
                  predicted_seconds_of_setup_of_each_layout  = 0.3,
                  most_minutes_of_everything               = 60,
                  maximum_seconds_of_each_sampling_timed_call  = Inf,
                  fewest_seconds_of_each_ground_truth_timed_call  = 1,
                  most_seconds_of_each_ground_truth_timed_call    = 2,
                  most_seconds_of_a_ground_truth_timed_call_of_one_leapfrog_step = Inf,
                  seconds_of_the_short_call_that_screens_each_layout  = 0.1,
                  fraction_slower_than_the_fastest_so_far_above_which_a_layout_keeps_its_short_call_only  = Inf,
                  L_of_the_untimed_warm_up_iteration       = 1)
            message(paste0(cell, " ", phase, ": ", n_chains_of_this_call, " chains x ",
                           threads_per_chain_of_this_call, " threads done"))

      }

}
