##
## ---- Start-up of every R process of the Klaus runs (the main process and each K-fold worker; R_PROFILE_USER) ---------------------
##
## NicoStan and NicoSIMD from the frozen library; the AUTO-CHUNKING library check of NicoStan replaced by a check
## that the library is one of the two builds every run of this analysis uses (fixed and random cutpoints), each
## matching its own build receipt (library, Stan file and converted C++).
##
{

      frozen_library <-  "/home/enzocerullo/R/frozen_library_of_the_MetaOrdDTA_sim"
      .libPaths(c(frozen_library, .libPaths()))
      loadNamespace("NicoStan")
      if (!all(substr(find.package("NicoStan"), 1, nchar(frozen_library)) == frozen_library)) stop("substr(find.package(\"NicoStan\"), 1, nchar(frozen_library)) == frozen_library is not TRUE")
      md5_of_the_libraries_of_the_analysis <-  c(
            DTA_NMA_Nyaga_ord_biv_FIXEDthr_NicoStan_fused_AVX512_nuisance_first_auto_chunked_model.so =
                  "c9ac5bfd7ee55731eb8b02aa3ecbf519",
            DTA_NMA_Nyaga_ord_biv_RANDthr_kappa_NicoStan_fused_AVX512_nuisance_first_auto_chunked_model.so =
                  "722a114978933bb3e5bd4a1ba55654bd")
      fn_check_the_AUTO_CHUNKING_library_of_the_analysis <-  local({

            md5_of_the_libraries_of_the_analysis <-  md5_of_the_libraries_of_the_analysis
            function(library) {

                  record <-  readRDS(sub("_model[.]so$", "_auto_chunking_report.rds", library))
                  md5_of_the_library <-  unname(tools::md5sum(library))
                  md5_of_the_build <-  unname(md5_of_the_libraries_of_the_analysis[basename(library)])
                  md5_of_the_converted_cpp <-  unname(tools::md5sum(record$generated_cpp))
                  if (!isTRUE(record$converted) || is.null(record$wrapper) ||
                      grepl("_auto_chunked[.]stan$", record$source) || !is.null(record$rows_per_tile) ||
                      !identical(record$N_chunks_of_auto_chunking, "read from the model's data") ||
                      !identical(md5_of_the_library, md5_of_the_build) ||
                      !identical(md5_of_the_library, record$library_md5) ||
                      !identical(record$source_md5, unname(tools::md5sum(record$source))) ||
                      !identical(record$converted_generated_cpp_md5, md5_of_the_converted_cpp)) {

                        stop("Not an AUTO-CHUNKING library of this analysis, or not as its receipt says: ",
                             library)

                  }
                  return(value_not_printed <- record)

            }

      })
      utils::assignInNamespace("R_fn_check_auto_chunked_BridgeStan_library",
                               fn_check_the_AUTO_CHUNKING_library_of_the_analysis,
                               ns = "NicoStan")
      rm(frozen_library, md5_of_the_libraries_of_the_analysis, fn_check_the_AUTO_CHUNKING_library_of_the_analysis)

}
##
## ---- Each NicoStan fit: the free C heap handed back to the system before and after it (malloc_trim) ------------------------
##
## (glibc keeps the memory freed after each fit in the C heap, so a K-fold worker grows by every fold's draws)
##
{

      dyn.load(file.path("/home/enzocerullo/Documents/Work/PhD_work/Klaus_collab_NMA_work/code",
                         "return_the_free_C_heap_to_the_system.so"))
      loadNamespace("MetaOrdDTA")
      fn_return_the_free_C_heap_to_the_system <-  function() {

            gc(full = TRUE)
            value_not_printed <- .Call("return_the_free_C_heap_to_the_system",
                            PACKAGE = "return_the_free_C_heap_to_the_system")

      }
      fn_sample_model_with_NicoStan_and_return_the_free_C_heap <-  local({

            sample_model_with_NicoStan <-  get("R_fn_sample_model_with_NicoStan",
                                             envir = getNamespace("MetaOrdDTA"))
            fn_return_the_free_C_heap_to_the_system <-  fn_return_the_free_C_heap_to_the_system
            function(...) {

                  fn_return_the_free_C_heap_to_the_system()
                  outs <-  sample_model_with_NicoStan(...)
                  fn_return_the_free_C_heap_to_the_system()
                  return(outs)

            }

      })
      utils::assignInNamespace("R_fn_sample_model_with_NicoStan",
                               fn_sample_model_with_NicoStan_and_return_the_free_C_heap,
                               ns = "MetaOrdDTA")
      rm(fn_return_the_free_C_heap_to_the_system, fn_sample_model_with_NicoStan_and_return_the_free_C_heap)

}
