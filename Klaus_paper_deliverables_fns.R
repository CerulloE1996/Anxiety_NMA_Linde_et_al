##
## ---- Functions for the Linde et al paper: study overview table, Table 1, network plots, dense summary ------------------------------
##
## Data: the 2026_05_11 database (2x2 tables and descriptive sheets as csv). Results: the LaTeX tables of the
## Klaus Overleaf document (made by MetaOrdDTA's R_fn_ranks_Youden_and_accuracy_at_thresholds.R).
##
##
## ---- Names and codes ---------------------------------------------------------------------------------------------------------------
##
Klaus_test_names_in_the_database <- c("GAD-7",
                                      "GAD-2",
                                      "HADS",
                                      "BAI",
                                      "STAI-S",
                                      "STAI-T",
                                      "PROMIS-SF-v1.0–Anxiety 8a",
                                      "OASIS")
##
Klaus_test_names_for_the_paper <- c("GAD-7",
                                    "GAD-2",
                                    "HADS-A",
                                    "BAI",
                                    "STAI-S",
                                    "STAI-T",
                                    "PROMIS-ASF8",
                                    "OASIS")
##
Klaus_test_names_in_the_Overleaf_tables <- c("GAD-7",
                                             "GAD-2",
                                             "HADS",
                                             "BAI",
                                             "STAI\\_S",
                                             "STAI\\_T",
                                             "PROMIS",
                                             "OASIS")
##
Klaus_setting_labels <- c("1" = "Non-healthcare",
                          "2" = "Clinical, across conditions",
                          "3" = "Clinical, specific condition")
##
Klaus_population_labels <- c("10" = "Non-healthcare, other",
                             "11" = "General population",
                             "12" = "Elderly",
                             "20" = "Mixed, other",
                             "21" = "Unselected primary care",
                             "30" = "Specific disease, other",
                             "31" = "Neurology: epilepsy",
                             "32" = "Neurology: other",
                             "33" = "Cardiology",
                             "34" = "Oncology",
                             "35" = "Pregnancy / perinatal")
##
## The shift between the threshold index of the fitted data and the questionnaire score (STAI = score - 20,
## PROMIS = raw score - 8); every other questionnaire is on its own score.
## The supplementary tables of the paper now show the original scores, so once tex_file is refreshed from the
## paper, the STAI and PROMIS shifts below go to 0 (the local tex_file still holds the shifted thresholds).
##
Klaus_threshold_shift_to_the_score <- c("GAD-7" = 0,
                                        "GAD-2" = 0,
                                        "HADS-A" = 0,
                                        "BAI" = 0,
                                        "STAI-S" = 20,
                                        "STAI-T" = 20,
                                        "PROMIS-ASF8" = 8,
                                        "OASIS" = 0)
##
##
## ---- Read the database -------------------------------------------------------------------------------------------------------------
##
Klaus_fn_read_the_database <- function(Klaus_dir,
                                       database_stem) {

      two_by_two <- read.csv(file.path(Klaus_dir, paste0(database_stem, "_2x2_tables.csv")),
                             check.names = FALSE)
      names(two_by_two) <- gsub("\n", " ", names(two_by_two))
      names(two_by_two)[1:6] <- c("study", "author", "year", "dx", "test", "cutoff")
      two_by_two$n_analysed <- two_by_two[["n analyzed"]]
      two_by_two$published <- two_by_two[["Cut-off published?"]]
      two_by_two$test_paper <- Klaus_test_names_for_the_paper[match(two_by_two$test,
                                                                   Klaus_test_names_in_the_database)]
      ##
      descriptive <- read.csv(file.path(Klaus_dir, paste0(database_stem, "_descriptive_full.csv")),
                              check.names = FALSE)
      names(descriptive)[1] <- "study"
      ##
      list(two_by_two = two_by_two,
           descriptive = descriptive)

}
##
##
## ---- LaTeX helpers -----------------------------------------------------------------------------------------------------------------
##
##
## ---- LaTeX styling of the Overleaf document: bold headers, the document's test names, $\geq$ thresholds, 2 x 2 ---------------------
##
Klaus_fn_bold <- function(x) {

      paste0("\\textbf{", x, "}")

}
##
Klaus_fn_test_name_in_the_document <- function(test_paper,
                                               test_names_style) {

      if (test_names_style == "Overleaf") {
            Klaus_test_names_in_the_Overleaf_tables[match(test_paper, Klaus_test_names_for_the_paper)]
      } else {
            Klaus_fn_escape_latex(test_paper)
      }

}
##
Klaus_fn_threshold_latex <- function(threshold_text) {

      ifelse(grepl("^>= ", threshold_text),
             paste0("$\\geq ", sub("^>= ", "", threshold_text), "$"),
             threshold_text)

}
##
Klaus_fn_two_by_two_latex <- function(x) {

      gsub("2x2", "$2 \\\\times 2$", x)

}
##
Klaus_fn_escape_latex <- function(x) {

      x <- gsub("\\\\", "\\\\textbackslash{}", x)
      x <- gsub("([&%$#_{}])", "\\\\\\1", x)
      x <- gsub("~", "\\\\textasciitilde{}", x)
      x <- gsub("–", "-", x)
      x <- gsub("≥", "$\\\\geq$ ", x)
      x

}
##
Klaus_fn_median_q1_q3 <- function(x,
                                  digits) {

      x <- x[!is.na(x)]
      q <- stats::quantile(x, c(0.5, 0.25, 0.75))
      sprintf(paste0("%.", digits, "f (%.", digits, "f/%.", digits, "f)"), q[1], q[2], q[3])

}
##
Klaus_fn_n_pct <- function(n,
                           total) {

      sprintf("%d (%.0f%%)", n, 100 * n / total)

}
##
##
## ---- The per-study overview table (one row per study) ------------------------------------------------------------------------------
##
Klaus_fn_study_overview_table <- function(data) {

      two_by_two <- data$two_by_two
      descriptive <- data$descriptive
      ##
      ## one row per study: the first publication's descriptors, every publication's author and year
      ##
      studies <- sort(unique(descriptive$study))
      rows <- lapply(studies, function(s) {
            d <- descriptive[descriptive$study == s, , drop = FALSE]
            pubs <- paste(paste(gsub("^\\s+|\\s+$", "", d$Author), d$Year), collapse = "; ")
            first <- d[1, , drop = FALSE]
            tests_of <- function(dx) {
                  t <- two_by_two[two_by_two$study == s & two_by_two$dx == dx, , drop = FALSE]
                  if (nrow(t) == 0) return("")
                  counts <- tapply(t$cutoff, t$test_paper, function(c) length(unique(c)))
                  kept <- Klaus_test_names_for_the_paper %in% names(counts)
                  counts <- counts[Klaus_test_names_for_the_paper[kept]]
                  paste(sprintf("%s (%d)", names(counts), counts), collapse = ", ")
            }
            n_of <- function(dx) {
                  t <- two_by_two[two_by_two$study == s & two_by_two$dx == dx, , drop = FALSE]
                  if (nrow(t) == 0) return(NA_integer_)
                  max(t$n_analysed, na.rm = TRUE)
            }
            data.frame(study = s,
                       publications = pubs,
                       country = gsub("^\\s+|\\s+$", "", first$Country),
                       setting = Klaus_setting_labels[as.character(first$setting_new)],
                       population = Klaus_population_labels[as.character(first$Population)],
                       reference_standard = gsub("^\\s+|\\s+$", "", first$ReferenceBrookeLevis),
                       reference_standard_detail = gsub("^\\s+|\\s+$", "", first[["Reference Standard"]]),
                       diagnostic_criteria = gsub("^\\s+|\\s+$", "", first[["DSM-IV or DSM 5"]]),
                       n_analysed = first[["n anal"]],
                       n_analysed_AAD = n_of("AAD"),
                       n_analysed_GAD = n_of("GAD"),
                       percent_female = suppressWarnings(as.numeric(first[["% female"]])),
                       mean_age = gsub("^\\s+|\\s+$", "", as.character(first$Mean_age)),
                       prevalence_AAD = first$Prevalence_AAD,
                       prevalence_GAD = first$Prevalence_GAD,
                       index_tests_AAD = tests_of("AAD"),
                       index_tests_GAD = tests_of("GAD"),
                       low_risk_of_bias = gsub("^\\s+|\\s+$", "", first[["Low Overall RoB?"]]),
                       stringsAsFactors = FALSE)
      })
      do.call(rbind, rows)

}
##
Klaus_fn_write_the_study_overview_table_tex <- function(overview,
                                                        file,
                                                        caption,
                                                        label,
                                                        test_names_style) {

      fmt_prev <- function(p) ifelse(is.na(p), "--", sprintf("%.0f", 100 * p))
      fmt_num <- function(x) ifelse(is.na(x), "--", as.character(x))
      tests_in_the_document <- function(x) {
            if (test_names_style == "Overleaf") {
                  document_names <- gsub("\\\\", "", Klaus_test_names_in_the_Overleaf_tables)
                  for (k in seq_along(Klaus_test_names_for_the_paper)) {
                        x <- gsub(paste0("\\b", Klaus_test_names_for_the_paper[k], "\\b"), document_names[k], x)
                  }
            }
            x
      }
      overview$index_tests_AAD <- tests_in_the_document(overview$index_tests_AAD)
      overview$index_tests_GAD <- tests_in_the_document(overview$index_tests_GAD)
      body <- sprintf("%d & %s & %s & %s & %s & %s & %s & %s & %s & %s & %s & %s & %s \\\\",
                      overview$study,
                      Klaus_fn_escape_latex(overview$publications),
                      Klaus_fn_escape_latex(overview$country),
                      Klaus_fn_escape_latex(overview$setting),
                      Klaus_fn_escape_latex(overview$population),
                      Klaus_fn_escape_latex(overview$reference_standard),
                      Klaus_fn_escape_latex(overview$diagnostic_criteria),
                      fmt_num(overview$n_analysed),
                      fmt_num(ifelse(is.na(overview$percent_female), NA,
                                     sprintf("%.0f", overview$percent_female))),
                      fmt_prev(overview$prevalence_AAD),
                      fmt_prev(overview$prevalence_GAD),
                      Klaus_fn_escape_latex(ifelse(overview$index_tests_AAD == "", "--",
                                                   overview$index_tests_AAD)),
                      Klaus_fn_escape_latex(ifelse(overview$index_tests_GAD == "", "--",
                                                   overview$index_tests_GAD)))
      header_names <- c("\\#", "Publication(s)", "Country", "Setting", "Population", "Reference standard",
                        "Criteria", "$N$", "\\% female", "Prev. AAD (\\%)", "Prev. GAD (\\%)",
                        "Index tests, AAD (thresholds)", "Index tests, GAD (thresholds)")
      header <- paste0(paste(Klaus_fn_bold(header_names), collapse = " & "), " \\\\")
      head <- c("\\begin{landscape}",
                "\\newcolumntype{P}[1]{>{\\raggedright\\arraybackslash}p{#1}}",
                "\\scriptsize",
                "\\setlength{\\tabcolsep}{3pt}",
                paste0("\\begin{longtable}{r P{3.0cm} P{1.6cm} P{1.9cm} P{2.0cm} P{1.3cm} P{1.1cm} r r r r ",
                       "P{2.9cm} P{2.9cm}}"),
                paste0("\\caption{", caption, "}\\label{", label, "} \\\\"),
                "\\toprule",
                header,
                "\\midrule",
                "\\endfirsthead",
                "\\toprule",
                header,
                "\\midrule",
                "\\endhead",
                "\\midrule",
                "\\multicolumn{13}{r}{\\textit{Continued on the next page}} \\\\",
                "\\endfoot",
                "\\bottomrule",
                paste0("\\multicolumn{13}{p{24cm}}{\\footnotesize $N$ = number of participants (i.e., the ",
                       "number analysed by each study); Prev. = prevalence of the target condition; the number ",
                       "in brackets after each index test is the number of thresholds at which the study ",
                       "reports ",
                       "a $2 \\times 2$ table for that target condition; -- = not reported (or not in that ",
                       "analysis).} \\\\"),
                "\\endlastfoot")
      writeLines(c(head, body, "\\end{longtable}", "\\end{landscape}"), file)
      value_not_printed <- file

}
##
##
## ---- Table 1 of the paper (characteristics of the included studies, counts by target condition) ------------------------------------
##
Klaus_fn_table_1_counts <- function(data) {

      two_by_two <- data$two_by_two
      overview <- Klaus_fn_study_overview_table(data)
      ##
      studies_of <- function(dx) sort(unique(two_by_two$study[two_by_two$dx == dx]))
      sets <- list(AAD = studies_of("AAD"),
                   GAD = studies_of("GAD"),
                   All = sort(unique(two_by_two$study)))
      ##
      first_year <- sapply(overview$study, function(s) {
            min(data$descriptive$Year[data$descriptive$study == s], na.rm = TRUE)
      })
      ##
      one_column <- function(dx) {
            ids <- sets[[dx]]
            o <- overview[overview$study %in% ids, , drop = FALSE]
            yr <- first_year[match(o$study, overview$study)]
            tt <- two_by_two[two_by_two$study %in% ids, , drop = FALSE]
            if (dx != "All") tt <- tt[tt$dx == dx, , drop = FALSE]
            n_study <- if (dx == "All") o$n_analysed else {
                  sapply(ids, function(s) max(tt$n_analysed[tt$study == s], na.rm = TRUE))
            }
            n_tests_per_study <- sapply(ids, function(s) length(unique(tt$test_paper[tt$study == s])))
            test_counts <- sapply(Klaus_test_names_for_the_paper, function(t) {
                  length(unique(tt$study[tt$test_paper == t]))
            })
            ref <- table(factor(o$reference_standard, levels = c("MINI", "SCID", "Structured")))
            crit <- o$diagnostic_criteria
            crit_dsm4 <- sum(crit == "DSM-IV")
            crit_dsm5 <- sum(crit %in% c("DSM 5", "DSM-5"))
            crit_both <- sum(crit == "DSM-IV/5")
            setting <- table(factor(o$setting, levels = Klaus_setting_labels))
            pop <- table(factor(o$population, levels = Klaus_population_labels))
            prev <- if (dx == "AAD") o$prevalence_AAD else if (dx == "GAD") o$prevalence_GAD else NA
            n_rows <- nrow(tt)
            n_pub <- sum(tt$published == 1, na.rm = TRUE)
            N <- length(ids)
            c("Total number of studies included (N_studies)" = as.character(N),
              "Publication years: 1998-2009" = Klaus_fn_n_pct(sum(yr <= 2009), N),
              "Publication years: 2010-2017" = Klaus_fn_n_pct(sum(yr >= 2010 & yr <= 2017), N),
              "Publication years: 2018-2026" = Klaus_fn_n_pct(sum(yr >= 2018), N),
              "Participants analysed (N): sum" = format(round(sum(n_study, na.rm = TRUE)), big.mark = ","),
              "Participants analysed (N): median (Q1/Q3)" = Klaus_fn_median_q1_q3(n_study, 0),
              "Mean age: median (Q1/Q3)" = Klaus_fn_median_q1_q3(suppressWarnings(as.numeric(o$mean_age)), 0),
              "Percentage female: median (Q1/Q3)" = Klaus_fn_median_q1_q3(o$percent_female, 0),
              "Number of index tests: one" = Klaus_fn_n_pct(sum(n_tests_per_study == 1), N),
              "Number of index tests: two" = Klaus_fn_n_pct(sum(n_tests_per_study == 2), N),
              "Number of index tests: three" = Klaus_fn_n_pct(sum(n_tests_per_study == 3), N),
              "Number of index tests: four" = Klaus_fn_n_pct(sum(n_tests_per_study == 4), N),
              "Number of index tests: five" = Klaus_fn_n_pct(sum(n_tests_per_study == 5), N),
              structure(Klaus_fn_n_pct(test_counts, N), names = paste0("Index test: ", Klaus_test_names_for_the_paper)),
              "Reference standard: MINI" = Klaus_fn_n_pct(ref[["MINI"]], N),
              "Reference standard: SCID" = Klaus_fn_n_pct(ref[["SCID"]], N),
              "Reference standard: other structured interview" = Klaus_fn_n_pct(ref[["Structured"]], N),
              "Diagnostic criteria: DSM-IV" = Klaus_fn_n_pct(crit_dsm4, N),
              "Diagnostic criteria: DSM-5" = Klaus_fn_n_pct(crit_dsm5, N),
              "Diagnostic criteria: both" = Klaus_fn_n_pct(crit_both, N),
              "Diagnostic criteria: unclear / not reported" = Klaus_fn_n_pct(N - crit_dsm4 - crit_dsm5 -
                                                                              crit_both, N),
              structure(Klaus_fn_n_pct(as.integer(setting), N), names = paste0("Setting: ", Klaus_setting_labels)),
              structure(Klaus_fn_n_pct(as.integer(pop), N), names = paste0("Population: ", Klaus_population_labels)),
              "Prevalence of the target condition: median (Q1/Q3), %" = if (dx == "All") "--" else {
                    Klaus_fn_median_q1_q3(100 * prev, 0)
              },
              "2x2 tables: total" = format(n_rows, big.mark = ","),
              "2x2 tables: reported in the publications" = Klaus_fn_n_pct(n_pub, n_rows),
              "2x2 tables: unpublished (obtained from the authors)" = Klaus_fn_n_pct(n_rows - n_pub, n_rows))
      }
      ##
      cols <- lapply(names(sets), one_column)
      out <- data.frame(Characteristic = names(cols[[1]]),
                        AAD = cols[[1]],
                        GAD = cols[[2]],
                        All = cols[[3]],
                        stringsAsFactors = FALSE,
                        row.names = NULL)
      out

}
##
Klaus_fn_write_table_1_tex <- function(table_1,
                                       file,
                                       caption,
                                       label,
                                       test_names_style) {

      characteristic <- Klaus_fn_two_by_two_latex(Klaus_fn_escape_latex(table_1$Characteristic))
      characteristic <- gsub("(N\\_studies)", "($N_{studies}$)", characteristic, fixed = TRUE)
      characteristic <- gsub("(N)", "($N$)", characteristic, fixed = TRUE)
      is_test_row <- grepl("^Index test: ", table_1$Characteristic)
      test_rows <- sub("^Index test: ", "", table_1$Characteristic[is_test_row])
      characteristic[is_test_row] <- paste0("Index test: ",
                                            Klaus_fn_test_name_in_the_document(test_rows, test_names_style))
      body <- sprintf("%s & %s & %s & %s \\\\",
                      characteristic,
                      Klaus_fn_escape_latex(table_1$AAD),
                      Klaus_fn_escape_latex(table_1$GAD),
                      Klaus_fn_escape_latex(table_1$All))
      lines <- c("\\begin{table}[H]",
                 "\\centering",
                 paste0("\\caption{", caption, "}\\label{", label, "}"),
                 "\\small",
                 "\\begin{tabular}{lccc}",
                 "\\toprule",
                 paste0(paste(Klaus_fn_bold(c("Characteristic", "AAD", "GAD", "All")), collapse = " & "),
                        " \\\\"),
                 "\\midrule",
                 body,
                 "\\bottomrule",
                 "\\end{tabular}",
                 "\\begin{tablenotes}",
                 "\\footnotesize",
                 "\\item AAD = any anxiety disorder;",
                 "GAD = generalised anxiety disorder.",
                 "\\item $N_{studies}$ = number of studies;",
                 "$N$ = number of participants",
                 "(i.e., the number analysed by each study for that target condition).",
                 paste0("\\item Each count is a number of studies (and the percentage of the studies in that ",
                        "column), except for the $2 \\times 2$ tables (i.e., the number of $2 \\times 2$ tables ",
                        "and the percentage of the $2 \\times 2$ tables in that column)."),
                 "\\end{tablenotes}",
                 "\\end{table}")
      writeLines(lines, file)
      value_not_printed <- file

}
##
##
## ---- Network plot: one node per questionnaire, one edge per direct comparison ------------------------------------------------------
##
Klaus_fn_network_counts <- function(two_by_two,
                                    dx) {

      t <- two_by_two[two_by_two$dx == dx, , drop = FALSE]
      per_study_test <- unique(t[, c("study", "test_paper", "n_analysed")])
      per_study_test <- per_study_test[!duplicated(per_study_test[, c("study", "test_paper")]), ]
      tests <- Klaus_test_names_for_the_paper
      N_studies <- sapply(tests, function(x) sum(per_study_test$test_paper == x))
      N <- sapply(tests, function(x) {
            round(sum(per_study_test$n_analysed[per_study_test$test_paper == x], na.rm = TRUE))
      })
      edges <- matrix(0L, length(tests), length(tests), dimnames = list(tests, tests))
      for (s in unique(per_study_test$study)) {
            ts <- per_study_test$test_paper[per_study_test$study == s]
            if (length(ts) > 1) {
                  for (i in seq_along(ts)) for (j in seq_along(ts)) if (i != j) {
                        edges[ts[i], ts[j]] <- edges[ts[i], ts[j]] + 1L
                  }
            }
      }
      list(tests = tests,
           N_studies = N_studies,
           N = N,
           edges = edges,
           N_studies_total = length(unique(per_study_test$study)))

}
##
Klaus_fn_draw_the_network <- function(counts,
                                      title) {

      tests <- counts$tests
      k <- length(tests)
      angle <- pi / 2 - 2 * pi * (seq_len(k) - 1) / k
      x <- cos(angle)
      y <- sin(angle)
      graphics::par(mar = c(0.5, 0.5, 2.5, 0.5), xpd = NA)
      graphics::plot(NA, xlim = c(-1.75, 1.75), ylim = c(-1.6, 1.6), axes = FALSE, xlab = "", ylab = "", asp = 1)
      graphics::title(main = title, cex.main = 1.3, line = 0.8)
      max_edge <- max(counts$edges)
      for (i in 1:(k - 1)) for (j in (i + 1):k) {
            e <- counts$edges[i, j]
            if (e > 0) {
                  graphics::segments(x[i], y[i], x[j], y[j], lwd = 0.8 + 10 * e / max_edge, col = "grey45")
                  graphics::text((x[i] + x[j]) / 2, (y[i] + y[j]) / 2, labels = e, cex = 0.75, col = "black",
                                 font = 2)
            }
      }
      radius <- 0.10 + 0.22 * sqrt(counts$N_studies / max(counts$N_studies))
      graphics::symbols(x, y, circles = radius, inches = FALSE, add = TRUE, bg = "steelblue3", fg = "steelblue4")
      for (i in seq_len(k)) {
            graphics::text(x[i] * 1.42, y[i] * 1.42 + 0.11, labels = tests[i], cex = 0.85)
            graphics::text(x[i] * 1.42, y[i] * 1.42, labels = bquote(N[studies] == .(counts$N_studies[i])),
                           cex = 0.85)
            graphics::text(x[i] * 1.42, y[i] * 1.42 - 0.11,
                           labels = bquote(N == .(format(counts$N[i], big.mark = ","))), cex = 0.85)
      }
      value_not_printed <- NULL

}
##
Klaus_fn_network_plots <- function(two_by_two,
                                   out_dir,
                                   file_stem) {

      counts_AAD <- Klaus_fn_network_counts(two_by_two, "AAD")
      counts_GAD <- Klaus_fn_network_counts(two_by_two, "GAD")
      titles <- list(bquote("(a) Any anxiety disorder (" * N[studies] == .(counts_AAD$N_studies_total) * ")"),
                     bquote("(b) Generalised anxiety disorder (" * N[studies] == .(counts_GAD$N_studies_total) *
                                ")"))
      ##
      for (dev in c("png", "pdf")) {
            f <- file.path(out_dir, paste0(file_stem, "_AAD_and_GAD.", dev))
            if (dev == "png") grDevices::png(f, width = 14, height = 7, units = "in", res = 300) else {
                  grDevices::pdf(f, width = 14, height = 7)
            }
            graphics::par(mfrow = c(1, 2))
            Klaus_fn_draw_the_network(counts_AAD, titles[[1]])
            Klaus_fn_draw_the_network(counts_GAD, titles[[2]])
            grDevices::dev.off()
      }
      for (dx in c("AAD", "GAD")) {
            cc <- if (dx == "AAD") counts_AAD else counts_GAD
            f <- file.path(out_dir, paste0(file_stem, "_", dx, ".png"))
            grDevices::png(f, width = 7, height = 7, units = "in", res = 300)
            Klaus_fn_draw_the_network(cc, titles[[if (dx == "AAD") 1 else 2]])
            grDevices::dev.off()
      }
      ##
      list(AAD = counts_AAD,
           GAD = counts_GAD)

}
##
##
## ---- Read the result tables of the Overleaf document (made by MetaOrdDTA's R functions) --------------------------------------------
##
Klaus_fn_read_table_block <- function(tex_lines,
                                      label) {

      start <- grep(label, tex_lines, fixed = TRUE)[1]
      if (is.na(start)) stop(paste("table label not found:", label))
      end <- start + grep("\\end{table}", tex_lines[start:length(tex_lines)], fixed = TRUE)[1] - 1
      tex_lines[start:end]

}
##
Klaus_fn_strip <- function(x) {

      x <- gsub("\\\\_", "_", x)
      x <- gsub("\\$", "", x)
      x <- gsub("\\\\geq", ">=", x)
      x <- gsub("\\\\ci\\{([^}]*)\\}\\{([^}]*)\\}", "(\\1, \\2)", x)
      x <- gsub("~", "", x)
      gsub("^\\s+|\\s+$", "", x)

}
##
Klaus_fn_read_AUC_ranks <- function(tex_lines,
                                    dx) {

      block <- Klaus_fn_read_table_block(tex_lines, paste0("table_", dx, "_AUC_ranks_model_A"))
      rows <- block[grepl(" & .* & .* & .* & .*\\\\\\\\$", block) & !grepl("textbf", block)]
      parts <- strsplit(Klaus_fn_strip(gsub("\\\\\\\\$", "", rows)), " & ")
      data.frame(test = sapply(parts, `[`, 1),
                 AUC = sapply(parts, `[`, 2),
                 rank_CrI = sapply(parts, `[`, 3),
                 rank_PrI = sapply(parts, `[`, 4),
                 P_rank_1 = sapply(parts, `[`, 5),
                 stringsAsFactors = FALSE)

}
##
Klaus_fn_read_Se_Sp_at_the_usual_thresholds <- function(tex_lines,
                                                        dx) {

      block <- Klaus_fn_read_table_block(tex_lines, paste0("tab:se_sp_usual_cut_offs_", dx))
      out <- NULL
      test <- NA
      for (ln in block) {
            if (grepl("multicolumn\\{3\\}\\{l\\}\\{\\\\textit", ln)) {
                  test <- Klaus_fn_strip(gsub(".*\\\\textbf\\{([^}]*)\\}.*", "\\1", ln))
            } else if (grepl("^\\$\\\\geq", ln)) {
                  p <- strsplit(Klaus_fn_strip(gsub("\\\\\\\\$", "", ln)), " & ")[[1]]
                  out <- rbind(out, data.frame(test = test, threshold = p[1], Se = p[2], Sp = p[3],
                                               stringsAsFactors = FALSE))
            }
      }
      out

}
##
Klaus_fn_read_Youden <- function(tex_lines,
                                 dx) {

      block <- Klaus_fn_read_table_block(tex_lines, paste0("table_", dx, "_Youden_model_A"))
      rows <- block[grepl("^[A-Z].* & \\$\\\\geq", block)]
      parts <- strsplit(Klaus_fn_strip(gsub("\\\\\\\\$", "", rows)), " & ")
      data.frame(test = sapply(parts, `[`, 1),
                 threshold = sapply(parts, `[`, 2),
                 Se = sapply(parts, `[`, 3),
                 Sp = sapply(parts, `[`, 4),
                 stringsAsFactors = FALSE)

}
##
Klaus_fn_read_pairwise_AUC_differences <- function(tex_lines,
                                                   dx) {

      block <- Klaus_fn_read_table_block(tex_lines, paste0("table_", dx, "_AUC_model_A"))
      rows <- block[grepl(" vs ", block)]
      parts <- strsplit(Klaus_fn_strip(gsub("\\\\\\\\$", "", rows)), " & ")
      pair <- strsplit(sapply(parts, `[`, 1), " vs ")
      data.frame(test_1 = sapply(pair, `[`, 1),
                 test_2 = sapply(pair, `[`, 2),
                 difference = sapply(parts, `[`, 2),
                 CrI = sapply(parts, `[`, 3),
                 stringsAsFactors = FALSE)

}
##
Klaus_fn_paper_name <- function(overleaf_name) {

      overleaf_names <- gsub("\\\\", "", Klaus_test_names_in_the_Overleaf_tables)
      Klaus_test_names_for_the_paper[match(overleaf_name, overleaf_names)]

}
##
Klaus_fn_threshold_on_the_score <- function(threshold_text,
                                            test_paper) {

      v <- as.numeric(gsub("[^0-9.]", "", gsub("\\(.*", "", threshold_text)))
      sprintf(">= %g", v + Klaus_threshold_shift_to_the_score[test_paper])

}
##
##
## ---- The dense summary of the main results (one table, both target conditions) -----------------------------------------------------
##
Klaus_fn_dense_summary <- function(tex_file,
                                   recommended_thresholds) {

      tex_lines <- readLines(tex_file, warn = FALSE)
      out <- NULL
      for (dx in c("AAD", "GAD")) {
            auc <- Klaus_fn_read_AUC_ranks(tex_lines, dx)
            usual <- Klaus_fn_read_Se_Sp_at_the_usual_thresholds(tex_lines, dx)
            youden <- Klaus_fn_read_Youden(tex_lines, dx)
            auc$test_paper <- Klaus_fn_paper_name(auc$test)
            usual$test_paper <- Klaus_fn_paper_name(usual$test)
            youden$test_paper <- Klaus_fn_paper_name(youden$test)
            for (t in Klaus_test_names_for_the_paper) {
                  a <- auc[auc$test_paper == t, ]
                  thr_rec <- recommended_thresholds[[t]]
                  u <- usual[usual$test_paper == t, ]
                  u$score <- Klaus_fn_threshold_on_the_score(u$threshold, t)
                  u <- u[u$score == sprintf(">= %g", thr_rec), ]
                  yo <- youden[youden$test_paper == t, ]
                  out <- rbind(out, data.frame(target_condition = dx,
                                               test = t,
                                               AUC = a$AUC,
                                               rank = a$rank_CrI,
                                               P_best = a$P_rank_1,
                                               recommended_threshold = sprintf(">= %g", thr_rec),
                                               Se_recommended = if (nrow(u) == 1) u$Se else "--",
                                               Sp_recommended = if (nrow(u) == 1) u$Sp else "--",
                                               Youden_threshold = Klaus_fn_threshold_on_the_score(yo$threshold,
                                                                                                  t),
                                               Se_Youden = gsub(" \\[.*", "", yo$Se),
                                               Sp_Youden = gsub(" \\[.*", "", yo$Sp),
                                               stringsAsFactors = FALSE))
            }
      }
      out

}
##
Klaus_fn_write_the_dense_summary_tex <- function(dense,
                                                 file,
                                                 caption,
                                                 label,
                                                 test_names_style) {

      lines <- c("\\begin{table}[H]",
                 "\\centering",
                 paste0("\\caption{", caption, "}\\label{", label, "}"),
                 "\\scriptsize",
                 "\\setlength{\\tabcolsep}{3pt}",
                 "\\begin{tabular}{llccc l cc l cc}",
                 "\\toprule",
                 paste0(" & & & & & \\multicolumn{3}{c}{", Klaus_fn_bold("Recommended threshold"), "} & ",
                        "\\multicolumn{3}{c}{", Klaus_fn_bold("Youden-optimal threshold"), "} \\\\"),
                 "\\cmidrule(lr){6-8} \\cmidrule(lr){9-11}",
                 paste0(paste(Klaus_fn_bold(c("Target", "Test", "AUC (\\%) (95\\% CrI)", "Rank (95\\% CrI)",
                                              "P(rank 1)", "Thr.", "Se (95\\% CrI)", "Sp (95\\% CrI)", "Thr.",
                                              "Se (95\\% CrI)", "Sp (95\\% CrI)")),
                              collapse = " & "), " \\\\"),
                 "\\midrule")
      for (dx in c("AAD", "GAD")) {
            d <- dense[dense$target_condition == dx, ]
            lines <- c(lines, sprintf("%s & %s & %s & %s & %s & %s & %s & %s & %s & %s & %s \\\\",
                                      c(dx, rep("", nrow(d) - 1)),
                                      Klaus_fn_test_name_in_the_document(d$test, test_names_style),
                                      gsub(" \\[.*", "", d$AUC),
                                      d$rank,
                                      d$P_best,
                                      Klaus_fn_threshold_latex(d$recommended_threshold),
                                      d$Se_recommended,
                                      d$Sp_recommended,
                                      Klaus_fn_threshold_latex(d$Youden_threshold),
                                      d$Se_Youden,
                                      d$Sp_Youden))
            if (dx == "AAD") lines <- c(lines, "\\midrule")
      }
      lines <- c(lines,
                 "\\bottomrule",
                 "\\end{tabular}",
                 "\\begin{tablenotes}",
                 "\\footnotesize",
                 "\\item All of the estimates are from Model A (i.e., fixed cutpoints with compound symmetry) -",
                 "the model favoured by K-fold cross-validation ($K = 24$).",
                 "\\item Rank $1$ = the highest AUC.",
                 "\\item P(rank $1$) = posterior probability that the test has the highest summary AUC.",
                 "\\item Thr. = threshold (i.e., the cut-off), on the scale of the questionnaire score",
                 "(STAI: $20$-$80$; PROMIS: raw score, $8$-$40$);",
                 "a participant scoring at or above the threshold is test-positive.",
                 "\\item AAD = any anxiety disorder;",
                 "GAD = generalised anxiety disorder.",
                 "\\item AUC = area under the summary ROC curve.",
                 "\\item Se = sensitivity;",
                 "Sp = specificity.",
                 "\\item CrI = credible interval (summary estimate).",
                 "\\end{tablenotes}",
                 "\\end{table}")
      writeLines(lines, file)
      value_not_printed <- file

}
##
##
## ---- The matrix of pairwise AUC differences of one target condition (row test minus column test) -----------------------------------
##
Klaus_fn_pairwise_AUC_matrix <- function(tex_file,
                                         dx) {

      tex_lines <- readLines(tex_file, warn = FALSE)
      tests <- Klaus_test_names_for_the_paper
      M <- matrix("", length(tests), length(tests), dimnames = list(tests, tests))
      p <- Klaus_fn_read_pairwise_AUC_differences(tex_lines, dx)
      p$t1 <- Klaus_fn_paper_name(p$test_1)
      p$t2 <- Klaus_fn_paper_name(p$test_2)
      for (r in seq_len(nrow(p))) {
            i <- match(p$t1[r], tests)
            j <- match(p$t2[r], tests)
            cell <- paste0(p$difference[r], " ", p$CrI[r])
            ## the table gives test_1 minus test_2; the matrix holds row minus column in both triangles
            M[i, j] <- cell
            M[j, i] <- Klaus_fn_negate_the_cell(cell)
      }
      M

}
##
Klaus_fn_negate_the_cell <- function(cell) {

      star <- grepl("\\*", cell)
      nums <- as.numeric(regmatches(cell, gregexpr("-?[0-9]+\\.[0-9]+", cell))[[1]])
      paste0(sprintf("%.1f", -nums[1]), " (", sprintf("%.1f", -nums[3]), ", ", sprintf("%.1f", -nums[2]), ")",
             if (star) "*" else "")

}
##
Klaus_fn_write_the_pairwise_AUC_matrix_tex <- function(M,
                                                       file,
                                                       caption,
                                                       label,
                                                       test_names_style) {

      tests <- rownames(M)
      names_in_the_document <- Klaus_fn_test_name_in_the_document(tests, test_names_style)
      lines <- c("\\begin{table}[H]",
                 "\\centering",
                 paste0("\\caption{", caption, "}\\label{", label, "}"),
                 "\\scriptsize",
                 "\\setlength{\\tabcolsep}{2.5pt}",
                 paste0("\\begin{tabular}{l", paste(rep("c", length(tests)), collapse = ""), "}"),
                 "\\toprule",
                 paste0(" & ", paste(Klaus_fn_bold(names_in_the_document), collapse = " & "), " \\\\"),
                 "\\midrule")
      for (i in seq_along(tests)) {
            cells <- M[i, ]
            cells[i] <- "--"
            lines <- c(lines, paste0(Klaus_fn_bold(names_in_the_document[i]), " & ",
                                     paste(cells, collapse = " & "), " \\\\"))
      }
      lines <- c(lines,
                 "\\bottomrule",
                 "\\end{tabular}",
                 "\\begin{tablenotes}",
                 "\\footnotesize",
                 "\\item Difference = the AUC of the row test minus the AUC of the column test",
                 "(percentage points), from Model A (i.e., fixed cutpoints with compound symmetry);",
                 "* indicates statistical significance ($95\\%$ CrI excludes zero).",
                 "\\item AUC = area under the summary ROC curve.",
                 "\\item CrI = credible interval (summary estimate).",
                 "\\end{tablenotes}",
                 "\\end{table}")
      writeLines(lines, file)
      value_not_printed <- file

}
##
##
## ---- The three blocks to paste into the Overleaf document, with their insertion points ---------------------------------------------
##
Klaus_fn_write_the_Overleaf_insertions <- function(out_dir,
                                                   file) {

      Klaus_rule <- paste0("%%%% ", strrep("-", 108))
      ## the document calls the credible interval CI
      read_for_the_document <- function(file) {
            gsub("CrI", "CI", readLines(file))
      }
      lines <- c("%% Three blocks to paste into the Klaus Overleaf document (Main.tex), in this order.",
                 "%% Preamble, next to \\usepackage{booktabs}: add",
                 "%% \\usepackage{longtable}",
                 "%% \\usepackage{pdflscape}",
                 "%% Figures folder: upload network_plot_AAD.png and network_plot_GAD.png.",
                 "",
                 "%% ---- Block 1: replaces the commented-out \"The dataset\" section (before \"Analysis plan\")",
                 "\\section{The dataset}",
                 "\\label{Application_dataset}",
                 "%%%%",
                 Klaus_rule,
                 "The data are those of the DIAQANDI database (version of $11$ May $2026$):",
                 "$132$ studies of the $8$ questionnaires",
                 "(i.e., the GAD-7, GAD-2, HADS, BAI, STAI\\_S, STAI\\_T, PROMIS and OASIS),",
                 "each evaluated against one or both of the two target conditions - namely any anxiety disorder",
                 "(AAD; the primary target condition) and generalised anxiety disorder (GAD).",
                 "%%",
                 "Table \\ref{table_1_characteristics} summarises the characteristics of the included studies,",
                 "for each of the two target conditions;",
                 "furthermore, figure \\ref{figure_networks} shows the two networks",
                 "(i.e., which questionnaires were evaluated together - and in how many studies).",
                 "%%",
                 "Note that not every study reported both target conditions;",
                 "hence, $N_{studies}$ and $N$ differ between AAD and GAD",
                 "(for instance, $99$ of the $132$ studies evaluated AAD, however only $81$ evaluated GAD).",
                 "%%",
                 "Every included study - together with its sample size, prevalence and the questionnaires it",
                 "evaluated - is listed in the online supplementary material",
                 "(table \\ref{table_overview_of_the_included_studies}).",
                 "%%%%",
                 "%%%%",
                 read_for_the_document(file.path(out_dir,
                                                 "table_1_characteristics_of_the_included_studies_Overleaf.tex")),
                 "%%%%",
                 "%%%%",
                 "\\begin{figure}[H]",
                 "    \\centering",
                 "    \\includegraphics[width=7.5cm]{Figures/network_plot_AAD.png}",
                 "    \\includegraphics[width=7.5cm]{Figures/network_plot_GAD.png}",
                 "    \\caption{Networks of the included studies, for AAD (left) and for GAD (right).",
                 "    The size of each node is proportional to the number of studies of that questionnaire",
                 "    ($N_{studies}$), and the width of each line to the number of studies evaluating both",
                 "    of the questionnaires it joins; $N$ = number of participants.}",
                 "    \\label{figure_networks}",
                 "\\end{figure}",
                 "%%%%",
                 "%%%%",
                 "",
                 "%% ---- Block 2: top of \"Interpretation of the results\", before \"Choice of model\"",
                 "%%%%",
                 Klaus_rule,
                 "\\paragraph{Summary of the main results.}",
                 "Table \\ref{table_dense_summary_of_the_main_results} summarises the main results",
                 "for both target conditions.",
                 "%%",
                 "More specifically, for each questionnaire, it gives the summary AUC - its rank and P(rank $1$)",
                 "(i.e., the posterior probability that it is the most accurate test) - as well as the",
                 "sensitivity and specificity at the usual and at the Youden-optimal cut-offs.",
                 "%%",
                 "Furthermore, tables \\ref{table_pairwise_AUC_differences_matrix_AAD} and",
                 "\\ref{table_pairwise_AUC_differences_matrix_GAD} give the pairwise differences in AUC",
                 "between every pair of questionnaires (in other words, the row test minus the column test),",
                 "for AAD and for GAD, respectively.",
                 "%%",
                 "Note that these are the same estimates as those of",
                 "tables \\ref{table_AAD_AUC_model_A} and \\ref{table_GAD_AUC_model_A};",
                 "however, they are shown here as an $8 \\times 8$ matrix,",
                 "hence any two questionnaires - for instance, the GAD-7 and the HADS - can be compared",
                 "directly, in either direction.",
                 "%%%%",
                 "%%%%",
                 read_for_the_document(file.path(out_dir, "dense_summary_of_the_main_results_Overleaf.tex")),
                 "%%%%",
                 "%%%%",
                 read_for_the_document(file.path(out_dir, "pairwise_AUC_differences_matrix_AAD_Overleaf.tex")),
                 "%%%%",
                 "%%%%",
                 read_for_the_document(file.path(out_dir, "pairwise_AUC_differences_matrix_GAD_Overleaf.tex")),
                 "%%%%",
                 "%%%%",
                 "",
                 "%% ---- Block 3: new appendix, after the sensitivity analyses",
                 "%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%",
                 "\\section{Appendix: overview of the included studies}",
                 "\\label{appendix_overview_of_the_included_studies}",
                 "%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%",
                 read_for_the_document(file.path(out_dir, "overview_of_the_included_studies_Overleaf.tex")))
      writeLines(lines, file)
      value_not_printed <- file

}
