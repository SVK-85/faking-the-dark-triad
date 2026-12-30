#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
#                                ┏┓┏┳┓┏┓┏┓  ┏┓                                 #
#                                ┗┓ ┃ ┣ ┃┃  ┣┓                                 #
#                                ┗┛ ┻ ┗┛┣┛  ┗┛                                 #
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
#                 Robust model comparisons and Holm correction                 #
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#

local({
  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  ## 6.1 Read and verify the completed Step 05 tables
  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  # 6.1.1 Resolve the input and output paths in the current project
  workspace <- parent.env(environment())
  required <- c(
    "project_root_dir", "results_root_dir", "output_dir_05", "output_dir_06",
    "dd_ggm_results"
  )
  present <- vapply(
    required, exists, logical(1), envir = workspace, inherits = FALSE
  )
  if (!all(present)) {
    stop("Run 00_Step.R to 05_Step.R in this R session.", call. = FALSE)
  }
  results <- file.path(project_root_dir, "Results_Dark_Triad")
  previous <- file.path(results, "Step05_Multigroup_GGM")
  target <- file.path(results, "Step06_Model_Comparisons")
  is_link <- function(path) {
    link <- Sys.readlink(path)
    !is.na(link) & nzchar(link)
  }
  if (!identical(results, results_root_dir) ||
      !identical(previous, output_dir_05) ||
      !identical(previous, dd_ggm_results$output_dir) ||
      !identical(target, output_dir_06) ||
      any(is_link(c(results, previous, target))) ||
      !dir.exists(target) || file.access(target, 3L) != 0L) {
    stop("Check the project paths and the Step 05 results.", call. = FALSE)
  }

  # 6.1.2 Use the original Step 05 tables in memory and standard CSV decimals
  numeric_locale <- Sys.getlocale("LC_NUMERIC")
  if (numeric_locale != "C") {
    Sys.setlocale("LC_NUMERIC", "C")
    on.exit(suppressWarnings(Sys.setlocale("LC_NUMERIC", numeric_locale)),
            add = TRUE)
  }
  previous_options <- options(OutDec = ".", scipen = 0)
  on.exit(options(previous_options), add = TRUE)
  read_csv <- function(path, ...) {
    utils::read.csv(
      path, stringsAsFactors = FALSE, check.names = FALSE,
      fileEncoding = "UTF-8", ...
    )
  }
  fit <- dd_ggm_results$fit
  tests <- dd_ggm_results$tests
  design <- dd_ggm_results$design

  # 6.1.3 Check the six cells, four models and three comparisons with M6
  restricted <- c("M1", "M2", "M3")
  models <- c(restricted, "M6")
  cells <- c(
    "Self_Honest", "Self_FakeGood", "Self_FakeBad",
    "Other_Honest", "Other_FakeGood", "Other_FakeBad"
  )
  stopifnot(
    nrow(fit) == 4L, setequal(fit$model, models),
    nrow(tests) == 3L, setequal(tests$restricted, restricted),
    all(tests$reference == "M6"),
    nrow(design) == 6L, setequal(design$cell, cells)
  )
  fit <- fit[match(models, fit$model), ]
  tests <- tests[match(restricted, tests$restricted), ]
  rownames(tests) <- NULL
  design <- design[match(cells, design$cell), ]
  stopifnot(
    all(design$n == c(143L, 147L, 132L, 138L, 134L, 140L)),
    all(fit$N == sum(design$n)), all(design$M1 == 1L),
    all(design$M2 == rep(1:2, each = 3L)), all(design$M3 == rep(1:3, 2L)),
    all(design$M6 == 1:6), all(fit$networks == c(1L, 2L, 3L, 6L)),
    all(fit$k == c(210L, 276L, 342L, 540L)),
    all(fit$df == c(330L, 264L, 198L, 0L)),
    all(tests$df == fit$df[1:3] - fit$df[4L]),
    all(tests$df == choose(12L, 2L) * (6L - fit$networks[1:3]))
  )

  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  ## 6.2 Check Satorra–Bentler 2001 and apply Holm across the three tests
  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  # 6.2.1 Verify the raw probabilities against the robust difference tests
  p_recalculated <- stats::pchisq(
    tests$chisq_SB2001, df = tests$df, lower.tail = FALSE
  )
  stopifnot(
    all(is.finite(tests$chisq_SB2001)), all(tests$chisq_SB2001 >= 0),
    all(is.finite(tests$p_raw)), all(tests$p_raw >= 0 & tests$p_raw <= 1),
    max(abs(p_recalculated - tests$p_raw)) < 1e-8,
    max(abs(tests$chisq_SB2001 - fit$chisq_MLR[1:3])) < 1e-6,
    max(abs(tests$p_raw - fit$p_MLR[1:3])) < 1e-8
  )

  # 6.2.2 Adjust the unrounded Step 05 probabilities together
  tests$p_Holm <- stats::p.adjust(tests$p_raw, method = "holm")
  stopifnot(all(tests$p_Holm >= tests$p_raw), all(tests$p_Holm <= 1))

  # 6.2.3 Use the original APA headers, labels and display precision
  dec <- function(x, digits) {
    formatC(x, format = "f", digits = digits, decimal.mark = ".")
  }
  p_apa <- function(x) ifelse(x < .001, "< .001", sub("^0", "", dec(x, 3L)))
  apa <- data.frame(
    Confronto = paste(tests$restricted, "vs", tests$reference),
    "Invarianza dei pesi degli archi" = c(
      "Tra le sei condizioni sperimentali",
      "Tra le tre istruzioni, a parità di prospettiva",
      "Tra le due prospettive, a parità di istruzione"
    ),
    "Δχ²_SB" = dec(tests$chisq_SB2001, 2L),
    "Δgl" = tests$df, p = p_apa(tests$p_raw), p_Holm = p_apa(tests$p_Holm),
    check.names = FALSE
  )

  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  ## 6.3 Compare the three alternative RQ2 models by AIC and BIC
  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  # 6.3.1 Compute each delta within M2, M3 and M6
  rq2 <- fit[match(c("M2", "M3", "M6"), fit$model), ]
  rownames(rq2) <- NULL
  stopifnot(
    max(abs(rq2$AIC - (-2 * rq2$logLik + 2 * rq2$k))) < 1e-6,
    max(abs(rq2$BIC - (-2 * rq2$logLik + log(rq2$N) * rq2$k))) < 1e-6
  )
  rq2$delta_AIC <- rq2$AIC - min(rq2$AIC)
  rq2$delta_BIC <- rq2$BIC - min(rq2$BIC)
  minima <- c(AIC = rq2$model[which.min(rq2$AIC)],
              BIC = rq2$model[which.min(rq2$BIC)])

  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  ## 6.4 Export the APA and full-precision tables
  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  # 6.4.1 Serialize doubles with 17 significant digits
  write_numeric <- function(data, path) {
    csv <- data
    doubles <- vapply(data, is.double, logical(1))
    csv[doubles] <- lapply(data[doubles], function(x) sprintf("%.17g", x))
    quote <- which(!vapply(data, is.numeric, logical(1)))
    utils::write.table(
      csv, path, sep = ",", quote = quote, qmethod = "double",
      row.names = FALSE, fileEncoding = "UTF-8"
    )
  }

  # 6.4.2 Stage the two CSVs and verify both before replacing earlier exports
  archive_results <- function() {
    filenames <- c("08_Confronti_Holm_APA.csv", "09_Confronti_Holm.csv")
    dest <- file.path(target, filenames)
    if (any(is_link(dest) | dir.exists(dest))) {
      stop("A Step 06 output path is a link or directory.", call. = FALSE)
    }
    folder <- tempfile(".comparisons-", tmpdir = target)
    if (!dir.create(folder, mode = "0700")) {
      stop("Cannot prepare the Step 06 directory.", call. = FALSE)
    }
    files <- file.path(folder, filenames)
    backups <- file.path(folder, paste0("previous-", filenames))
    replacing <- FALSE
    complete <- FALSE

    # 6.4.3 Restore the previous results if either file cannot be moved
    on.exit({
      if (!complete) {
        if (replacing) {
          unlink(dest[!file.exists(files)], expand = FALSE)
        }
        saved <- file.exists(backups)
        if (any(saved)) {
          file.rename(backups[saved], dest[saved])
        }
      }
      if (!complete && any(file.exists(backups))) {
        warning("Recover the previous results from ", folder, call. = FALSE)
      } else {
        unlink(folder, recursive = TRUE, expand = FALSE)
      }
    }, add = TRUE)

    utils::write.csv(apa, files[1L], row.names = FALSE, fileEncoding = "UTF-8")
    write_numeric(tests, files[2L])
    strings <- read_csv(files[1L], colClasses = "character")
    classes <- vapply(tests, function(x) {
      if (is.double(x)) "numeric" else typeof(x)
    }, character(1))
    observed <- read_csv(files[2L], colClasses = classes)
    stopifnot(
      identical(as.list(strings), lapply(apa, as.character)),
      isTRUE(all.equal(observed, tests, tolerance = .Machine$double.eps)),
      nrow(tests) == 3L
    )
    existing <- file.exists(dest)
    if (any(existing) && !all(file.rename(dest[existing], backups[existing]))) {
      stop("Cannot retain the previous Step 06 results.", call. = FALSE)
    }
    replacing <- TRUE
    if (!all(file.rename(files, dest))) {
      stop("Cannot replace both Step 06 results.", call. = FALSE)
    }
    complete <- TRUE
  }
  archive_results()

  # 6.4.4 Share the full-precision tables for inspection in Positron
  shared <- list(
    apa = apa, tests = tests, rq2 = rq2, minima = minima,
    p_recalculated = p_recalculated, output_dir = target
  )
  assign("dd_comparison_results", shared, envir = workspace)
  print(apa, row.names = FALSE, right = FALSE)
  print(rq2[c("model", "AIC", "delta_AIC", "BIC", "delta_BIC")],
        row.names = FALSE, digits = 8)
  cat("Step 06 | 2 CSV | 3 Holm tests | AIC:", minima[["AIC"]],
      "| BIC:", minima[["BIC"]], "\n")
})
