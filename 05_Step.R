#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
#                                ┏┓┏┳┓┏┓┏┓  ┏━                                 #
#                                ┗┓ ┃ ┣ ┃┃  ┗┓                                 #
#                                ┗┛ ┻ ┗┛┣┛  ┗┛                                 #
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
#                     Multigroup Gaussian graphical models                     #
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#

local({
  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  ## 5.1 Prepare the verified responses and preserve the six-cell design
  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  # 5.1.1 Require the setup, import and item key in the same workspace
  workspace <- parent.env(environment())
  required <- c(
    "project_root_dir", "results_root_dir", "output_dir_01", "output_dir_05",
    "raw_imported_data", "item_blocks", "dd_key", "registry_tables"
  )
  present <- vapply(
    required, exists, logical(1), envir = workspace, inherits = FALSE
  )
  if (!all(present)) {
    stop("Run 00_Step.R to 02_Step.R in this R session.", call. = FALSE)
  }
  if (!requireNamespace("psychonetrics", quietly = TRUE)) {
    stop("Step 05 requires the local psychonetrics package.", call. = FALSE)
  }
  version <- as.character(getNamespaceVersion("psychonetrics"))

  # 5.1.2 Use the in-memory responses and verify them against the saved import
  results <- file.path(project_root_dir, "Results_Dark_Triad")
  previous <- file.path(results, "Step01_Data_Import_and_Provenance")
  target <- file.path(results, "Step05_Multigroup_GGM")
  rds <- file.path(previous, "1.Step01_Imported_Data.rds")
  is_link <- function(path) {
    link <- Sys.readlink(path)
    !is.na(link) & nzchar(link)
  }
  if (!identical(results, results_root_dir) ||
      !identical(previous, output_dir_01) ||
      !identical(target, output_dir_05) ||
      any(is_link(c(results, previous, rds, target))) ||
      !dir.exists(target) || file.access(target, 3L) != 0L ||
      file.access(rds, 4L) != 0L) {
    stop("Check the project paths and rerun Steps 00 to 02.", call. = FALSE)
  }
  d <- raw_imported_data
  if (!identical(dim(d), c(834L, 187L)) ||
      !identical(d, readRDS(rds), num.eq = FALSE, single.NA = FALSE)) {
    stop("The in-memory data differ from the Step 01 import.", call. = FALSE)
  }
  items <- dd_key$item
  if (!identical(dd_key, registry_tables$DD_Item_Key) ||
      !identical(items, item_blocks$DD) || length(items) != 12L ||
      anyDuplicated(items) || !all(items %in% names(d))) {
    stop("Check the Dirty Dozen items and rerun Step 02.", call. = FALSE)
  }

  # 5.1.3 Preserve the historical group and within-cell observation order
  cells <- c(
    "Self_Honest", "Self_FakeGood", "Self_FakeBad",
    "Other_Honest", "Other_FakeGood", "Other_FakeBad"
  )
  n <- c(143L, 147L, 132L, 138L, 134L, 140L)
  dat <- d[items]
  dat$cell <- paste(d$SelfOther, d$Instructions, sep = "_")
  dat <- dat[order(match(dat$cell, cells)), , drop = FALSE]
  rownames(dat) <- NULL
  stopifnot(
    identical(unique(dat$cell), cells), !anyNA(dat),
    all(table(factor(dat$cell, levels = cells)) == n),
    all(vapply(dat[items], is.numeric, logical(1))),
    all(as.matrix(dat[items]) %in% 1:5)
  )

  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  ## 5.2 Specify the four models and fit them with psychonetrics
  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  # 5.2.1 Label each free edge by the equality block and its item pair
  blocks <- list(
    M1 = c(1L, 1L, 1L, 1L, 1L, 1L),
    M2 = c(1L, 1L, 1L, 2L, 2L, 2L),
    M3 = c(1L, 2L, 3L, 1L, 2L, 3L),
    M6 = c(1L, 2L, 3L, 4L, 5L, 6L)
  )
  omega_labels <- function(block) {
    labels <- array(0L, dim = c(12L, 12L, 6L))
    lower <- lower.tri(diag(12L))
    for (g in seq_along(block)) {
      labels[, , g][lower] <- 1L + seq_len(66L) + (block[g] - 1L) * 66L
    }
    labels
  }

  # 5.2.2 Fit observed scores as continuous with free means and scales
  group_arg <- if ("groupvar" %in% names(formals(psychonetrics::varcov))) {
    "groupvar"
  } else {
    "groups"
  }
  spec <- function(omega) {
    args <- list(
      data = dat, vars = items, omega = omega, delta = "diag",
      meanstructure = TRUE, estimator = "MLR", optimizer = "nlminb",
      storedata = TRUE
    )
    args[[group_arg]] <- "cell"
    do.call(psychonetrics::ggm, args)
  }
  notices <- data.frame(stage = character(), message = character())
  record_warnings <- function(expr, stage) {
    withCallingHandlers(expr, warning = function(w) {
      notices <<- rbind(notices, data.frame(
        stage = stage, message = conditionMessage(w)
      ))
      invokeRestart("muffleWarning")
    })
  }
  run_model <- function(model, stage) {
    message("Step 05 | Fitting ", stage)
    record_warnings(psychonetrics::runmodel(model, addMIs = FALSE), stage)
  }

  # 5.2.3 Fit the saturated reference first as in the original workflow
  M6 <- run_model(spec("full"), "M6")
  M1 <- run_model(psychonetrics::groupequal(M6, "omega"), "M1")
  M2 <- run_model(spec(omega_labels(blocks$M2)), "M2")
  M3 <- run_model(spec(omega_labels(blocks$M3)), "M3")
  models <- list(M1 = M1, M2 = M2, M3 = M3, M6 = M6)

  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  ## 5.3 Verify convergence and free parameters in the fitted models
  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  # 5.3.1 Check the optimizer, sample, and proper matrices in each model
  model_names <- names(models)
  expected_npar <- c(210L, 276L, 342L, 540L)
  expected_df <- c(330L, 264L, 198L, 0L)
  convergence <- lapply(seq_along(models), function(j) {
    id <- model_names[j]
    m <- models[[id]]
    o <- m@optim
    if (!isTRUE(o$convergence == 0L)) {
      stop(id, " did not converge: ", o$message, call. = FALSE)
    }
    stopifnot(
      isTRUE(m@computed), is.finite(o$value),
      m@optimizer == "nlminb", o$optimizer == "nlminb",
      m@robust$label == "MLR", m@robust$se == "robust.huber.white",
      m@robust$test == "yuan.bentler.mplus",
      identical(m@sample@groups$label, cells),
      all(m@sample@groups$nobs == n),
      identical(m@sample@variables$label, items),
      all(vapply(m@modelmatrices, function(x) isTRUE(x$proper), logical(1))),
      m@fitmeasures$npar == expected_npar[j], m@fitmeasures$df == expected_df[j]
    )

    # 5.3.2 Require the complete edge set and validate its equality blocks
    p <- m@parameters
    z <- p[p$matrix == "omega", ]
    pair_keys <- paste(
      pmin(z$row, z$col), pmax(z$row, z$col), sep = "/"
    )
    key <- paste(z$group_id, pair_keys, sep = "/")
    edge_block <- paste(blocks[[id]][z$group_id], pair_keys, sep = "/")
    n_edges <- 66L * length(unique(blocks[[id]]))
    stopifnot(
      nrow(z) == 396L, setequal(z$group_id, seq_along(cells)),
      all(table(z$group_id) == 66L), all(z$row != z$col),
      all(z$row %in% seq_along(items)), all(z$col %in% seq_along(items)),
      !anyDuplicated(key), all(z$par > 0),
      length(unique(edge_block)) == n_edges, length(unique(z$par)) == n_edges,
      nrow(unique(data.frame(edge_block, par = z$par))) == n_edges
    )

    # 5.3.3 Check 12 independent means and diagonal scales in each cell
    free <- p[p$matrix %in% c("mu", "delta") & p$par > 0, ]
    counts <- table(factor(free$matrix, levels = c("mu", "delta")),
                    factor(free$group_id, levels = seq_along(cells)))
    stopifnot(
      nrow(free) == 144L, all(counts == 12L), !anyDuplicated(free$par),
      all(free$row[free$matrix == "delta"] == free$col[free$matrix == "delta"]),
      !any(free$par %in% z$par)
    )
    data.frame(
      model = id, convergence = o$convergence, iterations = o$iterations[1L],
      optimizer_message = paste(o$message, collapse = " "),
      npar = expected_npar[j], df = expected_df[j]
    )
  })
  convergence <- do.call(rbind, convergence)

  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  ## 5.4 Compute the robust comparisons and prepare the five CSV tables
  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  # 5.4.1 Compare the restrictions separately with the saturated reference
  restricted <- c("M1", "M2", "M3")
  comparisons <- lapply(restricted, function(id) {
    args <- c(list(M6 = M6), models[id],
              list(scaled.test.method = "satorra.bentler.2001"))
    record_warnings(do.call(psychonetrics::compare, args), paste(id, "vs M6"))
  })
  names(comparisons) <- c("RQ1", "RQ2_M2", "RQ2_M3")
  tests <- do.call(rbind, lapply(seq_along(comparisons), function(j) {
    comparison <- comparisons[[j]]
    stopifnot(attr(comparison, "scaled.test.method") ==
                "satorra.bentler.2001")
    row <- as.data.frame(comparison)[2L, ]
    data.frame(
      RQ = c("RQ1", "RQ2", "RQ2")[j], restricted = restricted[j],
      reference = "M6", df = row$DF_diff, chisq_SB2001 = row$Chisq_diff_scaled,
      p_raw = row$p_value_scaled
    )
  }))
  stopifnot(
    all(tests$df == expected_df[1:3]),
    all(is.finite(tests$chisq_SB2001)), all(tests$chisq_SB2001 >= 0),
    all(is.finite(tests$p_raw)), all(tests$p_raw >= 0 & tests$p_raw <= 1),
    max(abs(stats::pchisq(tests$chisq_SB2001, tests$df, lower.tail = FALSE) -
            tests$p_raw)) < 1e-8
  )

  # 5.4.2 Export the original fit indices and unrounded weights and SEs
  fits <- do.call(rbind, lapply(model_names, function(id) {
    f <- models[[id]]@fitmeasures
    pick <- function(key) if (f$df == 0) NA_real_ else as.numeric(f[[key]])
    data.frame(
      model = id, N = sum(n), networks = length(unique(blocks[[id]])),
      k = f$npar, df = f$df, logLik = f$logl, AIC = f$aic.ll, BIC = f$bic,
      chisq_MLR = pick("chisq.scaled"), p_MLR = pick("pvalue.scaled"),
      CFI_robust = pick("cfi.robust"), TLI_robust = pick("tli.robust"),
      RMSEA_robust = pick("rmsea.robust"),
      RMSEA_low = pick("rmsea.ci.lower.robust"),
      RMSEA_high = pick("rmsea.ci.upper.robust"), SRMR = pick("srmr")
    )
  }))
  weights <- do.call(rbind, lapply(model_names, function(id) {
    m <- models[[id]]
    w <- psychonetrics::getmatrix(m, "omega", diag = FALSE)
    z <- m@parameters[m@parameters$matrix == "omega", ]
    stopifnot(identical(names(w), cells))
    for (g in seq_along(w)) {
      r <- z[z$group_id == g, ]
      stopifnot(max(abs(w[[g]][cbind(r$row, r$col)] - r$est)) < 1e-8)
    }
    data.frame(
      model = id, cell = cells[z$group_id],
      omega_block = blocks[[id]][z$group_id],
      item1 = items[pmin(z$row, z$col)], item2 = items[pmax(z$row, z$col)],
      weight = z$est, se_MLR = z$se
    )
  }))
  stopifnot(
    nrow(weights) == 1584L, all(table(weights$model, weights$cell) == 66L),
    all(is.finite(weights$weight)), all(is.finite(weights$se_MLR)),
    all(weights$se_MLR > 0),
    max(abs(tests$p_raw - fits$p_MLR[1:3])) < 1e-6
  )
  design <- data.frame(cell = cells, n = n, blocks)
  alternatives <- fits[fits$model %in% c("M2", "M3", "M6"), ]
  alternatives$delta_AIC <- with(alternatives, AIC - min(AIC))
  alternatives$delta_BIC <- with(alternatives, BIC - min(BIC))
  tables <- list(
    "01_Fit" = fits, "02_Tests" = tests, "03_Omega" = weights,
    "04_Design" = design, "06_RQ2_Alternative" = alternatives
  )

  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  ## 5.5 Verify the CSV exports and retain all four models in the session
  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  # 5.5.1 Stage the five files with the historical decimal separator
  archive_results <- function() {
    previous_options <- options(OutDec = ".", scipen = 0)
    on.exit(options(previous_options), add = TRUE)
    numeric_locale <- Sys.getlocale("LC_NUMERIC")
    if (numeric_locale != "C") {
      Sys.setlocale("LC_NUMERIC", "C")
      on.exit(suppressWarnings(Sys.setlocale("LC_NUMERIC", numeric_locale)),
              add = TRUE)
    }
    filenames <- paste0(names(tables), ".csv")
    dest <- file.path(target, filenames)
    if (any(is_link(dest) | dir.exists(dest))) {
      stop("A Step 05 output path is a link or directory.", call. = FALSE)
    }
    folder <- tempfile(".ggm-", tmpdir = target)
    if (!dir.create(folder, mode = "0700")) {
      stop("Cannot prepare the Step 05 directory.", call. = FALSE)
    }
    files <- file.path(folder, filenames)
    backups <- file.path(folder, paste0("previous-", filenames))
    replacing <- FALSE
    complete <- FALSE

    # 5.5.2 Restore earlier results if any file cannot be moved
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

    for (i in seq_along(tables)) {
      table <- tables[[i]]
      utils::write.csv(
        table, files[i], row.names = FALSE, na = "", fileEncoding = "UTF-8"
      )
      observed <- utils::read.csv(
        files[i], colClasses = "character", na.strings = character(),
        fileEncoding = "UTF-8", check.names = FALSE
      )
      expected <- lapply(table, function(x) {
        text <- as.character(x)
        text[is.na(x)] <- ""
        text
      })
      if (!identical(as.list(observed), expected)) {
        stop("Export differs from ", filenames[i], call. = FALSE)
      }
    }

    # 5.5.3 Retain previous exports until the new set is in place
    existing <- file.exists(dest)
    if (any(existing) && !all(file.rename(dest[existing], backups[existing]))) {
      stop("Cannot retain the previous Step 05 results.", call. = FALSE)
    }
    replacing <- TRUE
    if (!all(file.rename(files, dest))) {
      stop("Cannot replace all Step 05 results.", call. = FALSE)
    }
    complete <- TRUE
  }
  archive_results()

  # 5.5.4 Publish the fitted models, comparisons and diagnostics
  shared <- list(
    models = models, fit = fits, tests = tests, comparisons = comparisons,
    weights = weights, design = design, convergence = convergence,
    warnings = notices, psychonetrics_version = version, output_dir = target
  )
  assign("dd_ggm_results", shared, envir = workspace)
  print(convergence, row.names = FALSE)
  print(tests, digits = 6, row.names = FALSE)
  cat(
    "Step 05 | 4 models | 5 CSV |", nrow(weights), "edges with MLR SEs |",
    "psychonetrics", version, "|", nrow(notices), "warnings\n"
  )
})
