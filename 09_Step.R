#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
#                                ┏┓┏┳┓┏┓┏┓  ┏┓                                 #
#                                ┗┓ ┃ ┣ ┃┃  ┗┫                                 #
#                                ┗┛ ┻ ┗┛┣┛  ┗┛                                 #
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
#                Expected Influence and robust covariance in M3                #
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#

# Full run: source("09_Step.R", encoding = "UTF-8") after Steps 00-08.
# Replica is optional. NA in 03_Confronto_replica.csv means NOT_TESTED.
# Graphics only, from the project root (requires Step 09 01_EI_M3.csv):
#   Rscript --vanilla 09_Step.R --figures-only
# The three PNGs and the three-page PDF follow thesis Figures 5, 6 and 7.
local({
  workspace <- parent.env(environment())
  root <- normalizePath(
    get0("project_root_dir", envir = workspace, inherits = FALSE,
         ifnotfound = getwd()),
    winslash = "/", mustWork = TRUE
  )
  results <- file.path(root, "Results_Dark_Triad")
  target <- file.path(results, "Step09_Expected_Influence_M3")
  figures_only <- "--figures-only" %in% commandArgs(trailingOnly = TRUE) ||
    isTRUE(getOption("darktriad.step09.figures_only", FALSE))
  data_names <- c("01_EI_M3.csv", "02_Pesi_M3.csv", "03_Confronto_replica.csv",
                  "04_Stime_aggregate.rds")
  graphics_names <- c("05_EI_M3.pdf", "Figura_5_Honest.png",
                      "Figura_6_Faking_good.png", "Figura_7_Faking_bad.png")
  networks <- c("Honest", "FakeGood", "FakeBad")
  sample_n <- c(281L, 281L, 272L)
  items <- paste0("DD", seq_len(12L))
  colours <- c("#0072B2", "#D55E00", "#008660")
  is_link <- function(path) {
    link <- Sys.readlink(path)
    !is.na(link) & nzchar(link)
  }
  read_csv <- function(path, ...) {
    utils::read.csv(path, fileEncoding = "UTF-8", check.names = FALSE, ...)
  }
  stopifnot(
    "Use the existing local Step 09 directory in Results_Dark_Triad." =
      dir.exists(target) && !any(is_link(c(results, target))) &&
      file.access(target, 3L) == 0L,
    "Figures 5-7 require ggplot2 >= 3.4.0 and gtable." =
      requireNamespace("ggplot2", quietly = TRUE) &&
      utils::packageVersion("ggplot2") >= "3.4.0" &&
      requireNamespace("gtable", quietly = TRUE)
  )

  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  ## 9.1 Validate the complete M3 fit and the item and cell order
  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  # Local M3 checks.
  # The six cells share pairs of edge parameters by instruction.
  cells <- paste(rep(c("Self", "Other"), each = 3L),
                 rep(networks, 2L), sep = "_")
  blocks <- rep(seq_along(networks), 2L)

  ordered_rows <- function(keys, reference_keys) {
    index <- match(keys, reference_keys)
    stopifnot(!anyDuplicated(keys), !anyDuplicated(reference_keys),
              length(keys) == length(reference_keys), !anyNA(index))
    index
  }

  validate_edges <- function(parameters, omega) {
    ids <- function(type) {
      unique(parameters$par[parameters$matrix == type & parameters$par > 0L])
    }
    free <- parameters$par > 0L
    z <- parameters[parameters$matrix == "omega", , drop = FALSE]
    stopifnot(
      length(ids("mu")) == 72L, length(ids("delta")) == 72L,
      length(ids("omega")) == 198L, nrow(z) == 396L, all(z$par > 0L),
      setequal(parameters$par[free], seq_len(342L)),
      all(is.finite(parameters$est[free])),
      all(z$group_id %in% seq_along(cells)), all(z$row %in% 1:12),
      all(z$col %in% 1:12), identical(names(omega), cells)
    )
    z$i <- pmin(z$row, z$col)
    z$j <- pmax(z$row, z$col)
    z$blocco <- blocks[z$group_id]
    pair <- paste(z$blocco, z$i, z$j)
    stopifnot(
      all(z$i < z$j), all(table(z$par) == 2L), all(table(pair) == 2L),
      !anyDuplicated(paste(z$group_id, z$i, z$j)),
      nrow(unique(data.frame(pair, par = z$par))) == 198L
    )
    for (g in seq_along(cells)) {
      w <- omega[[g]]
      rows <- z[z$group_id == g, , drop = FALSE]
      stopifnot(
        identical(dim(w), c(12L, 12L)), nrow(rows) == 66L,
        isSymmetric(unname(w), tol = 1e-10), all(diag(w) == 0),
        max(abs(w)) < 1,
        max(abs(w[cbind(rows$i, rows$j)] - rows$est)) < 1e-8,
        max(abs(w - omega[[blocks[g]]])) < 1e-8
      )
      chol(diag(12L) - w)
    }
    # Keep one occurrence per shared parameter, in
    # network and numeric item order.
    z <- z[!duplicated(z$par), , drop = FALSE]
    z <- z[order(z$blocco, z$i, z$j), , drop = FALSE]
    unique_omega <- stats::setNames(omega[seq_along(networks)], networks)
    list(omega = unique_omega, z = z,
         ei = unlist(lapply(unique_omega, rowSums), use.names = FALSE))
  }

  incidence_matrix <- function(z) {
    A <- matrix(0, 36L, 198L)
    for (endpoint in c("i", "j")) {
      rows <- 12L * (z$blocco - 1L) + z[[endpoint]]
      A[cbind(rows, seq_len(nrow(z)))] <- 1
    }
    stopifnot(all(rowSums(A) == 11), all(colSums(A) == 2))
    A
  }

  # Validate the entire historical export before selecting M3. The same
  # parameter occurs in multiple cells, but each cell/edge key occurs once.
  check_reference <- function(ref, cols, file) {
    if (anyDuplicated(names(ref)) || !all(cols %in% names(ref)) ||
        anyNA(ref[cols])) {
      stop(basename(file), ": missing fields, duplicate columns or NA values.",
           call. = FALSE)
    }
  }

  check_keys <- function(keys, size, file) {
    duplicate <- anyDuplicated(keys)
    if (duplicate) {
      stop(basename(file), ": duplicate key at data row ", duplicate,
           " (", keys[duplicate], ").", call. = FALSE)
    }
    if (length(keys) != size) {
      stop(basename(file), ": expected ", size, " distinct rows, found ",
           length(keys), ".", call. = FALSE)
    }
  }

  read_edge_reference <- function(path) {
    ref <- read_csv(path, row.names = NULL, fill = FALSE)
    cols <- c("model", "cell", "omega_block",
              "item1", "item2", "weight", "se_MLR")
    check_reference(ref, cols, path)
    design <- rbind(M1 = rep(1L, 6L), M2 = rep(1:2, each = 3L),
                    M3 = blocks, M6 = 1:6)
    model_id <- match(ref$model, rownames(design))
    cell_id <- match(ref$cell, cells)
    a <- match(ref$item1, items)
    b <- match(ref$item2, items)
    stopifnot(
      "03_Omega.csv: invalid model, cell or edge." =
        !anyNA(c(model_id, cell_id, a, b)) && all(a != b)
    )
    # Normalize endpoint order so that DD1-DD2 and DD2-DD1 share a key.
    ref$item1 <- items[pmin(a, b)]
    ref$item2 <- items[pmax(a, b)]
    keys <- paste(ref$model, ref$cell, ref$item1, ref$item2)
    check_keys(keys, length(design) * choose(length(items), 2L), path)
    stopifnot(
      "03_Omega.csv: invalid block, weight or robust standard error." =
        is.numeric(ref$omega_block) &&
        all(ref$omega_block == design[cbind(model_id, cell_id)]) &&
        is.numeric(ref$weight) && all(is.finite(ref$weight)) &&
        all(abs(ref$weight) < 1) && is.numeric(ref$se_MLR) &&
        all(is.finite(ref$se_MLR)) && all(ref$se_MLR > 0)
    )
    ref[ref$model == "M3" & startsWith(ref$cell, "Self_"), , drop = FALSE]
  }

  read_ei_reference <- function(path) {
    ref <- read_csv(path, row.names = NULL, fill = FALSE)
    cols <- c("model", "omega_block", "network", "item", "n", "EI", "rank_EI")
    check_reference(ref, cols, path)
    labels <- list(M1 = "Comune", M2 = c("Self", "Other"), M3 = networks,
                   M6 = sub("_", " / ", cells, fixed = TRUE))
    models <- rep(names(labels), lengths(labels))
    groups <- unlist(labels, use.names = FALSE)
    sizes <- c(834L, 422L, 412L, sample_n, 143L, 147L, 132L, 138L, 134L, 140L)
    group_id <- match(paste(ref$model, ref$network), paste(models, groups))
    keys <- paste(ref$model, ref$network, ref$item)
    check_keys(keys, length(groups) * length(items), path)
    stopifnot(
      "01_DD_EI.csv: invalid model, network, item, block or sample size." =
        !anyNA(group_id) && all(ref$item %in% items) &&
        is.numeric(ref$omega_block) &&
        all(ref$omega_block == sequence(lengths(labels))[group_id]) &&
        is.numeric(ref$n) && all(ref$n == sizes[group_id]),
      "01_DD_EI.csv: invalid EI or rank." =
        is.numeric(ref$EI) && all(is.finite(ref$EI)) &&
        is.numeric(ref$rank_EI) && all(ref$rank_EI %in% seq_along(items))
    )
    ref[ref$model == "M3", , drop = FALSE]
  }

  # Files may be absent independently. A malformed file raises an error
  # before any output is staged. Only unavailable comparisons are NA.
  compare_replica <- function(ei, weights, replica) {
    errors <- c(omega = NA_real_, se_MLR = NA_real_, EI = NA_real_)
    edge_path <- file.path(replica, "Step04_DD_Psychonetrics", "03_Omega.csv")
    ei_path <- file.path(replica, "Step05_DD_Expected_Influence",
                         "tutti", "01_DD_EI.csv")
    paths <- c(edge_path, ei_path)
    if (any(is_link(paths) | dir.exists(paths))) {
      stop("Expected regular local reference files for Step 09.", call. = FALSE)
    }
    if (file.exists(edge_path)) {
      ref <- read_edge_reference(edge_path)
      j <- ordered_rows(paste(weights$rete, weights$item1, weights$item2),
                        paste(networks[ref$omega_block], ref$item1, ref$item2))
      errors["omega"] <- max(abs(weights$peso - ref$weight[j]))
      errors["se_MLR"] <- max(abs(weights$se_MLR - ref$se_MLR[j]))
    }
    if (file.exists(ei_path)) {
      ref <- read_ei_reference(ei_path)
      i <- ordered_rows(paste(ei$rete, ei$item), paste(ref$network, ref$item))
      stopifnot(all(ei$n == ref$n[i]), all(ei$rango == ref$rank_EI[i]))
      errors["EI"] <- max(abs(ei$EI - ref$EI[i]))
    }
    passed <- errors < 1e-4
    status <- ifelse(is.na(passed), "NOT_TESTED",
                     ifelse(passed, "PASS", "FAIL"))
    for (key in names(errors)) {
      message("Replica | ", key, " | ", status[[key]],
              if (is.na(passed[[key]])) " | reference unavailable" else
                paste0(" | max abs diff = ",
                       signif(errors[[key]], 8L), " | required < 1e-4"))
    }
    list(errors = errors, passed = passed, status = status)
  }

  run_analysis <- function() {
    # 9.1.1 Resolve the previous results in this R session
    required <- c(
      "project_root_dir", "results_root_dir", "output_dir_05", "output_dir_07",
      "output_dir_09", "dd_key", "item_blocks",
      "dd_ggm_results", "dd_ei_results"
    )
    present <- vapply(
      required, exists, logical(1), envir = workspace, inherits = FALSE
    )
    if (!all(present)) {
      stop("Run 00_Step.R to 08_Step.R in this R session.", call. = FALSE)
    }
    if (!identical(results, results_root_dir) ||
        !identical(output_dir_05,
                   file.path(results, "Step05_Multigroup_GGM")) ||
        !identical(output_dir_05, dd_ggm_results$output_dir) ||
        !identical(output_dir_07,
                   file.path(results, "Step07_Expected_Influence")) ||
        !identical(file.path(output_dir_07, "tutti"),
                   dd_ei_results$output_dir) ||
        !identical(target, output_dir_09)) {
      stop("Check the project paths and the Step 05 and 07 results.",
           call. = FALSE)
    }

    # 9.1.2 Confirm the MLR covariance implementation before using the model
    if (!requireNamespace("psychonetrics", quietly = TRUE) ||
        !requireNamespace("qgraph", quietly = TRUE)) {
      stop("Step 09 requires local psychonetrics and qgraph.", call. = FALSE)
    }
    ns <- asNamespace("psychonetrics")
    version <- as.character(getNamespaceVersion("psychonetrics"))
    robust_vcov <- get0("getVCOV_robust", envir = ns, inherits = FALSE)
    if (!is.function(robust_vcov)) {
      stop("Cannot verify MLR in psychonetrics ", version,
           ": the internal getVCOV_robust() function is unavailable.",
           call. = FALSE)
    }

    # 9.1.3 Check the fit and keep one estimate per shared edge ID
    model <- dd_ggm_results$models$M3
    expected_n <- c(143L, 147L, 132L, 138L, 134L, 140L)
    stopifnot(
      identical(items, dd_key$item), identical(items, item_blocks$DD),
      identical(dd_ggm_results$design$cell, cells),
      identical(dd_ggm_results$design$n, expected_n),
      model@fitmeasures$npar == 342L, model@fitmeasures$df == 198L,
      identical(model@optimizer, "nlminb"), isTRUE(model@computed),
      isTRUE(model@optim$convergence == 0L),
      is.finite(model@objective), model@objective < 1e20,
      identical(model@sample@groups$label, cells),
      identical(model@sample@variables$label, items),
      identical(as.integer(model@sample@groups$nobs), expected_n),
      identical(model@robust$label, "MLR"),
      identical(model@robust$se, "robust.huber.white"),
      length(model@modelmatrices) == 6L,
      all(vapply(model@modelmatrices, function(x) isTRUE(x$proper), logical(1)))
    )
    omega <- psychonetrics::getmatrix(model,
      "omega", threshold = FALSE, diag = FALSE)
    validated <- validate_edges(model@parameters, omega)
    z <- validated$z
    stopifnot(
      nrow(z) == 198L, !anyDuplicated(z$par),
      identical(names(validated$omega), networks),
      all(table(z$blocco) == 66L), all(is.finite(z$se) & z$se > 0)
    )

    #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
    ## 9.2 Calculate and verify the 36 one-step Expected Influence values
    #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
    # 9.2.1 Check signed row sums with qgraph and the edge incidence matrix
    A <- incidence_matrix(z)
    ei_values <- validated$ei
    ei_qgraph <- unlist(lapply(validated$omega, function(w) {
      qgraph::centrality(w, weighted = TRUE, signed = TRUE)$OutExpectedInfluence
    }), use.names = FALSE)
    ei_incidence <- drop(A %*% z$est)
    ei_checks <- c(
      qgraph = max(abs(ei_qgraph - ei_values)),
      incidence = max(abs(ei_incidence - ei_values))
    )
    stopifnot(
      identical(dim(A), c(36L, 198L)),
      length(ei_values) == 36L, length(ei_qgraph) == 36L,
      all(is.finite(ei_checks)), all(ei_checks < 1e-9)
    )

    # 9.2.2 Keep network and item order and rank the unrounded scores
    n <- expected_n[1:3] + expected_n[4:6]
    stopifnot(identical(n, sample_n))
    groups <- rep(seq_along(networks), each = length(items))
    ei <- data.frame(
      rete = rep(networks, each = 12L), n = rep(n, each = 12L),
      item = rep(items, 3L), EI = ei_values,
      rango = as.integer(stats::ave(-ei_values, groups, FUN = function(x) {
        rank(x, ties.method = "min")
      }))
    )
    weights <- data.frame(
      rete = networks[z$blocco], item1 = items[z$i], item2 = items[z$j],
      id = z$par, peso = z$est, se_MLR = z$se
    )

    # 9.2.3 Match the 36 profiles from Step 07 by network and item
    ei_key <- paste(ei$rete, ei$item)
    step07 <- dd_ei_results$EI
    step07 <- step07[step07$model == "M3", ]
    i <- ordered_rows(ei_key, paste(step07$network, step07$item))
    step07_delta <- max(abs(ei$EI - step07$EI[i]))
    stopifnot(all(ei$n == step07$n[i]), all(ei$rango == step07$rank_EI[i]),
              identical(ei$item[ei$rango == 1L], c("DD4", "DD12", "DD2")),
              is.finite(step07_delta), step07_delta < 1e-9)

    #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
    ## 9.3 Compare the historical replica weights, robust errors and EI
    #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
    # 9.3.1 Keep numeric I/O independent of the session locale
    numeric_locale <- Sys.getlocale("LC_NUMERIC")
    if (numeric_locale != "C") {
      Sys.setlocale("LC_NUMERIC", "C")
      on.exit(suppressWarnings(Sys.setlocale("LC_NUMERIC", numeric_locale)),
              add = TRUE)
    }
    previous_options <- options(OutDec = ".", scipen = 0)
    on.exit(options(previous_options), add = TRUE)
    # 9.3.2 Compare each available benchmark independently without changing M3.
    replica <- file.path(root, "Replica", "Results_Dark_Triad")
    audit <- compare_replica(ei, weights, replica)
    errors <- audit$errors
    comparison <- data.frame(
      controllo = names(errors), max_diff_assoluta = unname(errors)
    )

    #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
    ## 9.4 Verify the full Huber-White covariance and select the 198 edges
    #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
    # 9.4.1 Compare the public API with the package's explicit robust branch
    notices <- data.frame(stage = character(), message = character())
    covariance_call <- function(expr, stage) {
      withCallingHandlers(expr, warning = function(w) {
        notices <<- rbind(notices, data.frame(
          stage = stage, message = conditionMessage(w)
        ))
        invokeRestart("muffleWarning")
      })
    }
    valid_covariance <- function(x) {
      identical(dim(x), c(342L, 342L)) && all(is.finite(x))
    }
    message("Step 09 | Verifying the full Huber-White covariance")
    robust <- covariance_call(
      robust_vcov(model, information = "observed"), "getVCOV_robust"
    )
    if (!valid_covariance(robust)) {
      stop("getVCOV_robust() did not return a finite 342 x 342 matrix in ",
           "psychonetrics ", version, ".", call. = FALSE)
    }
    full <- covariance_call(
      psychonetrics::getVCOV(model, approximate_SEs = FALSE), "getVCOV"
    )
    if (!valid_covariance(full) || max(abs(full - robust)) >= 1e-8) {
      stop("getVCOV() does not match the explicit Huber-White result in ",
           "psychonetrics ", version, ".", call. = FALSE)
    }

    full_symmetry <- max(abs(full - t(full)))
    stopifnot(full_symmetry < 1e-8)

    # 9.4.2 Keep the edge axes in the same ID order as the incidence columns
    V <- as.matrix(full[weights$id, weights$id, drop = FALSE])
    symmetry_delta <- max(abs(V - t(V)))
    stopifnot(
      identical(dim(V), c(198L, 198L)), all(is.finite(V)),
      all(diag(V) > 0), symmetry_delta < 1e-8
    )
    se_delta <- max(abs(sqrt(diag(V)) - weights$se_MLR))
    stopifnot(is.finite(se_delta), se_delta < 1e-7)
    V <- (V + t(V)) / 2
    dimnames(V) <- list(as.character(weights$id), as.character(weights$id))

    #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
    ## 9.5 Export the M3 data, aggregate RDS and thesis figures
    #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
    # 9.5.1 Check the semantic alignment of the aggregate rows and columns
    aggregate <- list(ei = ei, pesi = weights, V = V, A = A)
    validate_aggregate <- function(x) {
      p <- x$pesi
      first <- match(paste(p$rete, p$item1), paste(x$ei$rete, x$ei$item))
      second <- match(paste(p$rete, p$item2), paste(x$ei$rete, x$ei$item))
      columns <- seq_len(nrow(p))
      stopifnot(
        identical(names(x), c("ei", "pesi", "V", "A")),
        identical(dim(x$V), c(198L, 198L)), isSymmetric(x$V),
        identical(rownames(x$V), as.character(p$id)),
        identical(colnames(x$V), as.character(p$id)),
        identical(dim(x$A), c(36L, 198L)), all(x$A %in% c(0, 1)),
        all(colSums(x$A) == 2), all(rowSums(x$A) == 11),
        !anyNA(first), !anyNA(second), all(first != second),
        all(x$A[cbind(first, columns)] == 1),
        all(x$A[cbind(second, columns)] == 1),
        max(abs(x$A %*% p$peso - x$ei$EI)) < 1e-9,
        max(abs(sqrt(diag(x$V)) - p$se_MLR)) < 1e-7
      )
    }
    validate_aggregate(aggregate)

    # 9.5.2 Verify standardized profiles, then stage all eight outputs
    profiles <- prepare_profiles(ei, validated$omega)
    archive_results(c(data_names, graphics_names), function(files) {
      for (i in seq_along(files[1:3])) {
        table <- list(ei, weights, comparison)[[i]]
        utils::write.csv(table, files[i], row.names = FALSE,
                         fileEncoding = "UTF-8",
                         na = "NA")
        observed <- read_csv(files[i], colClasses = "character")
        stopifnot(identical(as.list(observed), lapply(table, as.character)))
      }
      saveRDS(aggregate, files[4L])
      reloaded <- readRDS(files[4L])
      stopifnot(identical(reloaded, aggregate,
                          num.eq = FALSE, single.NA = FALSE))
      validate_aggregate(reloaded)
      draw_figures(profiles, files[5:8])
    })

    # 9.5.3 Share the verified aggregate and audit measurements
    checks <- c(
      ei_checks, step07 = step07_delta, covariance = max(abs(full - robust)),
      full_symmetry = full_symmetry,
      V_symmetry = symmetry_delta, V_SE = se_delta
    )
    shared <- list(
      agg = aggregate, checks = checks, errors = errors,
      archive_pass = audit$passed, archive_status = audit$status,
      warnings = notices, output_dir = target
    )
    assign("dd_m3_ei_results", shared, envir = workspace)
    message("Step 09 | 198 edges | 36 EI | Huber-White covariance verified")
  }

  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  ## 9.6 Thesis Figures 5-7, following Stampa/Figure_05_07.R
  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  # Standardize the 12 signed one-step EIs within each network. This copy
  # alone carries z. Step 10 still receives unrounded, unstandardized EI.
  prepare_profiles <- function(ei, omega = NULL) {
    stopifnot(
      "Expected 36 M3 estimates with one row per network and item." =
        is.data.frame(ei) && nrow(ei) == 36L && !anyDuplicated(names(ei)) &&
        all(c("rete", "n", "item", "EI", "rango") %in% names(ei)) &&
        is.numeric(ei$EI) && all(is.finite(ei$EI)) &&
        is.numeric(ei$n) && is.numeric(ei$rango) &&
        !anyDuplicated(paste(ei$rete, ei$item)) && setequal(ei$rete, networks),
      is.null(omega) || identical(names(omega), networks)
    )
    lapply(seq_along(networks), function(k) {
      d <- ei[ei$rete == networks[k], , drop = FALSE]
      stopifnot(nrow(d) == length(items), setequal(d$item, items),
                all(d$n == sample_n[k]), stats::sd(d$EI) > 0,
                all(d$rango == rank(-d$EI, ties.method = "min")))
      d <- d[match(items, d$item), , drop = FALSE]
      scores <- as.numeric(scale(d$EI))
      if ("z" %in% names(d)) {
        stopifnot(is.numeric(d$z), max(abs(d$z - scores)) < 1e-10)
      }
      if (!is.null(omega)) {
        w <- omega[[k]]
        dimnames(w) <- list(items, items)
        ct <- qgraph::centralityTable(
          w, labels = items, standardized = TRUE, relative = FALSE,
          signed = TRUE, weighted = TRUE
        )
        keep <- gsub(" ", "", as.character(ct$measure)) == "ExpectedInfluence"
        ct <- ct[keep, , drop = FALSE]
        stopifnot(nrow(ct) == 12L, setequal(as.character(ct$node), items))
        qz <- ct$value[match(items, as.character(ct$node))]
        stopifnot(all(is.finite(qz)), max(abs(qz - scores)) < 1e-10)
        scores <- qz
      }
      stopifnot(all(is.finite(scores)))
      d$z <- scores
      d$position <- 12:1
      d
    })
  }

  thesis_plot <- function(d, colour, limit, family) {
    labels <- c(
      "Manipolazione degli altri", "Ricorso all’inganno",
      "Adulazione per interesse personale", "Sfruttamento degli altri",
      "Mancanza di rimorso",
      "Indifferenza verso la moralità\ndelle proprie azioni",
      "Insensibilità verso gli altri", "Cinismo", "Desiderio di ammirazione",
      "Ricerca di attenzione", "Ricerca di prestigio sociale",
      "Aspettativa di trattamenti di favore"
    )
    ink <- "#1D2A36"
    u <- grid::unit
    axis_label <- expression("Expected Influence (punteggi " * italic(z) * ")")
    p <- ggplot2::ggplot(d, ggplot2::aes(x = z, y = position, group = 1)) +
      ggplot2::scale_x_continuous(
        breaks = seq(-floor(limit), floor(limit)),
        limits = c(-limit, limit), expand = c(0, 0)
      ) +
      ggplot2::scale_y_continuous(breaks = 1:12, limits = c(.5, 12.5),
                                  expand = c(0, 0)) +
      ggplot2::geom_vline(xintercept = 0, colour = "#748797",
                          linewidth = .42, linetype = "22") +
      ggplot2::geom_path(colour = colour, linewidth = .69,
                         linejoin = "round", lineend = "round") +
      ggplot2::geom_point(shape = 21, size = 3, colour = "white",
                          stroke = .45, fill = colour) +
      ggplot2::labs(x = axis_label, y = NULL) +
      ggplot2::theme_bw(base_size = 10, base_family = family) +
      ggplot2::theme(
        panel.grid.minor = ggplot2::element_blank(),
        panel.grid.major = ggplot2::element_line(colour = "#DFE5EA",
          linewidth = .31),
        panel.border = ggplot2::element_rect(colour = "#A8B6C2", fill = NA,
                                             linewidth = .35),
        plot.margin = ggplot2::margin(1.5, 2, 1.5, 2),
        axis.text = ggplot2::element_text(size = 9.7, colour = ink),
        axis.ticks = ggplot2::element_line(colour = "#8795A1", linewidth = .25),
        axis.ticks.length = u(2.4, "pt"),
        axis.title = ggplot2::element_text(size = 10.6, colour = ink),
        axis.text.y = ggplot2::element_blank(),
        axis.ticks.y = ggplot2::element_blank(),
        axis.ticks.length.y = u(0, "pt"),
        axis.title.x = ggplot2::element_text(margin = ggplot2::margin(t = 6))
      )

    # Keep the 181 pt label column and the thesis' 2.4 pt gap even when
    # ggplot2 collapses the space for the hidden y-axis ticks.
    g <- gtable::gtable_add_cols(ggplot2::ggplotGrob(p),
      u(181 + 2.4, "pt"), pos = 0)
    panel <- g$layout[g$layout$name == "panel", ]
    stopifnot(nrow(panel) == 1L)
    label <- function(text, x, y, size, face, align) {
      grid::textGrob(
        text, x = u(x, "pt"), y = y, just = c(align, "centre"),
        gp = grid::gpar(fontfamily = family, fontsize = size, fontface = face,
                        col = ink, lineheight = .94)
      )
    }
    for (i in seq_along(labels)) {
      y <- u((d$position[i] - .5) / 12, "npc")
      number_y <- y + u(if (i == 6L) 5 else 0, "pt")
      g <- gtable::gtable_add_grob(
        g, label(paste0(i, "."), 14.5, number_y, 9.5, 2, "right"),
        t = panel$t, l = 1, clip = "off", name = paste0("numero", i)
      )
      g <- gtable::gtable_add_grob(
        g, label(labels[i], 19, y, 9.35, 1, "left"),
        t = panel$t, l = 1, clip = "off", name = paste0("testo", i)
      )
    }
    g
  }

  draw_figures <- function(profiles, paths) {
    stopifnot(identical(basename(paths), graphics_names))
    scores <- unlist(lapply(profiles, function(d) d$z), use.names = FALSE)
    limit <- max(2.35, max(abs(scores)) + .15)
    cairo <- capabilities("cairo")
    windows <- .Platform$OS.type == "windows"
    family <- getOption("dd.ei.font", if (windows || !cairo)
                        "sans" else "Arial")
    draw <- function(k, font) {
      grid::grid.newpage()
      grid::grid.draw(thesis_plot(profiles[[k]], colours[k], limit, font))
    }
    save_png <- function(k) {
      type <- if (cairo) "cairo" else if (windows)
        "windows" else getOption("bitmapType")
      grDevices::png(paths[k + 1L], width = 150, height = 162, units = "mm",
                     res = 400, type = type, bg = "white")
      on.exit(grDevices::dev.off(), add = TRUE)
      draw(k, family)
    }
    for (k in seq_along(profiles)) save_png(k)
    if (cairo) {
      grDevices::cairo_pdf(paths[1L], width = 150 / 25.4, height = 162 / 25.4,
                           family = family, onefile = TRUE)
    } else {
      grDevices::pdf(paths[1L], width = 150 / 25.4, height = 162 / 25.4,
                     family = "Helvetica", useDingbats = FALSE)
    }
    on.exit(grDevices::dev.off(), add = TRUE)
    for (k in seq_along(profiles)) draw(k, if (cairo) family else "Helvetica")
    invisible(NULL)
  }

  # 9.6.1 Rebuild just the graphics from this run's EI, never the replica.
  redraw <- function(paths) {
    inputs <- file.path(target, data_names[c(1L, 4L)])
    if (!file.exists(inputs[1L]) || any(is_link(inputs) | dir.exists(inputs))) {
      stop("Figures only requires the local Step 09 CSV at ", inputs[1L],
           call. = FALSE)
    }
    profiles <- prepare_profiles(read_csv(inputs[1L]))
    if (file.exists(inputs[2L])) {
      stored <- prepare_profiles(readRDS(inputs[2L])$ei)
      for (k in seq_along(profiles)) {
        stopifnot("Step 09 CSV and RDS refer to different estimates." =
                    max(abs(profiles[[k]]$EI - stored[[k]]$EI)) < 1e-9 &&
                    all(profiles[[k]]$rango == stored[[k]]$rango))
      }
    }
    draw_figures(profiles, paths)
  }

  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  ## 9.7 Publish the selected outputs only after all devices close
  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  archive_results <- function(filenames, write_staged) {
    dest <- file.path(target, filenames)
    if (any(is_link(dest) | dir.exists(dest))) {
      stop("A Step 09 output path is a link or directory.", call. = FALSE)
    }
    folder <- file.path(target, ".step09-pending")
    if (!dir.create(folder, mode = "0700", showWarnings = FALSE)) {
      stop("Check for a running or interrupted Step 09 in ",
           folder, call. = FALSE)
    }
    files <- file.path(folder, filenames)
    backups <- file.path(folder, paste0("previous-", filenames))
    replacing <- FALSE
    complete <- FALSE

    # Restore the previous results if replacement cannot complete
    on.exit({
      if (!complete) {
        if (replacing) unlink(dest[!file.exists(files)], expand = FALSE)
        saved <- file.exists(backups)
        if (any(saved)) file.rename(backups[saved], dest[saved])
      }
      if (!complete && any(file.exists(backups))) {
        warning("Recover the previous results from ", folder, call. = FALSE)
      } else {
        unlink(folder, recursive = TRUE, expand = FALSE)
      }
    }, add = TRUE)

    write_staged(files)
    stopifnot(all(file.size(files) > 0))

    existing <- file.exists(dest)
    if (any(existing) && !all(file.rename(dest[existing], backups[existing]))) {
      stop("Cannot retain the previous Step 09 results.", call. = FALSE)
    }
    replacing <- TRUE
    if (!all(file.rename(files, dest))) {
      stop("Cannot replace all Step 09 results.", call. = FALSE)
    }
    complete <- TRUE
  }

  if (figures_only) {
    archive_results(graphics_names, redraw)
  } else {
    run_analysis()
  }
  message("Step 09 | Figures 5-7 | 3 PNGs at 400 dpi and 1 three-page PDF | ",
          target)
  invisible(NULL)
})
