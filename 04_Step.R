#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
#                                ┏┓┏┳┓┏┓┏┓  ┏┓                                 #
#                                ┗┓ ┃ ┣ ┃┃  ┃┃                                 #
#                                ┗┛ ┻ ┗┛┣┛  ┗╋                                 #
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
#               Dirty Dozen correlation and covariance matrices                #
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#

local({
  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  ## 4.1 Check the verified import, item key and group sizes
  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  # 4.1.1 Require Steps 00 to 03 in the same workspace
  workspace <- parent.env(environment())
  required <- c(
    "project_root_dir", "results_root_dir", "output_dir_01", "output_dir_04",
    "raw_imported_data", "item_blocks", "dd_key", "registry_tables",
    "dd_descriptive_tables"
  )
  present <- vapply(
    required, exists, logical(1), envir = workspace, inherits = FALSE
  )
  if (!all(present)) {
    stop("Run 00_Step.R to 03_Step.R in this R session.", call. = FALSE)
  }
  if (!requireNamespace("lavaan", quietly = TRUE)) {
    stop("Step 04 requires the local lavaan package.", call. = FALSE)
  }
  lavaan_lib <- dirname(getNamespaceInfo(asNamespace("lavaan"), "path"))
  lavaan_version <- utils::packageDescription(
    "lavaan", lib.loc = lavaan_lib, fields = "Version"
  )

  # 4.1.2 Use the in-memory data after checking the saved import
  results <- file.path(project_root_dir, "Results_Dark_Triad")
  previous <- file.path(results, "Step01_Data_Import_and_Provenance")
  target <- file.path(results, "Step04_Correlation_and_Covariance_Matrices")
  rds <- file.path(previous, "1.Step01_Imported_Data.rds")
  is_link <- function(path) {
    link <- Sys.readlink(path)
    !is.na(link) & nzchar(link)
  }
  if (!identical(results, results_root_dir) ||
      !identical(previous, output_dir_01) ||
      !identical(target, output_dir_04) ||
      any(is_link(c(results, previous, rds, target))) ||
      !dir.exists(target) || file.access(target, 3L) != 0L ||
      file.access(rds, 4L) != 0L) {
    stop("Check the project paths and rerun Steps 00 to 03.", call. = FALSE)
  }
  d <- raw_imported_data
  if (!identical(dim(d), c(834L, 187L)) ||
      !identical(d, readRDS(rds), num.eq = FALSE, single.NA = FALSE)) {
    stop("The in-memory data differ from the Step 01 import.", call. = FALSE)
  }
  items <- dd_key$item
  if (!identical(dd_key, registry_tables$DD_Item_Key) ||
      !identical(items, item_blocks$DD) || length(items) != 12L ||
      anyDuplicated(items) || !all(items %in% names(d)) ||
      !all(as.matrix(d[items]) %in% 1:5)) {
    stop("Check the Dirty Dozen items and rerun Step 02.", call. = FALSE)
  }

  # 4.1.3 Keep the order of the original Tables 10–21
  instructions <- c("Honest", "FakeGood", "FakeBad")
  perspectives <- c("Self", "Other")
  cells <- paste(rep(perspectives, each = 3L), rep(instructions, 2L), sep = "_")
  all_rows <- seq_len(nrow(d))
  partitions <- list(
    M1 = factor(rep("Totale", nrow(d))),
    M3 = factor(d$Instructions, levels = instructions),
    M2 = factor(d$SelfOther, levels = perspectives),
    M6 = factor(paste(d$SelfOther, d$Instructions, sep = "_"), levels = cells)
  )
  indices <- lapply(partitions, function(f) split(all_rows, f))
  groups <- do.call(c, unname(indices))
  expected_sizes <- c(
    834L, 281L, 281L, 272L, 422L, 412L,
    143L, 147L, 132L, 138L, 134L, 140L
  )
  sample <- dd_descriptive_tables[["03_Campione"]]
  sample_rows <- match(names(groups), sample$group)
  if (!identical(unname(lengths(groups)), expected_sizes) ||
      anyNA(sample_rows) || !identical(sample$n[sample_rows], expected_sizes)) {
    stop("Group sizes differ from the verified sample.", call. = FALSE)
  }
  for (level in names(indices)) {
    rows <- sort(unlist(indices[[level]], use.names = FALSE))
    if (!identical(rows, all_rows)) {
      stop("Unexpected group membership in ", level, call. = FALSE)
    }
  }

  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  ## 4.2 Estimate and check the matrices for Tables 10–21
  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  # 4.2.1 Preserve all warnings from the original two-step estimator
  polychoric <- function(z) {
    messages <- character()
    estimated <- withCallingHandlers(
      lavaan::lavCor(
        z, ordered = items, estimator = "two.step",
        cor.smooth = FALSE, output = "cor"
      ),
      warning = function(w) {
        messages <<- c(messages, conditionMessage(w))
        invokeRestart("muffleWarning")
      }
    )
    list(matrix = unclass(estimated), messages = messages)
  }

  # 4.2.2 Verify dimensions, both item axes, and symmetry
  check_matrix <- function(mat, type, group) {
    if (!identical(dim(mat), c(12L, 12L)) ||
        !identical(rownames(mat), items) || !identical(colnames(mat), items) ||
        !all(is.finite(mat)) || !isSymmetric(mat, tol = 1e-12)) {
      stop("Invalid ", type, " matrix for ", group, ".", call. = FALSE)
    }
  }
  matrix_table <- function(mat) data.frame(item = items, mat)

  # 4.2.3 Estimate Pearson and polychoric correlations for all 12 groups
  matrices <- group_info <- edges <- correlations <- diagnostics <- list()
  notices <- data.frame(
    tabella = integer(), gruppo = character(), messaggio = character()
  )
  for (i in seq_along(groups)) {
    group <- names(groups)[i]
    number <- 9L + i
    z <- d[groups[[group]], items, drop = FALSE]
    r <- stats::cor(z, method = "pearson")
    estimate <- polychoric(z)
    q <- estimate$matrix
    if (length(estimate$messages)) {
      notices <- rbind(notices, data.frame(
        tabella = number, gruppo = group, messaggio = estimate$messages
      ))
    }
    check_matrix(r, "Pearson", group)
    check_matrix(q, "polychoric", group)
    for (mat in list(r, q)) {
      stopifnot(max(abs(mat)) <= 1, all(abs(diag(mat) - 1) < 1e-10))
    }
    pair <- which(upper.tri(r), arr.ind = TRUE)
    item1 <- items[pair[, 1L]]
    item2 <- items[pair[, 2L]]
    correlations[[group]] <- data.frame(
      tabella = number, condizione = group, n = nrow(z),
      item1 = item1, item2 = item2,
      r_Pearson = as.numeric(r[pair]), rho_policorica = as.numeric(q[pair])
    )
    diagnostics[[group]] <- data.frame(
      tabella = number, gruppo = group, n = nrow(z),
      min_r = min(r[pair]), max_r = max(r[pair]),
      min_q = min(q[pair]), max_q = max(q[pair]),
      min_eig = min(eigen(q, symmetric = TRUE, only.values = TRUE)$values),
      warnings = length(estimate$messages)
    )
    matrices[[paste0("Pearson_", group)]] <- matrix_table(r)
    matrices[[paste0("Policorica_", group)]] <- matrix_table(q)

    # 4.2.4 Compute the sample covariance and M6 inversion check
    if (group %in% cells) {
      eigenvalues <- eigen(r, symmetric = TRUE, only.values = TRUE)$values
      rank <- qr(r)$rank
      stopifnot(
        all(is.finite(eigenvalues)), min(eigenvalues) > 1e-8, rank == 12L
      )
      covariance <- stats::cov(z)
      partial <- -stats::cov2cor(solve(r))
      diag(partial) <- 0
      check_matrix(covariance, "covariance", group)
      check_matrix(partial, "partial correlation", group)
      stopifnot(all(diag(covariance) > 0), max(abs(partial)) <= 1)
      edges[[group]] <- data.frame(
        cell = group, item1 = item1, item2 = item2,
        pearson = r[pair], partial_m6 = partial[pair]
      )
      group_info[[group]] <- data.frame(
        cell = group, n = nrow(z), rank = rank,
        min_eigen = min(eigenvalues),
        condition_number = max(eigenvalues) / min(eigenvalues)
      )
      matrices[[paste0("Cov_", group)]] <- matrix_table(covariance)
      matrices[[paste0("Partial_M6_", group)]] <- matrix_table(partial)
    }
  }

  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  ## 4.3 Reconcile the 396 M6 comparisons and 792 correlation pairs
  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  info <- do.call(rbind, group_info)
  weights <- do.call(rbind, edges)
  pairs <- do.call(rbind, correlations)
  checks <- do.call(rbind, diagnostics)
  stopifnot(
    nrow(weights) == 396L, nrow(pairs) == 792L,
    all(table(weights$cell) == 66L), all(table(pairs$tabella) == 66L),
    !anyDuplicated(weights[c("cell", "item1", "item2")]),
    !anyDuplicated(pairs[c("tabella", "item1", "item2")]),
    identical(pairs$r_Pearson[pairs$tabella >= 16L], weights$pearson),
    sum(checks$warnings) == nrow(notices)
  )
  tables <- c(matrices, list(
    "01_Diagnostica" = info,
    "02_Controllo_M6" = weights,
    "03_Correlazioni" = pairs,
    diagnostica = checks,
    avvisi_policoriche = notices
  ))
  stopifnot(length(matrices) == 36L, length(tables) == 41L)

  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  ## 4.4 Export the matrices and checks without modifying previous steps
  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  # 4.4.1 Stage the 41 UTF-8 files with the historical decimal separator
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
      stop("A Step 04 output path is a link or directory.", call. = FALSE)
    }
    folder <- tempfile(".matrices-", tmpdir = target)
    if (!dir.create(folder, mode = "0700")) {
      stop("Cannot prepare the Step 04 directory.", call. = FALSE)
    }
    files <- file.path(folder, filenames)
    backups <- file.path(folder, paste0("previous-", filenames))
    replacing <- FALSE
    complete <- FALSE

    # 4.4.2 Restore earlier results if any file cannot be moved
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
        table, files[i], row.names = FALSE, fileEncoding = "UTF-8"
      )
      observed <- utils::read.csv(
        files[i], colClasses = "character", na.strings = character(),
        fileEncoding = "UTF-8", check.names = FALSE
      )
      if (!identical(as.list(observed), lapply(table, as.character))) {
        stop("Export differs from ", filenames[i], call. = FALSE)
      }
    }

    # 4.4.3 Retain previous exports until the new set is in place
    existing <- file.exists(dest)
    if (any(existing) && !all(file.rename(dest[existing], backups[existing]))) {
      stop("Cannot retain the previous Step 04 results.", call. = FALSE)
    }
    replacing <- TRUE
    if (!all(file.rename(files, dest))) {
      stop("Cannot replace all Step 04 results.", call. = FALSE)
    }
    complete <- TRUE
  }
  archive_results()

  # 4.4.4 Publish the matrices and report the estimation diagnostics
  shared <- list(
    matrices = matrices, info = info, edges = weights, correlations = pairs,
    diagnostics = checks, warnings = notices, lavaan_version = lavaan_version,
    output_dir = target
  )
  assign("dd_matrix_results", shared, envir = workspace)
  cat(
    "Step 04 |", length(tables), "CSV |", nrow(weights), "M6 comparisons |",
    nrow(pairs), "correlation pairs | lavaan", lavaan_version, "|",
    nrow(notices), "lavaan warnings\n"
  )
  if (nrow(notices)) {
    message("See avvisi_policoriche.csv for the lavaan warnings.")
  }
  nonpositive <- checks$gruppo[checks$min_eig <= 0]
  if (length(nonpositive)) {
    warning(
      "Non-positive definite polychoric matrices: ",
      paste(nonpositive, collapse = ", "), call. = FALSE
    )
  }
})
