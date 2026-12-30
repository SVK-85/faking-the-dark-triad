#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
#                                ┏┓┏┳┓┏┓┏┓  ━┓                                 #
#                                ┗┓ ┃ ┣ ┃┃   ┃                                 #
#                                ┗┛ ┻ ┗┛┣┛   ╹                                 #
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
#                  One-step Expected Influence across models                   #
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#

local({
  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  ## 7.1 Read the verified Step 05 weights and confirm the network design
  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  # 7.1.1 Resolve the Step 05 inputs and the Step 07 directory
  workspace <- parent.env(environment())
  required <- c(
    "project_root_dir", "results_root_dir", "output_dir_05", "output_dir_07",
    "item_blocks", "dd_key"
  )
  present <- vapply(
    required, exists, logical(1), envir = workspace, inherits = FALSE
  )
  if (!all(present)) {
    stop("Run 00_Step.R to 06_Step.R in this R session.", call. = FALSE)
  }
  results <- file.path(project_root_dir, "Results_Dark_Triad")
  previous <- file.path(results, "Step05_Multigroup_GGM")
  target <- file.path(results, "Step07_Expected_Influence")
  out <- file.path(target, "tutti")
  paths <- file.path(previous, c("03_Omega.csv", "04_Design.csv", "01_Fit.csv"))
  is_link <- function(path) {
    link <- Sys.readlink(path)
    !is.na(link) & nzchar(link)
  }
  if (!identical(results, results_root_dir) ||
      !identical(previous, output_dir_05) ||
      !identical(target, output_dir_07) ||
      any(is_link(c(results, previous, target, out, paths))) ||
      any(!file.exists(paths) | dir.exists(paths)) ||
      any(file.access(paths, 4L) != 0L) ||
      !dir.exists(target) || file.access(target, 3L) != 0L) {
    stop("Check the project paths and the Step 05 exports.", call. = FALSE)
  }

  # 7.1.2 Match the precision available to the historical function
  numeric_locale <- Sys.getlocale("LC_NUMERIC")
  if (numeric_locale != "C") {
    Sys.setlocale("LC_NUMERIC", "C")
    on.exit(suppressWarnings(Sys.setlocale("LC_NUMERIC", numeric_locale)),
            add = TRUE)
  }
  previous_options <- options(OutDec = ".", scipen = 0)
  on.exit(options(previous_options), add = TRUE)
  read_csv <- function(path, ...) {
    utils::read.csv(path, fileEncoding = "UTF-8", check.names = FALSE, ...)
  }
  weights <- read_csv(paths[1L])
  design <- read_csv(paths[2L])
  fit <- read_csv(paths[3L])

  # 7.1.3 Confirm the original item and cell order
  items <- dd_key$item
  cells <- c(
    "Self_Honest", "Self_FakeGood", "Self_FakeBad",
    "Other_Honest", "Other_FakeGood", "Other_FakeBad"
  )
  networks <- list(
    M1 = "Comune", M2 = c("Self", "Other"),
    M3 = c("Honest", "FakeGood", "FakeBad"), M6 = sub("_", " / ", cells)
  )
  blocks <- list(
    M1 = rep(1L, 6L), M2 = rep(1:2, each = 3L),
    M3 = rep(1:3, 2L), M6 = 1:6
  )
  expected_sizes <- list(
    M1 = 834L, M2 = c(422L, 412L), M3 = c(281L, 281L, 272L),
    M6 = c(143L, 147L, 132L, 138L, 134L, 140L)
  )
  model_order <- names(networks)
  required_weights <- c(
    "model", "cell", "omega_block", "item1", "item2", "weight"
  )
  stopifnot(
    identical(items, item_blocks$DD), identical(items, paste0("DD", 1:12)),
    all(required_weights %in% names(weights)), nrow(weights) == 1584L,
    !anyNA(weights[required_weights]),
    all(c("cell", "n", model_order) %in% names(design)),
    length(design$cell) == 6L, setequal(design$cell, cells),
    all(c("model", "networks", "N") %in% names(fit)),
    nrow(fit) == 4L, setequal(fit$model, model_order),
    setequal(weights$model, model_order), all(weights$cell %in% cells),
    all(is.finite(weights$weight)), all(abs(weights$weight) <= 1)
  )
  design <- design[match(cells, design$cell), ]
  fit <- fit[match(model_order, fit$model), ]
  stopifnot(all(design$n == expected_sizes$M6),
            all(fit$N == sum(design$n)),
            all(fit$networks == lengths(networks)))

  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  ## 7.2 Reconstruct every cell matrix and calculate the exploratory EI
  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  # 7.2.1 Check the complete, unordered edge set within every cell
  cell_matrix <- function(z, model, cell) {
    i <- match(z$item1, items)
    j <- match(z$item2, items)
    key <- 12L * pmin(i, j) + pmax(i, j)
    if (nrow(z) != 66L || anyNA(i) || anyNA(j) ||
        any(i == j) || anyDuplicated(key)) {
      stop("Incomplete or duplicate edges in ", model, " / ", cell, ".",
           call. = FALSE)
    }
    mat <- matrix(0, 12L, 12L, dimnames = list(items, items))
    mat[cbind(i, j)] <- z$weight
    mat <- mat + t(mat)
    stopifnot(isSymmetric(mat), all(diag(mat) == 0))
    mat
  }

  # 7.2.2 Verify shared matrices and use the first cell as representative
  compute_model <- function(model) {
    z <- weights[weights$model == model, ]
    network_ids <- design[[model]]
    stopifnot(nrow(z) == 396L, all(network_ids == blocks[[model]]),
              all(z$omega_block == network_ids[match(z$cell, cells)]))
    matrices <- lapply(cells, function(cell) {
      cell_matrix(z[z$cell == cell, ], model, cell)
    })
    do.call(rbind, lapply(seq_along(networks[[model]]), function(block) {
      ids <- which(network_ids == block)
      mat <- matrices[[ids[1L]]]
      values <- vapply(matrices[ids], as.vector, numeric(length(mat)))
      max_difference <- max(apply(values, 1L, function(x) diff(range(x))))
      if (max_difference >= 1e-8) {
        stop("Shared weights differ in ", model, " / ",
             networks[[model]][block], ".", call. = FALSE)
      }
      n <- sum(design$n[ids])
      stopifnot(n == expected_sizes[[model]][block])

      # 7.2.3 Sum the eleven signed incident weights before ranking
      ei <- rowSums(mat)
      data.frame(
        model = model, omega_block = block, network = networks[[model]][block],
        n = n, item = items, EI = unname(ei),
        rank_EI = rank(-ei, ties.method = "min"), exploratory = TRUE,
        row.names = NULL
      )
    }))
  }
  profiles <- do.call(rbind, lapply(model_order, compute_model))
  stopifnot(
    nrow(profiles) == 144L, all(profiles$exploratory),
    all(table(factor(profiles$model, levels = model_order)) ==
          c(12L, 24L, 36L, 72L)),
    !anyDuplicated(profiles[c("model", "omega_block", "item")])
  )

  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  ## 7.3 Draw the four original model profiles with the verified network Ns
  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  # 7.3.1 Preserve the historical axis, colour and line conventions
  draw_profiles <- function(path) {
    grDevices::pdf(
      path, width = 11.69, height = 8.27, useDingbats = FALSE,
      title = "Dirty Dozen | Expected Influence"
    )
    on.exit(grDevices::dev.off(), add = TRUE)
    graphics::par(
      mar = c(6.1, 6.2, 6.7, 2), family = "sans", las = 1, fg = "#183548"
    )
    ticks <- pretty(range(profiles$EI), n = 8)
    colours <- c(
      "#1264A3", "#BD4E04", "#137962", "#804389", "#836609", "#344556"
    )
    symbols <- c(16, 17, 15, 18, 8, 4)
    for (model in model_order) {
      z <- profiles[profiles$model == model, ]
      ids <- seq_along(networks[[model]])
      y <- 12:1
      graphics::plot(
        NA, xlim = range(ticks), ylim = c(0.5, 12.5), yaxs = "i", type = "n",
        xlab = "Expected Influence a un passo (valori grezzi)",
        ylab = "", axes = FALSE
      )
      graphics::abline(h = y, col = "#E3EAEF")
      graphics::abline(v = ticks, col = "#DFE7EB")
      graphics::abline(h = c(4.5, 8.5), col = "#9CAFB9")
      graphics::axis(1, at = ticks, col = "#8195A3")
      graphics::axis(2, at = y, labels = items, tick = FALSE)
      for (block in ids) {
        v <- z$EI[z$omega_block == block]
        graphics::lines(
          v, y, col = colours[block], lwd = 1.6, lty = if (block <= 3) 1 else 2
        )
        graphics::points(v, y, col = colours[block], pch = symbols[block],
                         cex = 1.12)
      }

      # 7.3.2 Use the same names and sample sizes as the corresponding CSV rows
      title <- paste("Dirty Dozen  | ", model, " |  Profili di centralità")
      graphics::mtext(title, 3, 4.7, adj = 0, cex = 1.4, font = 2,
                      col = "#183548")
      graphics::mtext("Analisi esplorativa", 3, 4.7, adj = 1, col = "#137962")
      labels <- sprintf(
        "%s (n = %d)", networks[[model]], z$n[!duplicated(z$omega_block)]
      )
      graphics::legend(
        "top", inset = c(0, -0.165), xpd = NA, bty = "n",
        ncol = min(length(ids), 3L), legend = labels,
        col = colours[ids], lty = ifelse(ids <= 3L, 1, 2), lwd = 1.6,
        pch = symbols[ids], cex = 0.9
      )
      footer <- paste(
        "Le differenze osservate sono descrittive.",
        "Il rango 1 indica il valore di EI più alto nella rete."
      )
      graphics::mtext(footer, 1, 4.65, adj = 0, cex = 0.86, col = "#405663")
    }
  }

  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  ## 7.4 Export the full-precision profiles and the four-page PDF
  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  # 7.4.1 Stage the output pair inside the "tutti" directory
  archive_results <- function() {
    if (!dir.exists(out) && !dir.create(out, showWarnings = FALSE)) {
      stop("Cannot prepare the Step 07 tutti directory.", call. = FALSE)
    }
    filenames <- c("01_DD_EI.csv", "02_DD_EI.pdf")
    dest <- file.path(out, filenames)
    if (any(is_link(dest) | dir.exists(dest))) {
      stop("A Step 07 output path is a link or directory.", call. = FALSE)
    }
    folder <- tempfile(".ei-", tmpdir = out)
    if (!dir.create(folder, mode = "0700")) {
      stop("Cannot prepare the Step 07 exports.", call. = FALSE)
    }
    files <- file.path(folder, filenames)
    backups <- file.path(folder, paste0("previous-", filenames))
    replacing <- FALSE
    complete <- FALSE

    # 7.4.2 Restore the previous pair if the replacement cannot complete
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

    csv <- profiles
    csv$EI <- sprintf("%.17g", profiles$EI)
    utils::write.csv(
      csv, files[1L], row.names = FALSE, quote = FALSE, fileEncoding = "UTF-8"
    )
    draw_profiles(files[2L])
    strings <- read_csv(files[1L], colClasses = "character")
    stopifnot(identical(as.list(strings), lapply(csv, as.character)),
              file.size(files[2L]) > 0)

    existing <- file.exists(dest)
    if (any(existing) && !all(file.rename(dest[existing], backups[existing]))) {
      stop("Cannot retain the previous Step 07 results.", call. = FALSE)
    }
    replacing <- TRUE
    if (!all(file.rename(files, dest))) {
      stop("Cannot replace both Step 07 results.", call. = FALSE)
    }
    complete <- TRUE
  }
  archive_results()

  # 7.4.3 Expose the exploratory profiles in the current session
  assign("dd_ei_results", list(EI = profiles, output_dir = out),
         envir = workspace)
  cat("Step 07 | tutti |", nrow(profiles), "rows |", nrow(profiles) / 12L,
      "networks | exploratory\n")
})
