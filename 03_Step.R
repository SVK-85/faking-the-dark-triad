#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
#                                ┏┓┏┳┓┏┓┏┓  ┏┓                                 #
#                                ┗┓ ┃ ┣ ┃┃   ┫                                 #
#                                ┗┛ ┻ ┗┛┣┛  ┗┛                                 #
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
#              Dirty Dozen descriptive statistics and reliability              #
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#

local({
  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  ## 3.1 Check the verified import and item key from the shared session
  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  # 3.1.1 Require Steps 00 to 02 in the same workspace
  workspace <- parent.env(environment())
  required <- c(
    "project_root_dir", "results_root_dir", "output_dir_01", "output_dir_03",
    "raw_imported_data", "item_blocks", "group_counts", "dd_key",
    "registry_tables"
  )
  present <- vapply(
    required, exists, logical(1), envir = workspace, inherits = FALSE
  )
  if (!all(present)) {
    stop("Run 00_Step.R to 02_Step.R in this R session.", call. = FALSE)
  }

  # 3.1.2 Use the in-memory data after checking the saved import
  results <- file.path(project_root_dir, "Results_Dark_Triad")
  previous <- file.path(results, "Step01_Data_Import_and_Provenance")
  target <- file.path(results, "Step03_Descriptive_Statistics_and_Reliability")
  rds <- file.path(previous, "1.Step01_Imported_Data.rds")
  is_link <- function(path) {
    link <- Sys.readlink(path)
    !is.na(link) & nzchar(link)
  }
  if (!identical(results, results_root_dir) ||
      !identical(previous, output_dir_01) ||
      !identical(target, output_dir_03) ||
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

  # 3.1.3 Group the items using the verified key and check the stored sums
  if (!is.data.frame(dd_key) ||
      !identical(names(dd_key), c("item", "score", "domain")) ||
      nrow(dd_key) != 12L || anyNA(dd_key) ||
      !identical(dd_key, registry_tables$DD_Item_Key) ||
      !identical(dd_key$item, item_blocks$DD) || anyDuplicated(dd_key$item)) {
    stop("Check the Dirty Dozen item key and rerun Step 02.", call. = FALSE)
  }
  items <- dd_key$item
  scores <- unique(dd_key$score)
  scale <- split(items, factor(dd_key$score, levels = scores))
  domains <- unique(dd_key[c("score", "domain")])
  if (length(scores) != 3L || any(lengths(scale) != 4L) ||
      anyDuplicated(domains$score) || anyDuplicated(domains$domain) ||
      !all(c(items, scores, "Age", "Gender") %in% names(d)) ||
      anyNA(d[c(items, scores, "Age", "Gender")]) ||
      !all(as.matrix(d[items]) %in% 1:5)) {
    stop("Unexpected Dirty Dozen items, scores or demographics.",
         call. = FALSE)
  }
  labels <- stats::setNames(domains$domain, domains$score)
  for (score in scores) {
    if (!all(rowSums(d[scale[[score]]]) == d[[score]])) {
      stop("Unexpected Dirty Dozen item sum for ", score, call. = FALSE)
    }
  }

  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  ## 3.2 Form the four groupings of the original participants
  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  # 3.2.1 Preserve the perspective and instruction order from Step 01
  n_total <- nrow(d)
  perspectives <- rownames(group_counts)
  instructions <- colnames(group_counts)
  cells <- paste(
    rep(perspectives, each = length(instructions)),
    rep(instructions, times = length(perspectives)), sep = "_"
  )
  partitions <- list(
    M6 = factor(paste(d$SelfOther, d$Instructions, sep = "_"), levels = cells),
    M3 = factor(d$Instructions, levels = instructions),
    M2 = factor(d$SelfOther, levels = perspectives),
    M1 = factor(rep("Totale", n_total))
  )
  expected <- list(
    M6 = as.vector(t(group_counts)), M3 = colSums(group_counts),
    M2 = rowSums(group_counts), M1 = n_total
  )
  indices <- lapply(partitions, function(f) split(seq_len(n_total), f))

  # 3.2.2 Verify that each grouping covers the sample once
  for (level in names(indices)) {
    groups <- indices[[level]]
    if (!identical(sort(unlist(groups, use.names = FALSE)), seq_len(n_total)) ||
        !all(lengths(groups) == expected[[level]])) {
      stop("Unexpected group size or membership in ", level, call. = FALSE)
    }
  }

  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  ## 3.3 Compute sample, subscale and item statistics within each group
  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  # 3.3.1 Use sample SD, type 7 quartiles and central moments with divisor n
  descriptives <- function(x) {
    delta <- x - mean(x)
    m2 <- mean(delta^2)
    stopifnot(all(is.finite(x)), m2 > 0)
    data.frame(
      n = length(x), missing = sum(is.na(x)), mean = mean(x),
      sd = stats::sd(x), median = stats::median(x),
      IQR = stats::IQR(x, type = 7),
      min = min(x), max = max(x), skewness_g1 = mean(delta^3) / m2^1.5,
      excess_kurtosis_g2 = mean(delta^4) / m2^2 - 3
    )
  }
  bind_rows <- function(tables) {
    result <- do.call(rbind, unname(tables))
    rownames(result) <- NULL
    result
  }
  count_columns <- paste0("n_", 1:5)
  percentage_columns <- paste0("pct_", 1:5)

  summarize_group <- function(level, group) {
    x <- d[indices[[level]][[group]], , drop = FALSE]
    n <- nrow(x)

    # 3.3.2 Summarize age and the recorded gender categories
    age <- x$Age
    gender <- c("Female", "Male", "Other (Please specify)")
    counts <- tabulate(match(x$Gender, gender), nbins = 3L)
    stopifnot(sum(counts) == n)
    sample <- data.frame(
      level = level, group = group, n = n, pct_sample = 100 * n / n_total,
      age_mean = mean(age), age_sd = stats::sd(age),
      age_median = stats::median(age), age_IQR = stats::IQR(age, type = 7),
      age_min = min(age), age_max = max(age),
      female_n = counts[1L], female_pct = 100 * counts[1L] / n,
      male_n = counts[2L], male_pct = 100 * counts[2L] / n,
      other_n = counts[3L], other_pct = 100 * counts[3L] / n
    )

    # 3.3.3 Use four-item means and raw alpha based on the variance of sums
    subscales <- bind_rows(lapply(scores, function(score) {
      y <- x[scale[[score]]]
      k <- ncol(y)
      total_variance <- stats::var(rowSums(y))
      stopifnot(total_variance > 0)
      item_variance <- sum(vapply(y, stats::var, numeric(1)))
      alpha <- k / (k - 1) * (1 - item_variance / total_variance)
      data.frame(
        level = level, group = group, score = score, domain = labels[[score]],
        descriptives(rowMeans(y)), alpha_raw = alpha
      )
    }))

    # 3.3.4 Retain all five response categories, including zero counts
    item_stats <- bind_rows(lapply(seq_along(items), function(i) {
      y <- x[[items[i]]]
      frequency <- tabulate(y, nbins = 5L)
      stopifnot(sum(frequency) == n)
      counts <- as.list(stats::setNames(frequency, count_columns))
      percentages <- as.list(stats::setNames(
        100 * frequency / n, percentage_columns
      ))
      data.frame(
        level = level, group = group, item = items[i],
        score = dd_key$score[i], domain = dd_key$domain[i],
        descriptives(y), counts, percentages,
        empty_categories = sum(frequency == 0L),
        empty_values = paste(which(frequency == 0L), collapse = "|")
      )
    }))
    list(sample = sample, subscales = subscales, items = item_stats)
  }

  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  ## 3.4 Check counts and prepare the eight historical table layouts
  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  # 3.4.1 Verify denominators and reconcile frequencies within each grouping
  summaries <- list()
  for (level in names(indices)) {
    for (group in names(indices[[level]])) {
      summaries[[length(summaries) + 1L]] <- summarize_group(level, group)
    }
  }
  collect <- function(name) bind_rows(lapply(summaries, "[[", name))
  sample <- collect("sample")
  subscales <- collect("subscales")
  item_stats <- collect("items")
  stopifnot(
    all(rowSums(item_stats[count_columns]) == item_stats$n),
    all(abs(rowSums(item_stats[percentage_columns]) - 100) < 1e-10),
    all(item_stats$missing == 0L), all(subscales$missing == 0L)
  )
  for (level in names(indices)) {
    z <- item_stats[item_stats$level == level, ]
    stopifnot(
      sum(sample$n[sample$level == level]) == n_total,
      sum(subscales$n[subscales$level == level]) == length(scores) * n_total,
      sum(z$n) == length(items) * n_total
    )
    for (item in items) {
      stopifnot(
        all(colSums(z[z$item == item, count_columns]) ==
              tabulate(d[[item]], nbins = 5L))
      )
    }
  }

  # 3.4.2 Use a decimal point in the display tables and the CSV exports
  numeric_locale <- Sys.getlocale("LC_NUMERIC")
  if (numeric_locale != "C") {
    Sys.setlocale("LC_NUMERIC", "C")
    on.exit(suppressWarnings(Sys.setlocale("LC_NUMERIC", numeric_locale)))
  }

  # 3.4.3 Round only the two display tables
  mean_sd <- function(m, s) sprintf("%.2f (%.2f)", m, s)
  summary_table <- data.frame(
    level = sample$level, group = sample$group, n = sample$n,
    eta = mean_sd(sample$age_mean, sample$age_sd)
  )
  for (score in scores) {
    z <- subscales[subscales$score == score, ]
    stopifnot(identical(z$group, sample$group))
    summary_table[[labels[[score]]]] <- mean_sd(z$mean, z$sd)
  }
  profiles <- data.frame(item = items, sottoscala = dd_key$domain)
  for (i in seq_len(nrow(sample))) {
    z <- item_stats[
      item_stats$level == sample$level[i] & item_stats$group == sample$group[i],
    ]
    stopifnot(identical(z$item, items))
    heading <- paste(sample$level[i], sample$group[i], sep = "_")
    profiles[[heading]] <- mean_sd(z$mean, z$sd)
  }
  empty <- item_stats[item_stats$empty_categories > 0, c(
    "level", "group", "item", "n", "empty_values", count_columns,
    "pct_1", "pct_5"
  )]

  # 3.4.4 Preserve the two six-cell exports and all six extended layouts
  cell_items <- item_stats[item_stats$level == "M6", c(
    "group", "item", "n", "missing", count_columns, "empty_categories",
    "mean", "sd", "median", "IQR", "skewness_g1", "excess_kurtosis_g2",
    "pct_1", "pct_5"
  )]
  cell_subscales <- subscales[subscales$level == "M6", c(
    "group", "score", "n", "mean", "sd", "alpha_raw"
  )]
  names(cell_items)[1L] <- "cell"
  names(cell_subscales)[1L] <- "cell"
  tables <- list(
    "01_Item_per_cella" = cell_items,
    "02_Sottoscale_per_cella" = cell_subscales,
    "03_Campione" = sample,
    "04_Sottoscale" = subscales,
    "05_Item" = item_stats,
    "06_Sintesi_M_DS" = summary_table,
    "07_Profili_item_M_DS" = profiles,
    "08_Categorie_vuote" = empty
  )
  sizes <- vapply(tables, nrow, integer(1), USE.NAMES = FALSE)
  if (!identical(sizes, c(72L, 18L, 12L, 36L, 144L, 12L, 12L, 7L))) {
    stop("Unexpected number of rows in a Step 03 table.", call. = FALSE)
  }

  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  ## 3.5 Export the eight tables and share them with the current session
  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  # 3.5.1 Stage the new CSVs and verify their contents before replacement
  archive_results <- function() {
    previous_options <- options(OutDec = ".", scipen = 0)
    on.exit(options(previous_options), add = TRUE)
    filenames <- paste0(names(tables), ".csv")
    dest <- file.path(target, filenames)
    if (any(is_link(dest) | dir.exists(dest))) {
      stop("A Step 03 output path is a link or directory.", call. = FALSE)
    }
    folder <- tempfile(".descriptives-", tmpdir = target)
    if (!dir.create(folder, mode = "0700")) {
      stop("Cannot prepare the Step 03 directory.", call. = FALSE)
    }
    files <- file.path(folder, filenames)
    backups <- file.path(folder, paste0("previous-", filenames))
    replacing <- FALSE
    complete <- FALSE

    # 3.5.2 Restore earlier results if any file cannot be moved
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

    # 3.5.3 Retain the previous exports until the new set is in place
    existing <- file.exists(dest)
    if (any(existing) && !all(file.rename(dest[existing], backups[existing]))) {
      stop("Cannot retain the previous Step 03 results.", call. = FALSE)
    }
    replacing <- TRUE
    if (!all(file.rename(files, dest))) {
      stop("Cannot replace all Step 03 results.", call. = FALSE)
    }
    complete <- TRUE
  }
  archive_results()

  # 3.5.4 Publish the aggregate results for inspection in Positron
  assign("dd_descriptive_tables", tables, envir = workspace)
  cat(
    "Step 03 |", length(tables), "CSV | Sample:", nrow(sample),
    "| Subscales:", nrow(subscales), "| Items:", nrow(item_stats), "\n"
  )
})
