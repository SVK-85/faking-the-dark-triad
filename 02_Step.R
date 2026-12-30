#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
#                                ┏┓┏┳┓┏┓┏┓  ┏┓                                 #
#                                ┗┓ ┃ ┣ ┃┃  ┏┛                                 #
#                                ┗┛ ┻ ┗┛┣┛  ┗━                                 #
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
#                        Variable registry and codebook                        #
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#

local({
  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  ## 2.1 Verify the shared environment and the imported data
  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  # 2.1.1 Require Steps 00 and 01 in the same workspace
  workspace <- parent.env(environment())
  required <- c(
    "project_root_dir", "results_root_dir", "output_dir_01", "output_dir_02",
    "raw_imported_data", "source_data_file", "source_provenance", "item_blocks"
  )
  present <- vapply(
    required, exists, logical(1), envir = workspace, inherits = FALSE
  )
  if (!all(present)) {
    stop("Run 00_Step.R and 01_Step.R in this R session.", call. = FALSE)
  }

  # 2.1.2 Restrict inputs and outputs to the current project
  results <- file.path(project_root_dir, "Results_Dark_Triad")
  previous <- file.path(results, "Step01_Data_Import_and_Provenance")
  target <- file.path(results, "Step02_Variable_Registry_and_Codebook")
  raw_dir <- file.path(project_root_dir, "data_raw")
  csv <- file.path(raw_dir, "2022_DT_Faking_Data.csv")
  rds <- file.path(previous, "1.Step01_Imported_Data.rds")
  is_link <- function(path) {
    link <- Sys.readlink(path)
    !is.na(link) & nzchar(link)
  }
  if (!identical(results, results_root_dir) ||
      !identical(previous, output_dir_01) ||
      !identical(target, output_dir_02) ||
      !identical(csv, source_data_file) ||
      any(is_link(c(results, previous, target, raw_dir, csv, rds))) ||
      !dir.exists(target) || file.access(target, 3L) != 0L ||
      any(file.access(c(csv, rds), 4L) != 0L)) {
    stop("Check the project paths and rerun Steps 00 and 01.", call. = FALSE)
  }

  # 2.1.3 Check the OSF source against the digest recorded in Step 01
  digest <- "d4893ea1a3622163385aa870409a7de89b1d9c5414e81a5d0a04a5b47adc586c"
  if (!identical(source_provenance$sha256, digest) ||
      !identical(unname(tools::sha256sum(csv)), digest)) {
    stop("The source CSV or its provenance has changed.", call. = FALSE)
  }

  # 2.1.4 Verify memory and the RDS even if both were edited together
  d <- raw_imported_data
  matches_import <- function(x) {
    identical(d, x, num.eq = FALSE, single.NA = FALSE)
  }
  if (!matches_import(readRDS(rds))) {
    stop("The in-memory data differ from the Step 01 RDS.", call. = FALSE)
  }
  if (!matches_import(utils::read.csv(
    csv, fileEncoding = "UTF-8", na.strings = "NA",
    check.names = FALSE, row.names = NULL, stringsAsFactors = FALSE,
    strip.white = FALSE, fill = FALSE, comment.char = ""
  ))) {
    stop("The Step 01 data differ from the verified CSV.", call. = FALSE)
  }

  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  ## 2.2 Assign a single role to each source variable
  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  # 2.2.1 Add the auxiliary items to the four verified Dark Triad blocks
  sizes <- c(DD = 12L, FFMI = 52L, PNI = 28L, LSRP = 26L)
  for (b in names(sizes)) {
    if (!identical(item_blocks[[b]], paste0(b, seq_len(sizes[[b]])))) {
      stop("Unexpected Step 01 item block for ", b, call. = FALSE)
    }
  }
  if (!identical(names(item_blocks), names(sizes))) {
    stop("Unexpected Step 01 block order.", call. = FALSE)
  }
  blocks <- c(item_blocks, list(SO = paste0("SO", 1:18)))
  scores <- list(
    DD = c("DDMach", "DDPsych", "DDNarc"),
    FFMI = c("FFMIAntag", "FFMIAgency", "FFMIPlanful", "FFMITotal"),
    PNI = c(
      "PNIGrandiose", "PNIVulnerable", "PNIExploit", "PNISSE", "PNIGF",
      "PNICSE", "PNIHTS", "PNIDVS", "PNIER", "NarcTotal"
    ),
    LSRP = c("LSRPPrimary", "LSRPSecondary", "PsychTotal"),
    SO = c("Self", "Other")
  )

  # 2.2.2 Map the survey fields, design factors, items and stored scores
  roles <- list(
    survey_metadata = c("Progress", "Duration..in.seconds.", "ResponseId"),
    demographics = c(
      "Gender", "GenderOther", "Age", "EnglishFirstLanguage",
      "EnglishProficiency", "Ethnicity", "EthnicityOther"
    ),
    branch_field = grep("^[SO][.](H|FG|FB)[.]", names(d), value = TRUE),
    check_field = c("FFMI.S.C1", "P.S.C1", "PNI.O.C1", "P.O.C1"),
    inclusion_flag = "Participants",
    design = c("SelfOther", "Instructions"),
    auxiliary_item = blocks$SO,
    dark_triad_item = unlist(item_blocks, use.names = FALSE),
    stored_score = unlist(scores, use.names = FALSE)
  )

  # 2.2.3 Require complete coverage without overlapping assignments
  variables <- unlist(roles, use.names = FALSE)
  if (length(variables) != 187L || anyDuplicated(variables) ||
      !setequal(variables, names(d))) {
    stop("Expected one role for each of the 187 variables.", call. = FALSE)
  }
  by_name <- stats::setNames(rep(names(roles), lengths(roles)), variables)

  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  ## 2.3 Build the variable registry in the original column order
  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  # 2.3.1 Summarize fields without exporting identifiers or free text
  numeric_limit <- function(x, fun) {
    if (is.numeric(x)) fun(x, na.rm = TRUE) else NA_real_
  }
  registry <- data.frame(
    position = seq_along(d),
    variable = names(d),
    role = unname(by_name[names(d)]),
    block = NA_character_,
    item_number = NA_integer_,
    type = vapply(d, typeof, ""),
    n_present = colSums(!is.na(d)),
    n_missing = colSums(is.na(d)),
    n_unique = vapply(d, function(x) length(unique(x[!is.na(x)])), 0L),
    minimum = vapply(d, numeric_limit, 0.0, fun = min),
    maximum = vapply(d, numeric_limit, 0.0, fun = max),
    n_999 = vapply(d, function(x) {
      if (is.numeric(x)) sum(x == 999, na.rm = TRUE) else 0L
    }, 0L),
    note = "",
    row.names = NULL
  )

  # 2.3.2 Link each item and score to its block
  for (b in names(blocks)) {
    fields <- c(blocks[[b]], scores[[b]])
    registry$block[registry$variable %in% fields] <- b
    positions <- match(blocks[[b]], names(d))
    registry$item_number[positions] <- seq_along(blocks[[b]])
  }

  # 2.3.3 Preserve the Italian notes used in the thesis codebook
  registry$note[registry$role == "branch_field"] <-
    "Campo specifico della condizione. Gli NA strutturali sono conservati."
  registry$note[registry$role == "check_field"] <- paste(
    "Il valore 999 è presente nell’altra prospettiva di valutazione",
    "ed è conservato."
  )
  registry$note[registry$role == "stored_score"] <-
    "Punteggio composito depositato. Vedere la ricostruzione dei punteggi."
  registry$note[registry$variable == "Duration..in.seconds."] <-
    "999 indica una durata registrata in secondi."
  registry$note[registry$variable == "SelfOther"] <- paste(
    "Self = valutazione di sé. Other = valutazione di un amico immaginario.",
    "Gruppi indipendenti."
  )
  registry$note[registry$variable == "Instructions"] <-
    "Honest, FakeGood o FakeBad."
  registry$note[registry$variable %in% blocks$LSRP] <- paste(
    "Il file contiene 26 item. L’articolo ne descrive 19.",
    "Il sottoinsieme resta da verificare."
  )
  registry$note[registry$variable %in% blocks$PNI] <- paste(
    "Valori osservati da 1 a 5. L’articolo descrive sei categorie",
    "di risposta."
  )
  registry$note[registry$variable %in% scores$SO] <- paste(
    "Punteggio composito degli item SO. La variabile di raggruppamento",
    "è SelfOther."
  )

  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  ## 2.4 Reconstruct the stored scores from the observed item responses
  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  # 2.4.1 Estimate empirical weights separately for each item block
  reconstruct <- function(b) {
    x <- cbind(intercept = 1, as.matrix(d[blocks[[b]]]))
    y <- as.matrix(d[scores[[b]]])
    if (anyNA(x) || anyNA(y)) {
      stop("Incomplete items or scores in ", b, call. = FALSE)
    }
    fit <- qr(x)
    if (fit$rank != ncol(x)) {
      stop("The item matrix lacks full column rank in ", b, call. = FALSE)
    }

    # 2.4.1.1 Require integer intercepts and signed unit or zero weights
    estimates <- qr.coef(fit, y)
    weights <- round(estimates)
    items <- weights[-1L, , drop = FALSE]
    if (max(abs(estimates - weights)) >= 1e-7 || !all(items %in% -1:1)) {
      stop("Unexpected score coefficients in ", b, call. = FALSE)
    }

    # 2.4.1.2 Check exact reconstruction for every participant and score
    delta <- x %*% weights - y
    if (any(delta != 0)) {
      stop("Reconstruction failed for ", b, call. = FALSE)
    }
    select_items <- function(sign) {
      apply(items, 2L, function(v) paste(names(v)[v == sign], collapse = " "))
    }
    data.frame(
      block = b, score = colnames(y), intercept = as.integer(weights[1L, ]),
      weight_plus_1 = select_items(1), weight_minus_1 = select_items(-1),
      rows_checked = nrow(d), mismatches = colSums(delta != 0),
      row.names = NULL
    )
  }
  score_map <- do.call(rbind, lapply(names(blocks), reconstruct))

  # 2.4.2 Document the observed offset without changing the source scores
  offset <- d$PsychTotal - (d$LSRPPrimary + d$LSRPSecondary)
  if (!all(offset == 14)) {
    stop("Unexpected PsychTotal offset.", call. = FALSE)
  }
  registry$note[registry$variable == "PsychTotal"] <- paste(
    "Per tutti i partecipanti PsychTotal = LSRPPrimary + LSRPSecondary + 14.",
    "Verificare il calcolo."
  )

  # 2.4.3 Check all Dirty Dozen sums directly against the four assigned items
  dd_key <- data.frame(
    item = blocks$DD,
    score = rep(scores$DD, each = 4L),
    domain = rep(c("Machiavellismo", "Psicopatia", "Narcisismo"), each = 4L)
  )
  for (s in scores$DD) {
    ids <- dd_key$item[dd_key$score == s]
    if (!all(rowSums(d[ids]) == d[[s]])) {
      stop("Unexpected Dirty Dozen item sum for ", s, call. = FALSE)
    }
    registry$note[match(ids, names(d))] <- paste(
      "Contributo diretto al punteggio", s
    )
  }

  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  ## 2.5 Compare Dirty Dozen scores with the Table 1 reference values
  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  # 2.5.1 Order the six independent groups by perspective and instruction
  groups <- data.frame(
    SelfOther = rep(c("Self", "Other"), each = 3L),
    Instructions = rep(c("Honest", "FakeGood", "FakeBad"), 2L)
  )
  index <- lapply(seq_len(nrow(groups)), function(i) {
    which(d$SelfOther == groups$SelfOther[i] &
          d$Instructions == groups$Instructions[i])
  })
  if (!identical(lengths(index), c(143L, 147L, 132L, 138L, 134L, 140L))) {
    stop("Unexpected group size or order.", call. = FALSE)
  }

  # 2.5.2 Keep the Walker and MacCann (2024) values from the thesis script
  paper_mean <- list(
    DDMach = c(2.21, 1.71, 4.18, 1.99, 1.47, 3.95),
    DDPsych = c(1.87, 1.33, 4.50, 1.73, 1.22, 4.38),
    DDNarc = c(2.65, 2.19, 4.03, 2.30, 1.88, 3.83)
  )
  paper_sd <- list(
    DDMach = c(0.85, 0.76, 1.17, 0.85, 0.56, 1.06),
    DDPsych = c(0.71, 0.67, 0.80, 0.71, 0.40, 0.37),
    DDNarc = c(0.89, 0.84, 1.19, 0.94, 0.80, 1.07)
  )

  # 2.5.3 Compare means and sample SDs on the item scale at two decimals
  compare_score <- function(s) {
    values <- lapply(index, function(i) d[[s]][i] / 4)
    m <- vapply(values, mean, 0.0)
    sd1 <- vapply(values, stats::sd, 0.0)
    data.frame(
      groups, n = lengths(index), score = s,
      mean_csv = m, mean_paper = paper_mean[[s]],
      mean_match = round(m, 2) == paper_mean[[s]],
      sd_csv = sd1, sd_paper = paper_sd[[s]],
      sd_match = round(sd1, 2) == paper_sd[[s]]
    )
  }
  dd_table1 <- do.call(rbind, lapply(scores$DD, compare_score))

  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  ## 2.6 Count response categories and check the study characteristics
  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  # 2.6.1 Retain all five categories including those with zero observations
  count_categories <- function(i) {
    items <- d[index[[i]], blocks$DD, drop = FALSE]
    counts <- t(vapply(items, tabulate, integer(5L), nbins = 5L))
    if (any(rowSums(counts) != length(index[[i]]))) {
      stop("Category counts differ from the group size.", call. = FALSE)
    }
    colnames(counts) <- paste0("n_", 1:5)
    data.frame(
      SelfOther = groups$SelfOther[i], Instructions = groups$Instructions[i],
      item = blocks$DD, n = length(index[[i]]), counts,
      empty_categories = rowSums(counts == 0), row.names = NULL
    )
  }
  dd_categories <- do.call(rbind, lapply(seq_along(index), count_categories))

  # 2.6.2 Record discrepancies in the sample and instrument descriptions
  checks <- data.frame(
    quantity = c(
      "Età media", "DS campionaria dell’età",
      "Numero di partecipanti di genere femminile",
      "Categorie PNI osservate e descritte", "Item LSRP depositati e descritti"
    ),
    csv = c(
      mean(d$Age), stats::sd(d$Age), sum(d$Gender == "Female"),
      length(unique(unlist(d[blocks$PNI]))), length(blocks$LSRP)
    ),
    paper = c(27.46, 3.07, 557, 6, 19),
    article_section = c("2.1", "2.1", "2.1", "2.3", "2.3")
  )

  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  ## 2.7 Verify and export the six aggregate tables
  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  # 2.7.1 Preserve the historical table names and check the expected sizes
  tables <- list(
    Variable_Registry = registry,
    Empirical_Score_Map = score_map,
    DD_Item_Key = dd_key,
    DD_Table1_Checks = dd_table1,
    DD_Category_Counts = dd_categories,
    Study_Checks = checks
  )
  sizes <- vapply(tables, nrow, integer(1), USE.NAMES = FALSE)
  if (!identical(sizes, c(187L, 22L, 12L, 18L, 72L, 5L))) {
    stop("Unexpected number of rows in a Step 02 table.", call. = FALSE)
  }
  filenames <- sprintf("%d.Step02_%s.csv", seq_along(tables), names(tables))

  # 2.7.2 Read all fields as text to preserve blanks and section labels
  write_exports <- function(files) {
    for (i in seq_along(tables)) {
      utils::write.csv(
        tables[[i]], files[i], row.names = FALSE, na = "",
        fileEncoding = "UTF-8"
      )
    }
  }
  verify_exports <- function(files) {
    for (i in seq_along(tables)) {
      observed <- utils::read.csv(
        files[i], fileEncoding = "UTF-8", check.names = FALSE,
        colClasses = "character", na.strings = character()
      )
      expected <- lapply(tables[[i]], function(x) {
        value <- as.character(x)
        value[is.na(x)] <- ""
        value
      })
      if (!identical(lapply(observed, as.character), expected)) {
        stop("Export differs from ", filenames[i], call. = FALSE)
      }
    }
  }

  # 2.7.3 Replace previous results only after verifying all six files
  archive_results <- function() {
    # 2.7.3.1 Match the decimal point and number format of the reference CSVs
    previous_options <- options(OutDec = ".", scipen = 0)
    on.exit(options(previous_options), add = TRUE)
    dest <- file.path(output_dir_02, filenames)
    if (any(is_link(dest) | dir.exists(dest))) {
      stop("A Step 02 output path is a link or directory.", call. = FALSE)
    }
    folder <- tempfile(".registry-", tmpdir = output_dir_02)
    if (!dir.create(folder, mode = "0700")) {
      stop("Cannot prepare the Step 02 directory.", call. = FALSE)
    }
    files <- file.path(folder, filenames)
    previous <- file.path(folder, paste0("previous-", filenames))
    replacing <- FALSE
    complete <- FALSE

    # 2.7.3.2 Restore earlier results if a file cannot be moved
    on.exit({
      if (!complete) {
        if (replacing) {
          unlink(dest[!file.exists(files)], expand = FALSE)
        }
        saved <- file.exists(previous)
        if (any(saved)) {
          file.rename(previous[saved], dest[saved])
        }
      }
      if (!complete && any(file.exists(previous))) {
        warning("Recover the previous results from ", folder, call. = FALSE)
      } else {
        unlink(folder, recursive = TRUE, expand = FALSE)
      }
    }, add = TRUE)

    # 2.7.3.3 Retain the previous files until the new set is in place
    write_exports(files)
    verify_exports(files)
    existing <- file.exists(dest)
    if (any(existing) &&
        !all(file.rename(dest[existing], previous[existing]))) {
      stop("Cannot retain the previous Step 02 results.", call. = FALSE)
    }
    replacing <- TRUE
    if (!all(file.rename(files, dest))) {
      stop("Cannot replace all Step 02 results.", call. = FALSE)
    }
    complete <- TRUE
  }
  archive_results()

  # 2.7.4 Share the verified tables without changing the legacy workflow
  shared <- list(
    variable_registry = registry,
    empirical_score_map = score_map,
    dd_key = dd_key,
    dd_table1 = dd_table1,
    dd_categories = dd_categories,
    study_checks = checks,
    registry_tables = tables
  )
  invisible(list2env(shared, envir = workspace))
  cat("Step 02 | Variables:", nrow(registry), "| Scores:", nrow(score_map),
      "| Reconstruction errors:", sum(score_map$mismatches), "\n")
  cat("Table 1 | Mean differences:", sum(!dd_table1$mean_match),
      "| Sample SD differences:", sum(!dd_table1$sd_match), "\n")
  print(checks, row.names = FALSE, digits = 5)
})
