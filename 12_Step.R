#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
#                                ┏┓┏┳┓┏┓┏┓  ┓┏┓                                #
#                                ┗┓ ┃ ┣ ┃┃  ┃┏┛                                #
#                                ┗┛ ┻ ┗┛┣┛  ┻┗━                                #
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
#           Final validation of results, figures and reproducibility           #
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#

local({
  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  ## 12.1 Locate the project and define the audit ledger
  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  workspace <- parent.env(environment())
  resolve_root <- function() {
    configured <- get0("project_root_dir", envir = workspace, inherits = FALSE)
    if (!is.null(configured)) return(configured)
    for (frame in rev(sys.frames())) {
      path <- get0("ofile", envir = frame, inherits = FALSE)
      if (is.character(path) && length(path) == 1L && !is.na(path) &&
          basename(path) == "12_Step.R" &&
          file.exists(path)) return(dirname(path))
    }
    argument <- grep("^--file=", commandArgs(), value = TRUE)
    if (length(argument)) {
      path <- gsub("~+~", " ", sub("^--file=", "", argument[1L]), fixed = TRUE)
      if (basename(path) == "12_Step.R" && file.exists(path))
        return(dirname(path))
    }
    getwd()
  }
  root <- normalizePath(resolve_root(), winslash = "/", mustWork = TRUE)
  results <- file.path(root, "Results_Dark_Triad")
  target <- file.path(results, "Step12_Final_Validation")
  step_ids <- sprintf("%02d", 0:11)
  steps <- c("Computational_Environment", "Data_Import_and_Provenance",
             "Variable_Registry_and_Codebook",
             "Descriptive_Statistics_and_Reliability",
             "Correlation_and_Covariance_Matrices", "Multigroup_GGM",
             "Model_Comparisons", "Expected_Influence", "Network_Visualization",
             "Expected_Influence_M3", "Bootstrap_Stability", "Wald_Tests")
  dirs <- setNames(file.path(results,
                             paste0("Step", step_ids, "_", steps)), step_ids)
  out <- function(step, file)
    file.path(dirs[[sprintf("%02d", as.integer(step))]], file)
  rel <- function(path) {
    absolute <- normalizePath(path, winslash = "/", mustWork = FALSE)
    prefix <- paste0(root, "/")
    parent_prefix <- paste0(dirname(root), "/")
    ifelse(startsWith(absolute, prefix),
           substring(absolute, nchar(prefix) + 1L),
           ifelse(startsWith(absolute, parent_prefix),
                  paste0("../", substring(absolute, nchar(parent_prefix) + 1L)),
                  basename(absolute)))
  }
  is_link <- function(path) {
    link <- Sys.readlink(path)
    !is.na(link) & nzchar(link)
  }
  safe_file <- function(path) {
    if (length(path) != 1L || is.na(path) || !file.exists(path) ||
        dir.exists(path) || is_link(path)) {
      stop("Required file unavailable: ",
           paste(rel(path), collapse = ", "), call. = FALSE)
    }
    path
  }
  read_csv <- function(path) {
    utils::read.csv(safe_file(path), check.names = FALSE,
                    fileEncoding = "UTF-8",
                    stringsAsFactors = FALSE)
  }
  fmt <- function(x) paste(x, collapse = ", ")
  display <- function(x)
    paste(format(x, scientific = TRUE, digits = 10L, trim = TRUE),
                                collapse = ", ")
  ledger <- new.env(parent = emptyenv())
  ledger$rows <- list()
  states <- c("PASS", "WARNING", "FAIL", "NOT_TESTED")
  record <- function(id, step, description, expected, observed, status,
                     delta = NA_real_, tolerance = "", detail = "",
                     required = TRUE, cross = FALSE) {
    stopifnot(length(status) == 1L, status %in% states,
              !id %in% names(ledger$rows))
    ledger$rows[[id]] <- data.frame(
      id = id, step = sprintf("%02d", as.integer(step)),
      description = fmt(description),
      expected = fmt(expected), observed = fmt(observed),
      max_abs_delta = as.numeric(delta),
      tolerance = fmt(tolerance), status = status, explanation = fmt(detail),
      required = required, cross_step = cross, stringsAsFactors = FALSE
    )
    invisible(status)
  }
  verify <- function(id, step, description, expected, observed, ok,
                     delta = NA_real_, tolerance = "", detail = "",
                     required = TRUE, cross = FALSE) {
    record(id, step, description, expected, observed, if (isTRUE(ok))
           "PASS" else "FAIL",
           delta, tolerance, detail, required, cross)
  }
  guard <- function(step, id, description, expr) {
    tryCatch(force(expr), error = function(e) {
      record(id, step, description, "controllo completato",
             conditionMessage(e), "FAIL",
             detail = "Errore durante il controllo indipendente.")
      invisible(NULL)
    })
  }
  sha <- function(paths) unname(tools::sha256sum(paths))
  table_size <- function(path) {
    objects <- tryCatch({
      if (tolower(tools::file_ext(path)) == "csv") read_csv(path)
      else if (tolower(tools::file_ext(path)) == "rds") readRDS(safe_file(path))
      else NULL
    }, error = function(e) NULL)
    if (length(dim(objects)) == 2L)
      as.integer(dim(objects)) else rep(NA_integer_, 2L)
  }

  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  ## 12.2 Inventory the expected outputs before reading scientific values
  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  instruments <- c("Honest", "FakeGood", "FakeBad")
  cells <- paste(rep(c("Self", "Other"), each = 3L),
                 rep(instruments, 2L), sep = "_")
  aggregation <- c("Totale", instruments, "Self", "Other", cells)
  matrix_files <- function(prefix, keys) paste0(prefix, "_", keys, ".csv")
  singles <- c("M1_Comune", "M2_Self_report", "M2_Informant_report",
               paste0("M3_", c("Honest", "Faking_good", "Faking_bad")),
               paste0("M6_",
                      rep(c("Self_report", "Informant_report"), each = 3L),
                      "_", rep(c("Honest", "Faking_good", "Faking_bad"), 2L)))
  primary <- sprintf("Figura_%02d_M%d", 1:4, c(1,2,3,6))
  figure_files <- c(paste0(primary, ".png"), paste0(primary, ".pdf"),
                    file.path("Reti_singole", paste0(singles, ".png")),
                    file.path("Reti_singole", paste0(singles, ".pdf")))
  expected_outputs <- setNames(list(
    c("1.Step00_Computational_Environment.rds",
      "2.Step00_Computational_Environment.txt",
      "3.Step00_Package_Versions.txt", "4.Step00_Installed_Packages.csv"),
    c("1.Step01_Imported_Data.rds",
      "2.Step01_Source_Provenance.csv", "3.Step01_Group_Counts.csv",
      "4.Step01_Item_Blocks.csv", "5.Step01_OSF_Manifest.csv"),
    c("1.Step02_Variable_Registry.csv", "2.Step02_Empirical_Score_Map.csv",
      "3.Step02_DD_Item_Key.csv", "4.Step02_DD_Table1_Checks.csv",
      "5.Step02_DD_Category_Counts.csv", "6.Step02_Study_Checks.csv"),
    c("01_Item_per_cella.csv", "02_Sottoscale_per_cella.csv", "03_Campione.csv",
      "04_Sottoscale.csv", "05_Item.csv",
      "06_Sintesi_M_DS.csv", "07_Profili_item_M_DS.csv",
      "08_Categorie_vuote.csv"),
    c(matrix_files("Pearson", aggregation),
      matrix_files("Policorica", aggregation),
      matrix_files("Cov", cells),
      matrix_files("Partial_M6", cells), "01_Diagnostica.csv",
      "02_Controllo_M6.csv", "03_Correlazioni.csv",
      "avvisi_policoriche.csv", "diagnostica.csv"),
    c("01_Fit.csv", "02_Tests.csv", "03_Omega.csv",
      "04_Design.csv", "06_RQ2_Alternative.csv"),
    c("08_Confronti_Holm_APA.csv", "09_Confronti_Holm.csv"),
    file.path("tutti", c("01_DD_EI.csv", "02_DD_EI.pdf")),
    c(figure_files, "Coordinate.csv", "Pesi_delle_12_reti.csv"),
    c("01_EI_M3.csv", "02_Pesi_M3.csv", "03_Confronto_replica.csv",
      "04_Stime_aggregate.rds", "05_EI_M3.pdf", "Figura_5_Honest.png",
      "Figura_6_Faking_good.png", "Figura_7_Faking_bad.png"),
    c("01_Repliche.csv", "02_Stabilita_per_quota.csv",
      "03_CS_EI.csv", "04_CS_EI.pdf",
      "Figura_8_Honest.png", "Figura_9_Faking_good.png",
      "Figura_10_Faking_bad.png"),
    c("01_Riepilogo.csv", "02_Wald_congiunti.csv",
      "03_Edges_198.csv", "04_EI_36.csv",
      "05_Tutti_i_contrasti_locali_234.csv",
      "06_Tutti_i_contrasti_locali_p_sotto_05.csv",
      "07_Stime_M3.csv",
      "08_Edges_ricorrenti_tutte_le_stime.csv", "09_Sessione.txt")
  ), step_ids)
  scripts <- setNames(file.path(root, paste0(step_ids, "_Step.R")), step_ids)
  manifest_parts <- list()
  usable <- function(path) {
    file.exists(path) & !dir.exists(path) &
    !is_link(path) & !is.na(file.size(path)) &
      file.size(path) > 0
  }
  manifest_rows <- function(step, paths, role) {
    present <- usable(paths)
    extension <- tolower(tools::file_ext(paths))
    fingerprint <- rep(NA_character_, length(paths))
    fingerprint[present] <- sha(paths[present])
    measurements <- t(vapply(paths, table_size, integer(2)))
    variability <- ifelse(extension %in% c("pdf", "txt"),
                          "timestamp/metadati/ambiente",
                  ifelse(extension == "png", "dispositivo/font/ambiente",
                  ifelse(extension %in% c("rds", "csv") & step != "01",
                         "deterministico a parita di input/ambiente",
                         "contenuto statico")))
    data.frame(step = step, relative_path = rel(paths),
               filename = basename(paths),
               extension = extension,
               bytes = file.size(paths), sha256 = fingerprint,
               rows = measurements[, 1L], columns = measurements[, 2L],
               role = role, variability = variability,
               status = ifelse(present & !is.na(fingerprint), "PASS", "FAIL"))
  }
  for (step in step_ids) {
    files <- file.path(dirs[[step]], expected_outputs[[step]])
    good <- usable(files)
    verify(paste0(step, ".inventory"), step,
           "Output attesi, leggibili e non vuoti",
           length(files), paste0(sum(good), "/", length(files)), all(good),
           detail = if (!all(good))
             paste("Mancanti o vuoti:", fmt(rel(files[!good]))) else "")
    script <- scripts[[step]]
    guard(step, paste0(step, ".script.error"),
          "Lettura e parsing dello script", {
      parse(file = safe_file(script), encoding = "UTF-8", keep.source = FALSE)
      record(paste0(step, ".script"), step, "Lettura e parsing dello script",
             "R sintatticamente valido", basename(script), "PASS")
    })
    manifest_parts[[step]] <- rbind(manifest_rows(step, script, "script"),
                                    manifest_rows(step, files, "output"))
  }
  ripresa <- out("10", "Ripresa")
  if (!is_link(ripresa))
    manifest_parts[["bootstrap_checkpoints"]] <- manifest_rows("10",
    file.path(ripresa, c("configurazione.rds",
                         sprintf("blocco_%05d.rds", seq_len(80L)))),
    "evidenza dei checkpoint")
  original <- file.path(root, "data_raw", "2022_DT_Faking_Data.csv")
  manifest_parts[["dataset"]] <- manifest_rows("01",
    original, "input autorizzato")
  invisible(NULL)
  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  ## 12.3 Audit the environment, input, codebook and descriptive exports
  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  local({
    items <- paste0("DD", seq_len(12L))
    networks <- c("Honest", "FakeGood", "FakeBad")
    perspectives <- c("Self", "Other")
    cells <- c(outer(perspectives, networks, paste, sep = "_")[1, ],
               outer(perspectives, networks, paste, sep = "_")[2, ])
    sizes <- c(143L, 147L, 132L, 138L, 134L, 140L)
    groups <- c(cells, networks, perspectives, "Totale")
    levels <- rep(c("M6", "M3", "M2", "M1"), c(6L, 3L, 2L, 1L))
    n_expected <- c(sizes, 281L, 281L, 272L, 422L, 412L, 834L)
    block_size <- c(DD = 12L, FFMI = 52L, PNI = 28L, LSRP = 26L, SO = 18L)
    blocks <- lapply(names(block_size), function(x)
                     paste0(x, seq_len(block_size[x])))
    names(blocks) <- names(block_size)
    scores <- list(
      DD = c("DDMach", "DDPsych", "DDNarc"),
      FFMI = c("FFMIAntag", "FFMIAgency", "FFMIPlanful", "FFMITotal"),
      PNI = c("PNIGrandiose", "PNIVulnerable", "PNIExploit", "PNISSE", "PNIGF",
              "PNICSE", "PNIHTS", "PNIDVS", "PNIER", "NarcTotal"),
      LSRP = c("LSRPPrimary", "LSRPSecondary", "PsychTotal"),
      SO = c("Self", "Other")
    )
    domains <- c("Machiavellismo", "Psicopatia", "Narcisismo")
    key <- data.frame(item = items, score = rep(scores$DD, each = 4L),
                      domain = rep(domains, each = 4L))
    replica <- file.path(root, "Replica", "Results_Dark_Triad")
    raw_path <- file.path(root, "data_raw", "2022_DT_Faking_Data.csv")
    raw_sha <-
      "d4893ea1a3622163385aa870409a7de89b1d9c5414e81a5d0a04a5b47adc586c"
    get_data <- function() readRDS(out("01", "1.Step01_Imported_Data.rds"))
    csv <- function(step, file) read_csv(out(step, file))
    clean <- function(x) {
      y <- as.character(x)
      y[is.na(y)] <- ""
      y
    }
    delta_columns <- function(x, y) {
      if (!identical(names(x), names(y)) || nrow(x) != nrow(y)) return(Inf)
      discrepancies <- vapply(names(x), function(k) {
        a <- x[[k]]
        b <- y[[k]]
        if (is.numeric(a) && is.numeric(b)) {
          if (!identical(is.na(a), is.na(b))) return(Inf)
          return(max(c(0, abs(a[!is.na(a)] - b[!is.na(b)]))))
        }
        if (identical(clean(a), clean(b))) 0 else Inf
      }, numeric(1L))
      max(c(0, discrepancies))
    }
    compare <-
      function(id, step, description, x, y, tolerance = 0, cross = FALSE) {
      delta <- delta_columns(x, y)
      expected <- paste0(nrow(y), " x ", ncol(y), "; ordine e intestazioni")
      observed <- paste0(nrow(x), " x ", ncol(x),
                         if (is.infinite(delta))
                           "; struttura o categorie discordanti" else
                           paste0("; scarto ",
                             format(delta, scientific = TRUE)))
      verify(id, step, description, expected, observed,
             if (tolerance > 0) delta < tolerance else delta == 0,
             delta = delta, tolerance = if (tolerance > 0)
               paste("<", tolerance) else "identico",
             cross = cross)
    }
    indices <- function(d) {
      cell <- paste(d$SelfOther, d$Instructions, sep = "_")
      list_cell <- lapply(cells, function(g) which(cell == g))
      list_network <- lapply(networks, function(g) which(d$Instructions == g))
      list_perspective <- lapply(perspectives, function(g)
        which(d$SelfOther == g))
      stats::setNames(c(list_cell, list_network,
                        list_perspective, list(seq_len(nrow(d)))),
                      groups)
    }

    # Verify the original environment metadata and package inventory.
    guard("00", "00.env.read", "Lettura e struttura dell'ambiente", {
      e <- readRDS(out("00", "1.Step00_Computational_Environment.rds"))
      txt <- readLines(out("00", "2.Step00_Computational_Environment.txt"),
                       warn = FALSE)
      pk <- utils::read.delim(out("00", "3.Step00_Package_Versions.txt"),
                    stringsAsFactors = FALSE, colClasses = "character")
      inventory <- csv("00", "4.Step00_Installed_Packages.csv")
      required_packages <- c("lavaan", "psychonetrics", "qgraph",
                             "ggplot2", "gtable", "base64enc")
      if (isFALSE(e$system_zip))
        required_packages <- c(required_packages, "zip")
      required_env <- c("recorded_utc", "project_root",
                        "results_root", "r_version", "system",
                        "architecture", "platform",
                        "locale", "timezone", "rng_kind",
                        "library_paths", "system_zip",
                        "session", "required_package_versions")
      metadata <- all(required_env %in% names(e)) &&
        identical(e$project_root, ".") &&
        identical(e$results_root, "Results_Dark_Triad") &&
        is.logical(e$system_zip) && length(e$system_zip) == 1L &&
        all(nzchar(e$system[c("sysname", "release", "machine")])) &&
        all(nzchar(c(e$platform, e$architecture, e$locale, e$rng_kind))) &&
        identical(names(e$rng_kind), c("uniform", "normal", "sample")) &&
        any(grepl(e$recorded_utc, txt, fixed = TRUE)) &&
        any(grepl(e$r_version, txt, fixed = TRUE))
      verify("00.env.metadata", "00",
             "Radice relativa, sistema, architettura e configurazione R",
             ".; Results_Dark_Triad; metadati in RDS e TXT",
             paste(e$project_root, e$results_root,
                   e$r_version, e$system[["sysname"]],
                   e$architecture, sep = " | "), metadata)
      compatible <- getRversion() >= "4.5.0"
      same_platform <- identical(e$platform, R.version$platform) &&
        identical(e$r_version, R.version.string)
      record("00.env.runtime", "00",
             "Ambiente di verifica rispetto all'ambiente registrato",
             paste("R >= 4.5.0;", e$r_version, e$platform),
             paste(R.version.string, R.version$platform),
             if (!compatible) "FAIL" else if (same_platform)
               "PASS" else "WARNING",
             required = TRUE)
      stopifnot(all(c("Package", "Version", "LibPath",
                      "Built") %in% names(inventory)))
      good <- identical(pk$package, required_packages) &&
        all(nzchar(pk$version)) &&
        delta_columns(pk, e$required_package_versions) == 0 &&
        !anyDuplicated(inventory[c("Package", "LibPath")]) &&
        all(inventory$LibPath %in% names(e$library_paths)) &&
        all(paste(pk$package, pk$version) %in% paste(inventory$Package,
            inventory$Version))
      verify("00.env.packages", "00",
             "Versioni ed inventario dei pacchetti dichiarati nello Step 00",
             paste(required_packages, collapse = ", "),
             paste(paste(pk$package, pk$version), collapse = ", "), good)
    })

    # Recompare the byte fingerprint and entire RDS without leaking records.
    guard("01", "01.input.read", "Lettura e integrità del dataset", {
      d <- get_data()
      stopifnot(all(c("ResponseId", "SelfOther", "Instructions") %in% names(d)))
      raw_read <- file.exists(raw_path)
      sha <- if (raw_read) unname(tools::sha256sum(raw_path)) else ""
      record("01.input.sha", "01",
             "Impronta SHA-256 e dimensione del CSV originale",
             paste(raw_sha, "447666 byte"),
             if (raw_read) paste(sha, file.size(raw_path),
               "byte") else "CSV locale assente",
             if (!raw_read) "NOT_TESTED" else
               if (identical(sha, raw_sha) && file.size(raw_path) == 447666)
                 "PASS" else "FAIL")
      verify("01.input.shape", "01",
             "Dimensioni, valori mancanti e identificativi del dataset",
             "834 x 187; 9977 NA; 834 ID non vuoti e univoci",
             paste(paste(dim(d), collapse = " x "), sum(is.na(d)), "NA;",
                   length(unique(d$ResponseId)), "ID distinti"),
             identical(dim(d), c(834L, 187L)) && !anyDuplicated(names(d)) &&
               sum(is.na(d)) == 9977L && !anyNA(d$ResponseId) &&
               all(nzchar(trimws(d$ResponseId))) &&
               !anyDuplicated(d$ResponseId))
      if (raw_read) {
        original <- utils::read.csv(raw_path,
          fileEncoding = "UTF-8", na.strings = "NA",
                                    check.names = FALSE, row.names = NULL,
                    strip.white = FALSE, fill = FALSE, comment.char = "")
        ok <- identical(d, original, num.eq = FALSE, single.NA = FALSE)
        verify("01.input.identity", "01",
               "Identità integrale tra CSV analizzato e RDS importato",
               "Identità di tipi, ordine, valori e NA",
               if (ok) "Identità verificata" else "Discordanza",
               ok, cross = TRUE)
      } else {
        record("01.input.identity", "01",
               "Identità integrale tra CSV analizzato e RDS importato",
               "Confronto CSV originale e RDS",
               "CSV locale assente", "NOT_TESTED", cross = TRUE)
      }
    })
    guard("01", "01.provenance.read",
          "Lettura dei registri OSF e delle provenienze", {
      p <- csv("01", "2.Step01_Source_Provenance.csv")
      osf <- csv("01", "5.Step01_OSF_Manifest.csv")
      stopifnot(all(c("imported_utc", "r_version") %in% names(p)),
                all(c("id", "directory", "filename", "version",
                      "bytes", "sha256", "source") %in% names(osf)))
      scientific <- data.frame(article_doi = "10.1111/ijsa.12465",
        osf_project = "eb49g",
        osf_file = "8t4zh", source_file = basename(raw_path),
        md5 = "a0fc14c55876ebcff88b5332e8f9d452",
        sha256 = raw_sha, participants = 834L,
        variables = 187L, dark_triad_items = 118L,
        missing_cells_all = 9977L, missing_cells_items = 0L)
      ref_osf <- osf[osf$id == "8t4zh", , drop = FALSE]
      verify("01.provenance.source", "01",
             "Identificativi DOI, progetto OSF, integrità e registro del file",
             base::paste0(
               "DOI 10.1111/ijsa.12465; OSF eb49g/8t4zh; ",
               "digest e metadati concordanti"
             ),
             paste(p$article_doi, p$osf_project, p$osf_file),
             delta_columns(p[names(scientific)],
                           scientific) == 0 && nrow(osf) == 3L &&
               identical(osf$id, c("8t4zh", "drmep", "q75zc")) &&
               all(osf$version == 1L) &&
               all(grepl("^[0-9a-f]{64}$", osf$sha256)) &&
               nrow(ref_osf) == 1L && identical(ref_osf$sha256, raw_sha) &&
               ref_osf$bytes == 447666 && ref_osf$directory == "data_raw" &&
               ref_osf$filename == basename(raw_path) &&
               all(nzchar(p$imported_utc)) &&
               all(nzchar(p$r_version)))
      history <- file.path(replica, "Step00_Data_Import_and_Provenance",
                           "2.Step00_Source_Provenance.csv")
      if (file.exists(history)) {
        compare("01.archive.source", "01",
                "Provenienza scientifica nella replica storica",
                p[names(scientific)], read_csv(history)[names(scientific)])
      } else {
        record("01.archive.source", "01",
               "Provenienza scientifica nella replica storica",
               "Registro storico di provenienza", "Assente", "NOT_TESTED")
      }
    })
    guard("01", "01.groups.read",
          "Lettura e verifica delle sei celle e dei blocchi", {
      d <- get_data()
      idx <- indices(d)
      g <- csv("01", "3.Step01_Group_Counts.csv")
      expected <- expand.grid(SelfOther = perspectives, Instructions = networks,
                              stringsAsFactors = FALSE)
      expected$n <- as.integer(lengths(idx[paste(expected$SelfOther,
              expected$Instructions, sep = "_")]))
      compare("01.groups.counts", "01",
        "Numerosità delle sei celle sperimentali", g, expected, cross = TRUE)
      verify("01.groups.benchmark", "01",
             "Dimensioni delle sei celle nel disegno",
             paste(sizes, collapse = ", "),
             paste(lengths(idx)[1:6], collapse = ", "),
             identical(unname(lengths(idx)[1:6]), sizes))
      block_names <- names(blocks)[1:4]
      obs <- do.call(rbind, lapply(block_names, function(b) {
        q <- d[blocks[[b]]]
        data.frame(block = b, items = ncol(q),
                   complete_rows = sum(stats::complete.cases(q)),
                   missing_cells = sum(is.na(q)),
                   observed_min = min(q), observed_max = max(q))
      }))
      compare("01.blocks.complete", "01",
              "Copertura di 118 item, range e completezza",
              csv("01", "4.Step01_Item_Blocks.csv"), obs, cross = TRUE)
    })

    # Recompute codebook metadata independently and
    # confirm every score on all participants.
    guard("02", "02.registry.read", "Lettura di registro e codebook", {
      d <- get_data()
      g <- csv("02", "1.Step02_Variable_Registry.csv")
      groups_of_columns <- list(
        survey_metadata = c("Progress", "Duration..in.seconds.", "ResponseId"),
        demographics = c("Gender", "GenderOther", "Age", "EnglishFirstLanguage",
                         "EnglishProficiency", "Ethnicity", "EthnicityOther"),
        branch_field = grep("^[SO][.](H|FG|FB)[.]", names(d), value = TRUE),
        check_field = c("FFMI.S.C1", "P.S.C1", "PNI.O.C1", "P.O.C1"),
        inclusion_flag = "Participants",
        design = c("SelfOther", "Instructions"),
        auxiliary_item = blocks$SO,
        dark_triad_item = unlist(blocks[1:4], use.names = FALSE),
        stored_score = unlist(scores, use.names = FALSE)
      )
      var <- unlist(groups_of_columns, use.names = FALSE)
      stopifnot(length(var) == 187L, !anyDuplicated(var),
                setequal(var, names(d)))
      roles <- stats::setNames(rep(names(groups_of_columns),
          lengths(groups_of_columns)), var)
      mapped_names <- unlist(Map(c, blocks, scores), use.names = FALSE)
      classes <- stats::setNames(rep(names(blocks),
          lengths(blocks) + lengths(scores)), mapped_names)
      numerals <- stats::setNames(unlist(lapply(blocks, seq_along),
          use.names = FALSE),
                                  unlist(blocks, use.names = FALSE))
      range_of <- function(x, f) if (is.numeric(x))
        f(x, na.rm = TRUE) else NA_real_
      expect <- data.frame(
        position = seq_along(d), variable = names(d),
        role = unname(roles[names(d)]),
        block = unname(classes[names(d)]),
        item_number = unname(numerals[names(d)]),
        type = vapply(d, typeof, ""), n_present = colSums(!is.na(d)),
        n_missing = colSums(is.na(d)),
        n_unique = vapply(d, function(x) length(unique(x[!is.na(x)])), 1L),
        minimum = vapply(d, range_of, 0, min),
        maximum = vapply(d, range_of, 0, max),
        n_999 = vapply(d, function(x) if (is.numeric(x))
                       sum(x == 999, na.rm = TRUE) else 0L, 1L),
        row.names = NULL)
      compare("02.registry.values", "02",
              "Registro delle 187 variabili sul dataset importato",
              g[names(expect)], expect, 1e-12, cross = TRUE)
      verify("02.registry.codebook", "02",
             "Note del codebook e ruoli delle variabili",
             base::paste0(
               "Campo note e spiegazioni per tutti i ",
               "punteggi, le diramazioni e i controlli"
             ),
             paste(sum(nzchar(clean(g$note))), "note"), "note" %in% names(g) &&
               all(nzchar(clean(g$note[g$role %in% c("stored_score",
                         "branch_field", "check_field")]))))
    })
    guard("02", "02.scores.read",
          "Lettura della chiave dei 22 punteggi e dei dodici item DD", {
      d <- get_data()
      dd <- csv("02", "3.Step02_DD_Item_Key.csv")
      compare("02.key.dd", "02",
              "Ordine, sottoscale e domini dei dodici item DD", dd, key)
      m <- csv("02", "2.Step02_Empirical_Score_Map.csv")
      expected <- unlist(scores, use.names = FALSE)
      stopifnot(identical(names(m), c("block", "score",
            "intercept", "weight_plus_1", "weight_minus_1",
                                     "rows_checked", "mismatches")),
                identical(m$score, expected),
                identical(m$block, rep(names(scores), lengths(scores))))
      split_items <- function(x) if (is.na(x) || !nzchar(x))
        character() else strsplit(x, " ", fixed = TRUE)[[1L]]
      errors <- vapply(seq_len(nrow(m)), function(k) {
        plus <- split_items(m$weight_plus_1[k])
        minus <- split_items(m$weight_minus_1[k])
        if (anyDuplicated(c(plus, minus)) ||
            !all(c(plus, minus) %in% blocks[[m$block[k]]]) ||
            !is.finite(m$intercept[k]) ||
            m$intercept[k] != round(m$intercept[k])) return(Inf)
        got <- m$intercept[k] + rowSums(d[plus]) - rowSums(d[minus])
        max(abs(got - d[[m$score[k]]]))
      }, numeric(1L))
      dd_ok <- all(vapply(scores$DD, function(score) {
        all(rowSums(d[key$item[key$score == score]]) == d[[score]])
      }, logical(1L)))
      verify("02.scores.reconstruct", "02",
             "Ricostruzione delle 22 definizioni su tutte le 834 righe",
             base::paste0(
               "18348 riscontri esatti; offset ",
               "PsychTotal di 14; tre somme Dirty Dozen"
             ),
             sprintf("%d punteggi senza scarto; scarto massimo %s",
                     sum(errors == 0), max(errors)),
             all(errors == 0) && all(m$rows_checked == 834L) &&
             all(m$mismatches == 0L) &&
               all(d$PsychTotal - d$LSRPPrimary -
                   d$LSRPSecondary == 14L) && dd_ok,
             delta = max(errors), tolerance = "0", cross = TRUE)
    })
    guard("02", "02.tables.read",
          "Lettura dei controlli sulla Tabella 1 e delle frequenze", {
      d <- get_data()
      idx <- indices(d)[1:6]
      published <- csv("02", "4.Step02_DD_Table1_Checks.csv")
      category <- csv("02", "5.Step02_DD_Category_Counts.csv")
      study <- csv("02", "6.Step02_Study_Checks.csv")
      publication_groups <- expand.grid(cell = cells,
        score = scores$DD, stringsAsFactors = FALSE)
      pm <- c(2.21, 1.71, 4.18, 1.99, 1.47, 3.95,
              1.87, 1.33, 4.50, 1.73, 1.22, 4.38,
              2.65, 2.19, 4.03, 2.30, 1.88, 3.83)
      ps <- c(.85, .76, 1.17, .85, .56, 1.06, .71, .67, .80, .71, .40, .37,
              .89, .84, 1.19, .94, .80, 1.07)
      x <- Map(function(g, s) d[[s]][idx[[g]]] / 4,
        publication_groups$cell, publication_groups$score)
      cm <- vapply(x, mean, 0)
      cs <- vapply(x, stats::sd, 0)
      ref <- data.frame(SelfOther = rep(rep(perspectives, each = 3L), 3L),
                        Instructions = rep(networks, 6L), n = lengths(x),
                        score = publication_groups$score,
                        mean_csv = cm, mean_paper = pm,
                        mean_match = round(cm, 2L) == pm,
                        sd_csv = cs, sd_paper = ps,
                        sd_match = round(cs, 2L) == ps)
      compare("02.table1.values", "02",
              "Controllo dei 18 punteggi DD per cella contro la Tabella 1",
              published, ref, 1e-12)
      observed <- do.call(rbind, lapply(seq_along(idx), function(k) {
        counts <- t(vapply(d[idx[[k]], items],
                    tabulate, integer(5L), nbins = 5L))
        colnames(counts) <- paste0("n_", 1:5)
        data.frame(SelfOther = rep(perspectives, each = 3L)[k],
                   Instructions = rep(networks, 2L)[k],
                   item = items, n = lengths(idx)[k],
                   counts, empty_categories = rowSums(counts == 0),
                   row.names = NULL)
      }))
      compare("02.categories.values", "02",
              "Frequenze originali delle cinque categorie per item e cella",
              category, observed, cross = TRUE)
      ref_study <- c(mean(d$Age), stats::sd(d$Age), sum(d$Gender == "Female"),
                     length(unique(unlist(d[blocks$PNI]))), length(blocks$LSRP))
      stopifnot(all(c("quantity", "csv", "paper",
                      "article_section") %in% names(study)), nrow(study) == 5L)
      delta <- max(abs(study$csv - ref_study))
      verify("02.study.values", "02",
             "Controlli sui dati e sull'articolo originario",
             "5 valori CSV ricalcolati e benchmark pubblicati",
             paste(study$csv, collapse = "; "), delta < 1e-12 &&
               all(study$paper == c(27.46, 3.07, 557, 6, 19)),
             delta = delta, tolerance = "< 1e-12")
      mismatch <- c(sum(!ref$mean_match), sum(!ref$sd_match))
      if (any(mismatch > 0L) || any(round(study$csv, 2L) != study$paper)) {
        record("02.study.paper", "02",
               "Concordanza descrittiva con Walker e MacCann",
               "Valori pubblicati concordanti con il CSV",
               paste(mismatch[1L], "medie DD e",
                     mismatch[2L], "DS DD discordanti"),
               "WARNING", detail = base::paste0(
                 "Lo Step 02 registra anche le discrepanze preesistenti di ",
                 "età, conteggio femminile e strumenti."
               ), required = FALSE)
      }
    })
    guard("02", "02.archive.read", "Lettura del codebook e della replica", {
      hist <- file.path(replica, "Step01_Variable_Registry_and_Codebook")
      base <- c("Variable_Registry", "Empirical_Score_Map", "DD_Item_Key",
                "DD_Table1_Checks", "DD_Category_Counts", "Study_Checks")
      files <- file.path(hist,
                         sprintf("%d.Step01_%s.csv", seq_along(base), base))
      if (!all(file.exists(files))) {
        record("02.archive.match", "02",
               "Confronto del codebook con la replica",
               "6 CSV storici",
               paste(sum(file.exists(files)), "disponibili"), "NOT_TESTED")
      } else {
        deviations <- vapply(seq_along(base), function(i) {
          delta_columns(csv("02", sprintf("%d.Step02_%s.csv", i, base[i])),
                        read_csv(files[i]))
        }, numeric(1L))
        verify("02.archive.match", "02",
               "Confronto del codebook con la replica",
               "6 CSV concordanti", paste("Massimo scarto:", max(deviations)),
               max(deviations) < 1e-12,
               delta = max(deviations), tolerance = "< 1e-12")
      }
    })

    # Reconstruct the descriptive tables using only
    # the verified data and basic R.
    files03 <- c("01_Item_per_cella.csv",
                 "02_Sottoscale_per_cella.csv", "03_Campione.csv",
                 "04_Sottoscale.csv", "05_Item.csv", "06_Sintesi_M_DS.csv",
                 "07_Profili_item_M_DS.csv", "08_Categorie_vuote.csv")
    guard("03", "03.description.read",
          "Lettura dei dati e delle 8 tabelle descrittive", {
      d <- get_data()
      idx <- indices(d)
      verify("03.groups.counts", "03",
             "Copertura delle quattro partizioni M1, M2, M3, M6",
             paste(n_expected, collapse = ", "),
             paste(lengths(idx), collapse = ", "),
             identical(unname(lengths(idx)), n_expected) &&
               all(tapply(lengths(idx), levels, sum) == 834L), cross = TRUE)
      describe <- function(x) {
        z <- (x - mean(x)) / sqrt(mean((x - mean(x))^2))
        quint <- stats::quantile(x, c(.25, .75), names = FALSE, type = 7L)
        data.frame(n = length(x), missing = sum(is.na(x)), mean = mean(x),
                   sd = sqrt(stats::var(x)), median = stats::median(x),
                   IQR = diff(quint), min = min(x), max = max(x),
                   skewness_g1 = mean(z^3), excess_kurtosis_g2 = mean(z^4) - 3)
      }
      stats_by_group <- lapply(seq_along(idx), function(k) {
        g <- d[idx[[k]], , drop = FALSE]
        header <- data.frame(level = levels[k], group = groups[k])
        n <- nrow(g)
        age <- describe(g$Age)
        gender <- tabulate(match(g$Gender,
            c("Female", "Male", "Other (Please specify)")), 3L)
        stopifnot(sum(gender) == n)
        sample <- data.frame(header, n = n, pct_sample = 100 * n / nrow(d),
          age_mean = age$mean, age_sd = age$sd,
          age_median = age$median, age_IQR = age$IQR,
          age_min = age$min, age_max = age$max,
          female_n = gender[1], female_pct = 100 * gender[1] / n,
          male_n = gender[2], male_pct = 100 * gender[2] / n,
          other_n = gender[3], other_pct = 100 * gender[3] / n)
        scale <- do.call(rbind, lapply(seq_along(scores$DD), function(s) {
          y <- as.matrix(g[key$item[key$score == scores$DD[s]]])
          cov <- stats::cov(y)
          data.frame(header, score = scores$DD[s],
                     domain = domains[s], describe(rowMeans(y)),
                     alpha_raw = 4 / 3 * (1 - sum(diag(cov)) / sum(cov)))
        }))
        item <- do.call(rbind, lapply(seq_along(items), function(j) {
          x <- g[[items[j]]]
          f <- tabulate(x, 5L)
          data.frame(header, key[j, ], describe(x),
            as.list(stats::setNames(f, paste0("n_", 1:5))),
            as.list(stats::setNames(100 * f / n, paste0("pct_", 1:5))),
            empty_categories = sum(f == 0),
            empty_values = paste(which(f == 0), collapse = "|"))
        }))
        list(sample = sample, scale = scale, item = item)
      })
      collect <- function(field)
        do.call(rbind, lapply(stats_by_group, "[[", field))
      s <- collect("sample")
      z <- collect("scale")
      j <- collect("item")
      one <- j[j$level == "M6",
               c("group", "item", "n", "missing", paste0("n_", 1:5),
        "empty_categories", "mean", "sd", "median", "IQR",
        "skewness_g1", "excess_kurtosis_g2", "pct_1", "pct_5")]
      two <- z[z$level == "M6",
               c("group", "score", "n", "mean", "sd", "alpha_raw")]
      names(one)[1L] <- names(two)[1L] <- "cell"
      print_mean_sd <- function(m, sd)
        paste0(formatC(m, digits = 2L, format = "f", decimal.mark = "."),
                    " (", formatC(sd, digits = 2L,
                      format = "f", decimal.mark = "."), ")")
      six <- data.frame(s[c("level", "group", "n")],
                        eta = print_mean_sd(s$age_mean, s$age_sd))
      for (k in seq_along(domains)) {
        vals <- z[z$domain == domains[k], ]
        six[[domains[k]]] <- print_mean_sd(vals$mean, vals$sd)
      }
      seven <- data.frame(item = items, sottoscala = key$domain)
      for (k in seq_along(groups)) {
        vals <- j[j$group == groups[k], ]
        seven[[paste(levels[k], groups[k], sep = "_")]] <-
          print_mean_sd(vals$mean, vals$sd)
      }
      eight <- j[j$empty_categories > 0,
                 c("level", "group", "item", "n", "empty_values",
                                          paste0("n_", 1:5), "pct_1", "pct_5")]
      tables <- list(one, two, s, z, j, six, seven, eight)
      descriptions <- c("Item per cella", "Sottoscale e alpha per cella",
                        "Dati demografici",
                        "Statistiche sottoscale e alpha",
                        "Statistiche e frequenze item",
                        "Sintesi media e DS", "Profili ricomposti item",
                        "Categorie a frequenza zero")
      for (i in seq_along(files03)) {
        guard("03", paste0("03.csv.read.", i), paste("Lettura", files03[i]), {
          compare(paste0("03.csv.values.", i), "03",
                  descriptions[i], csv("03", files03[i]),
                  tables[[i]], 1e-12, cross = TRUE)
        })
      }
    })
    guard("03", "03.archive.read",
          "Lettura delle 8 tabelle descrittive archiviate", {
      hist <- file.path(replica, "Step02_DD_Descrittive", files03)
      if (!all(file.exists(hist))) {
        record("03.archive.match", "03",
               "Descrittive contro la replica", "8 CSV",
               paste(sum(file.exists(hist)), "disponibili"), "NOT_TESTED")
      } else {
        delta <- max(vapply(seq_along(files03), function(i) {
          delta_columns(csv("03", files03[i]), read_csv(hist[i]))
        }, numeric(1L)))
        verify("03.archive.match", "03", "Descrittive contro la replica",
               "8 CSV entro 1e-12",
               format(delta, scientific = TRUE), delta < 1e-12,
               delta = delta, tolerance = "< 1e-12")
      }
    })

    #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
    ## 12.4 Audit matrix values, their long-form
    ##      exports, and archival thresholds
    #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
    matrix_groups <- c("Totale", networks, perspectives, cells)
    type_files <- list(
      Pearson = paste0("Pearson_", matrix_groups, ".csv"),
      Policorica = paste0("Policorica_", matrix_groups, ".csv"),
      Cov = paste0("Cov_", cells, ".csv"),
      Partial = paste0("Partial_M6_", cells, ".csv"),
      Controlli = c("01_Diagnostica.csv", "02_Controllo_M6.csv",
                    "03_Correlazioni.csv",
                    "diagnostica.csv", "avvisi_policoriche.csv"))
    matrix_csv <- function(file) {
      frame <- csv("04", file)
      stopifnot(nrow(frame) == 12L, identical(names(frame), c("item", items)),
                identical(frame$item, items),
                all(vapply(frame[-1L], is.numeric, logical(1L))))
      value <- as.matrix(frame[-1L])
      rownames(value) <- items
      stopifnot(all(is.finite(value)), isSymmetric(value, tol = 1e-12))
      value
    }
    pair <- which(upper.tri(matrix(0, 12L, 12L)), arr.ind = TRUE)
    guard("04", "04.matrix.read", "Lettura verificata delle 36 matrici", {
      d <- get_data()
      idx <- indices(d)
      pearson <- poly <- vector("list", length(matrix_groups))
      names(pearson) <- names(poly) <- matrix_groups
      covar <- partial <- vector("list", length(cells))
      names(covar) <- names(partial) <- cells
      error_p <- error_c <- error_partial <- 0
      for (i in seq_along(matrix_groups)) {
        g <- matrix_groups[i]
        p <- matrix_csv(type_files$Pearson[i])
        q <- matrix_csv(type_files$Policorica[i])
        stopifnot(all(abs(p) <= 1), all(abs(q) <= 1),
                  max(abs(diag(p) - 1)) < 1e-10, max(abs(diag(q) - 1)) < 1e-10)
        pearson[[g]] <- p
        poly[[g]] <- q
        raw <- d[idx[[g]], items, drop = FALSE]
        ref <- stats::cor(raw)
        error_p <- max(error_p, abs(ref - p))
        if (g %in% cells) {
          k <- match(g, cells)
          c <- matrix_csv(type_files$Cov[k])
          s <- matrix_csv(type_files$Partial[k])
          stopifnot(all(diag(c) > 0), all(diag(s) == 0),
                    all(abs(s) <= 1), qr(p)$rank == 12L,
                    min(eigen(p, symmetric = TRUE,
                        only.values = TRUE)$values) > 1e-8)
          inv <- chol2inv(chol(ref))
          normalized <- -stats::cov2cor(inv)
          diag(normalized) <- 0
          error_c <- max(error_c, abs(stats::cov(raw) - c))
          error_partial <- max(error_partial, abs(normalized - s))
          covar[[g]] <- c
          partial[[g]] <- s
        }
      }
      verify("04.matrix.values", "04",
             "Assi, simmetria e ricalcolo Pearson, covarianze e parziali",
             "36 matrici 12 x 12; 24 matrici ricalcolate da dati/correlazioni",
             paste("Pearson", error_p, "Cov",
                   error_c, "Partial", error_partial),
             max(error_p, error_c, error_partial) < 1e-12,
             delta = max(error_p, error_c, error_partial),
             tolerance = "< 1e-12", cross = TRUE)
      min_poly <- vapply(poly, function(q)
        min(eigen(q, symmetric = TRUE, only.values = TRUE)$values), 0)
      verify("04.poly.structure", "04",
             "Ammissibilità delle dodici matrici policoriche salvate",
             "12 matrici simmetriche e definite positive, diagonali unitarie",
             paste(sum(min_poly > 0),
                   "definite positive; minimo", min(min_poly)),
             all(min_poly > 0))
      record("04.poly.reestimate", "04",
             "Ripetizione dell'ottimizzazione policorica",
             "Nuova stima con lavaan",
             "Controllati valori salvati e replica", "NOT_TESTED",
             required = FALSE, detail =
               "La verifica degli output non avvia l'analisi precedente.")
      guard("04", "04.matrix.controls.read",
            "Lettura delle 5 tabelle di controllo matrici", {
        warnings <- csv("04", "avvisi_policoriche.csv")
        stopifnot(identical(names(warnings),
                            c("tabella", "gruppo", "messaggio")),
                  all(warnings$gruppo %in% matrix_groups),
                  all(warnings$tabella == match(warnings$gruppo,
                      matrix_groups) + 9L))
        notice_count <- tabulate(match(warnings$gruppo, matrix_groups), 12L)
        r <- function(g) pearson[[g]][pair]
        q <- function(g) poly[[g]][pair]
        long <- do.call(rbind, lapply(seq_along(matrix_groups), function(i) {
          g <- matrix_groups[i]
          data.frame(tabella = i + 9L, condizione = g, n = lengths(idx)[g],
                     item1 = items[pair[, 1L]], item2 = items[pair[, 2L]],
                     r_Pearson = r(g), rho_policorica = q(g), row.names = NULL)
        }))
        diag_tables <- do.call(rbind,
          lapply(seq_along(matrix_groups), function(i) {
          g <- matrix_groups[i]
          data.frame(tabella = i + 9L, gruppo = g, n = lengths(idx)[g],
                     min_r = min(r(g)), max_r = max(r(g)),
                     min_q = min(q(g)), max_q = max(q(g)),
                     min_eig = min_poly[g],
                     warnings = notice_count[i], row.names = NULL)
        }))
        m6 <- do.call(rbind, lapply(cells, function(g) {
          data.frame(cell = g, item1 = items[pair[, 1L]],
                     item2 = items[pair[, 2L]],
                     pearson = r(g), partial_m6 = partial[[g]][pair],
                     row.names = NULL)
        }))
        m6_diag <- do.call(rbind, lapply(cells, function(g) {
          ev <- eigen(pearson[[g]], symmetric = TRUE, only.values = TRUE)$values
          data.frame(cell = g, n = lengths(idx)[g],
                     rank = qr(pearson[[g]])$rank,
                     min_eigen = min(ev),
                     condition_number = max(ev) / min(ev), row.names = NULL)
        }))
        compare("04.pairs.792", "04",
                "792 coppie esatte, complete e ordinate nelle 12 tabelle",
                csv("04", "03_Correlazioni.csv"), long, 1e-12, cross = TRUE)
        compare("04.m6.396", "04",
                "396 coppie Pearson/parziali nelle 6 celle M6",
                csv("04", "02_Controllo_M6.csv"), m6, 1e-12, cross = TRUE)
        compare("04.diagnostics.m6", "04",
                "Diagnostica del rango e dell'invertibilità M6",
                csv("04", "01_Diagnostica.csv"), m6_diag, 1e-12)
        compare("04.diagnostics.poly", "04",
                "Diagnostica matrici e avvisi registrati",
                csv("04", "diagnostica.csv"), diag_tables, 1e-12)
      })
    })
    # Keep the 41-file precision diagnostic separate
    # from the historical warning.
    archive_structure <- function(a, b) {
      if (!identical(dim(a), dim(b)) || !identical(names(a), names(b)) ||
          !identical(is.na(a), is.na(b))) return(FALSE)
      keys <- !vapply(b, is.numeric, logical(1L)) |
        names(b) %in% c("tabella", "n", "rank")
      identical(a[keys], b[keys])
    }
    for (type in names(type_files)) {
      guard("04", paste0("04.archive.read.", type),
            paste("Lettura replica", type), {
        hist <- file.path(replica, "Step03_DD_Matrici", type_files[[type]])
        if (!all(file.exists(hist))) {
          record(paste0("04.archive.", type), "04",
                 paste("Diagnostica storica", type),
                 paste(length(hist), "CSV storici"),
                 paste(sum(file.exists(hist)), "disponibili"),
                 "NOT_TESTED")
        } else {
          previous <- lapply(hist, read_csv)
          current <- lapply(type_files[[type]], function(file) csv("04", file))
          structure_ok <- all(mapply(archive_structure, current, previous))
          diff <- mapply(delta_columns, current, previous)
          largest <- which.max(diff)
          state <- if (!structure_ok || any(!is.finite(diff))) "FAIL"
                   else if (max(diff) >= 1e-12) "WARNING" else "PASS"
          record(paste0("04.archive.", type), "04",
                 paste("Diagnostica storica", type),
                 "Schema, chiavi e NA identici; scarto numerico documentato",
                 paste(basename(hist[largest]),
                       format(diff[largest], scientific = TRUE)),
                 state, delta = diff[largest],
                 tolerance = "1e-12, diagnostica comparativa",
                 detail = paste(
                   "Il rapporto dello Step 04 documenta il confronto a 1e-12.",
                    "Lo scostamento resta visibile e non determina l'esito",
                  "dell'avviso storico di Verifica.R. Le differenze di schema,",
                    "chiavi o valori non confrontabili restano FAIL."))
        }
      })
    }
    guard("04", "04.archive.correlations.read",
          "Confronto storico delle correlazioni",
          {
      file <- "03_Correlazioni.csv"
      archived <- file.path(replica, "Step03_DD_Matrici", file)
      if (!file.exists(archived)) {
        record("04.archive.correlations", "04",
               "Soglia di avviso storica per 03_Correlazioni.csv",
               "792 coppie archiviate",
               "Archivio non disponibile", "NOT_TESTED")
      } else {
        a <- csv("04", file)
        b <- read_csv(archived)
        aligned <- archive_structure(a, b)
        d <- delta_columns(a, b)
        state <- if (!aligned || !is.finite(d)) "FAIL"
                 else if (d > 1e-6) "WARNING" else "PASS"
        record("04.archive.correlations", "04",
               "Soglia di avviso storica per 03_Correlazioni.csv",
               "Struttura identica; avviso per scarto assoluto massimo > 1e-6",
               format(d, scientific = TRUE), state,
               delta = d, tolerance = "> 1e-6: WARNING",
               detail = paste(
                 "Verifica.R per la tabella lunga, dopo avere verificato",
                    "intestazioni, chiavi e valori mancanti. La soglia",
                    "non si estende alle matrici o alle altre tabelle."))
      }
    })
  })

  ## 12.4 Audit the GGM, model comparisons, EI and exported networks
  # 12.4.1 Verify the multigroup fits, comparisons, influence, and network files
  local({
    models <- c("M1", "M2", "M3", "M6")
    blocks <- c(1L, 2L, 3L, 6L)
    cells <- c("Self_Honest", "Self_FakeGood", "Self_FakeBad",
               "Other_Honest", "Other_FakeGood", "Other_FakeBad")
    sizes <- c(143L, 147L, 132L, 138L, 134L, 140L)
    networks <- data.frame(
      model = rep(models, blocks), block = sequence(blocks),
      n = c(834L, 422L, 412L, 281L, 281L, 272L, sizes),
      label = c("Comune", "Self", "Other", "Honest", "FakeGood", "FakeBad",
                sub("_", " / ", cells, fixed = TRUE)),
      figure = c("Sei condizioni", "Self-report", "Informant-report",
                 "Honest", "Faking good", "Faking bad",
                 paste(rep(c("Self-report", "Informant-report"), each = 3L),
                       rep(c("Honest", "Faking good", "Faking bad"), 2L),
                       sep = " × "))
    )
    items <- paste0("DD", seq_len(12L))
    pairs <- t(utils::combn(seq_along(items), 2L))
    model_blocks <- list(M1 = rep(1L, 6L), M2 = rep(1:2, each = 3L),
                         M3 = rep(1:3, 2L), M6 = seq_len(6L))
    archive <- file.path(root, "Replica", "Results_Dark_Triad")
    archive_model <- file.path(archive, "Step04_DD_Psychonetrics")

    csv <- function(step, name, columns) {
      x <- read_csv(out(step, name))
      missing <- setdiff(columns, names(x))
      if (length(missing)) {
        stop(name, " lacks required columns: ", paste(missing, collapse = ", "),
             call. = FALSE)
      }
      x
    }
    fit_cols <- c("model", "N", "networks", "k", "df", "logLik", "AIC", "BIC",
                  "chisq_MLR", "p_MLR", "CFI_robust",
                  "TLI_robust", "RMSEA_robust",
                  "RMSEA_low", "RMSEA_high", "SRMR")
    omega_cols <- c("model", "cell", "omega_block",
                    "item1", "item2", "weight", "se_MLR")
    tests_cols <- c("RQ", "restricted", "reference",
                    "df", "chisq_SB2001", "p_raw")
    ei_cols <- c("model", "omega_block", "network", "n",
                 "item", "EI", "rank_EI", "exploratory")
    figure_cols <- c("modello", "rete", "n", "item_1",
                     "item_2", "correlazione_parziale")
    ei_path <- file.path("tutti", "01_DD_EI.csv")

    make_omega <- function(i, j, weights) {
      stopifnot(length(weights) == 66L, all(is.finite(weights)),
                !anyNA(c(i, j)), all(i %in% 1:12), all(j %in% 1:12),
                all(i < j), !anyDuplicated(paste(i, j)))
      result <- matrix(0, 12L, 12L)
      result[cbind(i, j)] <- weights
      result + t(result)
    }
    representatives <- function(omega) {
      stopifnot(nrow(omega) == 1584L, !anyNA(omega[omega_cols]))
      lapply(seq_len(nrow(networks)), function(k) {
        model <- networks$model[k]
        cell <- cells[which(model_blocks[[model]] == networks$block[k])[1L]]
        part <- omega[omega$model == model & omega$cell == cell, ]
        stopifnot(nrow(part) == 66L)
        part
      })
    }
    diffs <- function(a, b) {
      stopifnot(length(a) == length(b), identical(is.na(a), is.na(b)))
      if (all(is.na(a))) return(0)
      max(abs(a - b), na.rm = TRUE)
    }

    guard("05", "05.fit.read",
          "Fit dimensions, model order, and information criteria", {
      fit <- csv("05", "01_Fit.csv", fit_cols)
      stopifnot(identical(names(fit), fit_cols), nrow(fit) == 4L)
      observed <- cbind(fit$N, fit$networks, fit$k, fit$df)
      expected <- cbind(834L, blocks, 144L + 66L * blocks,
                        540L - (144L + 66L * blocks))
      verify("05.fit.design", "05",
             "Sample, network counts, free parameters, and degrees of freedom",
             "N=834, networks 1/2/3/6, k 210/276/342/540, df 330/264/198/0",
             paste(fit$k, fit$df, sep = "/", collapse = ", "),
             identical(fit$model, models) && all(observed == expected))
      criterion_delta <- max(diffs(fit$AIC, -2 * fit$logLik + 2 * fit$k),
                             diffs(fit$BIC,
                              -2 * fit$logLik + log(fit$N) * fit$k))
      verify("05.fit.criteria", "05",
             "Recomputed AIC and BIC from log likelihood",
             "AIC=-2*logLik+2*k and BIC=-2*logLik+log(N)*k",
             "4 retained fits", criterion_delta < 1e-6,
             delta = criterion_delta, tolerance = "< 1e-6")
      non_saturated <- as.matrix(fit[1:3, 9:16])
      saturated <- as.matrix(fit[4L, 9:16])
      verify("05.fit.indices", "05",
             "Robust fit index domain and saturated-model blanks",
             "Finite restricted-fit indices; blank M6 indices",
             sprintf("%d finite restricted entries; %d M6 blanks",
                     sum(is.finite(non_saturated)),
                     sum(is.na(saturated))),
             all(is.finite(non_saturated)) && all(is.na(saturated)) &&
               all(fit$p_MLR[1:3] > 0 & fit$p_MLR[1:3] <= 1) &&
               all(fit$RMSEA_low[1:3] <= fit$RMSEA_robust[1:3] &
                     fit$RMSEA_robust[1:3] <= fit$RMSEA_high[1:3]))
    })
    guard("05", "05.design.read", "Six design cells and equality blocks", {
      design <- csv("05", "04_Design.csv", c("cell", "n", models))
      verify("05.design.blocks", "05",
             "Check design cells and equality block labels",
             "Ordered cells 143/147/132/138/134/140; 1/2/3/6 network blocks",
             paste(design$cell, design$n, sep = "=", collapse = ", "),
             identical(design$cell, cells) && identical(design$n, sizes) &&
               all(vapply(models, function(m)
                          identical(design[[m]], model_blocks[[m]]),
                          logical(1))))
    })
    guard("05", "05.omega.read",
      "All Omega weights, robust errors, and implied network admissibility", {
      omega <- csv("05", "03_Omega.csv", omega_cols)
      groups <- expand.grid(cell = cells, model = models,
                            stringsAsFactors = FALSE)
      ordered <- nrow(omega) == 1584L &&
        identical(omega$model, rep(groups$model, each = 66L)) &&
        identical(omega$cell, rep(groups$cell, each = 66L)) &&
        identical(omega$item1, rep(items[pairs[, 1L]], 24L)) &&
        identical(omega$item2, rep(items[pairs[, 2L]], 24L))
      estimate_ok <- all(is.finite(omega$weight) & abs(omega$weight) < 1)
      se_ok <- all(is.finite(omega$se_MLR) & omega$se_MLR > 0)
      expected_blocks <- mapply(function(m, g)
        model_blocks[[m]][match(g, cells)],
                                omega$model, omega$cell, USE.NAMES = FALSE)
      verify("05.omega.grid", "05",
             "Omega block, cell, and ordered item pair grid",
             base::paste0(
               "24 model/cell groups; 66 canonical pairs per cell; ",
               "|weight|<1; SE_MLR>0"
             ),
             sprintf("%d rows; %d finite weights; %d positive robust SE",
                     nrow(omega),
                     sum(is.finite(omega$weight)),
                     sum(is.finite(omega$se_MLR) & omega$se_MLR > 0)),
             ordered && estimate_ok && se_ok &&
             identical(omega$omega_block, expected_blocks))
      grouped <- split(seq_len(nrow(omega)),
                       list(omega$model, omega$omega_block,
                            omega$item1, omega$item2),
                       drop = TRUE)
      spread <- function(x) max(vapply(grouped, function(i)
          diff(range(x[i])), numeric(1)))
      weight_delta <- spread(omega$weight)
      se_delta <- spread(omega$se_MLR)
      verify("05.omega.equality", "05",
             "Tied Omega weights and errors across matching cells",
             base::paste0(
               "792 distinct model/block/item keys and ",
               "identical duplicate estimates"
             ),
             sprintf("%d keys; maximum weight spread %.16g; SE spread %.16g",
                     length(grouped), weight_delta, se_delta),
             length(grouped) == 792L && max(weight_delta, se_delta) < 1e-8,
             delta = max(weight_delta, se_delta), tolerance = "< 1e-8")
      eig_min <- vapply(seq_len(nrow(groups)), function(k) {
        z <- omega[omega$model == groups$model[k] &
                   omega$cell == groups$cell[k], ]
        mat <- make_omega(match(z$item1, items),
                          match(z$item2, items), z$weight)
        min(eigen(diag(12L) - mat, symmetric = TRUE, only.values = TRUE)$values)
      }, numeric(1))
      verify("05.omega.admissible", "05",
             "Positive definiteness of 24 I-Omega matrices",
             "Minimum eigenvalue > 0 in every cell",
             sprintf("%.16g", min(eig_min)),
             all(eig_min > 0))
    })
    guard("05", "05.omega.m6.read",
          "Compare saturated M6 to independent Step 04 precision matrices", {
      z <- csv("05", "03_Omega.csv", omega_cols)
      z <- z[z$model == "M6", ]
      prior <- csv("04", "02_Controllo_M6.csv",
                   c("cell", "item1", "item2", "partial_m6"))
      edge_key <- function(x) paste(x$cell, x$item1, x$item2)
      index <- match(edge_key(z), edge_key(prior))
      stopifnot(nrow(z) == 396L, nrow(prior) == 396L,
                !anyNA(index), !anyDuplicated(index))
      error <- diffs(z$weight, prior$partial_m6[index])
      verify("05.omega.m6", "05",
             "Saturated M6 weights match the independent matrix inverse check",
             "396 pairs match by cell and item",
             paste(length(index), "matching keys"),
             error < 1e-12, delta = error, tolerance = "< 1e-12", cross = TRUE)
    })
    guard("05", "05.test.read",
          "MLR test schema, differences, and raw p-values", {
      fit <- csv("05", "01_Fit.csv", fit_cols)
      tests <- csv("05", "02_Tests.csv", tests_cols)
      stopifnot(nrow(tests) == 3L)
      error <- diffs(tests$p_raw, stats::pchisq(tests$chisq_SB2001,
          tests$df, lower.tail = FALSE))
      verify("05.test.robust", "05", "Satorra-Bentler 2001 exported contrasts",
             base::paste0(
               "Three contrasts against M6; correct k/df differences and ",
               "chi-square tails"
             ),
             paste(tests$restricted, tests$df, sep = "/", collapse = ", "),
             identical(tests$restricted, models[1:3]) &&
               identical(tests$reference, rep("M6", 3L)) &&
               all(tests$df == fit$df[1:3] - fit$df[4L]) &&
               diffs(tests$chisq_SB2001, fit$chisq_MLR[1:3]) < 1e-6 &&
               diffs(tests$p_raw, fit$p_MLR[1:3]) < 1e-8 && error < 1e-8,
             delta = error, tolerance = "p < 1e-8; chi-square < 1e-6",
             detail = base::paste0(
               "Independent check of exported statistics and tails; robust ",
               "scaling inputs are not exported."
             ))
    })
    guard("05", "05.source.read", "MLR specification and run provenance", {
      code <- paste(readLines(file.path(root, "05_Step.R"),
          encoding = "UTF-8", warn = FALSE),
                    collapse = "\n")
      ok <- grepl('estimator = "MLR"', code, fixed = TRUE) &&
        grepl('optimizer = "nlminb"', code, fixed = TRUE) &&
        grepl('scaled.test.method = "satorra.bentler.2001"', code, fixed = TRUE)
      verify("05.source.specification", "05",
             "Estimator and optimizer in the audited source",
             "psychonetrics MLR; nlminb; Satorra-Bentler 2001",
             "Static source check", ok)
    })
    report_path <- file.path(root, "Verifiche", "Rapporto_Step_05.md")
    if (file.exists(report_path)) {
      report <- readLines(report_path, encoding = "UTF-8", warn = FALSE)
      rows <- grep("^\\| M[1236] \\|.*\\| 0 \\|", report, value = TRUE)
      verify("05.convergence.report", "05", "Retained convergence record",
             "Four model rows with optimizer code 0",
             paste(length(rows), "recorded models"),
             length(rows) == 4L, detail = base::paste0(
               "Contemporaneous validation report, not ",
               "a reconstruction from Fit.csv."
             ))
    } else {
      record("05.convergence.report", "05",
             "Retained convergence record", "Run report or fit objects",
             "Run report not available", "NOT_TESTED", required = FALSE)
    }
    live <- get0("dd_ggm_results", envir = workspace, inherits = FALSE)
    if (is.null(live)) {
      record("05.fit.object", "05",
             "Live parameter identifiers and optimizer state",
             "Four fitted GGM objects in the same R session",
             "Only exported CSVs available",
             "NOT_TESTED", required = FALSE,
             detail = base::paste0(
               "Omega keys are verified independently from CSV. Live models ",
               "are not exported."
             ))
    } else guard("05", "05.fit.object",
    "Live parameter identifiers and optimizer state", {
      fits <- live$models
      stopifnot(is.list(fits), setequal(models, names(fits)))
      ok <- vapply(seq_along(models), function(i) {
        m <- fits[[models[i]]]
        free <- unique(m@parameters$par[m@parameters$par > 0L])
        k <- 144L + 66L * blocks[i]
        isTRUE(m@computed) && isTRUE(m@optim$convergence == 0L) &&
          identical(m@optimizer, "nlminb") &&
          identical(m@robust$label, "MLR") &&
          setequal(free, seq_len(k)) && isTRUE(m@fitmeasures$npar == k) &&
          isTRUE(m@fitmeasures$df == 540L - k) &&
          identical(m@sample@groups$label, cells) &&
          all(m@sample@groups$nobs == sizes) &&
          length(m@modelmatrices) == length(cells) &&
          all(vapply(m@modelmatrices, function(x) isTRUE(x$proper), logical(1)))
      }, logical(1))
      verify("05.fit.object", "05",
             "Live parameter identifiers and optimizer state",
             base::paste0(
               "Four convergent, admissible MLR fits; correct unique ",
               "parameter IDs and design"
             ),
             fmt(paste(models, ifelse(ok, "verified", "inconsistent"))),
             all(ok), required = FALSE)
    })
    guard("05", "05.archive.read",
          "Archived fit, design, tests, and Omega benchmarks", {
      files <- c("01_Fit.csv", "02_Tests.csv", "03_Omega.csv", "04_Design.csv",
                 "06_RQ2_Alternative.csv")
      if (!all(file.exists(file.path(archive_model, files)))) {
        record("05.archive.benchmark", "05", "Archived model benchmarks",
               "Five reference CSVs", "One or more archives unavailable",
               "NOT_TESTED", required = FALSE)
      } else {
        changes <- vapply(files, function(name) {
          a <- read_csv(out("05", name))
          b <- read_csv(file.path(archive_model, name))
          stopifnot(identical(names(a), names(b)), identical(dim(a), dim(b)))
          numeric_cols <- vapply(a, is.numeric, logical(1))
          stopifnot(identical(as.list(a[!numeric_cols]),
              as.list(b[!numeric_cols])))
          max(vapply(seq_len(ncol(a))[numeric_cols], function(j)
                     diffs(a[[j]], b[[j]]), numeric(1)))
        }, numeric(1))
        record("05.archive.benchmark", "05", "Archived model CSV comparison",
               "Same schemas, keys, ordering, and missing values",
               paste(sub("[.]csv$", "", files),
                     format(changes, digits = 8), collapse = "; "),
               if (any(changes > 0)) "WARNING" else "PASS",
               delta = max(changes), required = FALSE,
               detail = base::paste0(
                 "Different fit estimates across the Mac and archived ",
                 "environments. The Step 05 report records those differences."
               ))
      }
    })

    guard("06", "06.holm.read",
          "Model comparisons, raw p-values, and Holm correction", {
      a <- csv("06", "09_Confronti_Holm.csv", c(tests_cols, "p_Holm"))
      old <- csv("05", "02_Tests.csv", tests_cols)
      stopifnot(nrow(a) == 3L, identical(names(a), c(tests_cols, "p_Holm")))
      raw_error <- diffs(a$p_raw, stats::pchisq(a$chisq_SB2001,
          a$df, lower.tail = FALSE))
      verify("06.tests.source", "06", "Step 06 raw tests match Step 05",
             "Same three keys, df and robust tests as Step 05",
             paste(a$restricted, a$df, collapse = ", "),
             identical(as.list(a[tests_cols[1:4]]),
                       as.list(old[tests_cols[1:4]])) &&
               diffs(a$chisq_SB2001, old$chisq_SB2001) < 1e-6 &&
               diffs(a$p_raw, old$p_raw) < 1e-8 && raw_error < 1e-8,
             delta = raw_error,
             tolerance = "p < 1e-8; chi-square < 1e-6", cross = TRUE)
      index <- order(a$p_raw)
      holm <- numeric(length(index))
      holm[index] <- pmin(1, cummax(rev(seq_along(index)) * a$p_raw[index]))
      error <- diffs(a$p_Holm, holm)
      verify("06.holm", "06", "Independent sorted Holm step-down calculation",
             "Three adjusted p-values",
             paste(format(holm, digits = 10), collapse = ", "),
             error < 1e-12, delta = error, tolerance = "< 1e-12")
    })
    guard("06", "06.apa.read", "Comparison labels and APA round-trip", {
      a <- csv("06", "09_Confronti_Holm.csv", c(tests_cols, "p_Holm"))
      filename <- "08_Confronti_Holm_APA.csv"
      fields <- c("Confronto", "Invarianza dei pesi degli archi",
                  "Δχ²_SB", "Δgl", "p", "p_Holm")
      x <- utils::read.csv(out("06", filename), colClasses = "character",
                           check.names = FALSE, fileEncoding = "UTF-8")
      fmt <- function(y, digits)
        formatC(y, format = "f", digits = digits, decimal.mark = ".")
      p_apa <- function(y) ifelse(y < .001, "< .001", sub("^0", "", fmt(y, 3L)))
      labels <- c("Tra le sei condizioni sperimentali",
                  "Tra le tre istruzioni, a parità di prospettiva",
                  "Tra le due prospettive, a parità di istruzione")
      values <- list(paste(a$restricted, "vs", a$reference),
                     labels, fmt(a$chisq_SB2001, 2L),
                     as.character(a$df), p_apa(a$p_raw), p_apa(a$p_Holm))
      verify("06.apa.values", "06",
             "APA labels, test order, and displayed rounding",
             "Three rows agreeing with numeric comparisons",
             paste(unlist(x["Confronto"]), collapse = ", "),
             identical(names(x), fields) &&
             identical(unname(as.list(x)), values))
      archive_path <- file.path(archive_model, filename)
      if (file.exists(archive_path)) {
        old <- utils::read.csv(archive_path, colClasses = "character",
                               check.names = FALSE, fileEncoding = "UTF-8")
        stopifnot(identical(names(old), fields), identical(dim(x), dim(old)))
        changed <- sum(as.matrix(old) != as.matrix(x))
        record("06.apa.archive", "06", "Archived APA display",
               "Published test order and Holm decisions",
               paste(changed, "changed display cells"),
               if (changed) "WARNING" else "PASS", required = FALSE,
               detail = base::paste0(
                 "Cross-environment chi-square rounding; detailed numeric ",
                 "comparison is recorded for Step 05."
               ))
      } else {
        record("06.apa.archive", "06",
               "Archived APA display", "Archived APA table",
               "Archive not available", "NOT_TESTED", required = FALSE)
      }
    })
    guard("06", "06.rq2.read", "RQ2 criterion deltas and minima", {
      f <- csv("05", "01_Fit.csv", fit_cols)
      a <- csv("05", "06_RQ2_Alternative.csv",
               c(fit_cols, "delta_AIC", "delta_BIC"))
      chosen <- f[match(c("M2", "M3", "M6"), f$model), ]
      error <- max(diffs(a$AIC, chosen$AIC), diffs(a$BIC, chosen$BIC),
                   diffs(a$delta_AIC, chosen$AIC - min(chosen$AIC)),
                   diffs(a$delta_BIC, chosen$BIC - min(chosen$BIC)))
      verify("06.rq2.criteria", "06", "Independent RQ2 deltas and minima",
             "AIC minimum M3; BIC minimum M2",
             sprintf("AIC %s; BIC %s", a$model[which.min(a$AIC)],
                     a$model[which.min(a$BIC)]),
             identical(a$model, chosen$model) &&
             a$model[which.min(a$AIC)] == "M3" &&
               a$model[which.min(a$BIC)] == "M2" && error < 1e-6,
             delta = error, tolerance = "< 1e-6", cross = TRUE)
    })

    guard("07", "07.ei.read",
          "Read the EI table and combine it with the original Omega weights", {
      ei <- csv("07", ei_path, ei_cols)
      omega <- csv("05", "03_Omega.csv", omega_cols)
      stopifnot(nrow(ei) == 144L, identical(names(ei), ei_cols))
      labels_ok <- identical(ei$model, rep(networks$model, each = 12L)) &&
        identical(ei$omega_block, rep(networks$block, each = 12L)) &&
        identical(ei$network, rep(networks$label, each = 12L)) &&
        identical(ei$n, rep(networks$n, each = 12L)) &&
        identical(ei$item, rep(items, 12L))
      verify("07.ei.grid", "07",
             "Network order, cohort sizes, and exploratory flag",
             "12 networks x 12 items, all exploratory", paste(nrow(ei), "rows"),
             labels_ok && all(ei$exploratory))
      compute <- function(rows) unlist(lapply(rows, function(z) {
        rowSums(make_omega(match(z$item1, items),
                           match(z$item2, items), z$weight))
      }), use.names = FALSE)
      rebuilt <- compute(representatives(omega))
      estimate_diff <- diffs(rebuilt, ei$EI)
      rank_ei <- unlist(lapply(split(rebuilt, rep(seq_len(12L), each = 12L)),
                    function(x) rank(-x, ties.method = "min")),
                    use.names = FALSE)
      verify("07.ei.omega", "07",
             "Independent signed sums of the 11 incident weights",
             "144 EI values and all within-network ranks",
             paste(sum(rank_ei == ei$rank_EI), "matching ranks"),
             estimate_diff < 1e-8 && all(rank_ei == ei$rank_EI),
             delta = estimate_diff,
             tolerance = "< 1e-8", cross = TRUE)
      old_paths <- c(file.path(archive,
          "Step05_DD_Expected_Influence", ei_path),
                     file.path(archive_model, "03_Omega.csv"))
      if (all(file.exists(old_paths))) {
        old_ei <- read_csv(old_paths[1L])
        old_omega <- read_csv(old_paths[2L])
        stopifnot(identical(as.list(ei[ei_cols[1:5]]),
                            as.list(old_ei[ei_cols[1:5]])))
        residual <- diffs(ei$EI - old_ei$EI,
                          rebuilt - compute(representatives(old_omega)))
        archive_diff <- diffs(ei$EI, old_ei$EI)
        verify("07.archive.residual", "07",
               "Explain archived EI shifts by the original weight shifts",
            "Signed weight-difference sums explain all shifts; ranks identical",
               sprintf("EI shift %.16g, residual %.16g",
                       archive_diff, residual),
               residual < 1e-8 && all(ei$rank_EI == old_ei$rank_EI),
               delta = residual, tolerance = "< 1e-8", cross = TRUE)
        record("07.archive.ei", "07", "Archived EI point estimates",
               "Reference archive with independently checked weight residual",
               sprintf("Largest estimate shift %.16g", archive_diff),
               if (archive_diff > 0) "WARNING" else "PASS",
               delta = archive_diff, required = FALSE)
      } else {
        record("07.archive.ei", "07", "Archived EI point estimates",
               "EI and Omega archived CSVs",
               "Archive not available", "NOT_TESTED",
               required = FALSE)
      }
    })

    guard("08", "08.figure.payload.read",
          "Network figure coordinate and weight payloads", {
      xy <- csv("08", "Coordinate.csv", c("item", "x", "y"))
      fixed_xy <- cbind(
        x = c(-11.4, 4.6, 22.6, -54.9, -61.1, -87,
              -50.3, 5.9, 87, 72.8, 74, 24.7),
        y = c(59.6, 13.3, 59.7, 37.7, -24.3, 1.4,
              -60, -58.1, 4.9, 35.2, -33.7, -14.7)
      )
      stopifnot(nrow(xy) == 12L)
      coordinate_delta <- diffs(as.matrix(xy[c("x", "y")]), fixed_xy)
      verify("08.figure.coordinates", "08", "Fixed historical coordinates",
             base::paste0(
               "12 ordered points at the coordinates specified by the ",
               "historical figure code"
             ),
             paste(nrow(xy), "coordinate rows"),
             identical(xy$item, seq_len(12L)) &&
               coordinate_delta == 0,
               delta = coordinate_delta, tolerance = "exact")
      payload <- csv("08", "Pesi_delle_12_reti.csv", figure_cols)
      omega <- csv("05", "03_Omega.csv", omega_cols)
      ref <- representatives(omega)
      stopifnot(nrow(payload) == 792L &&
                identical(payload$modello, rep(networks$model, each = 66L)) &&
                  identical(payload$rete, rep(networks$figure, each = 66L)) &&
                  identical(payload$n, rep(networks$n, each = 66L)))
      check <- lapply(seq_len(nrow(networks)), function(k) {
        observed <- payload[(k - 1L) * 66L + seq_len(66L), ]
        expected <- ref[[k]]
        i <- match(expected$item1, items)
        j <- match(expected$item2, items)
        order_expected <- order(abs(expected$weight), 12 * i + j)
        stopifnot(identical(observed$item_1, i[order_expected]),
                  identical(observed$item_2, j[order_expected]))
        list(error = diffs(observed$correlazione_parziale,
                           expected$weight[order_expected]),
             ei = rowSums(make_omega(observed$item_1,
                 observed$item_2, observed$correlazione_parziale)))
      })
      error <- max(vapply(check, function(x) x$error, numeric(1)))
      verify("08.figure.weights", "08",
             "All 792 represented weights match Omega",
             "12 networks, signed weights, order, and cell sizes",
             paste(nrow(payload), "weights"),
             error < 1e-8, delta = error, tolerance = "< 1e-8", cross = TRUE)
      ei <- csv("07", ei_path, ei_cols)
      stopifnot(nrow(ei) == 144L,
                identical(ei$model, rep(networks$model, each = 12L)),
                identical(ei$network, rep(networks$label, each = 12L)),
                identical(ei$item, rep(items, 12L)))
      rebuilt <- unlist(lapply(check, function(x) x$ei), use.names = FALSE)
      ranks <- unlist(lapply(check, function(x)
          rank(-x$ei, ties.method = "min")), use.names = FALSE)
      error <- diffs(ei$EI, rebuilt)
      verify("08.figure.ei", "08", "Step 08 payload recovers Step 07 signed EI",
             "144 values and ranks",
             paste(sum(ranks == ei$rank_EI), "matching ranks"),
             error < 1e-8 && all(ranks == ei$rank_EI), delta = error,
             tolerance = "< 1e-8", cross = TRUE)
    })

    # Read PNG IHDR and pHYs without decoding or modifying the image files.
    png_info <- function(path) {
      connection <- file(path, "rb")
      on.exit(close(connection))
      expected <- as.raw(c(137, 80, 78, 71, 13, 10, 26, 10))
      stopifnot(identical(readBin(connection, "raw", 8L), expected))
      dimensions <- NULL
      density <- NULL
      while (is.null(density)) {
        size <- readBin(connection, "integer", n = 1L,
                        size = 4L, endian = "big")
        type <- readBin(connection, "raw", 4L)
        stopifnot(length(size) == 1L, length(type) == 4L, size >= 0L,
                  seek(connection) + size + 4 <= file.size(path))
        name <- rawToChar(type)
        if (name == "IHDR") {
          stopifnot(size == 13L)
          dimensions <- readBin(connection, "integer",
            n = 2L, size = 4L, endian = "big")
          seek(connection, where = size - 8 + 4, origin = "current")
        } else if (name == "pHYs") {
          stopifnot(size == 9L)
          density <- readBin(connection, "integer", n = 2L,
                             size = 4L, endian = "big")
          stopifnot(identical(readBin(connection, "raw", 1L), as.raw(1L)))
        } else {
          stopifnot(!name %in% c("IDAT", "IEND"))
          seek(connection, where = size + 4, origin = "current")
        }
      }
      stopifnot(length(dimensions) == 2L, length(density) == 2L)
      c(dimensions, density * .0254)
    }
    stems <- c(sprintf("Figura_%02d_%s", seq_along(models), models),
               file.path("Reti_singole", paste0(networks$model, "_",
                        gsub("[^a-zA-Z0-9]+", "_",
                             c("Comune", networks$figure[-1L])))))
    pdf_names <- paste0(stems, ".pdf")
    png_names <- paste0(stems, ".png")
    width <- rep(424L, 16L)
    height <- c(351L, 503L, 504L, 519L, rep(382L, 12L))
    guard("08", "08.files.read",
          "Check the complete 4 + 12 network figure export set", {
      files <- gsub("\\\\", "/", list.files(dirs[["08"]], recursive = TRUE))
      allowed <- c(pdf_names, png_names)
      found <- grep("[.](pdf|png)$", files, value = TRUE, ignore.case = TRUE)
      verify("08.figure.files", "08",
             "Four main and twelve single network figures in both formats",
             "16 PDF and 16 PNG with matching prescribed filenames",
             paste(length(found), "figure files; missing",
                   paste(setdiff(allowed, found), collapse = ", ")),
             setequal(allowed, found))
    })
    guard("08", "08.png.read",
          "Read PNGs with original dimensions and resolution", {
      actual <- t(vapply(file.path(dirs[["08"]], png_names),
                  png_info, numeric(4L)))
      dims <- cbind(floor(width * 600 / 72), floor(height * 600 / 72))
      error <- max(abs(actual[, 3:4] - 600))
      verify("08.figure.png", "08", "PNG dimensions and pHYs density",
             "16 PNGs at the expected raster dimensions and 600 ppi",
             paste(nrow(actual), "readable metadata records"),
             all(actual[, 1:2] == dims) && error < .1, delta = error,
             tolerance = "< 0.1 ppi metadata rounding")
    })
    guard("08", "08.pdf.read", "Read PDF signatures and page geometry", {
      paths <- file.path(dirs[["08"]], pdf_names)
      signatures <- vapply(paths, function(path) {
        identical(readBin(path, "raw", n = 5L), charToRaw("%PDF-"))
      }, logical(1))
      verify("08.figure.pdf.headers", "08", "PDF signatures", "16 PDF headers",
             paste(sum(signatures), "valid PDF signatures"), all(signatures))
      if (requireNamespace("pdftools", quietly = TRUE)) {
        pages <- lapply(paths, pdftools::pdf_pagesize)
        valid <- vapply(seq_along(pages), function(i) {
          m <- pages[[i]]
          nrow(m) == 1L && abs(m$width - width[i]) < 1e-6 &&
            abs(m$height - height[i]) < 1e-6
        }, logical(1))
        verify("08.figure.pdf.geometry", "08", "PDF page count and geometry",
               "16 one-page PDFs with the historical number of points",
               paste(sum(valid),
                     "PDF pages with matching dimensions"), all(valid),
               tolerance = "< 1e-6 points")
      } else {
        record("08.figure.pdf.geometry", "08",
               "PDF page count and geometry", "16 one-page PDFs",
              "Optional pdftools unavailable; only signatures could be checked",
               "NOT_TESTED")
      }
    })
    guard("07", "07.pdf.read", "Read EI profile PDF", {
      path <- out("07", file.path("tutti", "02_DD_EI.pdf"))
      signature <- identical(readBin(path, "raw", n = 5L), charToRaw("%PDF-"))
      verify("07.ei.pdf", "07", "EI profile PDF header",
             "Valid PDF", as.character(signature), signature)
      if (requireNamespace("pdftools", quietly = TRUE)) {
        pages <- pdftools::pdf_length(path)
        verify("07.ei.pdf.pages", "07", "EI plot page count", "Four pages",
               paste(pages, "pages"), pages == 4L)
      } else {
        record("07.ei.pdf.pages", "07", "EI plot page count", "Four pages",
               "Optional pdftools unavailable", "NOT_TESTED")
      }
    })
  })

  ## 12.5 Audit the M3 aggregate, bootstrap ledger and bilateral Wald tests
  # 12.5 Check the validated M3 aggregate, bootstrap and Wald exports.
  local({
    networks <- c("Honest", "FakeGood", "FakeBad")
    items <- paste0("DD", seq_len(12L))
    sizes <- c(281L, 281L, 272L)
    cell_sizes <- c(143L, 147L, 132L, 138L, 134L, 140L)
    endpoints <- utils::combn(items, 2L)
    edge_names <- paste(sub("^DD", "", endpoints[1L, ]),
                        sub("^DD", "", endpoints[2L, ]), sep = "-")
    rds_path <- out("09", "04_Stime_aggregate.rds")
    find_key <- function(x, fields) {
      stopifnot(all(fields %in% names(x)))
      do.call(paste, c(x[fields], sep = " | "))
    }
    align <- function(x, ref, fields) {
      k <- find_key(x, fields)
      r <- find_key(ref, fields)
      idx <- match(k, r)
      stopifnot(length(k) == length(r), !anyDuplicated(k),
                !anyDuplicated(r), !anyNA(idx))
      ref[idx, , drop = FALSE]
    }
    distance <- function(x, y) {
      stopifnot(length(x) == length(y))
      if (!identical(unname(is.na(x)), unname(is.na(y)))) return(Inf)
      present <- !is.na(x)
      if (!all(is.finite(x[present]) & is.finite(y[present]))) return(Inf)
      max(c(0, abs(x[present] - y[present])), na.rm = TRUE)
    }
    clean_text <- function(x) ifelse(is.na(x), "", as.character(x))
    same_columns <- function(x, y) {
      identical(names(x), names(y)) && identical(dim(x), dim(y)) &&
        all(vapply(names(x), function(col) {
          if (is.character(y[[col]])) {
            identical(clean_text(x[[col]]), clean_text(y[[col]]))
          } else identical(x[[col]], y[[col]])
        }, logical(1)))
    }
    compare_table <- function(x, expected, tolerance) {
      stopifnot(identical(names(x), names(expected)),
                identical(dim(x), dim(expected)))
      numeric_cols <- vapply(expected, is.numeric, logical(1))
      deltas <- vapply(names(expected)[numeric_cols], function(col) {
        distance(x[[col]], expected[[col]])
      }, numeric(1L))
      categorical <- same_columns(x[!numeric_cols], expected[!numeric_cols])
      list(ok = categorical && all(deltas < tolerance), max = max(c(0, deltas)))
    }
    # The M3 EI and stability documents each have one page per instruction.
    check_profile_pdf <-
      function(step, filename, check_stability_legend = FALSE) {
      path <- out(step, filename)
      labels <- c("Honest", "Faking good", "Faking bad")
      structure <- tryCatch({
        bytes <- readBin(safe_file(path), "raw", n = file.info(path)$size)
        header <- length(bytes) >= 5L &&
        identical(bytes[seq_len(5L)], charToRaw("%PDF-"))
        trailer <- length(grepRaw("%%EOF",
            tail(bytes, 200L), fixed = TRUE)) > 0L
        if (!header || !trailer)
          stop("Invalid PDF header or trailer.", call. = FALSE)
        basename(path)
      }, error = identity)
      ok <- !inherits(structure, "error")
      verify(paste0(step, ".pdf.structure"), step,
             "Profile PDF header and trailer",
             "Valid PDF signatures",
             if (ok) structure else conditionMessage(structure), ok)
      if (!ok || !requireNamespace("pdftools", quietly = TRUE)) {
        reason <- if (ok) "Optional pdftools unavailable" else
          "PDF unavailable or invalid"
        record(paste0(step, ".pdf.page"), step,
               "Profile PDF page count", "Three PDF pages",
               reason, "NOT_TESTED")
        record(paste0(step, ".pdf.order"), step,
               "Profile PDF page order", fmt(labels),
               reason, "NOT_TESTED")
        if (check_stability_legend)
          record("10.pdf.legend", "10", "Stability PDF CS legend",
          "Three readable legends", reason, "NOT_TESTED")
        return(invisible(NULL))
      }
      n_pages <- tryCatch(pdftools::pdf_length(path), error = identity)
      parsed <- !inherits(n_pages, "error")
      observed <- if (parsed)
        sprintf("%d page(s)", n_pages) else conditionMessage(n_pages)
      count_ok <- parsed && identical(as.integer(n_pages), 3L)
      verify(paste0(step, ".pdf.page"), step,
             "Profile PDF page count", "Three PDF pages",
             observed, count_ok)
      if (!count_ok) {
        record(paste0(step, ".pdf.order"), step,
               "Profile PDF page order", fmt(labels),
               observed, if (parsed) "FAIL" else "NOT_TESTED")
        if (check_stability_legend)
          record("10.pdf.legend", "10", "Stability PDF CS legend",
          "Three readable legends", observed, "NOT_TESTED")
        return(invisible(NULL))
      }
      guard(step, paste0(step, ".pdf.order"), "Profile PDF page order", {
        # Condition titles are not printed.
        # The stable profile colors identify them.
        colors <- grDevices::col2rgb(c("#0072B2", "#D55E00", "#008660"))
        page_colors <- vapply(seq_len(n_pages), function(i) {
          raster <- pdftools::pdf_render_page(path, page = i, dpi = 72)
          rgb <- matrix(as.integer(raster),
                        nrow = dim(raster)[1L])[1:3, , drop = FALSE]
          detected <- apply(colors, 2L, function(color)
                            any(colSums(rgb == color) == 3L))
          if (sum(detected) == 1L) labels[detected] else "unidentified profile"
        }, character(1))
        verify(paste0(step, ".pdf.order"), step,
               "Profile PDF page order by profile color",
               fmt(labels), fmt(page_colors), identical(page_colors, labels))
      })
      if (check_stability_legend)
        guard("10", "10.pdf.legend", "Stability PDF CS legend", {
        coefficients <- read_csv(out("10", "03_CS_EI.csv"))
        stopifnot(identical(coefficients$rete, networks),
                  all(is.finite(coefficients$CS)))
        legend <- paste0("ExpectedInfluenceCS(.70)=",
                         sub("^0", "", formatC(coefficients$CS,
          format = "f", digits = 3, decimal.mark = ".")))
        observed <- vapply(strsplit(pdftools::pdf_text(path),
            "\n", fixed = TRUE), function(lines) {
          candidate <-
            grep("^Expected Influence[[:blank:]]+CS[(]\\.70[)][[:blank:]]*=",
                             trimws(lines), value = TRUE)
          if (length(candidate) == 1L) gsub("[[:blank:]]",
            "", candidate) else "legend missing or ambiguous"
        }, character(1))
        verify("10.pdf.legend", "10",
               "Stability PDF CS legend and expected-influence labels",
               fmt(legend), fmt(observed), identical(observed, legend))
      })
    }
    with_references <- function(step, id, description, paths, expression) {
      if (!all(file.exists(paths))) {
        record(id, step, description, "Archived reference files",
               paste(basename(paths[!file.exists(paths)]), collapse = ", "),
               "NOT_TESTED",
               detail = "At least one archived reference is unavailable.")
      } else guard(step, paste0(id, ".read"), description, expression)
    }

    # 12.5.1 Reconstruct each signed EI from the ordered edge incidence.
    guard("09", "09.aggregate.read",
          "Step 09 aggregate structure and numerical integrity", {
      s <- readRDS(rds_path)
      stopifnot(identical(names(s), c("ei", "pesi", "V", "A")))
      e <- s$ei
      p <- s$pesi
      edge_columns <- c("rete", "item1", "item2", "id", "peso", "se_MLR")
      ei_columns <- c("rete", "n", "item", "EI", "rango")
      stopifnot(identical(names(p), edge_columns),
                identical(names(e), ei_columns),
                all(vapply(p[c("id", "peso", "se_MLR")],
                           is.numeric, logical(1))),
                all(vapply(e[c("n", "EI", "rango")], is.numeric, logical(1))))
      ordered <- identical(p$rete, rep(networks, each = 66L)) &&
        identical(p$item1, rep(endpoints[1L, ], 3L)) &&
        identical(p$item2, rep(endpoints[2L, ], 3L)) &&
        all(is.finite(p$id) & p$id > 0 & p$id == floor(p$id)) &&
        length(unique(p$id)) == 198L && !is.unsorted(p$id, strictly = TRUE) &&
        identical(e$rete, rep(networks, each = 12L)) &&
        identical(e$item, rep(items, 3L)) && all(e$n == rep(sizes, each = 12L))
      verify("09.aggregate.order", "09", "Network, edge ID and item order",
             "3 ordered networks, 66 edges and 12 items each; n = 281/281/272",
             sprintf("%d edges, %d unique IDs, %d EI",
                     nrow(p), length(unique(p$id)), nrow(e)),
             ordered && all(is.finite(p$peso) & abs(p$peso) < 1) &&
             all(is.finite(e$EI)))
      V <- s$V
      stopifnot(identical(dim(V), c(198L, 198L)), all(is.finite(V)))
      eig <- min(eigen(V, symmetric = TRUE, only.values = TRUE)$values)
      symmetry <- max(abs(V - t(V)))
      ids <- as.character(p$id)
      verify("09.covariance", "09",
             "RDS covariance axes, symmetry and definiteness",
             base::paste0(
               "198 x 198, ordered parameter IDs on both axes, symmetry and ",
               "positive eigenvalues"
             ),
             sprintf("min eigenvalue=%.12g; maximum asymmetry=%.12g",
                     eig, symmetry),
             identical(dimnames(V), list(ids, ids)) &&
               isSymmetric(V, tol = 1e-10) && eig > 0,
             delta = symmetry,
             tolerance = "isSymmetric tol 1e-10; eigenvalues > 0")
      se_diff <- distance(sqrt(diag(V)), p$se_MLR)
      verify("09.covariance.se", "09",
             "Robust standard errors reconstructed from V",
             "sqrt(diag(V)) equal to the 198 recorded SEs",
             sprintf("%.12g", se_diff),
             se_diff < 1e-7 && all(p$se_MLR > 0),
             delta = se_diff, tolerance = "< 1e-7")
      reconstructed <- t(vapply(seq_len(nrow(e)), function(i) {
        as.numeric(p$rete == e$rete[i] &
                   (p$item1 == e$item[i] | p$item2 == e$item[i]))
      }, numeric(nrow(p))))
      A <- s$A
      stopifnot(identical(dim(A), c(36L, 198L)))
      direct <- vapply(seq_len(nrow(e)), function(i) {
        sum(p$peso[p$rete == e$rete[i] &
                   (p$item1 == e$item[i] | p$item2 == e$item[i])])
      }, numeric(1L))
      discrepancies <- c(signed_sum = distance(direct, e$EI),
                         incidence = distance(drop(A %*% p$peso), e$EI))
      discrepancy <- max(discrepancies)
      rank_ok <- all(unlist(lapply(networks, function(network) {
        j <- e$rete == network
        rank(-e$EI[j], ties.method = "min") == e$rango[j]
      })))
      verify("09.ei.incidence", "09",
             "Incidence, one-step EI and within-network ranks",
             "36 x 198 A, 11 edges per item, 2 endpoints and EI = signed A w",
             sprintf("Signed sum gap %.12g; matrix gap %.12g; ranks %s",
                     discrepancies[1L],
                     discrepancies[2L], if (rank_ok) "match" else "differ"),
             all(A == reconstructed) &&
             all(rowSums(A) == 11) && all(colSums(A) == 2) &&
               discrepancy < 1e-9 && rank_ok,
             delta = discrepancy, tolerance = "< 1e-9")
      z <- unlist(lapply(networks, function(network) {
        x <- e$EI[e$rete == network]
        (x - mean(x)) / stats::sd(x)
      }))
      independent <- unlist(lapply(networks, function(network) {
        as.numeric(scale(e$EI[e$rete == network]))
      }))
      standardized <- split(z, rep(networks, each = 12L))
      dz <- max(abs(z - independent))
      errors <- vapply(standardized, function(x)
                       max(abs(mean(x)), abs(stats::sd(x) - 1)), numeric(1))
      verify("09.ei.z", "09",
             "Within-network z scores used for thesis Figures 5–7",
             base::paste0(
               "36 raw EI standardized with sample SD ",
               "and mean 0, SD 1 per network"
             ),
             sprintf("Maximum standardization error %.12g", max(c(dz, errors))),
             max(c(dz, errors)) < 1e-10,
             delta = max(c(dz, errors)), tolerance = "< 1e-10")
    })

    guard("09", "09.csv.read", "Step 09 CSV and RDS alignment", {
      s <- readRDS(rds_path)
      p <- compare_table(read_csv(out("09", "02_Pesi_M3.csv")), s$pesi, 1e-10)
      e <- compare_table(read_csv(out("09", "01_EI_M3.csv")), s$ei, 1e-10)
      verify("09.csv.rds", "09",
             "198 edge estimates/SEs and 36 EI exported in RDS order",
             "Identical keys, ranks and estimates within CSV precision",
             sprintf("Maximum abs gap %.12g", max(p$max, e$max)),
             p$ok && e$ok, delta = max(p$max, e$max), tolerance = "< 1e-10")
    })

    guard("09", "09.step07.read",
          "Step 09 agreement with Step 07 M3 and Step 05 errors", {
      s <- readRDS(rds_path)
      f <- read_csv(out("07", file.path("tutti", "01_DD_EI.csv")))
      f <- f[f$model == "M3", ]
      names(f)[names(f) == "network"] <- "rete"
      f <- align(s$ei, f, c("rete", "item"))
      d <- distance(s$ei$EI, f$EI)
      verify("09.step07.ei", "09", "M3 EI, rank and group n match Step 07",
             "36 matches in both steps", sprintf("Max EI gap %.12g", d),
             d < 1e-9 && all(s$ei$n == f$n) && all(s$ei$rango == f$rank_EI),
             delta = d, tolerance = "< 1e-9", cross = TRUE)
      omega <- read_csv(out("05", "03_Omega.csv"))
      omega <- omega[omega$model == "M3", ]
      err <- vapply(c("Self_", "Other_"), function(cell) {
        q <- omega[startsWith(omega$cell, cell), ]
        q$rete <- sub(paste0("^", cell), "", q$cell)
        q <- align(s$pesi, q, c("rete", "item1", "item2"))
        max(distance(s$pesi$peso, q$weight), distance(s$pesi$se_MLR, q$se_MLR))
      }, numeric(1))
      verify("09.step05.edges", "09",
             "M3 weights and robust SEs match all six cells of Step 05",
             base::paste0(
               "Each instructed network equals both ",
               "its Self and Other edge values"
             ),
             sprintf("Maximum abs gap %.12g", max(err)),
             max(err) < 1e-8, delta = max(err),
             tolerance = "< 1e-8", cross = TRUE)
    })

    # Use the local comparison report and recheck
    # each available historical source.
    legacy <- file.path(root, "Replica", "Results_Dark_Triad")
    legacy_omega <- file.path(legacy, "Step04_DD_Psychonetrics", "03_Omega.csv")
    legacy_ei <- file.path(legacy, "Step05_DD_Expected_Influence",
                           "tutti", "01_DD_EI.csv")
    legacy_rds <- file.path(root, "Replica", "RQ3", "Step07",
                            "04_Stime_aggregate.rds")
    report_path <- out("09", "03_Confronto_replica.csv")
    measures <- c("omega", "se_MLR", "EI")
    limit <- 1e-4
    measure_ids <- paste0("09.replica.", measures)
    gap_text <- function(x) if (is.na(x)) "NA" else sprintf("%.17g", x)
    compare_report <- tryCatch({
      x <- utils::read.csv(safe_file(report_path), colClasses = "character",
                           na.strings = character(),
                           fill = FALSE, row.names = NULL,
                           check.names = FALSE, fileEncoding = "UTF-8")
      if (!identical(names(x), c("controllo", "max_diff_assoluta")) ||
          nrow(x) != 3L ||
          anyDuplicated(x$controllo) || !setequal(x$controllo, measures)) {
        stop(base::paste0(
          "Expected exactly one row for omega, ",
          "se_MLR and EI in the two-column CSV."
        ),
             call. = FALSE)
      }
      value <- x$max_diff_assoluta[match(measures, x$controllo)]
      unavailable <- !is.na(value) & value == "NA"
      delta <- suppressWarnings(as.numeric(value))
      invalid <- !unavailable & (!is.finite(delta) | delta < 0)
      if (any(invalid)) {
        stop(
          "Expected a finite nonnegative number or the explicit token NA for ",
             paste(paste0(measures[invalid], " = ",
                          encodeString(value[invalid], quote = '"')),
                   collapse = ", "), call. = FALSE)
      }
      setNames(delta, measures)
    }, error = identity)
    report_valid <- !inherits(compare_report, "error")
    verify("09.replica.report", "09", "Required local Step 09 comparison CSV",
           base::paste0(
             "Two columns, three unique keys and finite nonnegative ",
             "differences or explicit NA"
           ),
           if (report_valid) "Valid CSV for omega, se_MLR and EI" else
             conditionMessage(compare_report),
           report_valid, detail = rel(report_path))

    archived <- setNames(rep(NA_real_, length(measures)), measures)
    observation <- setNames(rep("", length(measures)), measures)
    archive_error <- observation
    reference_exists <- function(path) file.exists(path) || is_link(path)
    if (reference_exists(legacy_omega)) {
      historical_weights <- tryCatch({
        s <- readRDS(safe_file(rds_path))
        ref <- read_csv(legacy_omega)
        cols <- c("model", "cell", "item1", "item2", "weight", "se_MLR")
        stopifnot(all(cols %in% names(ref)), !anyDuplicated(names(ref)),
                  !anyNA(ref[c("model", "cell")]))
        ref <- ref[ref$model == "M3" & startsWith(ref$cell, "Self_"), ]
        first <- match(ref$item1, items)
        second <- match(ref$item2, items)
        stopifnot(!anyNA(first), !anyNA(second), all(first != second),
                  is.numeric(ref$weight), all(is.finite(ref$weight)),
                  is.numeric(ref$se_MLR),
                  all(is.finite(ref$se_MLR) & ref$se_MLR > 0))
        ref$item1 <- items[pmin(first, second)]
        ref$item2 <- items[pmax(first, second)]
        ref$rete <- sub("^Self_", "", ref$cell)
        ref <- align(s$pesi, ref, c("rete", "item1", "item2"))
        d <- c(omega = distance(s$pesi$peso, ref$weight),
               se_MLR = distance(s$pesi$se_MLR, ref$se_MLR))
        stopifnot(all(is.finite(d)))
        d
      }, error = identity)
      if (inherits(historical_weights, "error")) {
        archive_error[c("omega", "se_MLR")] <- paste(rel(legacy_omega),
                    conditionMessage(historical_weights))
      } else archived[names(historical_weights)] <- historical_weights
    }
    if (reference_exists(legacy_ei)) {
      historical_ei <- tryCatch({
        s <- readRDS(safe_file(rds_path))
        ref <- read_csv(legacy_ei)
        cols <- c("model", "network", "item", "n", "EI", "rank_EI")
        stopifnot(all(cols %in% names(ref)),
                  !anyDuplicated(names(ref)), !anyNA(ref$model))
        ref <- ref[ref$model == "M3", ]
        names(ref)[names(ref) == "network"] <- "rete"
        ref <- align(s$ei, ref, c("rete", "item"))
        stopifnot(is.numeric(ref$EI), all(is.finite(ref$EI)),
                  all(is.finite(s$ei$EI)))
        delta <- abs(s$ei$EI - ref$EI)
        loc <- which.max(delta)
        list(delta = delta[loc],
             location = sprintf("%s / %s %.15g (Mac) vs %.15g (archive)",
                  s$ei$rete[loc], s$ei$item[loc], s$ei$EI[loc], ref$EI[loc]),
             ranks = all(s$ei$n == ref$n & s$ei$rango == ref$rank_EI))
      }, error = identity)
      if (inherits(historical_ei, "error")) {
        archive_error["EI"] <- paste(rel(legacy_ei),
          conditionMessage(historical_ei))
      } else {
        archived["EI"] <- historical_ei$delta
        observation["EI"] <- paste("Recomputed archive maximum at",
          historical_ei$location)
        verify("09.replica.ranks", "09",
               "Historical EI benchmark ranks and sample sizes",
               "36 item and network keys have the same n and ranks",
               if (isTRUE(historical_ei$ranks))
                 "All n and ranks match" else "n or ranks differ",
               historical_ei$ranks, required = FALSE)
      }
    }
    if (!"09.replica.ranks" %in% names(ledger$rows)) {
      record("09.replica.ranks", "09",
             "Historical EI benchmark ranks and sample sizes",
             "Archived EI CSV with 36 M3 values",
             if (nzchar(archive_error["EI"]))
               archive_error["EI"] else rel(legacy_ei),
             if (nzchar(archive_error["EI"]))
               "FAIL" else "NOT_TESTED", required = FALSE)
    }

    # Preserve failures from either source.
    # Missing archives never erase a result in the local CSV.
    local_delta <- if (report_valid)
      compare_report else setNames(rep(NA_real_, 3L), measures)
    for (i in seq_along(measures)) {
      key <- measures[i]
      values <- c(local_delta[[key]], archived[[key]])
      evidence <- values[!is.na(values)]
      delta <- if (length(evidence)) max(evidence) else NA_real_
      status <- if (nzchar(archive_error[[key]]) ||
        any(evidence >= limit)) "FAIL"
        else if (length(evidence)) "PASS" else "NOT_TESTED"
      csv_note <- if (report_valid) paste("CSV", gap_text(local_delta[[key]]))
        else "CSV invalid or unavailable"
      archive_note <- if (nzchar(archive_error[[key]]))
        archive_error[[key]] else
        if (is.na(archived[[key]])) "archive unavailable" else
          paste("archive", gap_text(archived[[key]]))
      record(measure_ids[i], "09",
             paste("Historical Step 09 difference for", key),
             "Maximum absolute difference strictly below 1e-4",
             paste(csv_note, archive_note, sep = " / "), status,
             delta = delta, tolerance = "< 1e-4",
             detail = observation[[key]], required = FALSE)
    }

    measured <- names(archived)[!is.na(archived)]
    if (report_valid && length(measured)) {
      recomputed <- archived[measured]
      recorded <- local_delta[measured]
      differences <- abs(recomputed - recorded)
      # write.csv emits numeric columns at up to 15 significant decimal digits.
      # Permit only that rounding and the binary
      # conversion of the printed decimal.
      rounding <- 0.5 * 10^(floor(log10(recomputed)) - 14) +
        2 * .Machine$double.eps * recomputed
      consistent <- !is.na(recorded) & differences <= rounding
      describe <- vapply(measured, function(key) {
        paste0(key, ": CSV ", gap_text(recorded[[key]]), " / archive ",
               gap_text(recomputed[[key]]))
      }, character(1))
      verify("09.replica.coherence", "09",
             "Available archived comparisons reproduce the local CSV",
             "Same maxima within CSV writing precision",
             fmt(describe), all(consistent),
             delta = if (anyNA(differences)) NA_real_ else max(differences),
             tolerance =
               "half a unit at 15 significant digits plus decimal conversion",
             detail = if (all(consistent)) "" else paste("Discordant measures:",
               fmt(names(consistent)[!consistent])))
    } else {
      record("09.replica.coherence", "09",
             "Available archived comparisons reproduce the local CSV",
             "Valid local CSV and at least one usable archive CSV",
             if (report_valid) "No usable archive CSV" else
               "Missing or invalid local CSV",
             "NOT_TESTED", required = FALSE)
    }

    if (!reference_exists(legacy_rds)) {
      record("09.replica.rds", "09", "Independent historical RDS cross-check",
             "Optional historical RDS aggregate",
             rel(legacy_rds), "NOT_TESTED", required = FALSE)
    } else guard("09", "09.replica.rds",
    "Independent historical RDS cross-check", {
      s <- readRDS(safe_file(rds_path))
      a <- readRDS(safe_file(legacy_rds))
      ap <- align(s$pesi, a$pesi, c("rete", "item1", "item2"))
      ae <- align(s$ei, a$ei, c("rete", "item"))
      residual <- distance(drop(s$A %*% (s$pesi$peso - ap$peso)),
                           s$ei$EI - ae$EI)
      vdelta <- distance(as.numeric(s$V), as.numeric(a$V))
      verify("09.replica.rds", "09", "Independent historical RDS cross-check",
             base::paste0(
               "Same n, item ranks and IDs; signed edge ",
               "differences explain EI differences"
             ),
             sprintf(
               "Incident-weight residual %.12g; robust V max difference %.12g",
                     residual, vdelta),
             all(s$ei$n == ae$n & s$ei$rango == ae$rango) &&
             identical(s$pesi$id, ap$id) &&
               residual < 1e-9 && is.finite(vdelta),
             delta = residual, tolerance = "< 1e-9", required = FALSE)
    })

    check_profile_pdf("09", "05_EI_M3.pdf")
    fitted <- get0("dd_ggm_results", envir = workspace,
                   inherits = FALSE)$models$M3
    if (is.null(fitted) || !requireNamespace("psychonetrics", quietly = TRUE)) {
      record("09.robust.provenance", "09",
             "Recalculate the MLR sandwich from the live M3 fit",
             "Fitted parameter information and casewise score matrices",
             "Only the validated aggregated V and robust SEs are available",
             "NOT_TESTED",
             detail = base::paste0(
               "Symmetry, positive definiteness, SEs and ",
               "EI are tested using the aggregate."
             ),
             required = FALSE)
    } else guard("09", "09.robust.provenance",
    "Recalculate the MLR sandwich from the live M3 fit", {
      s <- readRDS(safe_file(rds_path))
      stopifnot(isTRUE(fitted@computed), isTRUE(fitted@optim$convergence == 0L),
                isTRUE(fitted@fitmeasures$npar == 342L),
                identical(fitted@robust$label, "MLR"),
                identical(fitted@robust$se, "robust.huber.white"))
      sandwich <- get0("getVCOV_robust",
                       envir = asNamespace("psychonetrics"), inherits = FALSE)
      if (is.function(sandwich)) {
        robust <- sandwich(fitted, information = "observed")
        stopifnot(identical(dim(robust), c(342L, 342L)), all(is.finite(robust)))
        recovered <- robust[s$pesi$id, s$pesi$id, drop = FALSE]
        discrepancy <- distance((recovered + t(recovered)) / 2, s$V)
        verify("09.robust.provenance", "09",
               "Recalculate the MLR sandwich from the live M3 fit",
               "Huber–White sandwich subset aligned by the 198 parameter IDs",
               sprintf("Maximum abs gap %.12g", discrepancy),
               discrepancy < 1e-8,
               delta = discrepancy, tolerance = "< 1e-8",
               required = FALSE, cross = TRUE)
      } else record("09.robust.provenance", "09",
      "Recalculate the MLR sandwich from the live M3 fit",
                   "Huber–White helper available",
                   "Installed psychonetrics has no robust helper",
                   "NOT_TESTED", required = FALSE)
    })

    # 12.5.2 Summarize the 2,000 logged bootstrap attempts without resampling.
    quotas <- c(.05, .10, .15, .20, .25, .30, .40, .50, .60, .75)
    log_names <- c("id", "replica", "seed", "drop_nominale", "drop_totale",
                   networks, "valida", "errore", "avvisi")
    # Audit the sealed Step 10 ledger without replaying the bootstrap.
    bootstrap_dir <- out("10", "Ripresa")
    configuration <- file.path(bootstrap_dir, "configurazione.rds")
    block_paths <- file.path(bootstrap_dir,
                             sprintf("blocco_%05d.rds", seq_len(80L)))
    checkpoint_files <- c(configuration, block_paths)
    boot_id <- seq_len(2000L)
    schedule <- data.frame(id = boot_id, replica = (boot_id - 1L) %% 200L + 1L,
                           seed = 40700L + boot_id,
                           drop_nominale = rep(quotas, each = 200L))
    schedule$drop_totale <- vapply(schedule$drop_nominale, function(q) {
      1 - sum(as.integer(round((1 - q) * cell_sizes))) / sum(cell_sizes)
    }, numeric(1L))
    present <- if (is_link(bootstrap_dir))
      rep(FALSE, length(checkpoint_files)) else
      usable(checkpoint_files)
    unexpected <- setdiff(list.files(bootstrap_dir,
        pattern = "^blocco_.*[.]rds$"),
                          basename(block_paths))
    verify("10.checkpoint.inventory", "10", "Bootstrap checkpoint inventory",
           base::paste0(
             "A regular configuration and 80 ",
             "distinct scheduled blocks in Ripresa"
           ),
           sprintf("%d/81 readable files; %d unexpected blocks",
                   sum(present), length(unexpected)),
           all(present) && !length(unexpected),
           detail = fmt(c(basename(checkpoint_files[!present]),
                                                              unexpected)))
    fingerprint <- function(x)
      unname(tools::sha256sum(bytes = serialize(x, NULL, version = 3L)))
    unseal <- function(file, provenance = NULL) {
      e <- tryCatch(readRDS(safe_file(file)), error = function(e) {
        stop("Could not read ", basename(file), ": ",
             conditionMessage(e), call. = FALSE)
      })
      if (is.null(provenance) && is.list(e) && "script" %in% names(e)) {
        stop(base::paste0(
          "Historical, unsealed configuration has no independently ",
          "verifiable integrity."
        ),
             call. = FALSE)
      }
      if (!is.list(e) || !identical(names(e), c("payload", "sha256")) ||
          !identical(e$sha256, fingerprint(list(provenance, e$payload)))) {
        stop("Integrity verification failed for ",
             basename(file), ".", call. = FALSE)
      }
      e$payload
    }
    # Read the relevant top-level definitions as syntax.
    # Nothing runs from Step 10.
    bootstrap_source <- function() {
      source <- parse(safe_file(scripts[["10"]]),
        encoding = "UTF-8", keep.source = FALSE)
      if (length(source) != 1L || !is.call(source[[1L]]) ||
          !identical(source[[1L]][[1L]], as.name("local"))) {
        stop(
          "Expected a single local block defining the Step 10 worker kernel.",
             call. = FALSE)
      }
      definitions <- Filter(function(x)
                            is.call(x) && identical(x[[1L]], as.name("<-")) &&
        length(x) == 3L && is.symbol(x[[2L]]), as.list(source[[1L]][[2L]])[-1L])
      names(definitions) <- vapply(definitions, function(x)
        as.character(x[[2L]]), character(1))
      if (anyDuplicated(names(definitions)))
        stop("Duplicate Step 10 definitions.", call. = FALSE)
      lapply(definitions, `[[`, 3L)
    }
    expected_kernel <- function(definitions) {
      inspect <- function(f) parse(text = deparse(f, control = "keepInteger"),
                                   keep.source = FALSE)[[1L]]
      functions <- c("rq_check", "rq_omega", "rq_stima",
                     "rq_valida", "rq_cor_profili", "rq_caso")
      normalized <- lapply(definitions[functions], function(definition) {
        stopifnot(is.call(definition),
                  identical(definition[[1L]], as.name("function")))
        # Evaluating a declared function creates a
        # closure without running its body or defaults.
        inspect(eval(definition, envir = baseenv()))
      })
      kernel <- c(list(rq_items = items, rq_reti = networks,
                       rq_celle = cells, rq_n = cell_sizes,
                       rq_blocchi = rep(seq_along(networks), 2L)),
                  normalized, list(setNames = inspect(stats::setNames)))
      fingerprint(kernel[sort(names(kernel))])
    }
    # Accept only the exact former v1 ID from a verified checkpoint.
    # Preserve its provenance so resumed blocks use the original configuration.
    legacy_algorithm <- function(id) {
      if (!is.character(id) || length(id) != 1L || is.na(id) ||
          !is.null(attributes(id))) return(FALSE)
      digest <- unname(tools::sha256sum(bytes = charToRaw(id)))
      identical(digest,
        "980efd0f07b551defbbe411ea6724508dc03ae9af96e60d23faf76f2ccbf3505")
    }
    config <- tryCatch({
      if (!present[1L]) stop("Configuration unavailable: ",
                             rel(configuration), call. = FALSE)
      unseal(configuration)
    }, error = identity)
    configured <- !inherits(config, "error") && is.list(config)
    got_config <- if (!configured) {
      list(ok = FALSE, detail = if (inherits(config, "error"))
           conditionMessage(config) else
        "Invalid configuration payload.")
    } else tryCatch({
      environment <-
        readRDS(safe_file(out("00", "1.Step00_Computational_Environment.rds")))
      versions <- environment$required_package_versions
      library_version <- versions$version[versions$package == "psychonetrics"]
      stopifnot(length(library_version) == 1L)
      expected <- list(algorithm = "darktriad.m3.case-dropping.v1",
        kernel = expected_kernel(bootstrap_source()),
        data = sha(safe_file(original)),
        step09 = sha(safe_file(rds_path)), R = environment$r_version,
        platform = environment$platform, psychonetrics = library_version,
        seed = 40700L, rng = c("L'Ecuyer-CMRG", "Inversion", "Rejection"),
        attempts = 200L,
        drops = quotas, block_size = 25L, schedule = fingerprint(schedule))
      if (legacy_algorithm(config[["algorithm"]])) {
        expected$algorithm <- config[["algorithm"]]
      }
      fields <- names(expected)
      matching <- vapply(fields, function(name) identical(config[[name]],
                         expected[[name]]), logical(1))
      changed <- c(if (!identical(names(config), fields))
                   "configuration fields/order", fields[!matching])
      list(ok = !length(changed), detail = if (length(changed))
        paste("Mismatched fields:", fmt(changed)) else
          paste("Step 09 SHA-256", config$step09))
    }, error = function(e) list(ok = FALSE, detail = conditionMessage(e)))
    verify("10.checkpoint.configuration", "10",
           "Bootstrap configuration and Step 09 provenance",
           base::paste0(
             "Valid seal, current CSV and Step 09 RDS SHA-256, runtime, exact ",
             "schedule and worker kernel"
           ),
           got_config$detail, got_config$ok, cross = TRUE)
    block_data <- NULL
    if (configured) {
      provenance <- fingerprint(config)
      verified <- lapply(block_paths[present[-1L]], function(path) {
        tryCatch(unseal(path, provenance), error = identity)
      })
      broken <- vapply(verified, inherits, logical(1), "error")
      if (any(broken)) {
        record("10.checkpoint.integrity", "10",
               "Bootstrap block integrity and configuration binding",
               "80 valid seals against the bootstrap configuration",
               fmt(vapply(verified[broken], conditionMessage,
                          character(1))), "FAIL")
      } else if (length(verified) != length(block_paths)) {
        record("10.checkpoint.integrity", "10",
               "Bootstrap block integrity and configuration binding",
               "80 valid seals against the bootstrap configuration",
               sprintf("%d present blocks authenticated; inventory incomplete",
                       length(verified)),
               "NOT_TESTED")
      } else {
        record("10.checkpoint.integrity", "10",
               "Bootstrap block integrity and configuration binding",
               "80 valid seals against the bootstrap configuration",
               "80 seals verified", "PASS")
        block_data <- verified
      }
    } else {
      record("10.checkpoint.integrity", "10",
             "Bootstrap block integrity and configuration binding",
             "80 valid seals against a readable bootstrap configuration",
             "Configuration not authenticated", "NOT_TESTED")
    }
    journal <- NULL
    if (!is.null(block_data)) {
      valid_block <- function(x, block) {
        ix <- (block - 1L) * 25L + seq_len(25L)
        if (!is.data.frame(x) || !identical(dim(x), c(25L, 11L)) ||
            !identical(names(x), log_names) ||
            !all(vapply(names(schedule), function(n)
                        identical(x[[n]], schedule[[n]][ix]),
                        logical(1))) ||
            !is.logical(x$valida) || anyNA(x$valida) ||
            !is.character(x$errore) || anyNA(x$errore) ||
            !is.character(x$avvisi) || anyNA(x$avvisi) ||
            !all(vapply(x[networks], is.double, logical(1)))) return(FALSE)
        values <- as.matrix(x[networks])
        valid <- values[x$valida, , drop = FALSE]
        invalid <- values[!x$valida, , drop = FALSE]
        all(is.finite(valid) & abs(valid) <= 1) &&
        all(is.na(invalid) & !is.nan(invalid)) &&
          identical(nzchar(x$errore), !x$valida)
      }
      block_ok <- vapply(seq_along(block_data), function(i)
                         valid_block(block_data[[i]], i), logical(1))
      verify("10.checkpoint.journal", "10",
             "Bootstrap checkpoint journal and schedule",
             base::paste0(
               "Each sealed block has its exact 25 IDs, quotas, seeds and ",
               "valid row schema"
             ),
             if (all(block_ok))
               "2,000 scheduled rows with valid outcome and warning fields"
             else paste("Invalid blocks:",
                        fmt(basename(block_paths[!block_ok]))), all(block_ok))
      if (all(block_ok)) journal <- do.call(rbind, block_data)
    } else {
      record("10.checkpoint.journal", "10",
             "Bootstrap checkpoint journal and schedule",
             "2,000 verified rows",
             "Complete authenticated blocks unavailable", "NOT_TESTED")
    }
    if (!is.null(journal)) guard("10", "10.checkpoint.csv",
      "Checkpoint journal compared with delivered CSV", {
      log <- read_csv(out("10", "01_Repliche.csv"))
      stopifnot(identical(names(log), log_names),
                identical(dim(log), c(2000L, 11L)))
      numeric <- names(journal)[vapply(journal, is.numeric, logical(1))]
      compare_numeric <- function(x, y) {
        if (!is.numeric(x) || !identical(is.na(x), is.na(y)))
          return(c(ok = 0, delta = Inf))
        present <- !is.na(x)
        x <- x[present]
        y <- y[present]
        error <- abs(x - y)
        rounding <- 0.5 * 10^(floor(log10(abs(y))) - 14) +
        2 * .Machine$double.eps * abs(y)
        c(ok = all(is.finite(x) & error <= rounding), delta = max(c(0, error)))
      }
      metric <- vapply(numeric, function(n)
                       compare_numeric(log[[n]], journal[[n]]), numeric(2L))
      text <- setdiff(log_names, numeric)
      same <- vapply(text, function(n)
                     identical(clean_text(log[[n]]), clean_text(journal[[n]])),
                     logical(1))
      different <- c(numeric[!as.logical(metric["ok", ])], text[!same])
      delta <- max(metric["delta", ])
      verify("10.checkpoint.csv", "10",
             "Checkpoint journal compared with delivered CSV",
             base::paste0(
               "Same IDs, seeds, quotas, validity, errors, warnings and ",
               "correlations within CSV precision"
             ),
             if (length(different))
               paste("Discordant columns:", fmt(different)) else
               sprintf("2,000 rows; largest numeric gap %.12g", delta),
               !length(different),
             delta = delta, tolerance =
               "half a unit at 15 significant digits plus decimal conversion")
    }) else {
      record("10.checkpoint.csv", "10",
             "Checkpoint journal compared with delivered CSV",
             "Authenticated checkpoint journal and local CSV",
             "Journal unavailable", "NOT_TESTED")
    }
    guard("10", "10.replicates.read", "Bootstrap attempt ledger", {
      x <- read_csv(out("10", "01_Repliche.csv"))
      stopifnot(identical(names(x), log_names),
                identical(dim(x), c(2000L, 11L)))
      q <- rep(quotas, each = 200L)
      kept <- vapply(quotas, function(q)
                     sum(round((1 - q) * cell_sizes)), numeric(1))
      overall <- rep(1 - kept / sum(cell_sizes), each = 200L)
      d <- distance(x$drop_totale, overall)
      verify("10.replicates.design", "10",
             "Bootstrap attempt IDs, seeds and planned removal",
             base::paste0(
               "IDs 1–2,000, seed 40700 + ID, 200 attempts per quota and ",
               "rounded six-cell totals"
             ),
             sprintf("n=%d; seeds %d–%d; largest effective drop gap %.12g",
                     nrow(x), min(x$seed), max(x$seed), d),
             identical(x$id, seq_len(2000L)) &&
             identical(x$seed, 40700L + seq_len(2000L)) &&
               identical(x$replica, rep(seq_len(200L), 10L)) &&
               all(x$drop_nominale == q) &&
               d < 1e-9,
             delta = d, tolerance = "< 1e-9 for effective quota")
      valid <- x$valida
      r <- as.matrix(x[networks])
      reason <- clean_text(x$errore)
      verify("10.replicates.validity", "10",
             "Valid and failed attempts with correlation range",
             base::paste0(
               "Triplette valide complete in [-1,1]; triplette fallite ",
               "mancanti con diagnostica"
             ),
             sprintf("%d valid, %d failed", sum(valid), sum(!valid)),
             is.logical(valid) && !anyNA(valid) &&
               identical(valid, stats::complete.cases(r)) &&
               all(is.finite(r[valid, , drop = FALSE]) &
                   abs(r[valid, , drop = FALSE]) <= 1) &&
               all(is.na(r[!valid, , drop = FALSE])) &&
               all(!nzchar(reason[valid])) && all(nzchar(reason[!valid])))
    })

    record("10.case.membership", "10",
           "Case identities and actual within-cell bootstrap selection",
           "Sampled case identifiers and replicate EI profiles",
           base::paste0(
             "The ledger contains seeds, effective quotas and resulting ",
             "correlations only"
           ),
           "NOT_TESTED", required = TRUE,
           detail = base::paste0(
             "Six-cell planned counts are reconstructed; actual within-cell ",
             "case membership and per-replicate correlations cannot be ",
             "recomputed without replaying the bootstrap."
           ))
    guard("10", "10.curves.read", "Bootstrap stability and CS re-aggregation", {
      delivered <- read_csv(out("10", "01_Repliche.csv"))
      use_checkpoint <- got_config$ok && !is.null(journal)
      x <- if (use_checkpoint) journal else delivered
      stopifnot(identical(names(x), log_names),
                identical(names(delivered), log_names))
      g <- expand.grid(rete = networks, drop_nominale = quotas,
                       stringsAsFactors = FALSE)
      bands <- matrix(NA_real_, nrow(g), 2L)
      expected <- do.call(rbind, lapply(seq_len(nrow(g)), function(i) {
        q <- g$drop_nominale[i]
        k <- match(g$rete[i], networks)
        group <- x$drop_nominale == q
        r <- x[[g$rete[i]]][group & x$valida]
        attempted <- sum(group)
        valid <- length(r)
        exceeds <- sum(r > .70)
        ns <- round((1 - q) * cell_sizes[c(k, k + 3L)])
        observed <- if (valid) stats::quantile(r, c(.025, .05, .50, .975),
                    type = 7L, names = FALSE) else rep(NA_real_, 4L)
        plotted <- delivered[[g$rete[i]]][delivered$drop_nominale == q &
          delivered$valida]
        if (length(plotted)) bands[i, ] <<- stats::quantile(plotted,
          c(.025, .975), type = 6L, names = FALSE)
        data.frame(rete = g$rete[i], drop_nominale = q,
                   drop = 1 - sum(ns) / sizes[k],
                   n_self = ns[1L], n_other = ns[2L], previsti = attempted,
                   validi = valid, falliti = attempted - valid,
                   superano_070 = exceeds,
                   prob = if (valid) exceeds / valid else NA_real_,
                   limite_inf = exceeds / attempted,
                   limite_sup = (exceeds + attempted - valid) / attempted,
                   r_medio = if (valid) mean(r) else NA_real_,
                   q025 = observed[1L], q05 = observed[2L],
                   mediana = observed[3L], q975 = observed[4L])
      }))
      curve <- read_csv(out("10", "02_Stabilita_per_quota.csv"))
      result <- compare_table(curve, expected, 1e-9)
      verify("10.curves.aggregate", "10",
             "Recomputed six-cell counts, frequencies, means and quantiles",
             "30 x 17; 3 networks per quota; type 7, strict r > .70",
             sprintf("%d x %d; largest gap %.12g",
                     nrow(curve), ncol(curve), result$max),
             result$ok, delta = result$max, tolerance = "< 1e-9",
             detail = if (!use_checkpoint)
               "Recalculated from the delivered journal CSV." else
               "Recalculated from the full-precision checkpoint journal.")
      band_gap <- max(abs(bands - as.matrix(expected[c("q025", "q975")])),
                      na.rm = TRUE)
      verify("10.thesis.bands", "10",
             "Type 6 graphic bands and type 7 CSV quantiles for Figures 8–10",
             "Type 6 central 95% bands reconstructed; type 7 retained in CSV",
             sprintf("Maximum |type 6 - type 7| %.12g", band_gap),
             all(is.finite(bands)) && result$ok,
             delta = band_gap, detail = paste(base::paste0(
               "Type 6 intervals recalculated from the serialized ",
               "correlations supplied to the plot."
             ),
               "Rendered ribbon edges are not recovered from pixels."))
      cs <- do.call(rbind, lapply(networks, function(network) {
        z <- expected[expected$rete == network, ]
        coefficient <- function(p) max(c(0, z$drop[which(p > .95)]))
        point <- coefficient(z$prob)
        lower <- coefficient(z$limite_inf)
        upper <- coefficient(z$limite_sup)
        data.frame(rete = network, CS = point, CS_min = lower, CS_max = upper,
                   al_limite_superiore = point == max(z$drop),
                   effetto_fallimenti = lower != upper,
                   validi = sum(z$validi), falliti = sum(z$falliti))
      }))
      candidate <- read_csv(out("10", "03_CS_EI.csv"))
      chk <- compare_table(candidate, cs, 1e-9)
      verify("10.CS", "10", "Independent CS(.70), CS_min and CS_max",
            "Strict r > .70 and proportion > .95; same CS from the current log",
             paste(formatC(cs$CS, digits = 9L, format = "f"), collapse = ", "),
             chk$ok, delta = chk$max, tolerance = "< 1e-9")
    })
    archive10 <- file.path(root, "Replica", "RQ3", "Step08")
    bootstrap_files <- c("01_Repliche.csv",
                         "02_Stabilita_per_quota.csv", "03_CS_EI.csv")
    with_references("10", "10.archive", "Bootstrap archive comparison",
                    file.path(archive10, bootstrap_files), {
      a <- read_csv(file.path(archive10, bootstrap_files[1L]))
      x <- read_csv(out("10", bootstrap_files[1L]))
      stopifnot(identical(names(a), log_names), identical(names(x), log_names),
                identical(x$id, a$id))
      good <- x$valida & a$valida
      r <- as.matrix(x[networks])
      old <- as.matrix(a[networks])
      dr <- max(abs(r[good, ] - old[good, ]))
      warning_ids <- x$id[clean_text(x$avvisi) != clean_text(a$avvisi)]
      warning_count <- length(warning_ids)
      v <- read_csv(file.path(archive10, bootstrap_files[2L]))
      u <- read_csv(out("10", bootstrap_files[2L]))
      qcols <- c("q025", "q05", "mediana", "q975")
      dv <- max(abs(as.matrix(v[qcols]) - as.matrix(u[qcols])))
      c0 <- read_csv(file.path(archive10, bootstrap_files[3L]))
      c1 <- read_csv(out("10", bootstrap_files[3L]))
      verify("10.archive.decisions", "10",
             "Archived attempt IDs, thresholds and CS conclusions",
             "Same seeds, failures, r > .70 decisions and CS/CS_min/CS_max",
             sprintf(
             "%d valid, %d failed; %d same failure IDs; max r difference %.12g",
                     sum(x$valida), sum(!x$valida),
                     sum(!x$valida & !a$valida), dr),
             identical(x$seed, a$seed) && identical(x$valida, a$valida) &&
               all((r[good, ] > .70) == (old[good, ] > .70)) &&
               compare_table(c1, c0, 1e-9)$ok,
               tolerance = "< 1e-9 for archived CS")
      record("10.archive.numeric", "10",
             "Cross-environment bootstrap correlation and quantile differences",
             "Same inference; archived estimates may differ numerically",
             sprintf(base::paste0(
               "max |dr|=%.12g; max quantile ",
               "gap=%.12g; %d warning text differences"
             ),
                     dr, dv, warning_count),
             if (dr > 1e-9 || dv > 1e-9 || warning_count > 0L)
               "WARNING" else "PASS",
             delta = max(dr, dv), required = FALSE,
             detail = paste(base::paste0(
               "Mac and archived fit outputs; different recorded warnings ",
               "alone are not fit failures."
             ),
                           "Any discrepancy in decisions is tested separately.",
                            if (length(warning_ids))
                              paste("Warning differences at IDs",
                    paste(warning_ids, collapse = ", "))))
    })
    check_profile_pdf("10", "04_CS_EI.pdf", check_stability_legend = TRUE)

    # 12.5.3 Independently compute exploratory Wald contrasts from Step 09.
    labels <- c("Honest", "Faking good", "Faking bad")
    comparison_names <- c("Honest vs Faking good", "Honest vs Faking bad",
                          "Faking good vs Faking bad")
    wald_files <- c("01_Riepilogo.csv",
                    "02_Wald_congiunti.csv", "03_Edges_198.csv",
                    "04_EI_36.csv", "05_Tutti_i_contrasti_locali_234.csv",
                    "06_Tutti_i_contrasti_locali_p_sotto_05.csv",
                    "07_Stime_M3.csv",
                    "08_Edges_ricorrenti_tutte_le_stime.csv", "09_Sessione.txt")
    joint_cols <- c("confronto", "indice", "chi2_Wald",
                    "gl", "p", "p_sotto_05", "metodo")
    local_cols <- c("confronto", "indice", "elemento",
                    "prima", "seconda", "valore_1",
                    "valore_2", "delta", "SE_MLR", "IC95_inf", "IC95_sup", "z",
                    "chi2_Wald", "gl", "p", "p_sotto_05", "metodo")
    schemas <- list(c("confronto", "n_edges", "edges",
                      "n_EI", "EI"), joint_cols,
                    local_cols, local_cols, local_cols, local_cols,
                    c("indice", "elemento", "Honest",
                      "Faking_good", "Faking_bad"), local_cols)
    shapes <- list(c(3L, 5L), c(6L, 7L), c(198L, 17L),
                   c(36L, 17L), c(234L, 17L),
                   c(31L, 17L), c(78L, 5L), c(15L, 17L))
    for (i in seq_len(8L)) {
      guard("11", paste0("11.file.", i, ".read"),
            paste("Read", wald_files[i]), {
        x <- read_csv(out("11", wald_files[i]))
        variable_rows <- i %in% c(6L, 8L)
        shape_ok <- if (variable_rows) ncol(x) == length(schemas[[i]]) else
          identical(dim(x), shapes[[i]])
        expected_shape <- if (variable_rows) {
          paste0("Righe definite dai contrasti; ",
                 length(schemas[[i]]), " colonne")
        } else paste(shapes[[i]], collapse = " x ")
        verify(paste0("11.file.", i, ".shape"), "11",
               paste(wald_files[i], "shape and headers"),
               expected_shape, paste(dim(x), collapse = " x "),
               shape_ok && identical(names(x), schemas[[i]]))
      })
    }
    read_wald <- function(i) {
      d <- read_csv(out("11", wald_files[i]))
      stopifnot(identical(names(d), schemas[[i]]))
      d
    }
    fit_wald <- function(s) {
      pair <- utils::combn(seq_along(networks), 2L)
      stopifnot(identical(dim(s$V), c(198L, 198L)),
                identical(dim(s$A), c(36L, 198L)),
                length(s$pesi$peso) == 198L)
      specifications <- list(Edges = diag(198L), EI = s$A)
      results <- vector("list", ncol(pair) * length(specifications))
      k <- 0L
      for (j in seq_len(ncol(pair))) {
        for (measure in names(specifications)) {
          k <- k + 1L
          D <- specifications[[measure]]
          elements <- if (measure == "Edges") edge_names else items
          size <- length(elements)
          a <- pair[1L, j]
          b <- pair[2L, j]
          row_a <- seq_len(size) + (a - 1L) * size
          row_b <- seq_len(size) + (b - 1L) * size
          Q <- D[row_a, , drop = FALSE]
          R <- D[row_b, , drop = FALSE]
          L <- Q - R
          w <- s$pesi$peso
          point_a <- drop(Q %*% w)
          point_b <- drop(R %*% w)
          d <- point_a - point_b
          covariance <- tcrossprod(Q %*% s$V, Q) + tcrossprod(R %*% s$V, R) -
            tcrossprod(Q %*% s$V, R) - tcrossprod(R %*% s$V, Q)
          C <- tcrossprod(L %*% s$V, L)
          E <- eigen(covariance, symmetric = TRUE)
          stopifnot(qr(L)$rank == size, qr(C)$rank == size, all(E$values > 0),
                    distance(as.numeric(C), as.numeric(covariance)) < 1e-10,
                    distance(d, drop(L %*% w)) < 1e-10)
          stat <- sum(drop(crossprod(E$vectors, d))^2 / E$values)
          se <- sqrt(diag(covariance))
          z <- d / se
          p <- stats::pchisq(z^2, 1L, lower.tail = FALSE)
          joint_p <- stats::pchisq(stat, size, lower.tail = FALSE)
          results[[k]] <- list(
            joint = data.frame(confronto = comparison_names[j],
              indice = measure,
                               chi2_Wald = stat, gl = size, p = joint_p,
                    p_sotto_05 = joint_p < .05, metodo = "Wald MLR, lineare"),
            local = data.frame(confronto = comparison_names[j],
              indice = measure,
                    elemento = elements, prima = labels[a], seconda = labels[b],
                    valore_1 = point_a, valore_2 = point_b,
                    delta = d, SE_MLR = se,
                               IC95_inf = d - stats::qnorm(.975) * se,
                               IC95_sup = d + stats::qnorm(.975) * se,
                               z = z, chi2_Wald = z^2, gl = 1L, p = p,
                    p_sotto_05 = p < .05, metodo = "Wald MLR, lineare")
          )
        }
      }
      list(joint = do.call(rbind, lapply(results, "[[", "joint")),
           local = do.call(rbind, lapply(results, "[[", "local")))
    }

    guard("11", "11.formulas.read",
          "Independent Huber–White Wald computations", {
      s <- readRDS(rds_path)
      fit <- fit_wald(s)
      observed <- read_wald(2L)
      expected <- align(observed, fit$joint, c("confronto", "indice"))
      w_delta <- distance(observed$chi2_Wald, expected$chi2_Wald)
      p_delta <- distance(observed$p, expected$p)
      metadata <- c("confronto", "indice", "gl", "p_sotto_05", "metodo")
      verify("11.wald.joint", "11",
        "Six joint Wald statistics from covariance blocks and spectral solve",
             base::paste0(
               "Three ranks 66 and three ranks 12, followed by upper ",
               "chi-square tails"
             ),
             sprintf("Max abs W gap %.12g; max p gap %.12g", w_delta, p_delta),
             identical(find_key(observed, c("confronto", "indice")),
                       find_key(fit$joint, c("confronto", "indice"))) &&
               same_columns(observed[metadata], expected[metadata]) &&
               w_delta < 1e-7 && p_delta < 1e-10,
             delta = max(w_delta, p_delta), tolerance = "W < 1e-7; p < 1e-10")
      observed <- read_wald(5L)
      expected <- align(observed, fit$local,
                        c("confronto", "indice", "elemento"))
      independent <- compare_table(observed, expected, 1e-10)
      worst <- which.max(abs(observed$p - expected$p))
      verify("11.wald.local", "11",
             "All 234 local estimates, SE, IC, z, chi-square and bilateral p",
             base::paste0(
               "Broadcast covariance blocks, first minus second and ",
               "unadjusted threshold p < .05"
             ),
             sprintf(
             "max gap %.12g; max p gap at %s: %.15g observed vs %.15g expected",
                     independent$max, find_key(observed,
                       c("confronto", "indice", "elemento"))[worst],
                     observed$p[worst], expected$p[worst]),
             independent$ok &&
               all(abs(observed$p -
                       2 * stats::pnorm(-abs(observed$z))) < 1e-10),
             delta = independent$max, tolerance = "< 1e-10")
      points <- read_wald(7L)
      expected_points <- data.frame(
        indice = c(rep("Edges", 66L), rep("EI", 12L)),
        elemento = c(edge_names, items),
        rbind(matrix(s$pesi$peso, 66L, 3L), matrix(s$ei$EI, 12L, 3L))
      )
      names(expected_points)[3:5] <- names(points)[3:5]
      estimate_check <- compare_table(points, expected_points, 1e-10)
      ranks <- unlist(lapply(points[67:78, 3:5], function(x)
                             rank(-x, ties.method = "min")),
                      use.names = FALSE)
      verify("11.step09.points", "11",
             "Wald source estimates and Table 24 ranks",
             "78 estimates per network match the Step 09 edges and raw EI",
             sprintf("Maximum point gap %.12g", estimate_check$max),
             estimate_check$ok && all(ranks == s$ei$rango),
             delta = estimate_check$max, tolerance = "< 1e-10", cross = TRUE)
    })

    guard("11", "11.links.read",
          "Wald output joins, ordering and strict p selection", {
      summary <- read_wald(1L)
      edges <- read_wald(3L)
      nodes <- read_wald(4L)
      x <- read_wald(5L)
      selected <- read_wald(6L)
      recurring <- read_wald(8L)
      sel <- x[x$p < .05, ]
      recurring_ids <-
        names(which(table(sel$elemento[sel$indice == "Edges"]) > 1L))
      ordering <- order(match(x$confronto, comparison_names),
                        match(x$indice, c("EI", "Edges")), -x$delta)
      matched <- same_columns(edges, x[x$indice == "Edges", ]) &&
        same_columns(nodes, x[x$indice == "EI", ]) &&
        same_columns(selected, sel) &&
        same_columns(recurring, edges[edges$elemento %in% recurring_ids, ])
      summary_expected <- do.call(rbind, lapply(comparison_names, function(id) {
        z <- sel[sel$confronto == id, ]
        e <- z$elemento[z$indice == "Edges"]
        n <- z$elemento[z$indice == "EI"]
        data.frame(confronto = id, n_edges = length(e),
                   edges = paste(e, collapse = ", "),
                   n_EI = length(n), EI = paste(n, collapse = ", "))
      }))
      verify("11.wald.selection", "11",
             "Unadjusted Wald output joins, signs and reporting order",
             base::paste0(
               "Selezione p grezzo < .05, unioni coerenti e delta con segno ",
               "in ordine decrescente"
             ),
             sprintf("%d edges + %d EI; %d recurring",
                     sum(sel$indice == "Edges"),
                     sum(sel$indice == "EI"), nrow(recurring)),
             all(x$p_sotto_05 == (x$p < .05)) &&
               identical(ordering, seq_len(nrow(x))) && matched &&
               same_columns(summary, summary_expected))
    })
    guard("11", "11.session.read",
          "Wald input fingerprint and computing environment", {
      session <- readLines(out("11", wald_files[9L]),
                           encoding = "UTF-8", warn = FALSE)
      md5 <- unname(tools::md5sum(rds_path))
      verify("11.session.input", "11",
             "Session log links the approved RDS by fingerprint",
            "R version, platform and current RDS MD5 appear in a non-empty log",
             sprintf("%d lines; RDS MD5 %s", length(session), md5),
             length(session) > 5L &&
             any(grepl("R version", session, fixed = TRUE)) &&
               any(grepl("Platform:", session, fixed = TRUE)) &&
               any(grepl(md5, session, fixed = TRUE)))
    })

    archive11 <- file.path(root, "Replica", "Step10_Wald")
    with_references("11", "11.replica", "Historical Wald benchmarks",
                    c(legacy_rds,
                      file.path(archive11, wald_files[c(2L, 5L)])), {
      jf <- read_wald(2L)
      lf <- read_wald(5L)
      jk <- c("confronto", "indice")
      lk <- c(jk, "elemento")
      jref <- align(jf, read_csv(file.path(archive11, wald_files[2L])), jk)
      lref <- align(lf, read_csv(file.path(archive11, wald_files[5L])), lk)
      arch_refit <- fit_wald(readRDS(legacy_rds))
      a_j <- align(jref, arch_refit$joint, jk)
      a_l <- align(lref, arch_refit$local, lk)
      aj <- compare_table(jref, a_j, 1e-7)
      al <- compare_table(lref, a_l, 1e-10)
      verify("11.replica.same.rds", "11",
             "Independent calculations on the archive's own RDS",
             base::paste0(
               "Archive joint and local metrics agree with independent ",
               "formulas on its input"
             ),
             sprintf("largest joint gap %.12g; local %.12g", aj$max, al$max),
             aj$ok && al$ok, delta = max(aj$max, al$max),
             tolerance = "Joint < 1e-7; local < 1e-10")
      different <- sum(jf$p_sotto_05 != jref$p_sotto_05) +
        sum(lf$p_sotto_05 != lref$p_sotto_05)
      verify("11.replica.decisions", "11",
             "Wald decisions and signs agree with the historical estimates",
             "0 changed unadjusted decisions; same 234 signed local contrasts",
             sprintf("%d changed decisions", different),
             different == 0L && all(sign(lf$delta) == sign(lref$delta)))
      dd5 <- which(lf$confronto == comparison_names[2L] &
                     lf$indice == "EI" & lf$elemento == "DD5")
      stopifnot(length(dd5) == 1L)
      shifted <- distance(lf$p[dd5], lref$p[dd5])
      verify("11.replica.DD5", "11",
             "DD5 Honest vs Faking bad unrounded p-value and decision",
             "DD5 remains below .05 in both environments",
             sprintf("Mac %.15g; archive %.15g; Mac delta %.15g", lf$p[dd5],
                     lref$p[dd5], lf$delta[dd5]),
             lf$p[dd5] < .05 && lref$p[dd5] < .05 && lf$delta[dd5] < 0,
             delta = shifted, tolerance = "Strict p < .05 in both environments")
      dj <- distance(jf$chi2_Wald, jref$chi2_Wald)
      dp <- distance(lf$p, lref$p)
      record("11.replica.numeric", "11",
             "Cross-environment Wald numeric differences",
             base::paste0(
               "Archive may have different estimates; ",
               "decision checks remain separate"
             ),
             sprintf(base::paste0(
               "joint chi-square %.12g, joint p %.12g, ",
               "local p %.12g, local delta %.12g"
             ),
                     dj, distance(jf$p, jref$p), dp,
                     distance(lf$delta, lref$delta)),
             if (max(dj, dp) > 1e-10) "WARNING" else "PASS",
             delta = max(dj, dp), required = FALSE,
             detail = base::paste0(
               "The earlier Mac/archived M3 estimates differ. On the archive ",
               "RDS the independent computation ",
               "reproduces the archived values."
             ))
    })
  })
  # Measure the numeric markers in the six verified embedded thesis rasters.
  # Calibrations are bound to their hashes so a new
  # Word graphic cannot inherit them.
  audit_raster_values <- function(number, path, ei = NULL, bootstrap = NULL) {
    hashes <- c(
      "d663d15e4aaeb03746236338ad45899e4d5320da4c1831a40c79af163b11a0eb",
      "dcc45ee68c56f8b82f100ca31fa90539f0d659c4cadd15af3eed129f4bfc0330",
      "42cad153f7c19ef5448592ce43c80e2285f96c10b1c332dacc9dc542fe70e31f",
      "f827437b4111f11a8462032405a41f6fd79e0523d3cc864d6c69adc4a134d301",
      "3edca0ace25b619e66a877fabc9f96bd14d55782169521bae862c6e6f915663e",
      "a87fc1959ffc0fca0ce77832b45a6e1491f4c60fed05644c86aef03172082228"
    )
    stopifnot(length(number) == 1L, number %in% 5:10)
    if (!requireNamespace("png", quietly = TRUE)) {
      return(list(tested = FALSE, detail = "Pacchetto png non disponibile."))
    }
    if (!identical(unname(tools::sha256sum(path)), hashes[number - 4L])) {
      return(list(tested = FALSE, detail =
                  "Hash del raster diverso dalla calibrazione degli assi."))
    }
    k <- (number - 5L) %% 3L + 1L
    network <- c("Honest", "FakeGood", "FakeBad")[k]
    color <- c("#0072B2", "#D55E00", "#008660")[k]
    argb <- function(color) {
      rgb <- grDevices::col2rgb(color)[, 1L]
      bitwOr(-16777216L, sum(rgb * c(1L, 256L, 65536L)))
    }
    clusters <- function(x) {
      if (length(x)) split(x, cumsum(c(TRUE, diff(x) > 1L))) else list()
    }
    longest_run <- function(x) {
      runs <- rle(x)
      max(c(0L, runs$lengths[runs$values]))
    }
    points <- function(mask, minimum) {
      spans <- apply(mask, 1L, longest_run)
      t(vapply(clusters(which(spans >= minimum)), function(line) {
        wide <- line[spans[line] == max(spans[line])]
        blocks <- clusters(which(mask[wide[1L], ]))
        c(along = mean(wide),
          across = mean(blocks[[which.max(lengths(blocks))]]))
      }, numeric(2L)))
    }

    source <- png::readPNG(path, native = TRUE)
    stopifnot(identical(dim(source), c(if (number < 8L)
          2551L else 1968L, 2362L)))
    pixels <- t(matrix(as.integer(source), nrow = dim(source)[2L],
                       ncol = dim(source)[1L]))
    mask <- pixels == argb(color)
    if (number < 8L) {
      rows <- ei[ei$rete == network, , drop = FALSE]
      stopifnot(identical(rows$item, paste0("DD", seq_len(12L))),
                all(is.finite(rows$EI)))
      markers <- points(mask, 34L)
      ticks <- vapply(
        clusters(which(colSums(pixels == argb("#DFE5EA")) > 1000)), mean, 0)
      stopifnot(nrow(markers) == 12L,
                identical(unname(ticks), c(1125, 1407, 1689, 1971, 2253)))
      resolution <- 1 / mean(diff(ticks))
      actual <- (markers[, "across"] - ticks[3L]) * resolution
      expected <- drop(scale(rows$EI))
      delta <- max(abs(actual - expected))
      return(list(tested = TRUE, ok = delta <= resolution, delta = delta,
                  resolution = resolution, points = length(actual),
                  detail =
                    "Marker dei 12 item, calibrati sui cinque tick da -2 a 2."))
    }

    rows <- bootstrap[bootstrap$rete == network, , drop = FALSE]
    stopifnot(nrow(rows) == 10L, all(is.finite(rows$drop)),
              all(is.finite(rows$r_medio)), !anyDuplicated(rows$drop_nominale))
    rows <- rows[order(rows$drop_nominale), ]
    mask[seq_len(210L), ] <- FALSE
    markers <- points(t(mask), 27L)
    stopifnot(nrow(markers) == 10L)
    ticks_x <- rbind(c(466, 738, 1009, 1281, 1553, 1824, 2096),
                     c(467, 740, 1013, 1286, 1559, 1832, 2105),
                     c(462, 735, 1007, 1280, 1553, 1825, 2098))[k, ]
    slope <- stats::coef(stats::lm(seq(.9, .3, by = -.1) ~ ticks_x))
    actual_x <- slope[1L] + slope[2L] * markers[, "along"]
    resolution <- 1 / 698.5
    actual_y <- (992.5 - markers[, "across"]) * resolution
    delta <- max(abs(actual_y - rows$r_medio))
    delta_x <- max(abs(actual_x - (1 - rows$drop)))
    list(tested = TRUE, ok = delta <= resolution && delta_x <= abs(slope[2L]),
         delta = delta, resolution = resolution, delta_x = delta_x,
         resolution_x = abs(slope[2L]), points = length(actual_y),
         detail = base::paste0(
           "Dieci marker calibrati sui tick dei partecipanti mantenuti e ",
           "della correlazione."
         ))
  }

  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  ## 12.6 Check the numbered tables and figures in the latest thesis
  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  scratch <- tempfile("darktriad-validation-")
  if (!dir.create(scratch, mode = "0700"))
    stop("Cannot create the verification workspace.")
  # The scratch directory is used only for extracts of existing files.
  run_thesis <- function() {
    on.exit(unlink(scratch, recursive = TRUE), add = TRUE)
    configured <- getOption("darktriad.validation.thesis",
                            Sys.getenv("DARKTRIAD_THESIS_DOCX", unset = ""))
    # Only auto-select a final document whose text identifies this study.
    # An explicit path takes precedence, including when the file is absent.
    study_doc <- function(path) {
      tryCatch({
        con <- unz(path, "word/document.xml", open = "rb")
        on.exit(close(con), add = TRUE)
        doc <- xml2::read_xml(con, options = "NONET")
        runs <- xml2::xml_find_all(doc, "//w:t", xml2::xml_ns(doc))
        text <- paste(xml2::xml_text(utils::head(runs, 500L)), collapse = "")
        key <- tolower(gsub("[^a-zA-Z]", "", text))
        all(vapply(c("darktriad", "fakinggood", "fakingbad"), function(x)
          grepl(x, key, fixed = TRUE), logical(1)))
      }, error = function(e) FALSE)
    }
    explicit <- nzchar(configured)
    candidates <- if (explicit) configured else list.files(
      c(root, file.path(root, "Scrittura")),
      "(definitiva|finale).*\\.docx$", full.names = TRUE, ignore.case = TRUE
    )
    candidates <- candidates[!startsWith(basename(candidates), "~$") &
                             usable(candidates)]
    missing_reader <- length(candidates) &&
      !requireNamespace("xml2", quietly = TRUE)
    if (!explicit && length(candidates)) {
      candidates <- if (!missing_reader)
        candidates[vapply(candidates, study_doc, logical(1))] else character()
    }
    thesis <- if (length(candidates))
      candidates[which.max(file.info(candidates)$mtime)] else ""
    old_word <- file.path(root, "Scrittura",
                          "Dirty_Dozen_Tabelle_1-29_Figure_1-10.docx")
    table_sources <- c(
      rep(c("03_Campione.csv", "04_Sottoscale.csv", "05_Item.csv"), c(4, 1, 4)),
      rep("03_Correlazioni.csv", 12L),
      "01_Fit.csv + 09_Confronti_Holm.csv", "06_RQ2_Alternative.csv",
      "01_EI_M3.csv + 07_Stime_M3.csv",
      rep("06_Tutti_i_contrasti_locali_p_sotto_05.csv", 5L)
    )
    table_steps <- c(rep("03", 9L), rep("04", 12L),
                     "05, 06", "05", "09, 11", rep("11", 5L))
    table_parameters <- c(rep("n; età; genere", 4L),
                          "M/DS/alpha grezzo per sottoscala",
       rep("DD1–DD12; M/DS/asimmetria/curtosi", 4L),
       rep("66 Pearson inferiori e 66 policoriche superiori", 12L),
       "Fit MLR; p grezzo/Holm; k e gl", "M2/M3/M6; AIC/BIC e delta",
       "EI grezze e ranghi per rete",
       rep("p grezzo < .05; delta con segno; SE MLR; z e p", 5L))
    table_audit <- data.frame(
      number = 1:29, step = table_steps,
      source = table_sources, parameters = table_parameters,
      check = rep("Confronto delle celle con il Word", 29L),
      cells_compared = NA_integer_,
      cells_changed = NA_integer_,
      status = "NOT_TESTED", notes = "", caption = "",
      word_source = if (nzchar(thesis)) rel(thesis) else ""
    )
    table_paths <- lapply(1:29, function(i) {
      if (i <= 9L) return(out("03", table_sources[i]))
      if (i <= 21L) return(out("04", table_sources[i]))
      if (i == 22L) return(c(out("05", "01_Fit.csv"),
                             out("06", "09_Confronti_Holm.csv")))
      if (i == 23L) return(out("05", table_sources[i]))
      if (i == 24L) return(c(out("09", "01_EI_M3.csv"),
                             out("11", "07_Stime_M3.csv")))
      out("11", table_sources[i])
    })
    table_audit$source <- vapply(table_paths, function(x)
      fmt(rel(x)), character(1))
    graphic_prefix <- c(primary, paste0("Figura_", 5:10, "_",
                        rep(c("Honest", "Faking_good", "Faking_bad"), 2L)))
    graphic_basename <- paste0(graphic_prefix, ".png")
    graph_folders <- c(rep(dirs[["08"]], 4L),
      rep(file.path(root, "Figure_EI_M3", "Figure_5_6_7_APA"), 3L),
      rep(file.path(root, "Figure_EI_M3", "Figure_8_9_10_APA"), 3L))
    local_graphics <- file.path(graph_folders, graphic_basename)
    rendered_dir <- getOption("darktriad.validation.rendered_png",
                    Sys.getenv("DARKTRIAD_VALIDATION_RENDERED_PNG",
                               unset = ""))
    if (nzchar(rendered_dir))
      local_graphics[5:10] <- file.path(rendered_dir, graphic_basename[5:10])
    else {
      revised_locations <- file.path(rep(dirs[c("09", "10")], each = 3L),
        graphic_basename[5:10])
      present <- usable(revised_locations)
      local_graphics[(5:10)[present]] <- revised_locations[present]
    }
    figure_audit <- data.frame(
      number = 1:10, step = rep(c("08", "09", "10"), c(4L, 3L, 3L)),
      source = c(rep(fmt(rel(c(out("08", "Pesi_delle_12_reti.csv"),
                out("08", "Coordinate.csv")))), 4L),
       rep(rel(out("09", "04_Stime_aggregate.rds")), 3L),
       rep(fmt(rel(c(out("10", "01_Repliche.csv"),
                     out("10", "03_CS_EI.csv")))), 3L)),
      local_png = rel(local_graphics), embedded_png = "", archived_png = "",
      local_sha256 = "", embedded_sha256 = "", archived_sha256 = "",
      pixel_count_changed = NA_integer_, pixel_fraction_changed = NA_real_,
      pixel_pct_changed = NA_real_, local_size_px = "",
      embedded_size_px = "", local_ppi = "", embedded_ppi = "",
      word_layout_mm = "", aspect_delta = NA_real_, palette = "", caption = "",
      binary_identity = "NOT_TESTED", pixel_identity = "NOT_TESTED",
      archive_binary_identity = "NOT_TESTED",
      archive_pixel_identity = "NOT_TESTED",
      graphic_equivalence = "NOT_TESTED",
      visual_review = "", coordinate_review = "",
      label_review = "", legend_review = "",
      render_difference = "", graphics_commit = "",
      numeric_equivalence = "NOT_TESTED",
      parameters = c(
        rep("12 item; palette DD; pesi parziali con segno e scala comune", 4L),
        rep("EI z entro rete; 12 item; linea a z = 0", 3L),
        rep("Media Pearson e banda quantile tipo 6; n conservato; CS(.70)", 3L)
      ),
      check = base::paste0(
        "Immagine incorporata, metadati, confronto disponibile ",
        "e fonte numerica"
      ),
      status = "NOT_TESTED", notes = ""
    )
    manifest_word <- if (nzchar(thesis))
      manifest_rows("12", thesis, "tesi verificata") else NULL
    if (!nzchar(thesis) || missing_reader) {
      reason <- if (!missing_reader)
        paste("Tesi non individuata. Indicare il file con",
              "darktriad.validation.thesis o DARKTRIAD_THESIS_DOCX.") else
        "Pacchetto xml2 non disponibile."
      record("12.thesis.input", "12",
             "Disponibilità della tesi Word e del lettore OOXML",
             "tesi .docx e xml2", reason, "NOT_TESTED")
      table_audit$notes <- figure_audit$notes <- reason
      return(list(tables = table_audit, figures = figure_audit,
                  manifest = manifest_word))
    }
    norm_text <- function(text) {
      trimws(gsub("[\\p{Z}\\s]+", " ",
                  gsub("\u2212", "-", enc2utf8(text), fixed = TRUE),
                  perl = TRUE))
    }
    equal_text <- function(a, b) norm_text(a) == norm_text(b)
    equal_labels <- function(a, b) {
      gsub(" ", "", norm_text(a), fixed = TRUE) == gsub(" ",
        "", norm_text(b), fixed = TRUE)
    }
    word_data <- function(path, folder) {
      dir.create(folder)
      members <- utils::unzip(safe_file(path), list = TRUE)$Name
      metadata <- c("word/document.xml", "word/_rels/document.xml.rels")
      media <- grep("^word/media/[A-Za-z0-9._-]+\\.(png|jpe?g)$", members,
                    ignore.case = TRUE, value = TRUE)
      stopifnot(all(metadata %in% members))
      utils::unzip(path, files = c(metadata, media), exdir = folder)
      doc <- xml2::read_xml(file.path(folder, metadata[1L]), options = "NONET")
      references <- xml2::read_xml(file.path(folder, metadata[2L]),
        options = "NONET")
      ns <- xml2::xml_ns(doc)
      nodes <- xml2::xml_find_all(doc, "/w:document/w:body/*", ns)
      get_text <- function(node) {
        paste(xml2::xml_text(xml2::xml_find_all(node, ".//w:t", ns)),
              collapse = "")
      }
      texts <- vapply(nodes, get_text, character(1))
      types <- xml2::xml_name(nodes)
      table_ids <- integer()
      figure_rows <- list()
      for (j in seq_len(length(nodes) - 1L)) {
        if (types[j] != "p") next
        caption <- norm_text(texts[j])
        match_id <- regmatches(caption,
          regexec("^(Tabella|Figura)\\s+([0-9]+)(?:\\.|$)",
                    caption, perl = TRUE))[[1L]]
        if (!length(match_id)) next
        number <- match_id[3L]
        if (match_id[2L] == "Tabella" && types[j + 1L] == "tbl") {
          table_ids[number] <- j + 1L
        }
        if (match_id[2L] == "Figura") {
          next_nodes <- seq.int(j + 1L, min(j + 3L, length(nodes)))
          for (k in next_nodes) {
            drawing <- xml2::xml_find_first(nodes[[k]], ".//a:blip", ns)
            if (inherits(drawing, "xml_missing")) next
            attrs <- xml2::xml_attrs(drawing)
            id <- unname(attrs[names(attrs) %in% c("embed", "r:embed")])
            rels <- xml2::xml_children(references)
            link <- xml2::xml_attr(rels[xml2::xml_attr(rels,
                  "Id") %in% id], "Target")
            if (length(link) == 1L && paste0("word/", link) %in% media) {
              extent <- xml2::xml_find_first(nodes[[k]], ".//wp:extent", ns)
              mm <- as.numeric(vapply(c("cx", "cy"), function(name) {
                xml2::xml_attr(extent, name)
              }, character(1))) / 36000
              figure_rows[[number]] <- list(
                member = paste0("word/", link),
                path = file.path(folder, "word", link),
                title = texts[j],
                note = texts[min(k + 1L, length(nodes))], mm = mm
              )
              break
            }
          }
        }
      }
      picked <- lapply(table_ids, function(i) {
        rows <- xml2::xml_find_all(nodes[[i]], "./w:tr", ns)
        lapply(rows, function(row) {
          vapply(xml2::xml_find_all(row, "./w:tc", ns), get_text, character(1))
        })
      })
      captions <- setNames(texts[table_ids - 1L], names(table_ids))
      notes <- setNames(texts[table_ids + 1L], names(table_ids))
      list(tables = picked, captions = captions,
           notes = notes, figures = figure_rows,
           text = texts)
    }
    word <- tryCatch(word_data(thesis, file.path(scratch, "latest")),
                     error = identity)
    if (inherits(word, "error")) {
      reason <- conditionMessage(word)
      record("12.thesis.input", "12",
             "Lettura della tesi Word", "OOXML leggibile",
             reason, "FAIL")
      table_audit$notes <- figure_audit$notes <- reason
      return(list(tables = table_audit, figures = figure_audit,
                  manifest = manifest_word))
    }
    verify("12.thesis.index", "12",
           "Tabelle e figure della tesi collegate al contenuto Word",
           "29 tabelle, 10 figure incorporate", sprintf("%d tabelle, %d figure",
             length(word$tables), length(word$figures)),
           identical(sort(as.integer(names(word$tables))), 1:29) &&
             identical(sort(as.integer(names(word$figures))), 1:10),
           detail = basename(thesis))
    archival_word <- if (usable(old_word))
      tryCatch(word_data(old_word, file.path(scratch, "archived")),
                    error = function(e) NULL) else NULL

    # 12.6.1 Reuse the read-only editorial mappers on temporary file aliases.
    adapters <- file.path(root, "Stampa", c("Tabelle_01_09.R",
        "Tabelle_10_21.R", "Tabelle_22_23.R"))
    legacy_dirs <- c("Step02_DD_Descrittive", "Step03_DD_Matrici",
                     "Step04_DD_Psychonetrics")
    groups <- list(1:9, 10:21, 22:23)
    editor_names <- c("dd_celle_01_09", "dd_celle_10_21", "dd_celle_22_23")
    alias_files <-
      list(out("03", c("03_Campione.csv", "04_Sottoscale.csv", "05_Item.csv")),
                        out("04", "03_Correlazioni.csv"),
                        out("05", c("01_Fit.csv", "02_Tests.csv")))
    confirm_cells <- function(table, data) {
      m <- regmatches(names(data),
                      regexec("^T([0-9]+)R([0-9]+)C([0-9]+)$", names(data)))
      m <- do.call(rbind, m)
      rows <- as.integer(m[, 3L])
      cols <- as.integer(m[, 4L])
      printed <- mapply(function(r, c)
                        table[[r]][c], rows, cols, USE.NAMES = FALSE)
      stopifnot(length(printed) == length(data), !anyNA(printed))
      bad <- which(!equal_text(printed, unname(data)))
      list(count = length(data), bad = length(bad),
           examples = if (length(bad))
             fmt(head(paste0(names(data)[bad], " ", printed[bad],
                    " -> ", data[bad]), 4L)) else "")
    }
    compare_table <- function(i, expected, labels_ok = TRUE, note_ok = TRUE) {
      if (is.null(expected)) return(invisible(NULL))
      table_audit$cells_compared[i] <<- expected$count
      table_audit$cells_changed[i] <<- expected$bad
      table_audit$status[i] <<- if (!labels_ok || !note_ok)
        "FAIL" else if (expected$bad) "WARNING" else "PASS"
      table_audit$notes[i] <<- paste(expected$examples,
        if (!labels_ok) "Ordine, etichette o segni discordanti." else "",
        if (!note_ok) "Nota metodologica non corrispondente." else "")
    }
    for (i in seq_along(groups)) {
      table_group <- groups[[i]]
      values <- tryCatch({
        directory <- file.path(scratch, legacy_dirs[i])
        dir.create(directory)
        stopifnot(all(file.copy(alias_files[[i]], directory)))
        editor <- new.env()
        sys.source(safe_file(adapters[i]), envir = editor)
        editor[[editor_names[i]]](scratch)
      }, error = identity)
      if (inherits(values, "error")) {
        table_audit$notes[table_group] <- conditionMessage(values)
        next
      }
      for (n in table_group) {
        data <- values[startsWith(names(values), sprintf("T%02d", n))]
        outcome <- tryCatch(confirm_cells(word$tables[[as.character(n)]],
                            data), error = identity)
        if (inherits(outcome, "error"))
          table_audit$notes[n] <- conditionMessage(outcome)
        else compare_table(n, outcome)
      }
    }

    # 12.6.2 Check the current M3 table cells and the
    #        unadjusted Wald selections.
    decimal <- function(x, digits = 3L)
      formatC(x, format = "f", digits = digits, decimal.mark = ".")
    greek_p <- function(p) ifelse(p < .001, "< .001",
       sub("^0", "", vapply(p, function(x)
                            decimal(x, if (abs(x - .05) < .0005) 5L else 3L),
                             character(1))))
    label_key <- tryCatch(read_csv(file.path(root,
          "Modelli", "Chiave_item.csv")), error = identity)
    aggregates <- tryCatch(
      readRDS(safe_file(out("09", "04_Stime_aggregate.rds"))), error = identity)
    estimate <- tryCatch(read_csv(out("11", "07_Stime_M3.csv")),
                         error = identity)
    selected <- tryCatch(read_csv(out("11",
          "06_Tutti_i_contrasti_locali_p_sotto_05.csv")), error = identity)
    if (!inherits(label_key, "error") && !inherits(aggregates, "error") &&
        !inherits(estimate, "error") && !inherits(selected, "error")) {
      m3_tables <- function() {
        ord <- 1:12
        z <- estimate[estimate$indice == "EI", ]
        a <- aggregates$ei
        output <- lapply(1:12, function(j) {
          indices <- c(j, j + 12L, j + 24L)
          ei <- as.numeric(z[j, c("Honest", "Faking_good", "Faking_bad")])
          c(paste0(ord[j], label_key$apice[j]), label_key$contenuto[j],
            as.vector(rbind(decimal(ei), as.character(a$rango[indices]))))
        })
        body <- word$tables[["24"]][-c(1L, 2L)]
        estimate_order <- identical(z$elemento, paste0("DD", ord)) &&
          identical(vapply(body, length, integer(1)), rep(8L, 12L)) &&
          all(equal_text(unlist(lapply(body, head, 2L)),
                         unlist(lapply(output, head, 2L))))
        compare_cells <- function(actual, expected) {
          bad <- which(!equal_text(actual, expected))
          list(count = length(expected), bad = length(bad),
               examples = if (length(bad))
                 fmt(head(paste(actual[bad], "->", expected[bad]), 4L)) else "")
        }
        compare_table(24L, compare_cells(unlist(lapply(body, tail, 6L)),
                    unlist(lapply(output, tail, 6L))), estimate_order)
        comparison <- c("Honest vs Faking good",
                        "Honest vs Faking bad", "Honest vs Faking bad",
                        "Faking good vs Faking bad",
                        "Faking good vs Faking bad")
        measure <- c("Edges", "EI", "Edges", "EI", "Edges")
        for (i in seq_along(comparison)) {
          n <- i + 24L
          d <- selected[selected$confronto == comparison[i] &
                        selected$indice == measure[i], ]
          label_list <- lapply(strsplit(sub("^DD", "", d$elemento),
              "-", fixed = TRUE), function(pair) {
            ord <- as.integer(pair)
            paste0("Item ", ord, label_key$apice[ord],
                   label_key$contenuto[ord], collapse = " ")
          })
          val1 <- decimal(d$valore_1)
          val2 <- decimal(d$valore_2)
          if (measure[i] == "Edges") {
            val1 <- sub("^(-?)0\\.", "\\1.", val1)
            val2 <- sub("^(-?)0\\.", "\\1.", val2)
          }
          formatted <- cbind(val1, val2, decimal(d$delta), decimal(d$SE_MLR),
                             decimal(d$z, 2L), greek_p(d$p))
          body <- word$tables[[as.character(n)]][-1L]
          printed <- unlist(lapply(body, tail, 6L))
          notes <- word$notes[[as.character(n)]]
          if (nrow(d) != length(body)) {
            compare_table(n, list(count = 0L, bad = NA_integer_,
                examples = paste("Righe Word", length(body),
                          "risultati", nrow(d))), labels_ok = FALSE)
            next
          }
          ordered <- all(equal_labels(unlist(lapply(body, head, 1L)),
              unlist(label_list))) &&
            all(diff(d$delta) <= 0) && all(d$p < .05)
          note <- grepl("robusto", notes, fixed = TRUE) &&
            grepl("senza correzione", notes, fixed = TRUE) &&
            grepl("bilaterali", notes, fixed = TRUE)
          compare_table(n, compare_cells(printed, as.vector(t(formatted))),
                        ordered, note)
        }
      }
      guard("12", "12.thesis.m3.tables.error",
            "Celle M3 e Wald del Word", m3_tables())
    }
    table_audit$caption <- vapply(1:29, function(n) {
      item <- word$captions[[as.character(n)]]
      if (is.null(item)) "" else item
    }, character(1))
    for (n in 1:29) {
      record(sprintf("12.thesis.table.%02d", n),
             "12", paste("Tabella", n, "della tesi"),
             "celle visualizzate, chiavi e ordine coerenti",
             paste("celle", table_audit$cells_compared[n],
                   "differenze", table_audit$cells_changed[n]),
             table_audit$status[n], detail = table_audit$notes[n])
    }
    joint <- tryCatch(read_csv(out("11", "02_Wald_congiunti.csv")),
                      error = identity)
    if (!inherits(joint, "error")) {
      test_notes <- word$text[grepl("χ²\\((66|12)\\)", word$text)]
      expected <- paste0("χ²(", joint$gl, ") = ", decimal(joint$chi2_Wald, 2L),
                         ifelse(joint$p < .001, ", p < .001",
                           paste0(", p = ", greek_p(joint$p))))
      matches <- vapply(expected, function(s)
                        any(grepl(s, test_notes, fixed = TRUE)), logical(1))
      record("12.thesis.wald.notes", "12",
             "Sei Wald congiunti nel testo o nelle note",
             "6 riscontri alla precisione editoriale",
             paste(sum(matches), "/ 6"),
             if (all(matches)) "PASS" else "WARNING",
             detail = fmt(expected[!matches]))
    }
    contrasts <- tryCatch(read_csv(out("11", "04_EI_36.csv")), error = identity)
    text <- norm_text(word$text)
    heading <- grep("^5[.]5[.]4([.][[:space:]]|[[:space:]]|$)", text)
    interval <- character()
    if (length(heading)) {
      headings <-
        grep("^[1-9][0-9]*([.][0-9]+){1,2}[.]?[[:space:]]+[[:alpha:]]", text)
      section <- unlist(lapply(heading, function(first) {
        limit <- min(c(length(text) + 1L, headings[headings > first]))
        text[seq_along(text) > first & seq_along(text) < limit]
      }), use.names = FALSE)
      item2 <- section[grepl("\\bitem[[:space:]]+2\\b", section,
                             ignore.case = TRUE, perl = TRUE)]
      number <- "[+-]?(?:[0-9]+(?:[.,][0-9]+)?|[.,][0-9]+)"
      pattern <- paste0("\\[[[:space:]]*(", number,
                        ")[[:space:]]*[,;][[:space:]]*(",
                        number, ")[[:space:]]*\\]")
      printed <- unlist(regmatches(item2,
          gregexpr(pattern, item2, perl = TRUE)))
      if (length(printed) == 1L) interval <- regmatches(printed,
        regexec(pattern, printed, perl = TRUE))[[1L]]
    }
    observed <- if (inherits(contrasts, "error")) NULL else
      contrasts[contrasts$confronto == "Faking good vs Faking bad" &
                contrasts$elemento == "DD2", ]
    if (!is.null(observed) && nrow(observed) == 1L && length(interval) == 3L) {
      expected <- decimal(c(observed$IC95_inf, observed$IC95_sup))
      printed <- as.numeric(sub(",", ".", interval[-1L], fixed = TRUE))
      computed <- as.numeric(expected)
      record("12.thesis.wald.dd2.ci", "12", "IC 95% di DD2 nel §5.5.4",
             paste0("[", fmt(expected), "]"), interval[1L],
             if (identical(printed, computed)) "PASS" else "WARNING",
             detail = base::paste0(
               "Il confronto usa i limiti del Wald per DD2 arrotondati alla ",
               "precisione editoriale."
             ))
    } else record("12.thesis.wald.dd2.ci", "12", "IC 95% di DD2 nel §5.5.4",
            "Un intervallo nel paragrafo sull’item 2 e un contrasto DD2 locale",
                  "Intervallo o contrasto assente o ambiguo", "NOT_TESTED")

    # 12.6.3 Compare existing PNGs and embedded
    #        images without rendering new plots.
    png_info <- function(path) {
      con <- file(safe_file(path), "rb")
      on.exit(close(con))
      signature <- as.raw(c(137, 80, 78, 71, 13, 10, 26, 10))
      stopifnot(identical(readBin(con, "raw", 8L), signature))
      uint <- function() readBin(con, "integer",
        n = 1L, size = 4L, endian = "big")
      size <- integer()
      ppi <- numeric()
      repeat {
        n <- uint()
        if (!length(n)) break
        chunk <- rawToChar(readBin(con, "raw", 4L))
        if (chunk == "IDAT" || chunk == "IEND") break
        if (chunk == "IHDR") {
          size <- c(uint(), uint())
          seek(con, n - 8L, origin = "current")
        } else if (chunk == "pHYs") {
          xy <- c(uint(), uint())
          if (readBin(con, "raw", 1L) == as.raw(1)) ppi <- xy * .0254
        } else seek(con, n, origin = "current")
        seek(con, 4L, origin = "current")
      }
      stopifnot(length(size) == 2L, all(size > 0))
      list(size = size, ppi = ppi)
    }
    pixels <- function(path) png::readPNG(safe_file(path), native = TRUE)
    identity_test <- function(left, right) {
      if (is.null(left) || is.null(right) || !usable(left) || !usable(right))
        return(c("NOT_TESTED", "NOT_TESTED"))
      binary <- identical(sha(left), sha(right))
      pixel <- if (!requireNamespace("png", quietly = TRUE)) "NOT_TESTED" else {
        lhs <- pixels(left)
        rhs <- pixels(right)
        if (identical(dim(lhs), dim(rhs)) && all(lhs == rhs))
          "IDENTICAL" else "DIFFERENT"
      }
      c(if (binary) "IDENTICAL" else "DIFFERENT", pixel)
    }
    covariates <- c("Honest", "FakeGood", "FakeBad")
    colors <- c("#0072B2", "#D55E00", "#008660")
    read_palette <- function(path, hex) {
      if (!requireNamespace("png", quietly = TRUE)) return("NOT_TESTED")
      ras <- bitwAnd(pixels(path), 16777215L)
      c <- grDevices::col2rgb(hex)
      codes <- c[1L, ] + c[2L, ] * 256L + c[3L, ] * 65536L
      paste0(hex, ":", vapply(codes, function(value)
          sum(ras == value), integer(1)),
             collapse = "; ")
    }
    bootstrap <- tryCatch(read_csv(out("10", "01_Repliche.csv")),
                          error = identity)
    bootstrap_cs <- tryCatch(read_csv(out("10", "03_CS_EI.csv")),
                             error = identity)
    bootstrap_curve <- tryCatch(read_csv(out("10",
          "02_Stabilita_per_quota.csv")), error = identity)
    historical_ei <- tryCatch(read_csv(file.path(root,
          "Replica", "RQ3", "Step07", "01_EI_M3.csv")),
                              error = identity)
    review_path <- getOption("darktriad.validation.figure_review",
                             Sys.getenv("DARKTRIAD_VALIDATION_FIGURE_REVIEW",
                              unset = ""))
    visual <- if (nzchar(review_path) && usable(review_path)) {
      tryCatch(read_csv(review_path), error = function(e) NULL)
    } else NULL
    for (i in 1:10) {
      id <- sprintf("12.thesis.figure.%02d", i)
      fig <- word$figures[[as.character(i)]]
      archive <- archival_word$figures[[as.character(i)]]
      row <- figure_audit[i, , drop = FALSE]
      outcome <- tryCatch({
        if (is.null(fig)) stop("Didascalia o immagine Word assente.")
        row$caption <- fig$title
        row$embedded_png <- fig$member
        row$embedded_sha256 <- sha(fig$path)
        img <- png_info(fig$path)
        row$embedded_size_px <- paste(img$size, collapse = " × ")
        row$embedded_ppi <- if (length(img$ppi))
          fmt(formatC(img$ppi, format = "f", digits = 4L)) else "non dichiarati"
        row$word_layout_mm <- fmt(round(fig$mm, 3L))
        row$aspect_delta <-
          abs((img$size[1L] / img$size[2L]) / (fig$mm[1L] / fig$mm[2L]) - 1)
        if (!is.null(archive)) {
          row$archived_png <- paste(rel(old_word), archive$member, sep = "::")
          row$archived_sha256 <- sha(archive$path)
        }
        if (usable(local_graphics[i])) {
          local_img <- png_info(local_graphics[i])
          row$local_size_px <- paste(local_img$size, collapse = " × ")
          row$local_ppi <- if (length(local_img$ppi)) fmt(formatC(local_img$ppi,
              format = "f", digits = 4L)) else "non dichiarati"
          row$local_sha256 <- sha(local_graphics[i])
        }
        ids <- identity_test(local_graphics[i], fig$path)
        row$binary_identity <- ids[1L]
        row$pixel_identity <- ids[2L]
        if (row$pixel_identity == "DIFFERENT" &&
            identical(row$local_size_px, row$embedded_size_px)) {
          different <- pixels(local_graphics[i]) != pixels(fig$path)
          row$pixel_count_changed <- sum(different)
          row$pixel_fraction_changed <- mean(different)
          row$pixel_pct_changed <- 100 * row$pixel_fraction_changed
        }
        ids <- identity_test(archive$path, fig$path)
        row$archive_binary_identity <- ids[1L]
        row$archive_pixel_identity <- ids[2L]
        row$palette <- read_palette(fig$path,
          if (i <= 4L) c("#F7D780", "#B8E5DC", "#D6CEFB", "#144FAD", "#C33321")
          else colors[(i - 5L) %% 3L + 1L])
        if (row$pixel_identity == "IDENTICAL") {
          row$graphic_equivalence <- "IDENTICAL_PIXELS"
          row$pixel_count_changed <- 0L
          row$pixel_fraction_changed <- 0
          row$pixel_pct_changed <- 0
        }
        if (!is.null(visual) &&
            all(c("number", "embedded_sha256", "local_sha256",
                                     "assessment") %in% names(visual))) {
          hit <- visual[visual$number == i &
                        visual$embedded_sha256 == row$embedded_sha256 &
                          ifelse(is.na(visual$local_sha256),
                            "", visual$local_sha256) ==
                          row$local_sha256, , drop = FALSE]
          if (nrow(hit) == 1L) {
            row$visual_review <- hit$assessment
            for (field in intersect(c("coordinate_review",
                  "label_review", "legend_review",
                    "render_difference", "graphics_commit"), names(hit))) {
              row[[field]] <- if (is.na(hit[[field]])) "" else hit[[field]]
            }
            if (i <= 4L || isTRUE(hit$visual_agreement == "YES")) {
              row$graphic_equivalence <- "COMPARABLE_IN_VISUAL_REVIEW"
            }
          }
        }
        note <- fig$note
        if (i <= 4L) {
          row$numeric_equivalence <- if (grepl("834", note, fixed = TRUE))
            "METADATI COERENTI" else "WARNING"
          row$notes <-
            paste("M1/M2/M3/M6; asset di rete e dati verificati allo Step 08.",
            base::paste0(
              "Lo spessore, lo stile delle linee e le quote ",
              "non sono inferiti dai soli pixel."
            ))
        } else if (i <= 7L) {
          k <- i - 4L
          if (!inherits(aggregates, "error") &&
              !inherits(historical_ei, "error")) {
            raw <- aggregates$ei$EI[aggregates$ei$rete == covariates[k]]
            ref <- historical_ei$EI[historical_ei$rete == covariates[k]]
            difference <- max(abs(drop(scale(raw)) - drop(scale(ref))))
            row$numeric_equivalence <- if (difference == 0)
              "IDENTICAL" else "DIFFERENT"
            row$notes <- sprintf(base::paste0(
              "Valori z entro rete, media 0 e DS 1. ",
              "Scarto z Mac/archivio %.8g. Nota: %s"
            ),
                                 difference, substr(note, 1L, 120L))
          }
        } else {
          k <- i - 7L
          if (!inherits(bootstrap, "error") &&
              !inherits(bootstrap_cs, "error") &&
              !inherits(bootstrap_curve, "error")) {
            cur <- bootstrap_curve[bootstrap_curve$rete == covariates[k], ]
            cs <- bootstrap_cs$CS[bootstrap_cs$rete == covariates[k]]
            bands <- t(vapply(cur$drop_nominale, function(p) stats::quantile(
              bootstrap[[covariates[k]]][bootstrap$valida &
                bootstrap$drop_nominale == p],
              c(.025, .975), type = 6L, names = FALSE), numeric(2)))
            band_delta <- max(abs(bands - as.matrix(cur[, c("q025", "q975")])))
            j <- match(cs, cur$drop)
            descriptor <- function(x) grepl(x, note, fixed = TRUE)
            observed <- sub("^0", "", decimal(cs))
            notes_ok <- length(cs) == 1L && !is.na(j) &&
            descriptor(paste("CS(.70) =", observed)) &&
              descriptor(paste(cur$superano_070[j],
                  "repliche su", cur$validi[j]))
            row$numeric_equivalence <- if (notes_ok)
              "NOTA CS CONCORDE" else "WARNING"
            row$notes <-
              sprintf(paste("CS %s; %d superamenti su %d alla quota critica.",
               base::paste0(
                 "Fascia centrale tipo 6, CSV tipo 7; scarto massimo fra ",
                 "convenzioni %.8g."
               ),
               base::paste0(
                 "Asse x: percentuale mantenuta, in ordine inverso; y: ",
                 "Pearson da -1 a 1."
               )),
               observed, cur$superano_070[j], cur$validi[j], band_delta)
          }
        }
        if (i >= 5L) {
          measured <- tryCatch(audit_raster_values(i,
              fig$path, ei = aggregates$ei,
                    bootstrap = bootstrap_curve), error = identity)
          if (inherits(measured, "error")) {
            record(paste0(id, ".values"), "12",
                   "Coordinate numeriche dei marker nel Word",
                   "valori entro un pixel per asse",
                   conditionMessage(measured), "FAIL")
          } else if (measured$tested) {
            extra <- if (i >= 8L)
              paste0("; scarto x ", display(measured$delta_x),
                    " per ", display(measured$resolution_x),
                    " per pixel") else ""
            verify(paste0(id, ".values"), "12",
                   "Coordinate numeriche dei marker nel Word",
                   "valori entro un pixel per asse",
                   paste0(measured$points, " marker; scarto y ",
                          display(measured$delta), extra),
                   measured$ok, measured$delta,
                   paste0("≤ ", display(measured$resolution)),
                   measured$detail, cross = TRUE)
            row$numeric_equivalence <- if (measured$ok)
              "AGREES_AT_ONE_PIXEL" else "WARNING"
            row$notes <- paste0(row$notes, " ",
              measured$detail, " Scarto massimo asse valori ",
                    display(measured$delta), " per ",
                    display(measured$resolution),
                                " per pixel", extra, ".")
          } else {
            record(paste0(id, ".values"), "12",
                   "Coordinate numeriche dei marker nel Word",
                   "marker disponibili in un raster calibrato",
                   measured$detail, "NOT_TESTED")
          }
        }
        row$status <- if ((i <= 4L || nzchar(rendered_dir)) &&
                          !usable(local_graphics[i])) {
          "FAIL"
        } else if (row$pixel_identity == "IDENTICAL" &&
        row$numeric_equivalence != "WARNING") {
          "PASS"
        } else if (row$pixel_identity == "DIFFERENT" ||
        row$numeric_equivalence == "WARNING") {
          "WARNING"
        } else "NOT_TESTED"
        if (row$pixel_identity == "NOT_TESTED") {
          row$notes <- paste(row$notes,
            "Confronto con il PNG editoriale locale non eseguito.")
        }
        row
      }, error = function(e) {
        row$status <- "FAIL"
        row$notes <- conditionMessage(e)
        row
      })
      figure_audit[i, ] <- outcome
      record(id, "12", paste("Figura", i, "della tesi"),
             "immagine accessibile e confronto con PNG locale",
             paste(outcome$pixel_identity,
                   outcome$numeric_equivalence, sep = " / "),
             outcome$status, detail = outcome$notes,
             required = i <= 4L || nzchar(rendered_dir))
    }
    bound <- sum(figure_audit$archive_binary_identity == "IDENTICAL")
    compiled <- sum(figure_audit$archive_binary_identity != "NOT_TESTED")
    record("12.thesis.figure.archived", "12",
           "Asset Word contro il documento d'archivio",
           "10 immagini con SHA-256 e pixel verificabili",
           sprintf("%d identiche su %d confrontate", bound, compiled),
           if (bound == 10L) "PASS" else if (compiled)
             "WARNING" else "NOT_TESTED",
           required = FALSE, detail =
             "Confronto tra Word. È distinto dalle esportazioni PNG locali.")
    list(tables = table_audit, figures = figure_audit, manifest = manifest_word)
  }
  thesis_audit <- run_thesis()
  # 12.7 Audit portability from the source and the available local Git tree
  dependencies <- local({
    entries <- list()
    repo <- getOption("darktriad.validation.repo",
                      Sys.getenv("DARKTRIAD_REFERENCE_REPO"))
    if (!is.character(repo) || length(repo) != 1L || is.na(repo)) repo <- ""
    if (!nzchar(repo) && file.exists(file.path(root, ".git"))) repo <- root
    git <- unname(Sys.which("git"))
    git_read <- function(args) {
      if (!nzchar(git) || !nzchar(repo) || !dir.exists(repo))
        return(character())
      output <- tryCatch(suppressWarnings(system2(
        git, c("-C", shQuote(repo), "-c", "core.quotepath=false", args),
        stdout = TRUE, stderr = FALSE
      )), error = function(e) character())
      if (!is.null(attr(output, "status"))) character() else output
    }
    audited_ref <- ""
    revision <- ""
    requested_ref <- getOption("darktriad.validation.ref",
      Sys.getenv("DARKTRIAD_REFERENCE_REF"))
    if (!is.character(requested_ref) ||
        length(requested_ref) != 1L || is.na(requested_ref))
      requested_ref <- ""
    refs <- if (nzchar(requested_ref))
      requested_ref else c("refs/heads/main", "refs/remotes/origin/main",
                           "HEAD")
    for (ref in refs) {
      revision <- git_read(c("rev-parse", "--verify", "--end-of-options",
                             shQuote(paste0(ref, "^{commit}"))))
      if (length(revision) == 1L && grepl("^[0-9a-f]{40,64}$", revision)) {
        audited_ref <- ref
        break
      }
    }
    tracked <- if (nzchar(audited_ref))
      git_read(c("ls-tree", "-r", "--name-only", revision)) else character()
    reference_source <- function(step) {
      file <- paste0(step, "_Step.R")
      if (!file %in% tracked) return(character())
      git_read(c("show", paste0(revision, ":", file)))
    }
    source_09 <- reference_source("09")
    source_10 <- reference_source("10")
    active_local <- lapply(scripts[c("09", "10")], function(file) {
      if (usable(file)) readLines(file, warn = FALSE,
        encoding = "UTF-8") else character()
    })
    literal <- function(source, text)
      any(grepl(paste0('"', text, '"'), source, fixed = TRUE))
    archive <- character()
    # An optional archive supplies evidence only, never the active revision.
    archive_ref <- getOption("darktriad.validation.archive_ref", "")
    if (is.character(archive_ref) && length(archive_ref) == 1L &&
        !is.na(archive_ref) && nzchar(archive_ref)) {
      commit <- git_read(c("rev-parse", "--verify", "--end-of-options",
                           shQuote(paste0(archive_ref, "^{commit}"))))
      if (length(commit) == 1L && grepl("^[0-9a-f]{40,64}$", commit)) {
        archive <- git_read(c("ls-tree", "-r", "--name-only", commit))
      }
    }
    add <- function(step, kind, dependency, required,
                    local_status, git_status = "N/A",
                    evidence = "", remediation = "") {
      entries[[length(entries) + 1L]] <<- data.frame(
        step = step, kind = kind, dependency = dependency, required = required,
        local_status = local_status, git_status = git_status,
        evidence = evidence, remediation = remediation, stringsAsFactors = FALSE
      )
    }
    check_file <- function(step, kind, path, required = TRUE,
                           evidence = "", remediation = "",
                           external = FALSE, remote_required = TRUE) {
      present <- usable(file.path(root, path))
      git_status <- if (external) "EXTERNAL" else if (!length(tracked) ||
                    is.na(remote_required)) "NOT_TESTED" else
        if (!remote_required) "NOT_REQUIRED" else if (path %in% tracked)
          "TRACKED" else "MISSING"
      if (git_status == "MISSING" && path %in% archive) {
        evidence <- paste(evidence, "Presente nella ref locale dell'archivio.")
      }
      add(step, kind, path, required,
          if (present) "PASS" else if (required) "FAIL" else "NOT_TESTED",
          git_status, evidence, remediation)
    }

    # 12.7.1 Identify mandatory source files and runtime inputs
    for (step in step_ids) {
      check_file(step, "script", paste0(step, "_Step.R"),
                 evidence = "Punto di ingresso dell'analisi.",
                 remediation =
                   "Includere il file validato nel pacchetto del workflow.")
    }
    check_file("12", "script candidato", "12_Step.R", remote_required = FALSE,
               evidence = base::paste0(
                 "Validatore locale. La presenza nell'inventario Git è ",
                 "controllata separatamente."
               ))
    check_file("01", "dato autorizzato",
               "data_raw/2022_DT_Faking_Data.csv", external = TRUE,
               evidence = "Dato individuale escluso intenzionalmente da Git.",
               remediation = base::paste0(
                 "Richiedere la copia autorizzata locale e verificarne la ",
                 "SHA-256 prima dell'importazione."
               ))
    rq_files <- c("RQ3/07_M3_EI.R", "RQ3/08_M3_CS.R", "RQ3/Grafici_RQ3.R")
    for (step in c("09", "10")) {
      remote_source <- if (step == "09") source_09 else source_10
      for (path in rq_files) {
        local_uses <- literal(active_local[[step]], basename(path))
        known <- length(remote_source) > 0L
        remote_uses <- if (known) literal(remote_source, basename(path)) else NA
        if (local_uses || isTRUE(remote_uses)) {
          check_file(step, "source storico", path, required = local_uses,
                     remote_required = remote_uses,
                     evidence = paste("Locale:", if (local_uses)
                       "usato" else "assente dal flusso",
                         "ramo auditato:", if (!known) "non verificato"
                         else if (remote_uses)
                           "usato nel calcolo integrale" else "non richiesto"),
                     remediation = base::paste0(
                       "Integrare le funzioni chiamate, inclusi gli helper ",
                       "dei worker PSOCK."
                     ))
        }
      }
    }
    archive_guards <- c(
    "Replica/Results_Dark_Triad/Step04_DD_Psychonetrics/03_Omega.csv"
      = "edge_path",
    "Replica/Results_Dark_Triad/Step05_DD_Expected_Influence/tutti/01_DD_EI.csv"
      = "ei_path"
    )
    for (path in names(archive_guards)) {
      required_archive <- function(source) {
        literal(source, basename(path)) && literal(source, "Replica") &&
          !any(grepl(paste0("if (file.exists(", archive_guards[[path]], "))"),
               source, fixed = TRUE))
      }
      local_archive <- required_archive(active_local[["09"]])
      remote_archive <- if (length(source_09))
        required_archive(source_09) else NA
      check_file("09", if (local_archive || isTRUE(remote_archive))
                 "replica richiesta" else
                   "riferimento editoriale o scientifico",
                   path, required = local_archive,
                 remote_required = remote_archive,
                 evidence = paste("Benchmark aggregato. Locale:",
                   if (local_archive) "obbligatorio."
                                 else "facoltativo.", "Ramo auditato:",
                                 if (is.na(remote_archive)) "non verificato."
                    else if (remote_archive)
                      "obbligatorio." else "facoltativo."),
                 remediation = base::paste0(
                   "Fornire i soli aggregati autorizzati ",
                   "con impronta quando disponibili."
                 ))
    }
    for (path in c("Stampa/Tabelle_01_09.R",
                   "Stampa/Tabelle_10_21.R", "Stampa/Tabelle_22_23.R",
                   "Stampa/Tabelle_24_29.R", "Stampa_M3/Figure_5_6_7_M3.R",
                   "Stampa_M3/Figure_8_9_10_M3.R", "Modelli/Chiave_item.csv",
                   "Scrittura/Dirty_Dozen_Tabelle_1-29_Figure_1-10.docx",
                   "Replica/RQ3/Step08/01_Repliche.csv",
                   "Replica/Step10_Wald/02_Wald_congiunti.csv")) {
      check_file("12", "riferimento editoriale o scientifico",
                 path, required = FALSE,
                 evidence = base::paste0(
                   "Riferimento utile al controllo, estraneo al calcolo ",
                   "analitico 00–11."
                 ),
                 remediation = base::paste0(
                   "Documentare distribuzione, versione e impronta dei ",
                   "riferimenti da usare nella validazione."
                 ))
    }
    for (step in c("10", "11")) {
      path <-
        "Results_Dark_Triad/Step09_Expected_Influence_M3/04_Stime_aggregate.rds"
      add(step, "output a monte", path, TRUE,
          if (usable(file.path(root, path))) "PASS" else "FAIL", "GENERATED",
          base::paste0(
            "Generato dallo Step 09 durante la ",
            "sequenza; non è un input da tracciare."
          ))
    }
    input <- do.call(rbind, entries)
    missing_local <-
      unique(input$dependency[input$required & input$local_status == "FAIL"])
    verify("12.dependencies.local", "12", "Dipendenze obbligatorie su disco",
           "Tutti i file locali obbligatori disponibili",
           if (length(missing_local)) fmt(missing_local) else "Disponibili",
           !length(missing_local))

    if (length(tracked)) {
      record("12.dependencies.git_tree", "12",
             "Struttura del repository locale di riferimento",
             "Inventario Git di una ref locale verificabile",
             paste(audited_ref, revision,
                   paste(length(tracked), "file tracciati")), "PASS",
             detail =
               "Lettura di git ls-tree, senza rete o modifica della copia Git.")
      missing_repo <- unique(input$dependency[input$step != "12" &
                       (input$required | input$kind %in% c("source storico",
                           "replica richiesta")) &
                       input$git_status == "MISSING"])
      verify("12.dependencies.clean_clone", "12",
             "Sufficienza statica del clone per eseguire 00–11",
             base::paste0(
               "Sorgenti e benchmark resi obbligatori ",
               "dall'effettivo codice di ramo"
             ),
             if (length(missing_repo))
               fmt(missing_repo) else "Tutti i file obbligatori tracciati",
             !length(missing_repo),
             detail = base::paste0(
               "Dataset esterno autorizzato; output generati in sessione. Lo ",
               "Step 12 è valutato separatamente."
             ))
      optional_archive <- unique(
        input$dependency[input$kind == "riferimento editoriale o scientifico" &
                    input$git_status == "MISSING"])
      verify("12.dependencies.validation_bundle",
             "12", "Sorgente della verifica nel clone",
             "12_Step.R tracciato",
             if ("12_Step.R" %in% tracked) "presente" else "assente",
             "12_Step.R" %in% tracked,
             detail = paste("Riferimenti di verifica esterni o assenti:",
                            fmt(optional_archive)))
      readme <- git_read(c("show", paste0(revision, ":README.md")))
      stale_readme <- any(grepl("Run_00_08.R", readme, fixed = TRUE)) &&
        !"Run_00_08.R" %in% tracked
      if (length(readme)) record("12.dependencies.readme",
        "12", "Comandi di avvio documentati",
        "Script indicati dal README disponibili nel ramo",
        if (stale_readme)
          "Il README indica Run_00_08.R, che non è tracciato." else
          "Nessun riferimento obsoleto a Run_00_08.R rilevato",
        if (stale_readme) "WARNING" else "PASS", required = FALSE)
      same <- seq_along(scripts)
      guard("12", "12.dependencies.git_blob.read",
            "Confronto degli script locali con i blob Git", {
        hash <- vapply(scripts[same], function(path) {
          if (!usable(path)) return(NA_character_)
          x <- git_read(c("hash-object", "--no-filters", "--", shQuote(path)))
          if (length(x) == 1L) x else NA_character_
        }, character(1))
        expected <- vapply(basename(scripts[same]), function(path) {
          x <- git_read(c("rev-parse", paste0(revision, ":", path)))
          if (length(x) == 1L) x else NA_character_
        }, character(1))
        verified <- !is.na(hash) & !is.na(expected) & hash == expected
        if (length(verified)) verify(
          "12.dependencies.git_blob", "12",
          "Identità di contenuto degli script tracciati",
          paste(length(same), "blob identici agli script locali"),
          paste(sum(verified), "/", length(same)), all(verified),
          detail = if (!all(verified)) paste("File con contenuto diverso:",
            fmt(basename(scripts[same])[!verified])) else ""
        )
        for (i in seq_along(same)) {
          path <- scripts[[same[i]]]
          reference_blob <- if (!is.na(expected[i]) &&
            dir.exists(repo) && usable(file.path(repo, basename(path))) &&
              identical(git_read(c("hash-object", "--no-filters",
                    "--", shQuote(file.path(repo, basename(path))))),
                        unname(expected[i]))) sha(file.path(repo,
                        basename(path))) else NA_character_
          add(step_ids[same[i]], "allineamento script", basename(path), TRUE,
              if (verified[i]) "PASS" else "FAIL", "TRACKED",
              paste("SHA-256 locale", if (usable(path))
                    sha(path) else NA_character_,
                    "; riferimento", reference_blob,
                    "; blob locale", hash[i], "; blob di ref", expected[i]),
              base::paste0(
                "Sincronizzare espressamente la versione ",
                "di lavoro dopo la revisione."
              ))
        }
      })
    } else {
      record("12.dependencies.git_tree", "12",
             "Struttura del repository locale di riferimento",
             "Clone Git leggibile e git disponibile",
             "Nessuna ref verificabile",
             "NOT_TESTED", detail =
               "Indicare darktriad.validation.repo o DARKTRIAD_REFERENCE_REPO.")
      record("12.dependencies.clean_clone", "12",
             "Sufficienza statica del clone con il solo dataset",
             "Inventario Git dei sorgenti e benchmark",
             "Nessuna ref verificabile", "NOT_TESTED")
      record("12.dependencies.validation_bundle",
             "12", "Sorgente della verifica nel clone",
             "12_Step.R tracciato", "Nessuna ref verificabile", "NOT_TESTED")
      record("12.dependencies.git_blob", "12",
             "Identità di contenuto degli script tracciati",
             "12 blob di riferimento", "Nessuna ref verificabile", "NOT_TESTED")
    }
    candidate <- file.path(root, "12_Step.R")
    candidate_ok <- usable(candidate) && tryCatch({
      length(parse(safe_file(candidate), encoding = "UTF-8",
                   keep.source = FALSE)) > 0L
    }, error = function(e) FALSE)
    required_rows <- c("12.dependencies.clean_clone",
                       "12.dependencies.git_blob")
    core_ok <- all(vapply(required_rows, function(id) {
      entry <- ledger$rows[[id]]
      !is.null(entry) && identical(entry$status, "PASS")
    }, logical(1)))
    blocked_core <- length(missing_local) || (length(tracked) > 0L && !core_ok)
    candidate_status <- if (!candidate_ok || blocked_core)
      "FAIL" else if (!length(tracked))
      "NOT_TESTED" else "PASS"
    record("12.dependencies.candidate_bundle", "12",
           "Verifica statica dell'aggiunta del solo validatore",
           base::paste0(
             "Sorgenti 00–11 verificati, file candidato analizzabile e input ",
             "locali obbligatori presenti"
           ),
           if (candidate_ok) paste("SHA-256 candidato",
             sha(candidate)) else "Candidato mancante o illeggibile",
           candidate_status, detail = base::paste0(
             "Il test del contenuto candidato e l’inventario del commit ",
             "esistente sono distinti."
           ))
    record("12.dependencies.worktree", "12",
           "Collocazione della cartella analitica",
           "Contesto Git dichiarato per l'audit",
           if (file.exists(file.path(root, ".git")))
             "Cartella analitica con Git" else
              base::paste0(
                "Cartella analitica senza .git; ",
                "inventario ottenuto da una copia isolata"
              ),
           if (length(tracked)) "PASS" else "NOT_TESTED")
    record("12.dependencies.run", "12",
           "Esecuzione completa 00–11 da clone pulito",
           "Run scientifico osservato con prova di partenza senza output",
           base::paste0(
             "La sola lettura dei file e della sessione non documenta lo ",
             "stato di partenza"
           ),
           "NOT_TESTED", required = TRUE,
           detail = base::paste0(
             "Per la prova end-to-end da zero occorrono log e inventario ",
             "iniziale della sessione esterna al validatore."
           ))

    # 12.7.2 Read only AST tokens, not executable analysis code
    syntax <- lapply(scripts, function(path) {
      if (!usable(path)) return(NULL)
      tryCatch(getParseData(parse(path,
            keep.source = TRUE, encoding = "UTF-8")),
               error = function(e) NULL)
    })
    for (step in step_ids) {
      tokens <- syntax[[step]]
      if (is.null(tokens)) {
        add(step, "analisi statica", basename(scripts[[step]]), TRUE, "FAIL",
            evidence = "Sorgente mancante o non analizzabile.")
        next
      }
      source_calls <- tokens$line1[tokens$token == "SYMBOL_FUNCTION_CALL" &
        tokens$text == "source"]
      if (length(source_calls)) add(step, "chiamata source()",
        basename(scripts[[step]]), TRUE, "PASS",
                    evidence = paste("Chiamate dinamiche alle righe",
                      fmt(source_calls),
                    "con percorsi descritti nelle righe source storico."))
      packages <- sort(unique(tokens$text[tokens$token == "SYMBOL_PACKAGE"]))
      if (length(packages))
        add(step, "namespace dichiarati", fmt(packages), TRUE, "PASS",
                    evidence =
                      "Chiamate namespace rilevate nell'AST del sorgente.")
    }
    parsed <- !vapply(syntax, is.null, logical(1))
    verify("12.dependencies.parse", "12",
           "Analisi sintattica statica degli script 00–11",
           "12 script R leggibili e analizzabili",
           paste(sum(parsed), "/ 12"), all(parsed))
    literals <- unlist(lapply(syntax, function(tokens) {
      constants <- tokens$text[tokens$token == "STR_CONST"]
      vapply(constants, function(value)
             as.character(parse(text = value)[[1L]])[1L], character(1))
    }), use.names = FALSE)
    absolute <- unique(
      grep("^(/[^/[:space:]]|~[^/[:space:]]*/|[A-Za-z]:[/\\\\]|\\\\\\\\)",
                            literals, value = TRUE))
    homes <- absolute[startsWith(absolute, "~/")]
    fixed <- setdiff(absolute, homes)
    if (length(fixed)) add(
      "12", "percorso assoluto", fmt(fixed), TRUE, "FAIL",
      remediation = "Ricavare i percorsi dalla directory del progetto."
    )
    if (length(homes)) add(
      "01", "scorciatoia locale", fmt(homes), FALSE, "WARNING",
      evidence = base::paste0(
        "Percorsi di ricerca aggiuntivi; ",
        "il percorso canonico è data_raw."
      ),
      remediation = base::paste0(
        "Configurare il run offline con il CSV già ",
        "nella directory canonica."
      )
    )
    verify("12.dependencies.paths", "12",
           "Percorsi assoluti personali nei letterali R",
           "Nessun percorso fisso assoluto",
           if (length(fixed)) fmt(fixed) else "Nessuno",
           !length(fixed), detail = base::paste0(
             "Ricerca statica dei letterali; le scorciatoie opzionali ~/ sono ",
             "elencate separatamente."
           ))
    installs <- vapply(syntax, function(tokens) {
      !is.null(tokens) && any(tokens$token == "SYMBOL_FUNCTION_CALL" &
        tokens$text == "install.packages")
    }, logical(1))
    verify("12.dependencies.install", "12",
           "Installazione automatica negli script analitici",
           "Nessuna chiamata a install.packages",
           paste(sum(installs), "script con chiamate"), !any(installs))
    add("01", "rete opzionale",
        "darktriad.offline e darktriad.supplements", FALSE, "WARNING",
        evidence = base::paste0(
          "01_Step.R può chiamare OSF per file non presenti se la modalità ",
          "offline non è attivata."
        ),
        remediation = base::paste0(
          "Attivare offline e disattivare supplementi nel futuro runner; ",
          "verificare il CSV locale prima di source()."
        ))

    # 12.7.3 Resolve the declared shared-workspace object graph
    producers <- c(
      project_root_dir = "00", results_root_dir = "00",
      setNames(rep("00", length(step_ids)), paste0("output_dir_", step_ids)),
      raw_imported_data = "01",
      source_data_file = "01", source_provenance = "01",
      item_blocks = "01", group_counts = "01",
      dd_key = "02", registry_tables = "02",
      dd_descriptive_tables = "03", dd_ggm_results = "05", dd_ei_results = "07"
    )
    configured_inputs <- lapply(step_ids, function(step) {
      tokens <- syntax[[step]]
      if (is.null(tokens)) return(character())
      line_text <- readLines(scripts[[step]], encoding = "UTF-8", warn = FALSE)
      start <- grep("^  required <- c[(]", line_text)
      if (step == "01") start <- grep("^  paths <- c[(]", line_text)
      if (length(start) != 1L) return(character())
      if (grepl("[)]$", line_text[start])) {
        end <- start
      } else {
        end <- which(seq_along(line_text) > start &
                     grepl("^  [)]$", line_text))[1L]
      }
      expr <- parse(text = line_text[start:end])[[1L]][[3L]]
      stopifnot(is.call(expr), identical(expr[[1L]], as.name("c")))
      as.character(as.list(expr)[-1L])
    })
    bad_order <- character()
    for (i in seq_along(step_ids)) {
      step <- step_ids[i]
      needed <- configured_inputs[[i]]
      for (object in needed) {
        producer <- unname(producers[object])
        ok <- !is.na(producer) && producer < step
        add(step, "oggetto condiviso", object, TRUE, if (ok) "PASS" else "FAIL",
            evidence = if (ok) paste("Pubblicato dallo Step",
              producer) else "Produttore non risolto o non precedente.",
            remediation = "Eseguire gli step in ordine in un unico ambiente R.")
        if (!ok) bad_order <- c(bad_order, paste(step, object, sep = "/"))
      }
    }
    verify("12.dependencies.workspace", "12",
           "Ordine dei produttori degli oggetti condivisi dichiarati",
           base::paste0(
             "Ogni oggetto obbligatorio ha un ",
             "produttore precedente; nessun ciclo"
           ),
           if (length(bad_order)) fmt(bad_order) else
             paste(sum(lengths(configured_inputs)), "archi statici validi"),
           !length(bad_order) && all(parsed),
           detail = base::paste0(
             "Step 10–11 accettano percorsi del workspace opzionali; l'audit ",
             "non ha effettuato source() degli step."
           ))
    add("10", "oggetto condiviso opzionale",
        "dd_ggm_results$models$M3", FALSE, "PASS",
        evidence = base::paste0(
          "Fornito dallo Step 05; in sua assenza lo Step ",
          "10 ricostruisce un M3 di partenza."
        ))
    if (any(vapply(active_local, literal, logical(1),
                   "00_Setup_Importazione.R"))) {
      add("09", "source storico opzionale", "00_Setup_Importazione.R", FALSE,
          if (usable(file.path(root, "00_Setup_Importazione.R")))
            "PASS" else "NOT_TESTED",
          "N/A", "Riferimento condizionale rilevato nel sorgente locale.")
    }

    # 12.7.4 Record installed packages, graphics
    #        capabilities and execution preconditions
    packages <- c("lavaan", "psychonetrics", "qgraph",
                  "ggplot2", "gtable", "base64enc")
    version <- function(name)
      tryCatch(as.character(utils::packageVersion(name)),
                                      error = function(e) NA_character_)
    versions <- vapply(packages, version, character(1))
    for (i in seq_along(packages)) {
      add("00", "pacchetto R", packages[i], TRUE,
          if (is.na(versions[i])) "FAIL" else "PASS",
          evidence = if (is.na(versions[i]))
            "Assente nelle librerie R locali." else versions[i],
          remediation = base::paste0(
            "Verificare le versioni prima del run; ",
            "nessuna installazione automatica."
          ))
    }
    verify("12.dependencies.packages", "12",
           "Pacchetti obbligatori dello Step 00",
           "Sei namespace manutenuti disponibili",
           fmt(paste(packages,
                     ifelse(is.na(versions), "assente", versions), sep = "=")),
           all(!is.na(versions)), detail =
             "Riscontro nelle librerie installate; non carica i namespace.")
    has_zip <- nzchar(unname(Sys.which("zip"))) || !is.na(version("zip"))
    add("00", "utility o pacchetto R",
        "zip (comando di sistema o pacchetto)", TRUE,
        if (has_zip) "PASS" else "FAIL",
        evidence = "Step 00 richiede il pacchetto zip in assenza del comando.")
    verify("12.dependencies.zip", "12", "Alternativa portabile per zip",
           "Utility zip o pacchetto R disponibile",
           if (has_zip) "Presente" else "Assente", has_zip)
    optional <- c("rstudioapi", "xml2", "pdftools", "png")
    opt_versions <- vapply(optional, version, character(1))
    for (i in seq_along(optional)) add(
      if (optional[i] == "rstudioapi") "00" else "12",
      "pacchetto R opzionale", optional[i], FALSE,
      if (is.na(opt_versions[i])) "NOT_TESTED" else "PASS", evidence = ifelse(
        is.na(opt_versions[i]), "Assente", opt_versions[i]),
      remediation = base::paste0(
        "Serve alla funzione di individuazione editor, lettura Word o ",
        "ispezione dei file grafici."
      )
    )
    caps <- capabilities(c("png", "cairo", "sockets"))
    add("08", "dispositivo grafico",
        "PNG, Cairo/Arial oppure PDF/Helvetica", TRUE,
        if (isTRUE(caps[["png"]])) "PASS" else "FAIL",
        evidence = paste("Cairo", caps[["cairo"]],
          "; bitmapType", getOption("bitmapType")),
        remediation = base::paste0(
          "Dichiarare backend e font per risultati pixel-identici; ",
          "verificare i fallback headless."
        ))
    add("08", "font", "Arial; Helvetica/sans", FALSE, "NOT_TESTED",
        evidence = base::paste0(
          "Famiglie esplicite nel codice; disponibilità effettiva non ",
          "dedotta dal nome."
        ),
        remediation =
          "Verificare i font realmente risolti sul sistema di destinazione.")
    add("10", "parallelismo locale", "parallel PSOCK / socket locale", FALSE,
        if (isTRUE(caps[["sockets"]])) "PASS" else "NOT_TESTED",
        evidence = base::paste0(
          "Capability R statica; l'apertura reale ",
          "delle porte non è stata provata."
        ),
        remediation =
          "Usare darktriad.bootstrap.cores=1L quando PSOCK è bloccato.")
    add("12", "ambiente",
        paste(Sys.info()[["sysname"]], R.version$arch), FALSE, "PASS",
        evidence = paste(R.version.string, ";", R.version$platform),
        remediation = base::paste0(
          "Archiviare versione di R, BLAS, compilatore e pacchetti; ripetere ",
          "su un secondo ambiente per verificarne la portabilità."
        ))
    verify("12.dependencies.png", "12",
           "Capability PNG dell'installazione locale",
           "Supporto PNG di R", paste(caps[["png"]]), isTRUE(caps[["png"]]),
           detail = base::paste0(
             "La presenza di Cairo, il dispositivo effettivo e i font ",
             "influiscono sui pixel."
           ))
    record("12.dependencies.portable_run", "12",
           "Portabilità dinamica su altri sistemi operativi",
           "Esecuzioni osservate su sistemi aggiuntivi",
           paste(Sys.info()[["sysname"]], R.version$arch),
           "NOT_TESTED", required = FALSE,
           detail = base::paste0(
             "Nessuna prova multipiattaforma, nessuna nuova connessione PSOCK ",
             "o renderizzazione."
           ))
    do.call(rbind, entries)
  })

  # Record the output references and code used in
  # this audit, outside the result tree.
  manifest_parts[["validator"]] <- manifest_rows("12",
    file.path(root, "12_Step.R"), "script di verifica")
  reference_rows <- dependencies[dependencies$kind %in% c(
    "source storico", "replica richiesta",
    "riferimento editoriale o scientifico"
  ) & usable(file.path(root, dependencies$dependency)), ]
  for (step in unique(reference_rows$step)) {
    manifest_parts[[paste0("references-", step)]] <- manifest_rows(
      step, file.path(root, reference_rows$dependency[reference_rows$step ==
          step]), "riferimento locale"
    )
  }

  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  ## 12.8 Summarize the completed and blocked checks
  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  checks <- do.call(rbind, unname(ledger$rows))
  rownames(checks) <- NULL
  dimension_labels <- c(
    internal_consistency = "A. Internal numerical consistency",
    historical_replication = "B. Historical replication",
    thesis_agreement = "C. Thesis numerical and graphical agreement",
    repository_portability = "D. Repository portability",
    end_to_end_reproducibility = "E. End-to-end computational reproducibility"
  )
  dimension_of <- function(id) {
    if (id %in% c("04.poly.reestimate", "05.fit.object", "09.robust.provenance",
                  "10.case.membership", "12.dependencies.run",
                  "12.dependencies.portable_run")) {
      return("end_to_end_reproducibility")
    }
    if (startsWith(id, "12.thesis.") || identical(id, "10.thesis.bands"))
      return("thesis_agreement")
    if (startsWith(id, "12.dependencies.") || grepl("^[0-9]{2}[.]script", id))
      return("repository_portability")
    if (grepl("[.](archive|replica)([.]|$)", id) ||
        id %in% c("09.replica", "10.archive", "11.replica", "02.study.paper",
                  "05.convergence.report"))
      return("historical_replication")
    "internal_consistency"
  }
  checks$dimension <- vapply(checks$id, dimension_of, character(1))
  criteria_class <- function(id, fallback) {
    if (id == "04.archive.correlations")
      return("avviso archivistico documentato")
    if (startsWith(id, "04.archive."))
      return("diagnostica di precisione sulle 41 esportazioni")
    if (id %in% paste0("09.replica.", c("omega", "se_MLR", "EI")))
      return("criterio archivistico RQ3")
    if (id == "09.replica.report")
      return("formato del CSV di scarti locale obbligatorio")
    if (id == "09.replica.coherence")
      return("riconciliazione dei massimi entro la precisione del CSV")
    if (id %in% c("07.archive.residual", "09.replica.ranks", "09.replica.rds"))
      return("coerenza della differenza tra ambienti")
    if (id %in% c("10.archive.decisions",
                  "11.replica.decisions", "11.replica.DD5"))
      return("stabilità delle decisioni")
    if (id == "11.replica.same.rds")
      return("coerenza sullo stesso RDS d'archivio")
    if (id %in% c("05.archive.benchmark",
                  "10.archive.numeric", "11.replica.numeric"))
      return("scostamento numerico tra ambienti")
    if (grepl("^12[.]thesis[.]figure[.][0-9]+[.]values$", id))
      return("risoluzione dei marker del raster")
    if (fallback == "thesis_agreement")
      return("precisione editoriale o confronto grafico")
    if (fallback == "internal_consistency")
      return("coerenza interna o tra export locali")
    unname(dimension_labels[fallback])
  }
  checks$criteria_scope <- mapply(criteria_class,
    checks$id, checks$dimension, USE.NAMES = FALSE)
  cross_step <- checks[checks$cross_step, , drop = FALSE]
  count <- function(checks, step, section = "step", label = step) {
    counts <- table(factor(checks$status, levels = states))
    blocked <- checks$required & checks$status %in% c("FAIL", "NOT_TESTED")
    status <- if (any(checks$status == "FAIL")) "FAIL"
      else if (any(blocked) ||
               !any(checks$status %in% c("PASS", "WARNING"))) "NOT_TESTED"
      else if (any(checks$status != "PASS")) "WARNING"
      else "PASS"
    data.frame(step = step, section = section,
               label = label, total = nrow(checks),
      PASS = as.integer(counts[1L]), WARNING = as.integer(counts[2L]),
      FAIL = as.integer(counts[3L]), NOT_TESTED = as.integer(counts[4L]),
      required_blocked = sum(blocked),
      validation_complete = nrow(checks) > 0L &&
      !any(blocked) && !any(checks$status == "FAIL"),
      status = status)
  }
  dimensions <- do.call(rbind, lapply(names(dimension_labels), function(key) {
    count(checks[checks$dimension == key, , drop = FALSE],
          key, "dimension", dimension_labels[[key]])
  }))
  by_step <- do.call(rbind, lapply(c(step_ids, "12"), function(step) {
    count(checks[checks$step == step, , drop = FALSE], step)
  }))
  total <- count(checks, "TOTAL", "overall")
  summary <- rbind(by_step, dimensions, total)
  verdict <- total$status

  # Compare with the preserved verification without
  # assigning retroactive dimension statuses.
  previous_dir <- getOption("darktriad.validation.previous",
                            Sys.getenv("DARKTRIAD_VALIDATION_PREVIOUS_DIR",
                              unset = target))
  previous_csv <- file.path(previous_dir, "02_Validation_Checks.csv")
  previous_checks <- if (usable(previous_csv))
    tryCatch(read_csv(previous_csv), error = function(e) NULL) else NULL
  before_after <- data.frame()
  status_changes <- data.frame()
  if (!is.null(previous_checks) &&
      all(c("id", "status") %in% names(previous_checks))) {
    before <- count(previous_checks, "Precedente", "overall")
    after <- total
    after$step <- "Revisionato"
    before_after <- rbind(before, after)
    ids <- union(previous_checks$id, checks$id)
    a <- previous_checks$status[match(ids, previous_checks$id)]
    b <- checks$status[match(ids, checks$id)]
    a[is.na(a)] <- "assente"
    b[is.na(b)] <- "assente"
    status_changes <- data.frame(id = ids[a != b],
      prima = a[a != b], dopo = b[a != b])
  }
  manifest <- do.call(rbind,
                      unname(c(manifest_parts, list(thesis_audit$manifest))))
  rownames(manifest) <- NULL
  manifest <- manifest[!duplicated(manifest$relative_path), , drop = FALSE]
  test_path <- getOption("darktriad.validation.test_evidence",
                         Sys.getenv("DARKTRIAD_VALIDATION_TEST_EVIDENCE",
                           unset = ""))
  test_evidence <- if (nzchar(test_path) && usable(test_path)) {
    tryCatch(read_csv(test_path), error = function(e) NULL)
  } else NULL
  markdown <- function(data, columns = names(data)) {
    if (!nrow(data)) return("Nessuna voce.")
    escape <- function(x) {
      y <- ifelse(is.na(x), "", as.character(x))
      gsub("|", "\\|", gsub("[\r\n]+", " ", y), fixed = TRUE)
    }
    cells <- lapply(data[columns], escape)
    header <- paste0("| ", paste(columns, collapse = " | "), " |")
    rule <- paste0("| ",
                   paste(rep("---", length(columns)), collapse = " | "), " |")
    c(header, rule, apply(as.data.frame(cells), 1L, function(row) {
      paste0("| ", paste(row, collapse = " | "), " |")
    }))
  }
  findings <- checks[checks$status != "PASS", , drop = FALSE]
  blocked <- findings[findings$required &
                      findings$status %in% c("FAIL", "NOT_TESTED"), ]
  tolerance_notes <- c(
    "## Provenienza e applicabilità delle soglie",
    "",
    "| Controlli | Criterio | Fonte e perimetro |",
    "| --- | --- | --- |",
    base::paste0(
      "| 00–02: schema, chiavi, conteggi, hash, score ricostruiti | ",
      "Uguaglianza esatta, anche tra item, esiti e identificativi | Step ",
      "01 e 02, regole discrete. Il limite < 1e-7 di 02_Step.R:244–247 ",
      "riguarda la stima dei coefficienti da arrotondare. i punteggi ",
      "prodotti si controllano esattamente dopo l'arrotondamento. |"
    ),
    base::paste0(
      "| 02.registry.values, 02.table1.values, 02.study.values | Scarto ",
      "assoluto < 1e-12 | Limite tecnico del validatore per confronto ",
      "tra salvataggio decimale e ricalcolo dello stesso input. Il ",
      "confronto con l'articolo resta distinto e usa l'arrotondamento a ",
      "due decimali di 02_Step.R:329–331. |"
    ),
    base::paste0(
      "| 02.archive.match, 03.archive.match | Scarto assoluto < 1e-12 | ",
      "Metro stretto del validatore per le riproduzioni numeriche ",
      "archiviate qui raccolte. Non è un criterio metodologico imposto ",
      "dall'archivio. Verifica.R:35–55 usa > 1e-6 soltanto come avviso ",
      "per le tre tabelle descrittive 03/04/05, la tabella delle ",
      "correlazioni e i sei file fit/Omega/Holm elencati, dopo ",
      "uguaglianza di schema, categorie e NA. |"
    ),
    base::paste0(
      "| 03.csv.values.1–8 | Scarto assoluto < 1e-12 | Limite tecnico ",
      "del validatore per ricostruzione delle stesse quantità sui dati ",
      "importati e lettura dei decimali. L'IQR tipo 7 e il controllo ",
      "percentuali 1e-10 appartengono alla fase produttiva ",
      "03_Step.R:164,189,246. |"
    ),
    base::paste0(
      "| 04.matrix.values, simmetria, diagonali, rango | Simmetria ",
      "1e-12. diagonale Pearson/policoriche unitaria entro < 1e-10. ",
      "autovalore minimo Pearson M6 > 1e-8 e rango 12 | ",
      "04_Step.R:157–187,207–219. Ricalcolo locale ",
      "Pearson/covarianze/parziali entro < 1e-12 è un limite tecnico ",
      "dell'audit per risultati derivati e arrotondamento CSV. La soglia ",
      "di simmetria non misura concordanza tra due matrici. |"
    ),
    base::paste0(
      "| 04.pairs.792, 04.m6.396, 04.diagnostics.m6 e .poly | Scarto ",
      "assoluto < 1e-12 | Controllo tecnico delle esportazioni e delle ",
      "loro identità aritmetiche sullo stesso input. ",
      "04_Step.R:189–202,214–229 definisce la derivazione. Non si ",
      "applica al confronto fra ottimizzazioni su piattaforme diverse. |"
    ),
    base::paste0(
      "| Step 04, confronto storico ufficiale della tabella lunga | ",
      "Avviso se scarto assoluto > 1e-6 | Verifica.R:35–55 si applica ",
      "qui a Step03_DD_Matrici/03_Correlazioni.csv storico ↔ uno dei 41 ",
      "moderni. non autorizza estensione alle 36 matrici o alle altre ",
      "quattro tabelle di controllo. |"
    ),
    base::paste0(
      "| Step 04, verifica di precisione sulle 41 esportazioni contro ",
      "replica | < 1e-12 come diagnosi storica stretta, distinta ",
      "dall'avviso ufficiale | Dossier ",
      "Verifiche/Rapporto_Step_04.md:8–11,34–42,55–82. 74 policoriche e ",
      "15 valori derivati superano il metro diagnostico. 3,350123e-8 non ",
      "supera l'avviso su 03_Correlazioni. I valori sono preservati, con ",
      "l'interpretazione condizionata alla natura del controllo. |"
    ),
    base::paste0(
      "| 05.fit.criteria e 06.rq2.criteria | AIC/BIC < 1e-6 | ",
      "Stampa/Tabelle_22_23.R:28–29 e 06_Step.R:174–176 per le stesse ",
      "formule. Estensione del validatore ai delta del medesimo input. ",
      "La selezione delle minime AIC/BIC è un confronto separato. |"
    ),
    base::paste0(
      "| 05.omega.equality, 08.figure.weights e .ei, 09.step05.edges | ",
      "Scarto assoluto < 1e-8 | 05_Step.R:287. 07_Step.R:177. ",
      "08_Step.R:154–155 per parametri condivisi, 10_Step.R:129 per ",
      "confronto dei pesi del fit. Applicazione allo stesso output ",
      "numerico e agli SE/ricostruzioni è una ",
      "scelta tecnica del validatore. |"
    ),
    base::paste0(
      "| 05.omega.m6 | Scarto assoluto < 1e-12 | Limite tecnico Step 12 ",
      "per confronto locale tra due calcoli: fit M6 saturo e inversa ",
      "Pearson di 04_Step.R:208–216. Non è un limite archivistico. |"
    ),
    base::paste0(
      "| 05.test.robust, 06.tests.source, 06.holm | Scarto p < 1e-8, χ² ",
      "< 1e-6, Holm < 1e-12 | 06_Step.R:142–149 verifica identità di ",
      "fit/test e ricalcola Holm. < 1e-12 è limite tecnico dell'audit ",
      "per ricalcolare Holm dai p grezzi. |"
    ),
    base::paste0(
      "| 07.ei.omega e 07.archive.residual | Scarto assoluto < 1e-8 | ",
      "07_Step.R:177–189 dà il limite < 1e-8 ai pesi condivisi, mentre ",
      "Verifica.R:18–29 usa < 1e-10 per la somma dei corrispondenti ",
      "pesi. Il limite di Step 12 alla somma/residuo è una scelta ",
      "tecnica più larga, distinta dalla ",
      "concordanza puntuale con la replica. |"
    ),
    base::paste0(
      "| 08.figure.coordinates, .png, .pdf.geometry | Coordinate esatte. ",
      "< 0,1 ppi. < 1e-6 pt | 08_Step.R:166–172,329–354 specifica ",
      "coordinate, dimensioni e 600 ppi. Le tolleranze sui metadati sono ",
      "scelte di validazione, per densità PNG discreta o lettura ",
      "geometria PDF. Non sono limiti di stima. |"
    ),
    base::paste0(
      "| 09.covariance, .se, .ei.incidence, .step07.ei | Simmetria 1e-10 ",
      "e PD. SE < 1e-7. EI < 1e-9 | 11_Step.R:117,129–145 per V dopo ",
      "simmetrizzazione, 09_Step.R:146,178,273–301 per simmetria prima ",
      "di simmetrizzare e riscontri SE/EI. La tolleranza 1e-8 di Step 09 ",
      "sul sandwich e prima del passo di simmetrizzazione non è un ",
      "limite per confronto d'archivio. |"
    ),
    base::paste0(
      "| 09.ei.z, .csv.rds, .replica.coherence, .replica.rds | z/CSV < ",
      "1e-10. Riconciliazione dei massimi entro 15 cifre significative ",
      "del CSV. Residuo < 1e-9 | RQ3/Verifica_RQ3.R:10–12,16–29 usa 1e-9 ",
      "sul confronto numerico interno. Il residuo verifica le differenze ",
      "del solo RDS storico, che è facoltativo. |"
    ),
    base::paste0(
      "| 09.replica.omega, .se_MLR ed .EI | Scarto assoluto strettamente ",
      "< 1e-4 | 09_Step.R e RQ3/07_M3_EI.R:175. Le misure usano il CSV ",
      "locale e i benchmark disponibili. I ranghi, la coerenza interna e ",
      "il confronto con l’RDS storico hanno controlli dedicati. |"
    ),
    base::paste0(
      "| 10.replicates.design, .curves.aggregate, .CS, ",
      ".archive.decisions | < 1e-9 a confronto interno di quote/CS. ",
      "decisioni esatte r > .70 e proporzione > .95. quantili tipo 7 ",
      "CSV, tipo 6 banda | RQ3/Verifica_RQ3.R:10–12,32–56 e ",
      "RQ3/08_M3_CS.R:68–90. Stampa_M3/Figure_8_9_10_M3.R:88,101–109. ",
      "Conteggi osservati 1986/14 e coefficienti storici sono benchmark ",
      "da tenere distinti dalla validità ",
      "strutturale e dal ricalcolo locale. |"
    ),
    base::paste0(
      "| 10.archive.numeric, 11.replica.numeric | Soglie tecniche di ",
      "notifica 1e-9, 1e-10 | Scelte del validatore per segnalare ",
      "spostamenti di stima. Non sono criteri metodologici. Non ",
      "confondere con gli esiti di decisione, testati separatamente. |"
    ),
    base::paste0(
      "| 11.wald.joint e .local, .step09.points, .replica.same.rds | ",
      "Wald < 1e-7. p e contrasti < 1e-10. corrispondenza p < .05 ",
      "esatta. IC con .975 | 11_Step.R:175–205,245–257 per le formule e ",
      "le tolleranze dei confronti tra calcoli. Per i punti esportati e ",
      "la riproduzione sullo stesso RDS d'archivio lo Step 12 usa limiti ",
      "tecnici. I confronti fra RDS diversi sono separati. |"
    ),
    base::paste0(
      "| 11.replica.DD5 e .decisions | Uguaglianza delle decisioni non ",
      "arrotondate, p < .05 | 11_Step.R:196,203,250–252. Lo scarto del p ",
      "è un dato osservato, non una soglia di equivalenza numerica. |"
    ),
    base::paste0(
      "| 12, confronto tabelle e note, incluse Tab. 22 e 26 | ",
      "Uguaglianza della rappresentazione prevista | I moduli ",
      "Stampa/Tabelle_01_09.R, Tabelle_10_21.R:18, Tabelle_22_23.R:48 e ",
      "Tabelle_24_29.R:65. < .001 è una convenzione di presentazione del ",
      "p. la distanza < .0005 da .05 seleziona 5 decimali anziché 3 e ",
      "non altera la decisione. |"
    ),
    base::paste0(
      "| 12, contenuto numerico delle immagini Word 5–10 | Errore ≤ un ",
      "pixel per asse, con asse calibrato sull'hash del raster | Limite ",
      "di risoluzione dell'audit sulle immagini incorporate. Non ",
      "stabilisce identità tra raster o riproducibilità di un calcolo. ",
      "L'uguaglianza pixel per pixel e SHA-256 si valutano esattamente e ",
      "separatamente. |"
    )
  )
  editorial_numbers <- tryCatch({
    archived <- file.path(root, "Replica", "RQ3", "Step07",
                          "04_Stime_aggregate.rds")
    import_dd2 <- function(s) {
      get_row <- function(network)
        which(s$ei$rete == network & s$ei$item == "DD2")
      L <- s$A[get_row("FakeGood"), ] - s$A[get_row("FakeBad"), ]
      d <- sum(L * s$pesi$peso)
      se <- sqrt(drop(L %*% s$V %*% L))
      c(delta = d, SE = se, lower = d - qnorm(.975) * se,
        upper = d + qnorm(.975) * se,
        p = 2 * pnorm(-abs(d / se)))
    }
    local_dd2 <-
      import_dd2(readRDS(safe_file(out("09", "04_Stime_aggregate.rds"))))
    q <- read_csv(out("11", "04_EI_36.csv"))
    q <- q[q$elemento == "DD2" & q$confronto == "Faking good vs Faking bad", ]
    stopifnot(nrow(q) == 1L, max(abs(local_dd2 - as.numeric(q[1L,
                    c("delta", "SE_MLR", "IC95_inf",
                      "IC95_sup", "p")]))) < 1e-10)
    archived_dd2 <- if (usable(archived))
      import_dd2(readRDS(archived)) else rep(NA_real_, 5L)
    as.data.frame(cbind(fonte = c("Mac", "Archivio"),
                        rbind(local_dd2, archived_dd2)))
  }, error = function(e) data.frame(
    stato = "NOT_TESTED", motivo = conditionMessage(e)
  ))
  report <- c(
    "# Verifica finale di riproducibilità computazionale",
    "",
    paste("**Esito:**", verdict, if (total$validation_complete)
          "· verifica obbligatoria completata."
                               else "· validazione completa non dimostrata."),
    "",
    sprintf(base::paste0(
      "Controlli eseguiti o censiti: **%d**. PASS **%d**, WARNING ",
      "**%d**, FAIL **%d**, NOT_TESTED **%d**."
    ),
            total$total, total$PASS, total$WARNING,
            total$FAIL, total$NOT_TESTED),
    "",
    base::paste0(
      "I controlli leggono gli output già salvati e ricalcolano quantità ",
      "derivate. Il confronto con la replica e il confronto con le celle ",
      "arrotondate della tesi sono registrati con criteri distinti."
    ),
    "",
    "## Corrispondenza delle numerazioni",
    "",
    base::paste0(
      "Gli Step moderni 00 e 01 separano ambiente e importazione dello ",
      "storico 00. Il registro 01 storico corrisponde allo Step 02. ",
      "Descrittive 02, matrici 03, GGM 04, confronti 04b, EI 05 e figure ",
      "06 corrispondono agli Step 03–08. RQ3/07 e RQ3/08 corrispondono a ",
      "09 e 10. Wald 10 corrisponde a 11. La vecchia verifica 11 ",
      "confluisce in 12. RQ3/09 confrontava item entro rete e resta ",
      "estraneo ai Wald tra istruzioni."
    ),
    "",
    "## Cinque dimensioni della validazione",
    "",
    markdown(dimensions, c("label", "PASS", "WARNING",
                           "FAIL", "NOT_TESTED", "status")),
    "",
    base::paste0(
      "I controlli su archivi e documenti editoriali hanno prerequisiti ",
      "separati dal calcolo. Una nuova esecuzione scientifica completa ",
      "richiede un ambiente e prove diverse dalla lettura degli output. ",
      "Ogni FAIL rimane nella relativa dimensione."
    ),
    "",
    "## Replica storica di M3",
    "",
    markdown(checks[startsWith(checks$id, "09.replica."), ],
             c("id", "status", "observed", "max_abs_delta", "explanation")),
    "",
    "## Prima e dopo",
    "",
    if (nrow(before_after))
      markdown(before_after, c("step", "total", "PASS", "WARNING",
               "FAIL", "NOT_TESTED", "status")) else
                 "Versione precedente non disponibile per il confronto.",
    "",
    markdown(status_changes),
    "",
    base::paste0(
      "La simmetria continua a usare 1e-12. Lo scarto a 1e-12 sulle 41 ",
      "esportazioni resta diagnostico secondo il rapporto dello Step 04. ",
      "L'avviso storico oltre 1e-6 è applicato soltanto a ",
      "03_Correlazioni.csv. Il limite stretto di 1e-4 per l'EI dello ",
      "Step 09 rimane invariato. Nel bootstrap e nei Wald, conteggi e ",
      "decisioni archivistici sono riscontri separati dalla ",
      "ricostruzione degli output locali. Le bande tipo 6 possono anche ",
      "coincidere con il tipo 7."
    ),
    "",
    tolerance_notes,
    "",
    "## Riepilogo per Step",
    "",
    markdown(by_step, c("step", "total", "PASS", "WARNING", "FAIL",
                        "NOT_TESTED", "required_blocked", "status")),
    "",
    "## Controlli obbligatori bloccanti",
    "",
    markdown(blocked, c("id", "status", "expected", "observed",
                        "tolerance", "explanation")),
    "",
    "## Scostamenti e limiti della verifica",
    "",
    markdown(findings, c("id", "status", "observed", "max_abs_delta",
                         "tolerance", "explanation")),
    "",
    "## Tabelle e figure della tesi",
    "",
    sprintf(base::paste0(
      "Tabelle mappate: %d. Figure mappate: %d. Il CSV delle tabelle ",
      "riporta quante celle Word sono state lette ",
      "e le differenze di arrotondamento."
    ),
            nrow(thesis_audit$tables), nrow(thesis_audit$figures)),
    "",
    base::paste0(
      "Per i PNG, le colonne SHA-256, confronto dei pixel e confronto ",
      "con il Word archivistico identificano le prove svolte. ",
      "L'uguaglianza di dimensioni, risoluzione e palette non implica ",
      "identità dei pixel. La corrispondenza di didascalie, numerosità, ",
      "CS e dati numerici non certifica la posizione esatta di ogni ",
      "elemento nel PNG. Per le Figure 5–10 la misura dei marker è ",
      "vincolata agli hash dei raster e alla risoluzione di un pixel. La ",
      "ricostruzione delle bande grafiche usa i quantili tipo 6, quella ",
      "del CSV usa il tipo 7. Le coordinate dei bordi di tutte le fasce ",
      "restano fuori dal confronto a un pixel."
    ),
    "",
    markdown(thesis_audit$figures,
             c("number", "step", "binary_identity", "pixel_identity",
      "pixel_count_changed", "pixel_pct_changed",
      "local_size_px", "embedded_size_px",
      "local_ppi", "embedded_ppi", "archive_binary_identity",
      "numeric_equivalence", "status")),
    "",
    markdown(thesis_audit$figures[5:10, ],
             c("number", "local_sha256", "embedded_sha256",
      "graphics_commit")),
    "",
    markdown(thesis_audit$figures[5:10, ],
             c("number", "coordinate_review", "label_review",
      "legend_review", "render_difference")),
    "",
    markdown(thesis_audit$figures[nzchar(thesis_audit$figures$visual_review), ],
             c("number", "visual_review")),
    "",
    "## Correzioni editoriali da valutare",
    "",
    base::paste0(
      "Le righe seguenti riguardano il documento effettivamente letto. ",
      "Gli scarti del calcolo locale rispetto alla ",
      "replica sono mostrati separatamente."
    ),
    markdown(checks[checks$id %in% c("12.thesis.table.22", "12.thesis.table.26",
      "12.thesis.wald.notes", "12.thesis.wald.dd2.ci"), ],
      c("id", "status", "expected", "observed", "explanation")),
    "",
    markdown(editorial_numbers),
    "",
    "## Dipendenze e portabilità",
    "",
    base::paste0(
      "L’inventario Git resta quello del commit locale dichiarato. Il ",
      "controllo separato del candidato valuta la sua aggiunta ai ",
      "sorgenti esistenti. Il CSV individuale resta un input locale ",
      "autorizzato. Gli archivi aggregati e i riferimenti editoriali ",
      "servono alle rispettive verifiche."
    ),
    "",
    base::paste0(
      "La modalità rigorosa salva i nove rapporti prima di interrompersi ",
      "se `validation_complete` è FALSE. La portabilità dinamica su ",
      "altri sistemi resta da verificare."
    ),
    "",
    markdown(checks[startsWith(checks$id, "12.dependencies."), ],
             c("id", "status", "observed", "explanation")),
    "",
    markdown(dependencies[dependencies$git_status %in% c("MISSING",
          "NOT_TRACKED") |
                             dependencies$local_status %in% c("MISSING",
                              "UNAVAILABLE", "FAIL"), ],
             c("step", "dependency", "local_status",
               "git_status", "remediation")),
    "",
    base::paste0(
      "Il manifest registra le impronte dei file attesi e dei ",
      "riferimenti consultati. L'hash identifica i byte, mentre ",
      "timestamp, metadati, grafica e ambienti diversi possono produrre ",
      "byte differenti. La configurazione e gli 80 blocchi attesi dello ",
      "Step 10 sono censiti come evidenze. I file temporanei, le copie ",
      "di sicurezza e i nove output di questa ",
      "verifica restano fuori dal manifest."
    ),
    "",
    "## Collaudo dei casi negativi",
    "",
    if (is.null(test_evidence))
      "Evidenza esterna del collaudo non fornita a questa esecuzione."
    else markdown(test_evidence),
    ""
  )

  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  ## 12.9 Publish the diagnostics and expose the launcher result
  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  payload <- list(
    "01_File_Manifest.csv" = manifest,
    "02_Validation_Checks.csv" = checks,
    "03_Cross_Step_Consistency.csv" = cross_step,
    "04_Thesis_Tables_Validation.csv" = thesis_audit$tables,
    "05_Thesis_Figures_Validation.csv" = thesis_audit$figures,
    "06_Dependencies.csv" = dependencies,
    "07_Validation_Summary.csv" = summary
  )
  publish <- function() {
    stopifnot(!any(is_link(c(results, target))))
    if (!dir.exists(results) && !dir.create(results))
      stop("Cannot create the results directory.")
    stage <- tempfile(".step12-verified-", tmpdir = results)
    if (!dir.create(stage, mode = "0700"))
      stop("Cannot stage the Step 12 reports.")
    on.exit(unlink(stage, recursive = TRUE), add = TRUE)
    for (name in names(payload)) {
      file <- file.path(stage, name)
      utils::write.csv(payload[[name]], file, row.names = FALSE, na = "",
                       fileEncoding = "UTF-8")
      restored <- read_csv(file)
      stopifnot(identical(names(restored), names(payload[[name]])),
                identical(dim(restored), dim(payload[[name]])))
    }
    writeLines(enc2utf8(report), file.path(stage,
        "08_Final_Validation_Report.md"), useBytes = TRUE)
    session <- c("Step 12 | Offline validation of existing results",
                 paste("Run UTC:",
                       format(Sys.time(), tz = "UTC", usetz = TRUE)),
                 paste("Final status:", verdict),
                 capture.output(utils::sessionInfo()))
    writeLines(enc2utf8(session),
               file.path(stage, "09_Session_Info.txt"), useBytes = TRUE)
    stopifnot(length(list.files(stage)) == 9L,
              all(file.size(list.files(stage, full.names = TRUE)) > 0))
    lock <- file.path(results, ".step12-publish-lock")
    if (!dir.create(lock, mode = "0700", showWarnings = FALSE)) {
      stop("Cannot obtain the Step 12 publication lock.")
    }
    on.exit(unlink(lock, recursive = TRUE), add = TRUE)
    backup <- NULL
    if (file.exists(target) || is_link(target)) {
      stopifnot(dir.exists(target), !is_link(target))
      backup <- tempfile("Step12_Final_Validation_previous-", tmpdir = results)
      if (!file.rename(target, backup))
        stop("Cannot retain the previous Step 12 reports.")
    }
    if (!file.rename(stage, target)) {
      if (!is.null(backup) && !file.rename(backup, target)) {
        warning("Recover the previous reports from ", backup, call. = FALSE)
      }
      stop("Cannot publish the Step 12 reports.")
    }
  }
  publish()
  assign("dd_validation_results", list(
    checks = checks, cross_step = cross_step,
    summary = summary, manifest = manifest,
    tables = thesis_audit$tables,
    figures = thesis_audit$figures, dependencies = dependencies,
    dimensions = dimensions, before_after = before_after,
    status_changes = status_changes,
    internal_consistency = dimensions$status[1L],
    historical_replication = dimensions$status[2L],
    thesis_agreement = dimensions$status[3L],
    repository_portability = dimensions$status[4L],
    end_to_end_reproducibility = dimensions$status[5L],
    status = verdict, validation_complete = total$validation_complete,
    output_dir = target
  ), envir = workspace)
  message(sprintf(
      "Step 12 | %s | %d PASS | %d WARNING | %d FAIL | %d NOT_TESTED",
                  verdict, total$PASS, total$WARNING,
                  total$FAIL, total$NOT_TESTED))
  strict <- getOption("darktriad.validation.strict",
                       identical(tolower(
                           Sys.getenv("DARKTRIAD_VALIDATION_STRICT")), "true"))
  if (isTRUE(strict) && !total$validation_complete) {
    stop(base::paste0(
      "Step 12 did not establish complete ",
      "validation. Diagnostics were published."
    ),
         call. = FALSE)
  }
})
