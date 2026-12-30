#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
#                                 ┏┓┏┳┓┏┓┏┓  ┏                                 #
#                                 ┗┓ ┃ ┣ ┃┃  ┃                                 #
#                                 ┗┛ ┻ ┗┛┣┛  ┻                                 #
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
#                          Data import and provenance                          #
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#

local({
  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  ## 1.1 Verify the shared environment and define the source files
  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  # 1.1.1 Locate the directories prepared by Step 00 in this session
  workspace <- parent.env(environment())
  paths <- c("project_root_dir", "results_root_dir", "output_dir_01")
  available <- vapply(
    paths, exists, logical(1), envir = workspace, inherits = FALSE
  )
  if (!all(available)) {
    stop("Run 00_Step.R first in the same R session.", call. = FALSE)
  }

  # 1.1.2 Restrict the exports to the Step 01 directory
  results <- file.path(project_root_dir, "Results_Dark_Triad")
  target <- file.path(results, "Step01_Data_Import_and_Provenance")
  is_link <- function(path) {
    link <- Sys.readlink(path)
    !is.na(link) & nzchar(link)
  }
  if (!identical(results, results_root_dir) ||
      !identical(target, output_dir_01) ||
      any(is_link(c(results, target))) || !dir.exists(target) ||
      file.access(target, 3L) != 0L) {
    stop("Check the Step 01 directory and rerun 00_Step.R.", call. = FALSE)
  }

  # 1.1.3 Identify the original dataset and the two supplementary files
  osf_files <- data.frame(
    id = c("8t4zh", "drmep", "q75zc"),
    directory = c("data_raw", "OSF", "OSF"),
    filename = c(
      "2022_DT_Faking_Data.csv",
      "20210714_SupplementaryMaterials.docx",
      "PREREG PDF Anonymous for reviewers..pdf"
    ),
    version = c(1L, 1L, 1L),
    bytes = c(447666L, 197846L, 88521L),
    sha256 = c(
      "d4893ea1a3622163385aa870409a7de89b1d9c5414e81a5d0a04a5b47adc586c",
      "18ff8af67a7d4e4567e0a1ffd7f0eece2d9bd479d056ed072ef614bcf80e16ee",
      "a42f0cff391651096c1615fb0709aa7b63e6d4a451f80fd2e8bbce474a2db44b"
    ),
    stringsAsFactors = FALSE
  )
  osf_paths <- file.path(
    project_root_dir, osf_files$directory, osf_files$filename
  )

  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  ## 1.2 Retrieve and verify the original OSF files
  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  # 1.2.1 Check the file size and SHA-256 digest against the OSF record
  verify_osf_file <- function(path, record) {
    isTRUE(file.size(path) == record$bytes) &&
      identical(unname(tools::sha256sum(path)), record$sha256)
  }

  # 1.2.2 Locate the original OSF archive and extracted files
  downloads <- path.expand("~/Downloads")
  archive_name <- "Walker_MacCann_2024_OSF.zip"
  archives <- unique(c(
    getOption("darktriad.osf_zip", character()),
    file.path(project_root_dir, archive_name),
    file.path(downloads, archive_name)
  ))
  extracted <- file.path(downloads, "Walker_MacCann_2024_OSF")
  projects <- path.expand(c(
    "~/Dark_Triad_Faking", "~/Downloads/FAKING_THE_DARK_TRIAD"
  ))

  # 1.2.3 Retrieve a missing file from OSF without recording access details
  download_osf_file <- function(record, path) {
    if (isTRUE(getOption("darktriad.offline", FALSE))) {
      return(FALSE)
    }
    old <- options(timeout = max(180, getOption("timeout", 60)))
    on.exit(options(old), add = TRUE)
    url <- paste0("https://osf.io/download/", record$id, "/")
    key <- Sys.getenv("DARKTRIAD_OSF_VIEW_ONLY")
    if (nzchar(key)) {
      key <- utils::URLencode(key, reserved = TRUE)
      url <- paste0(url, "?view_only=", key)
    }
    for (attempt in 1:3) {
      status <- tryCatch(
        suppressWarnings(utils::download.file(
          url, path, method = "libcurl", mode = "wb", quiet = TRUE
        )),
        error = function(e) 1L
      )
      if (isTRUE(status == 0L) && verify_osf_file(path, record)) {
        return(TRUE)
      }
      unlink(path, expand = FALSE)
      if (attempt < 3L) {
        Sys.sleep(2^attempt)
      }
    }
    FALSE
  }

  # 1.2.4 Reuse verified local files before contacting OSF
  get_osf_file <- function(record, dest) {
    # 1.2.4.1 Leave existing project files in place
    folder <- dirname(dest)
    if (is_link(folder) || is_link(dest)) {
      stop("Unexpected link for ", record$filename, call. = FALSE)
    }
    if (file.exists(dest)) {
      if (!verify_osf_file(dest, record)) {
        stop(
          "Local file differs from the original and was left unchanged. ",
          record$filename, call. = FALSE
        )
      }
      return("local")
    }
    if (!dir.exists(folder) && !dir.create(folder, mode = "0700")) {
      stop("Cannot create the source directory.", call. = FALSE)
    }

    # 1.2.4.2 Verify each file before moving it into the project
    cache <- tempfile(".osf-", tmpdir = folder)
    if (!dir.create(cache, mode = "0700")) {
      stop("Cannot prepare the local OSF directory.", call. = FALSE)
    }
    on.exit(unlink(cache, recursive = TRUE, expand = FALSE), add = TRUE)
    tmp <- file.path(cache, record$filename)
    retain <- function(origin) {
      if (!verify_osf_file(tmp, record) || file.exists(dest) ||
          is_link(dest) || !file.rename(tmp, dest)) {
        stop("Cannot store ", record$filename, call. = FALSE)
      }
      origin
    }

    # 1.2.4.3 Extract only the requested member of the local OSF archive
    for (zip in archives[file.exists(archives)]) {
      member <- paste0("OSF/", record$filename)
      tryCatch(
        suppressWarnings(utils::unzip(
          zip, files = member, exdir = cache, junkpaths = TRUE
        )),
        error = function(e) NULL
      )
      if (file.exists(tmp) && verify_osf_file(tmp, record)) {
        return(retain("local_OSF_zip"))
      }
      unlink(tmp, expand = FALSE)
    }

    # 1.2.4.4 Check extracted archives and earlier project directories
    folders <- c(
      file.path(extracted, "OSF"), extracted,
      file.path(projects, record$directory), downloads
    )
    copies <- file.path(folders, record$filename)
    for (path in copies[file.exists(copies)]) {
      if (verify_osf_file(path, record) && file.copy(path, tmp)) {
        return(retain("verified_local_copy"))
      }
    }

    # 1.2.4.5 Use OSF only when no verified local copy is available
    if (download_osf_file(record, tmp)) {
      return(retain("download"))
    }
    stop(
      "No verified source found. Place the original file in ",
      record$directory, "/", record$filename, call. = FALSE
    )
  }

  # 1.2.5 Require the dataset and record the status of each supplement
  osf_files$source <- vapply(seq_len(nrow(osf_files)), function(i) {
    record <- osf_files[i, ]
    dest <- osf_paths[i]
    if (record$id == "8t4zh") {
      return(get_osf_file(record, dest))
    }
    if (!file.exists(dest) &&
        isFALSE(getOption("darktriad.supplements", TRUE))) {
      return("not_requested")
    }
    tryCatch(get_osf_file(record, dest), error = function(e) {
      message("Optional file unavailable. ", record$filename)
      "unverified_or_missing"
    })
  }, character(1))

  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  ## 1.3 Import the original dataset
  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  # 1.3.1 Confirm the identity of the CSV immediately before import
  data_record <- osf_files[osf_files$id == "8t4zh", ]
  source_data_file <- osf_paths[osf_files$id == "8t4zh"]
  if (!verify_osf_file(source_data_file, data_record)) {
    stop("The source CSV failed verification.", call. = FALSE)
  }

  # 1.3.2 Preserve names, row order, whitespace and numeric values of 999
  raw_imported_data <- utils::read.csv(
    source_data_file, fileEncoding = "UTF-8", na.strings = "NA",
    check.names = FALSE, row.names = NULL, stringsAsFactors = FALSE,
    strip.white = FALSE, fill = FALSE, comment.char = ""
  )

  # 1.3.3 Check the dataset dimensions, column names and missing cells
  if (!identical(dim(raw_imported_data), c(834L, 187L)) ||
      anyDuplicated(names(raw_imported_data)) ||
      sum(is.na(raw_imported_data)) != 9977L) {
    stop("Unexpected dimensions, names or missing values.", call. = FALSE)
  }

  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  ## 1.4 Verify participant identifiers and experimental group sizes
  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  # 1.4.1 Check each response identifier without changing the source column
  fields <- c("ResponseId", "SelfOther", "Instructions")
  if (!all(fields %in% names(raw_imported_data))) {
    stop("Missing identifier or experimental condition.", call. = FALSE)
  }
  ids <- raw_imported_data$ResponseId
  if (anyNA(ids) || any(!nzchar(trimws(ids))) || anyDuplicated(ids)) {
    stop("Missing, empty or duplicate response identifier.", call. = FALSE)
  }

  # 1.4.2 Order the experimental conditions for the frequency table only
  group_counts <- with(raw_imported_data, table(
    SelfOther = factor(SelfOther, levels = c("Self", "Other")),
    Instructions = factor(
      Instructions, levels = c("Honest", "FakeGood", "FakeBad")
    )
  ))

  # 1.4.3 Compare the six group sizes with Table 1 of the original study
  expected_counts <- rbind(c(143L, 147L, 132L), c(138L, 134L, 140L))
  if (any(group_counts != expected_counts) ||
      sum(group_counts) != nrow(raw_imported_data)) {
    stop("Experimental group sizes differ from Table 1.", call. = FALSE)
  }

  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  ## 1.5 Check item completeness and observed response ranges
  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  # 1.5.1 Identify the 118 items in their original column order
  item_blocks <- list(
    DD   = paste0("DD",   1:12),
    FFMI = paste0("FFMI", 1:52),
    PNI  = paste0("PNI",  1:28),
    LSRP = paste0("LSRP", 1:26)
  )
  item_names <- unlist(item_blocks, use.names = FALSE)
  observed <- grep(
    "^(DD|FFMI|PNI|LSRP)[0-9]+$", names(raw_imported_data), value = TRUE
  )
  if (!identical(observed, item_names)) {
    stop("Unexpected item names or column order.", call. = FALSE)
  }

  # 1.5.2 Count complete responses and measure the range of each item block
  check_block <- function(block) {
    x <- raw_imported_data[item_blocks[[block]]]
    if (!all(vapply(x, is.integer, logical(1)))) {
      stop("Noninteger item responses in ", block, call. = FALSE)
    }
    data.frame(
      block = block,
      items = ncol(x),
      complete_rows = sum(stats::complete.cases(x)),
      missing_cells = sum(is.na(x)),
      observed_min = min(x, na.rm = TRUE),
      observed_max = max(x, na.rm = TRUE)
    )
  }
  block_checks <- do.call(rbind, lapply(names(item_blocks), check_block))

  # 1.5.3 Verify completeness and observed response ranges across blocks
  if (any(block_checks$complete_rows != nrow(raw_imported_data)) ||
      any(block_checks$missing_cells != 0L) ||
      any(block_checks$observed_min != 1L) ||
      any(block_checks$observed_max != c(5L, 5L, 5L, 4L))) {
    stop("Unexpected item completeness or response range.", call. = FALSE)
  }

  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  ## 1.6 Archive the imported data and record their provenance
  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  # 1.6.1 Record the source identifiers, file digests and import statistics
  source_provenance <- data.frame(
    article_doi = "10.1111/ijsa.12465",
    osf_project = "eb49g",
    osf_file = data_record$id,
    source_file = basename(source_data_file),
    md5 = unname(tools::md5sum(source_data_file)),
    sha256 = unname(tools::sha256sum(source_data_file)),
    imported_utc = format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
    r_version = R.version.string,
    participants = nrow(raw_imported_data),
    variables = ncol(raw_imported_data),
    dark_triad_items = length(item_names),
    missing_cells_all = sum(is.na(raw_imported_data)),
    missing_cells_items = sum(block_checks$missing_cells)
  )
  if (!identical(source_provenance$sha256, data_record$sha256)) {
    stop("The source CSV changed during import.", call. = FALSE)
  }

  # 1.6.2 Keep participant records separate from aggregate reports
  filenames <- c(
    "1.Step01_Imported_Data.rds",
    "2.Step01_Source_Provenance.csv",
    "3.Step01_Group_Counts.csv",
    "4.Step01_Item_Blocks.csv",
    "5.Step01_OSF_Manifest.csv"
  )
  reports <- list(
    source_provenance,
    as.data.frame(group_counts, responseName = "n", stringsAsFactors = FALSE),
    block_checks,
    osf_files
  )

  # 1.6.3 Write the archive and four reports to a temporary directory
  write_exports <- function(files) {
    saveRDS(raw_imported_data, files[1L], version = 3)
    for (i in seq_along(reports)) {
      utils::write.csv(
        reports[[i]], files[i + 1L], row.names = FALSE, fileEncoding = "UTF-8"
      )
    }
  }

  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  ## 1.7 Verify the exported files
  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  # 1.7.1 Compare the archived object and each report with the import
  verify_exports <- function(files) {
    if (!identical(
      readRDS(files[1L]), raw_imported_data, num.eq = FALSE, single.NA = FALSE
    )) {
      stop("The RDS archive differs from the import.", call. = FALSE)
    }
    for (i in seq_along(reports)) {
      observed <- utils::read.csv(
        files[i + 1L], fileEncoding = "UTF-8", check.names = FALSE,
        colClasses = "character", na.strings = character()
      )
      expected <- lapply(reports[[i]], as.character)
      if (!identical(lapply(observed, as.character), expected)) {
        stop("Export differs from ", filenames[i + 1L], call. = FALSE)
      }
    }
  }

  # 1.7.2 Replace previous results only after verifying all five files
  archive_results <- function() {
    dest <- file.path(output_dir_01, filenames)
    if (any(is_link(dest) | dir.exists(dest))) {
      stop("A Step 01 output path is a link or directory.", call. = FALSE)
    }
    folder <- tempfile(".import-", tmpdir = output_dir_01)
    if (!dir.create(folder, mode = "0700")) {
      stop("Cannot prepare the Step 01 directory.", call. = FALSE)
    }
    files <- file.path(folder, filenames)
    previous <- file.path(folder, paste0("previous-", filenames))
    replacing <- FALSE
    complete <- FALSE

    # 1.7.2.1 Restore earlier results if a file cannot be moved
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

    # 1.7.2.2 Retain the previous files until the new set is in place
    write_exports(files)
    verify_exports(files)
    existing <- file.exists(dest)
    if (any(existing) &&
        !all(file.rename(dest[existing], previous[existing]))) {
      stop("Cannot retain the previous Step 01 results.", call. = FALSE)
    }
    replacing <- TRUE
    if (!all(file.rename(files, dest))) {
      stop("Cannot replace all Step 01 results.", call. = FALSE)
    }
    complete <- TRUE
  }
  archive_results()

  # 1.7.3 Share the verified import and its metadata with subsequent steps
  shared <- list(
    raw_imported_data = raw_imported_data,
    source_data_file = source_data_file,
    source_provenance = source_provenance,
    osf_files = osf_files,
    group_counts = group_counts,
    item_blocks = item_blocks,
    item_names = item_names,
    block_checks = block_checks
  )
  invisible(list2env(shared, envir = workspace))
  print(group_counts)
  print(block_checks, row.names = FALSE)
})
