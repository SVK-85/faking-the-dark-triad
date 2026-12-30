################################################################################
###  ╔═╗╔═╗╦╔═╦╔╗╔╔═╗  ╔═╗╔═╗╔═╗╔╦╗  ╔═╗╔╗╔╔╦╗  ╔═╗╔═╗╦╔═╦╔╗╔╔═╗  ╔╗ ╔═╗╔╦╗  ###
###  ╠╣ ╠═╣╠╩╗║║║║║ ╦  ║ ╦║ ║║ ║ ║║  ╠═╣║║║ ║║  ╠╣ ╠═╣╠╩╗║║║║║ ╦  ╠╩╗╠═╣ ║║  ###
###  ╚  ╩ ╩╩ ╩╩╝╚╝╚═╝  ╚═╝╚═╝╚═╝═╩╝  ╩ ╩╝╚╝═╩╝  ╚  ╩ ╩╩ ╩╩╝╚╝╚═╝  ╚═╝╩ ╩═╩╝  ###
################################################################################
############  ╦╔╗╔  ╔╦╗╔═╗╦═╗╦╔═  ╔╦╗╦═╗╦╔═╗╔╦╗  ╔╦╗╦═╗╔═╗╦╔╦╗╔═╗   ############
############  ║║║║   ║║╠═╣╠╦╝╠╩╗   ║ ╠╦╝║╠═╣ ║║   ║ ╠╦╝╠═╣║ ║ ╚═╗•  ############
############  ╩╝╚╝  ═╩╝╩ ╩╩╚═╩ ╩   ╩ ╩╚═╩╩ ╩═╩╝   ╩ ╩╚═╩ ╩╩ ╩ ╚═╝•  ############
################################################################################
##################  ╔═╗  ╔═╗╔═╗╦ ╦╔═╗╦ ╦╔═╗╔╦╗╔═╗╔╦╗╦═╗╦╔═╗  ###################
##################  ╠═╣  ╠═╝╚═╗╚╦╝║  ╠═╣║ ║║║║║╣  ║ ╠╦╝║║    ###################
##################  ╩ ╩  ╩  ╚═╝ ╩ ╚═╝╩ ╩╚═╝╩ ╩╚═╝ ╩ ╩╚═╩╚═╝  ###################
################################################################################
###############  ╔╗╔╔═╗╔╦╗╦ ╦╔═╗╦═╗╦╔═  ╔═╗╔╗╔╔═╗╦  ╦ ╦╔═╗╦╔═╗  ################
###############  ║║║║╣  ║ ║║║║ ║╠╦╝╠╩╗  ╠═╣║║║╠═╣║  ╚╦╝╚═╗║╚═╗  ################
###############  ╝╚╝╚═╝ ╩ ╚╩╝╚═╝╩╚═╩ ╩  ╩ ╩╝╚╝╩ ╩╩═╝ ╩ ╚═╝╩╚═╝  ################
################################################################################
#                    Master's thesis by Margherita Mannelli                    #
#                      margherita.mannelli@stud.unifi.it                       #
#                    Thesis supervisor: Andrea Svicher, PhD                    #
#                 University of Florence, Italy  |  FORLILPSI                  #
#                           andrea.svicher@unifi.it                            #
################################################################################
#          Secondary analysis of data from Walker and MacCann (2024)           #
#         https://doi.org/10.1111/ijsa.12465  |  https://osf.io/eb49g/         #
#                2022_DT_Faking_Data.csv  |  OSF file ID: 8t4zh                #
################################################################################
#                               OSF Registration                               #
#                        https://osf.io/f5tdk/overview                         #
#                            10.17605/OSF.IO/F5TDK                             #
#                          OSF Registration ID: f5tdk                          #
################################################################################

#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
#                                ┏┓┏┳┓┏┓┏┓  ┏┓                                 #
#                                ┗┓ ┃ ┣ ┃┃  ┃┃                                 #
#                                ┗┛ ┻ ┗┛┣┛  ┗┛                                 #
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
#                       Project setup and R environment                        #
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#

local({
  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  ## 0.1 Create the workflow directories
  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  # 0.1.1 Locate the project without changing the working directory
  workspace <- parent.env(environment())
  resolve_root <- function() {
    # 0.1.1.1 Identify the project from files retained in a source archive
    find_project <- function(folder) {
      if (length(folder) != 1L || is.na(folder) || !dir.exists(folder)) {
        return(NULL)
      }
      folder <- normalizePath(folder, "/", mustWork = TRUE)
      legacy <- c("00_Setup_Importazione.R", "01_Registro_Variabili.R")
      repeat {
        if (all(file.exists(file.path(folder, legacy)))) {
          return(folder)
        }
        step <- file.path(folder, "00_Step.R")
        if (file.access(step, 4L) == 0L && !dir.exists(step)) {
          lines <- readLines(step, warn = FALSE, encoding = "UTF-8")
          if (any(grepl("Results_Dark_Triad", lines, fixed = TRUE))) {
            return(folder)
          }
        }
        parent <- dirname(folder)
        if (identical(parent, folder)) {
          return(NULL)
        }
        folder <- parent
      }
    }

    # 0.1.1.2 Recognize the saved script and numbered download copies
    script_dir <- function(path) {
      pattern <- "^00_Step( ?[(][0-9]+[)]| [0-9]+)?[.][Rr]$"
      if (!is.character(path) || length(path) != 1L || is.na(path) ||
          !grepl(pattern, basename(path)) || !file.exists(path)) {
        return(NULL)
      }
      folder <- normalizePath(dirname(path), "/", mustWork = TRUE)
      if (basename(path) == "00_Step.R") {
        return(folder)
      }
      find_project(folder)
    }

    # 0.1.1.3 Follow the innermost source call, including calls from LauncheR
    for (frame in rev(sys.frames())) {
      path <- get0("ofile", envir = frame, inherits = FALSE)
      if (is.character(path) && isTRUE(frame$chdir) && !is.null(frame$owd)) {
        path <- file.path(getwd(), basename(path))
      }
      folder <- script_dir(path)
      if (!is.null(folder)) {
        return(folder)
      }
    }

    # 0.1.1.4 Resolve the script path supplied by Rscript
    args <- grep("^--file=", commandArgs(FALSE), value = TRUE)
    if (length(args)) {
      path <- sub("^--file=", "", args[[1L]])
      if (!file.exists(path)) {
        path <- gsub("~+~", " ", path, fixed = TRUE)
      }
      folder <- script_dir(path)
      if (!is.null(folder)) {
        return(folder)
      }
    }

    # 0.1.1.5 Recover the editor path when Positron sources a temporary file
    project <- NULL
    if (interactive()) {
      ide <- function(value) tryCatch(value, error = function(e) NULL)
      editor <- ide(rstudioapi::getSourceEditorContext()$path)
      if (!length(editor) || !nzchar(editor)) {
        editor <- ide(rstudioapi::getActiveDocumentContext()$path)
      }
      folder <- script_dir(editor)
      if (!is.null(folder)) {
        return(folder)
      }
      project <- ide(rstudioapi::getActiveProject())
    }

    # 0.1.1.6 Search the open project and the working directory upwards
    for (start in unique(c(project, getwd()))) {
      folder <- find_project(start)
      if (!is.null(folder)) {
        return(folder)
      }
    }
    stop(
      "Open the project folder in Positron and run the saved 00_Step.R.",
      call. = FALSE
    )
  }
  project_root_dir <- resolve_root()

  # 0.1.2 Define the main results directory
  results_name <- "Results_Dark_Triad"
  results_root_dir <- file.path(project_root_dir, results_name)

  # 0.1.3 Map Steps 00-11 to their output directories
  step_dir_labels <- c(
    "00" = "Computational_Environment",
    "01" = "Data_Import_and_Provenance",
    "02" = "Variable_Registry_and_Codebook",
    "03" = "Descriptive_Statistics_and_Reliability",
    "04" = "Correlation_and_Covariance_Matrices",
    "05" = "Multigroup_GGM",
    "06" = "Model_Comparisons",
    "07" = "Expected_Influence",
    "08" = "Network_Visualization",
    "09" = "Expected_Influence_M3",
    "10" = "Bootstrap_Stability",
    "11" = "Wald_Tests"
  )
  step_ids <- names(step_dir_labels)
  step_paths <- file.path(
    results_root_dir,
    paste0("Step", step_ids, "_", step_dir_labels)
  )

  # 0.1.4 Create the results directories and prevent writes through links
  is_link <- function(path) {
    link <- Sys.readlink(path)
    !is.na(link) & nzchar(link)
  }
  directories <- c(results_root_dir, step_paths)
  for (path in directories) {
    if (is_link(path)) {
      stop("Unexpected directory link at ", path, call. = FALSE)
    }
    if (!dir.exists(path)) {
      dir.create(path, showWarnings = FALSE)
    }
    if (!dir.exists(path) || file.access(path, 3L) != 0L) {
      stop("Cannot create or write to ", path, call. = FALSE)
    }
  }

  # 0.1.5 Name the output directories for use in subsequent steps
  names(step_paths) <- paste0("output_dir_", step_ids)
  output_dir_00 <- step_paths[["output_dir_00"]]

  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  ## 0.2 Define and load the required R packages
  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  # 0.2.1 Identify the packages used for analysis and reporting
  required_packages_global <- c(
    "lavaan", "psychonetrics", "qgraph", "ggplot2", "gtable", "base64enc"
  )

  # 0.2.2 Use the zip package when the system zip utility is unavailable
  system_zip <- nzchar(Sys.which("zip"))
  if (!system_zip) {
    required_packages_global <- c(required_packages_global, "zip")
  }

  # 0.2.3 Load the required namespaces without changing the search path
  for (pkg in required_packages_global) {
    loadNamespace(pkg)
  }

  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  ## 0.3 Record the computational environment
  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  # 0.3.1 Record the session after loading the workflow packages
  session <- utils::sessionInfo()
  recorded_utc <- format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
  session_text <- utils::capture.output(print(session))
  session_text <- gsub(path.expand("~"), "~", session_text, fixed = TRUE)

  # 0.3.2 Label the active libraries in search order without disclosing paths
  libraries <- .libPaths()
  library_ids <- sprintf("library_%02d", seq_along(libraries))
  library_types <- ifelse(
    libraries == normalizePath(.Library, "/"), "R", "User or site"
  )

  # 0.3.3 Keep attached packages distinct from namespace-only dependencies
  session_versions <- function(packages) {
    vapply(packages, function(pkg) pkg$Version, character(1))
  }

  # 0.3.4 Record the platform, locale and random number generators
  computational_environment <- list(
    recorded_utc = recorded_utc,
    project_root = ".",
    results_root = results_name,
    r_version = R.version.string,
    system = Sys.info()[c("sysname", "release", "machine")],
    architecture = R.version$arch,
    platform = R.version$platform,
    locale = Sys.getlocale(),
    timezone = Sys.timezone(),
    rng_kind = stats::setNames(RNGkind(), c("uniform", "normal", "sample")),
    library_paths = stats::setNames(library_types, library_ids),
    system_zip = system_zip,
    session = list(
      running = session$running,
      base = session$basePkgs,
      attached = session_versions(session$otherPkgs),
      loaded = session_versions(session$loadedOnly),
      matprod = session$matprod,
      lapack_version = session$LA_version
    )
  )

  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  ## 0.4 Document package versions and installed packages
  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  # 0.4.1 Record the version of each namespace loaded for the workflow
  package_versions_global <- data.frame(
    package = required_packages_global,
    version = vapply(
      required_packages_global,
      function(pkg) as.character(getNamespaceVersion(pkg)),
      character(1),
      USE.NAMES = FALSE
    ),
    row.names = NULL
  )
  computational_environment$required_package_versions <- package_versions_global

  # 0.4.2 Retain a separate inventory entry for each installed copy
  installed <- utils::installed.packages(lib.loc = libraries, noCache = TRUE)
  installed_package_inventory <- data.frame(
    Package = installed[, "Package"],
    Version = installed[, "Version"],
    LibPath = library_ids[match(installed[, "LibPath"], libraries)],
    Built = installed[, "Built"],
    row.names = NULL
  )

  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  ## 0.5 Save the computational environment and share workflow objects
  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  # 0.5.1 Define the four output files in the Step 00 directory
  files <- file.path(
    output_dir_00,
    c(
      "1.Step00_Computational_Environment.rds",
      "2.Step00_Computational_Environment.txt",
      "3.Step00_Package_Versions.txt",
      "4.Step00_Installed_Packages.csv"
    )
  )
  if (any(is_link(files) | dir.exists(files))) {
    stop("A Step 00 output path is a link or directory.", call. = FALSE)
  }

  # 0.5.2 Save the environment record and a readable session summary
  report <- c(
    paste("Recorded at", recorded_utc),
    paste("Time zone", computational_environment$timezone),
    paste("Random number generators", paste(RNGkind(), collapse = ", ")),
    "",
    "Workflow packages",
    utils::capture.output(print(package_versions_global, row.names = FALSE)),
    "",
    "R session",
    session_text
  )
  saveRDS(computational_environment, files[1L])
  writeLines(enc2utf8(report), files[2L], useBytes = TRUE)

  # 0.5.3 Export the workflow versions and the full inventory separately
  utils::write.table(
    package_versions_global, files[3L], sep = "\t",
    quote = FALSE, row.names = FALSE
  )
  utils::write.csv(
    installed_package_inventory, files[4L],
    row.names = FALSE, fileEncoding = "UTF-8"
  )

  # 0.5.4 Share the directory paths and environment records with later steps
  shared <- c(
    list(
      project_root_dir = project_root_dir,
      results_root_dir = results_root_dir,
      step_dir_labels = step_dir_labels,
      required_packages_global = required_packages_global,
      computational_environment = computational_environment,
      package_versions_global = package_versions_global,
      installed_package_inventory = installed_package_inventory
    ),
    as.list(step_paths)
  )
  invisible(list2env(shared, envir = workspace))
  print(package_versions_global, row.names = FALSE)
})
