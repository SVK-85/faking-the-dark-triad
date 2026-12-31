#  _                     _          ___     ___
# | |   __ _ _  _ _ _  __| |_  ___ | _ \   | _ \
# | |__/ _` | || | ' \/ _| ' \/ -_)|   / _ |   /
# |____\__,_|\_,_|_||_\__|_||_\___||_|_\(_)|_|_\
#                  Version 2.0

# Open this file in R and choose Source. Select a local directory when asked.
# Terminal: Rscript --vanilla LauncheR.R --output="/existing/directory"
# A new project verifies one GitHub revision and retrieves the CSV from OSF.
# Use --demo for a display preview and --check for a preflight without analysis.
# One clean analysis session supports optional live call sampling.
# Use --console=static to suppress animated output.

local({
  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
  ## 1. Configure the launcher
  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
  names_all <- sprintf('%02d_Step.R', 0:12)
  default_repo <- 'SVK-85/faking-the-dark-triad'
  fail <- function(...) stop(..., call. = FALSE)
  utc <- function(x = Sys.time()) format(x, '%Y-%m-%d %H:%M:%S UTC', tz = 'UTC')
  section <- 'FAKING THE DARK TRIAD | R ANALYSIS LAUNCHER'

  parse_config <- function(args) {
    flags <- c('--help', '--list', '--check', '--pause', '--github', '--strict',
               '--live', '--demo', '--resume')
    valued <- c('--through', '--repo', '--ref', '--console', '--output',
                '--dataset')
    if (!is.character(args) || anyNA(args)) fail(
      'Launcher arguments must be strings.')
    keys <- sub('=.*$', '', args)
    if (anyDuplicated(keys) || any(!(args %in% flags | keys %in% valued & grepl(
      '=.+$', args)))) {
      fail('Invalid or repeated arguments. Use --help for usage.')
    }
    value <- function(key, default) {
      i <- match(key, keys)
      if (is.na(i)) default else substring(args[i], nchar(key) + 2L)
    }
    modes <- intersect(c('--help', '--list', '--check', '--demo'), args)
    if (length(modes) > 1L) fail('Select one of --help/--list/--check/--demo.')
    through <- value('--through', '12')
    if (!grepl('^[0-9]{1,2}$', through) || as.integer(through) > 12L) {
      fail('--through must be between 00 and 12.')
    }
    through <- as.integer(through)
    repo <- sub('^https://github[.]com/', '', value('--repo', default_repo))
    repo <- sub('[.]git$', '', sub('/$', '', repo))
    if (!identical(tolower(repo), tolower(default_repo))) {
      fail('Only the official Dark Triad repository is supported.')
    }
    ref <- tolower(value('--ref', 'main'))
    if (!grepl('^(main|[a-f0-9]{40})$', ref)) {
      fail('--ref must be main or a full 40-character GitHub commit.')
    }
    display <- value('--console', 'auto')
    if (!display %in% c('auto', 'mono', 'static', 'line')) fail(
      '--console must be auto, mono, line or static.')
    list(display = display, mode = if (length(modes)) substring(modes, 3L) else
      'run',
         through = through, required = names_all[seq_len(through + 1L)],
         pause = '--pause' %in% args, strict = '--strict' %in% args,
         live = '--live' %in% args, resume = '--resume' %in% args,
         output = value('--output', ''), dataset = value('--dataset', ''),
         repository = default_repo, ref = ref)
  }

  show_help <- function() {
    writeLines(c(section,
      'Rscript --vanilla LauncheR.R --output="/existing/directory" [options]',
      '--output=DIR   Select an existing writable directory',
      '--resume       Resume the exact project chosen by --output or picker',
      '--ref=SHA      Select a full GitHub commit (default main)',
      '--dataset=CSV  Optionally supply the byte-verified original OSF file',
      '--check        Verify GitHub sources and prerequisites only',
      '--list         List the steps of the verified GitHub snapshot',
      '--through=NN   Execute steps 00 through NN (default 12)',
      '--strict       Exit with an error when validation is incomplete',
      '--pause        Pause between steps and accept q to stop',
      '--live         Return run metadata without the workspace',
      '--console=auto|mono|line|static',
      '--demo         Preview the monitor without analysis or downloads',
      '--help         Display these options',
      '',
      'In an R IDE, use Source and select a local output directory.',
      'A normal run creates a new numbered local project.',
      'If OSF cannot provide the verified file, an interactive run offers',
      'a file picker for a local copy. Batch runs can use --dataset.', 
      'For interactive arguments, set options(darktriad.launcher.args = ...).',
      'The dashboard needs 20 or 44 rows, 80 columns, and cursor support.',
      'Use darktriad.console.rows to declare the visible number of rows.',
      'NO_COLOR disables the palette.'))
  }

  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
  ## 2. Locate the project and source files
  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
  link <- function(path) {
    target <- Sys.readlink(path)
    !is.na(target) & nzchar(target)
  }
  regular <- function(path) file.exists(path) & !dir.exists(path) & !link(path)
  absolute <- function(path) normalizePath(path, winslash = '/', mustWork =
    TRUE)
  destination_title <- 'Select local output directory'

  dialog_path <- function(pick) {
    tryCatch({
      path <- suppressWarnings(pick())
      if (!length(path) || is.na(path[1L]) || !nzchar(path[1L])) {
        return(NA_character_)
      }
      if (!is.character(path) || length(path) != 1L) return(NULL)
      path
    }, error = function(error) NULL)
  }

  desktop_pick <- function(command, args) {
    result <- suppressWarnings(system2(command, args, stdout = TRUE,
                                       stderr = FALSE))
    status <- attr(result, 'status', exact = TRUE)
    if (!is.null(status)) {
      if (identical(as.integer(status), 1L)) return(NA_character_)
      return(NULL)
    }
    if (!length(result) || !nzchar(result[1L])) return(NA_character_)
    if (length(result) != 1L) return(NULL)
    result
  }

  mac_picker <- function(title, directory) {
    osa <- '/usr/bin/osascript'
    if (file.access(osa, 1L) != 0L) return(NULL)
    choose_dir <- tolower(as.character(directory))
    choose_file <- tolower(as.character(!directory))
    script <- paste(c(
      "ObjC.import('AppKit');",
      'var app = $.NSApplication.sharedApplication;',
      'app.setActivationPolicy($.NSApplicationActivationPolicyAccessory);',
      'app.activateIgnoringOtherApps(true);',
      'var panel = $.NSOpenPanel.openPanel;',
      sprintf("panel.setTitle('%s');", title),
      "panel.setPrompt('Select');",
      sprintf('panel.setCanChooseDirectories(%s);', choose_dir),
      sprintf('panel.setCanChooseFiles(%s);', choose_file),
      sprintf('panel.setCanCreateDirectories(%s);', choose_dir),
      "panel.runModal == $.NSModalResponseOK ?",
      "  ObjC.unwrap(panel.URL.path) : '';"
    ), collapse = '\n')
    dialog_path(function() {
      result <- suppressWarnings(system2(
        osa, c('-l', 'JavaScript', '-e', shQuote(script)),
        stdout = TRUE, stderr = FALSE
      ))
      if (!is.null(attr(result, 'status', exact = TRUE)) ||
          length(result) > 1L) stop('Native picker is unavailable.')
      result
    })
  }

  native_destination <- function() {
    home <- path.expand('~')
    if (requireNamespace('rstudioapi', quietly = TRUE) &&
        rstudioapi::isAvailable() && rstudioapi::hasFun('selectDirectory')) {
      path <- dialog_path(function() {
        rstudioapi::selectDirectory(caption = destination_title,
                                    label = 'Select', path = home)
      })
      if (!is.null(path)) return(path)
    }

    if (.Platform$OS.type == 'windows') {
      return(dialog_path(function() {
        getExportedValue('utils', 'choose.dir')(default = home,
                                               caption = destination_title)
      }))
    }

    if (identical(Sys.info()[['sysname']], 'Darwin')) {
      return(mac_picker(destination_title, directory = TRUE))
    }

    display <- Sys.getenv(c('DISPLAY', 'WAYLAND_DISPLAY'))
    if (!any(nzchar(display))) return(NULL)
    zenity <- Sys.which('zenity')
    if (nzchar(zenity)) {
      path <- desktop_pick(zenity, c('--file-selection', '--directory',
                                    '--title', shQuote(destination_title)))
      if (!is.null(path)) return(path)
    }
    kdialog <- Sys.which('kdialog')
    if (nzchar(kdialog)) {
      path <- desktop_pick(kdialog, c('--title', shQuote(destination_title),
                                      '--getexistingdirectory', shQuote(home)))
      if (!is.null(path)) return(path)
    }
    if (capabilities('tcltk')) {
      return(dialog_path(function() {
        tcltk::tk_choose.dir(default = home, caption = destination_title)
      }))
    }
    NULL
  }

  destination_path <- function(path) {
    empty <- !is.character(path) || length(path) != 1L || is.na(path) ||
      !nzchar(path)
    if (empty || grepl('[[:cntrl:]]', path)) {
      fail('Select one valid local output directory.')
    }
    path <- path.expand(path)
    if (!dir.exists(path)) fail('The output directory does not exist: ', path)
    root <- absolute(path)
    if (grepl('[[:cntrl:]]', root)) fail('Invalid local output path.')
    if (file.access(root, 2L) != 0L) {
      fail('The output directory is not writable: ', root)
    }
    root
  }

  select_destination <- function(explicit = NULL) {
    if (!is.null(explicit)) return(destination_path(explicit))
    prompt <- interactive() || isatty(stdin())
    if (!prompt) fail('Specify --output=/path/to/an/existing/directory.')
    path <- native_destination()
    if (is.null(path)) {
      cat(destination_title, '\n', sep = '')
      label <- 'Directory (Enter cancels) '
      if (interactive()) {
        path <- readline(label)
      } else {
        cat(label)
        flush.console()
        path <- readLines(stdin(), n = 1L, warn = FALSE)
      }
    }
    if (!length(path) || is.na(path) || !nzchar(path)) return(NULL)
    destination_path(path)
  }

  resolve_destination <- function(base, resume = FALSE) {
    base <- destination_path(base)
    if (isTRUE(resume)) {
      directories <- file.path(base, c('data_raw', 'Results_Dark_Triad'))
      if (any(link(directories) |
              (file.exists(directories) & !dir.exists(directories)))) {
        fail('The selected project has an unsafe data or results directory.')
      }
      return(base)
    }

    prefix <- 'Dark_Triad_'
    existing <- list.files(base, all.files = TRUE, ignore.case = TRUE,
                           pattern = '^Dark_Triad_[0-9]{3,}$')
    numbers <- suppressWarnings(as.integer(substring(
      existing, nchar(prefix) + 1L)))
    if (anyNA(numbers)) fail('The output directory numbering is exhausted.')
    number <- max(c(0L, numbers))
    repeat {
      if (number == .Machine$integer.max) {
        fail('The output directory numbering is exhausted.')
      }
      number <- number + 1L
      root <- file.path(base, sprintf('%s%03d', prefix, number))
      if (dir.create(root, mode = '0700', showWarnings = FALSE)) {
        return(absolute(root))
      }
      if (!file.exists(root) && !link(root)) {
        fail('Could not create an isolated project inside: ', base)
      }
    }
  }

  offer_output_directory <- function(path) {
    if (!interactive() || !dir.exists(path)) return(invisible(NULL))
    choice <- utils::askYesNo('Open the local output directory?',
                             default = FALSE)
    if (!isTRUE(choice)) return(invisible(NULL))
    root <- absolute(path)
    shell_open <- function() {
      if (.Platform$OS.type == 'windows') {
        getExportedValue('utils', 'shell.exec')(root)
        return(TRUE)
      }
      command <- if (identical(Sys.info()[['sysname']], 'Darwin')) {
        '/usr/bin/open'
      } else Sys.which('xdg-open')
      if (!nzchar(command)) return(FALSE)
      system2(command, shQuote(root), wait = FALSE, stdout = FALSE,
              stderr = FALSE)
      TRUE
    }
    opened <- tryCatch(shell_open(), error = function(error) FALSE)
    if (!isTRUE(opened)) message('Use your file manager to open ', root)
    invisible(opened)
  }

  verify_project <- function(root) {
    results <- file.path(root, 'Results_Dark_Triad')
    nodes <- c(results, file.path(results, 'Launcher'),
               vapply(sprintf('%02d', 0:12), function(id) {
                 step_directory(root, id)
               }, character(1)))
    nodes <- c(nodes, file.path(step_directory(root, '10'), 'Ripresa'))
    if (any(link(nodes) | (file.exists(nodes) & !dir.exists(nodes)))) {
      fail('The Dark Triad output destination is unsafe.')
    }
    invisible(NULL)
  }

  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
  ## 3. Acquire and verify a single GitHub revision
  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
  github_download <- function(url, path, purpose, json = FALSE) {
    headers <- c('User-Agent' = 'LauncheR/2.0',
                 'Cache-Control' = 'no-cache')
    if (json) headers <- c(headers,
      Accept = 'application/vnd.github+json',
      'X-GitHub-Api-Version' = '2022-11-28')
    code <- tryCatch(utils::download.file(
      url, path, method = 'libcurl', mode = 'wb', quiet = TRUE,
      headers = headers), warning = function(w) 1L, error = function(e) 1L)
    if (!isTRUE(code == 0L) || !isTRUE(file.size(path) > 0)) {
      fail('GitHub HTTPS download failed for ', purpose, '.')
    }
    invisible(path)
  }

  github_json <- function(url, purpose, staging) {
    temp <- tempfile('github-metadata-', tmpdir = staging)
    on.exit(unlink(temp), add = TRUE)
    github_download(url, temp, purpose, json = TRUE)
    data <- tryCatch(jsonlite::fromJSON(temp, simplifyVector = FALSE),
                     error = function(e) NULL)
    if (!is.list(data) || is.null(names(data))) {
      fail('Invalid GitHub response for ', purpose, '.')
    }
    data
  }

  github_oid <- function(x) {
    is.character(x) && length(x) == 1L && !is.na(x) &&
      grepl('^[0-9a-f]{40}$', x)
  }

  github_object_hash <- function(type, bytes) {
    header <- charToRaw(paste(type, length(bytes)))
    digest::digest(c(header, as.raw(0), bytes), algo = 'sha1',
                   serialize = FALSE)
  }

  github_tree_entries <- function(tree, expected) {
    if (!identical(tree$sha, expected) || !identical(tree$truncated, FALSE) ||
        !is.list(tree$tree) || !length(tree$tree)) {
      fail('Invalid or truncated GitHub root tree.')
    }
    entries <- tree$tree
    paths <- vapply(entries, function(entry) {
      mode <- entry$mode
      path <- entry$path
      type <- c('040000' = 'tree', '100644' = 'blob', '100755' = 'blob',
                '120000' = 'blob', '160000' = 'commit')
      if (!is.character(path) || length(path) != 1L || is.na(path) ||
          !nzchar(path) || grepl('/', path, fixed = TRUE) ||
          path %in% c('.', '..') || !github_oid(entry$sha) ||
          length(mode) != 1L || !mode %in% names(type) ||
          !identical(entry$type, unname(type[mode]))) {
        fail('Invalid GitHub root tree entry.')
      }
      path
    }, character(1))
    if (anyDuplicated(paths)) fail('Duplicate path in the GitHub root tree.')
    tree_keys <- vapply(entries, function(entry) {
      paste0(enc2utf8(entry$path), if (entry$type == 'tree') '/' else '')
    }, character(1))
    encoded <- lapply(entries[order(tree_keys, method = 'radix')],
      function(entry) {
        id <- seq.int(1L, 39L, 2L)
        oid <- substring(entry$sha, id, id + 1L)
        mode <- sub('^0+', '', entry$mode)
        c(charToRaw(paste(mode, enc2utf8(entry$path))), as.raw(0),
          as.raw(strtoi(oid, base = 16L)))
      })
    if (!identical(github_object_hash('tree', do.call(c, encoded)),
                   expected)) {
      fail('GitHub root tree checksum mismatch.')
    }
    names(entries) <- paths
    entries
  }

  acquire_revision <- function(ref, staging) {
    if (!is.character(ref) || length(ref) != 1L || is.na(ref) ||
        !grepl('^[A-Za-z0-9][A-Za-z0-9_./-]*$', ref) ||
        grepl('[.][.]|//|/$', ref)) {
      fail('Invalid GitHub branch, tag or commit.')
    }
    if (!dir.exists(staging) || isTRUE(nzchar(Sys.readlink(staging),
                                             keepNA = TRUE)) ||
        length(list.files(staging, all.files = TRUE,
                          no.. = TRUE))) {
      fail('GitHub acquisition requires an empty staging directory.')
    }
    if (!capabilities('libcurl')) fail('R needs HTTPS support via libcurl.')
    if (!requireNamespace('digest', quietly = TRUE) ||
        !requireNamespace('jsonlite', quietly = TRUE)) {
      fail('GitHub acquisition requires the digest and jsonlite R packages.')
    }
    repository <- 'SVK-85/faking-the-dark-triad'
    repo_id <- 1518038767
    api <- paste0('https://api.github.com/repos/', repository)
    remote <- github_json(api, 'repository identity', staging)
    if (!isTRUE(remote$id == repo_id) ||
        !identical(remote$full_name, repository) ||
        !identical(remote$visibility, 'public')) {
      fail('GitHub repository identity does not match the official study.')
    }
    # This is the only request that uses the potentially changeable ref.
    commit <- github_json(paste0(api, '/commits/',
      utils::URLencode(ref, reserved = TRUE)), 'commit resolution', staging)
    revision <- commit$sha
    tree <- commit$commit$tree$sha
    if (!github_oid(revision) || !github_oid(tree) ||
        (grepl('^[A-Fa-f0-9]{40}$', ref) &&
         !identical(revision, tolower(ref)))) {
      fail('GitHub returned an invalid commit or tree ID.')
    }
    root <- github_json(paste0(api, '/git/trees/', tree),
                        'immutable root tree', staging)
    entries <- github_tree_entries(root, tree)
    tracked <- names(entries)
    steps <- sprintf('%02d_Step.R', 0:12)
    numbered <- grep('^[0-9]{2}_Step[.]R$', tracked, value = TRUE)
    if (!identical(sort(numbered, method = 'radix'), steps)) {
      fail('The official revision must contain 13 numbered steps.')
    }
    files <- file.path(staging, steps)
    blobs <- character(length(steps))
    finished <- FALSE
    on.exit(if (!finished) unlink(files), add = TRUE)
    raw_base <- paste0('https://raw.githubusercontent.com/', repository, '/',
                     revision, '/')
    for (i in seq_along(steps)) {
      step <- steps[i]
      entry <- entries[[step]]
      size <- entry$size
      if (!entry$mode %in% c('100644', '100755') ||
          !is.numeric(size) || length(size) != 1L || !is.finite(size) ||
          size <= 0 || size > .Machine$integer.max || size != floor(size)) {
        fail('Expected a regular GitHub source blob: ', step)
      }
      github_download(paste0(raw_base, step), files[i], step)
      if (!isTRUE(file.size(files[i]) == size)) {
        fail('GitHub source size mismatch: ', step)
      }
      bytes <- readBin(files[i], 'raw', n = as.integer(size))
      if (length(bytes) != size ||
          !identical(github_object_hash('blob', bytes), entry$sha)) {
        fail('GitHub source blob checksum mismatch: ', step)
      }
      blobs[i] <- entry$sha
      parse(file = files[i], encoding = 'UTF-8', keep.source = FALSE)
    }
    sha <- hash(files)
    if (length(sha) != length(steps) || anyNA(sha) ||
        any(!grepl('^[0-9a-f]{64}$', sha))) {
      fail('Could not register SHA-256 for the GitHub sources.')
    }
    finished <- TRUE
    list(files = files, digest = unname(sha), blobs = blobs, tracked = tracked,
         repo = '', revision = revision, ref = ref,
         label = paste0('https://github.com/', repository),
         tree = tree, repo_id = repo_id)
  }

  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
  ## 4. Check the execution plan and prerequisites
  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
  hash <- function(paths) {
    if (!'sha256sum' %in% getNamespaceExports('tools')) fail(
      'This workflow requires tools::sha256sum.')
    unname(tools::sha256sum(paths))
  }

  launcher_library <- function() {
    file.path(tools::R_user_dir('LauncheR', 'data'),
              paste(R.version$platform, getRversion(), sep = '-'))
  }

  prerequisites <- function(config, acquisition_only = FALSE) {
    if (getRversion() < '4.6.2' ||
        !'sha256sum' %in% getNamespaceExports('tools')) {
      fail('Use R 4.6.2 or newer with tools::sha256sum.')
    }
    if (!capabilities('libcurl')) fail('R needs libcurl with HTTPS support.')
    packages <- c('jsonlite', 'digest')
    if (!acquisition_only) {
      packages <- c(packages, 'callr', 'lavaan', 'psychonetrics', 'qgraph',
                    'ggplot2', 'gtable', 'base64enc')
      if (!nzchar(Sys.which('zip'))) packages <- c(packages, 'zip')
      if (config$through >= 8L && !capabilities('png')) {
        fail('R needs PNG graphics support.')
      }
      if (config$through >= 9L && '--figures-only' %in%
          commandArgs(trailingOnly = TRUE)) {
        fail('Start an analysis session without --figures-only.')
      }
    }
    pinned <- !acquisition_only && config$through >= 10L
    check <- function() {
      required <- function(pkg) {
        version <- tryCatch(utils::packageVersion(pkg),
                            error = function(e) NULL)
        if (is.null(version)) return(FALSE)
        if (pkg == 'psychonetrics' && pinned && version != '0.17.8') {
          return(FALSE)
        }
        if (pkg == 'ggplot2' && config$through >= 9L && version < '3.4.0') {
          return(FALSE)
        }
        requireNamespace(pkg, quietly = TRUE)
      }
      missing <- packages[!vapply(packages, required, logical(1))]
      missing
    }
    missing <- check()
    if (length(missing)) {
      versions <- ifelse(missing == 'psychonetrics' & pinned,
                         'psychonetrics 0.17.8', missing)
      cat('Required R packages: ', paste(versions, collapse = ', '), '\n',
          sep = '')
      loaded <- intersect(missing, loadedNamespaces())
      if (length(loaded)) {
        cat('Restart R after installing incompatible packages.\n')
      }
      if (!interactive() || length(loaded) || !identical(
        utils::menu(c('Install in a separate personal R library', 'Cancel'),
                    title = 'Install required packages from CRAN?'), 1L)) {
        fail('Install the listed packages in your R library and retry.')
      }
      install_dependencies(missing, pinned)
      if (length(check())) {
        fail('Required package versions are unavailable. Check installation.')
      }
    }
    if (!acquisition_only && config$through >= 9L &&
        !is.function(get0('getVCOV_robust',
          envir = asNamespace('psychonetrics'), inherits = FALSE))) {
      fail('psychonetrics must expose the Huber-White covariance helper.')
    }
    invisible(NULL)
  }

  install_dependencies <- function(packages, pinned) {
    library_path <- launcher_library()
    if (!dir.exists(library_path)) {
      dir.create(library_path, recursive = TRUE, mode = '0700')
    }
    if (!dir.exists(library_path) || file.access(library_path, 2L) != 0L) {
      fail('Cannot write the personal library: ', library_path)
    }
    .libPaths(c(library_path, .libPaths()))
    cran <- 'https://cloud.r-project.org'
    exact <- pinned && 'psychonetrics' %in% packages
    ordinary <- if (exact) setdiff(packages, 'psychonetrics') else packages
    if (length(ordinary)) {
      utils::install.packages(ordinary, lib = library_path, repos = cran)
    }
    if (!exact) return(invisible(NULL))
    kind <- getOption('pkgType', .Platform$pkgType)
    if (kind %in% c('both', 'binary')) kind <- .Platform$pkgType
    db <- tryCatch(utils::available.packages(repos = cran, type = kind),
                   error = function(e) NULL)
    if (!is.null(db) && 'psychonetrics' %in% rownames(db) &&
        identical(unname(db['psychonetrics', 'Version']), '0.17.8')) {
      utils::install.packages('psychonetrics', lib = library_path,
                              repos = cran, type = kind, available = db)
      return(invisible(NULL))
    }
    sources <- paste0(cran, '/src/contrib/',
      c('', 'Archive/psychonetrics/'), 'psychonetrics_0.17.8.tar.gz')
    stage <- tempfile('launcher-package-')
    if (!dir.create(stage, mode = '0700')) fail('Cannot stage the package.')
    on.exit(unlink(stage, recursive = TRUE), add = TRUE)
    package <- file.path(stage, 'psychonetrics_0.17.8.tar.gz')
    fetched <- FALSE
    for (url in sources) {
      fetched <- isTRUE(tryCatch(utils::download.file(
        url, package, method = 'libcurl', mode = 'wb', quiet = TRUE
      ) == 0L && file.size(package) > 0L,
        warning = function(w) FALSE, error = function(e) FALSE))
      if (fetched) break
    }
    if (!fetched) fail('Cannot obtain psychonetrics 0.17.8 from CRAN.')
    desc <- 'psychonetrics/DESCRIPTION'
    if (!identical(utils::untar(package, files = desc, exdir = stage), 0L)) {
      fail('Cannot read the archived psychonetrics requirements.')
    }
    info <- read.dcf(file.path(stage, desc))
    if (info[1L, 'Package'] != 'psychonetrics' ||
        info[1L, 'Version'] != '0.17.8') fail('Unexpected CRAN archive.')
    fields <- intersect(c('Depends', 'Imports', 'LinkingTo'), colnames(info))
    requires <- trimws(strsplit(paste(stats::na.omit(info[1L, fields]),
                                    collapse = ','), ',', fixed = TRUE)[[1L]])
    requires <- unique(trimws(sub('[(].*', '', requires)))
    requires <- setdiff(requires, c('', 'R'))
    if (length(requires)) {
      missing <- requires[!vapply(requires, requireNamespace, logical(1),
                                  quietly = TRUE)]
      if (length(missing)) utils::install.packages(missing, lib = library_path,
        repos = cran)
    }
    if (!nzchar(Sys.which('make'))) fail(
      'Building archived psychonetrics requires a platform R toolchain.')
    utils::install.packages(package, lib = library_path, repos = NULL,
                            type = 'source')
    invisible(NULL)
  }

  verify_dataset <- function(root, required = FALSE) {
    path <- file.path(root, 'data_raw', '2022_DT_Faking_Data.csv')
    if (link(dirname(path)) ||
        (file.exists(dirname(path)) && !dir.exists(dirname(path))) ||
        link(path)) fail('Unsafe dataset location: ', path)
    if (!file.exists(path) && !required) return(FALSE)
    expected <-
      'd4893ea1a3622163385aa870409a7de89b1d9c5414e81a5d0a04a5b47adc586c'
    if (!regular(path) || !isTRUE(file.size(path) == 447666) ||
        !identical(hash(path), expected)) {
      fail('Dataset is missing or differs from the original OSF file: ', path)
    }
    TRUE
  }

  use_published_osf_link <- function() {
    current <- Sys.getenv('DARKTRIAD_OSF_VIEW_ONLY', unset = NA_character_)
    if (!is.na(current) && nzchar(current)) return(function() NULL)
    # Public sharing link in Walker & MacCann (2024), DOI 10.1111/ijsa.12465.
    article_link <- paste0('https://osf.io/eb49g/?view_only=',
      '28d4eceb865049558c8b1818596cb684')
    Sys.setenv(DARKTRIAD_OSF_VIEW_ONLY = sub('^.*[?]view_only=', '',
      article_link))
    function() {
      if (is.na(current)) Sys.unsetenv('DARKTRIAD_OSF_VIEW_ONLY') else
        Sys.setenv(DARKTRIAD_OSF_VIEW_ONLY = current)
    }
  }

  isolate_osf_discovery <- function(workspace) {
    parent <- parent.env(workspace)
    lookup <- new.env(parent = parent)
    unused <- tempfile('launcher-osf-discovery-')
    # Step 01 keeps its OSF retrieval code. Archive discovery cannot use
    # another project's files in the OSF-only branch.
    lookup$path.expand <- function(path) {
      legacy <- grepl('^~(/|$)', path)
      path[legacy] <- paste0(unused, substring(path[legacy], 2L))
      base::path.expand(path)
    }
    parent.env(workspace) <- lookup
    function() parent.env(workspace) <- parent
  }

  snapshot_manifest <- function(root) {
    file.path(root, 'LauncheR_Source_Manifest.csv')
  }

  source_record <- function(origin) {
    data.frame(repository = origin$label, revision = origin$revision,
      tree = origin$tree, script = names_all, git_blob = origin$blobs,
      sha256 = origin$digest, stringsAsFactors = FALSE)
  }

  read_snapshot <- function(root) {
    path <- snapshot_manifest(root)
    if (!regular(path) || is.na(file.size(path)) || file.size(path) > 16000) {
      fail('Resume requires the original launcher source manifest.')
    }
    record <- utils::read.csv(path, colClasses = 'character',
                              check.names = FALSE, fileEncoding = 'UTF-8')
    fields <- c('repository', 'revision', 'tree', 'script', 'git_blob',
                'sha256')
    if (!identical(names(record), fields) ||
        !identical(record$script, names_all) || anyNA(record) ||
        !all(record$repository ==
             paste0('https://github.com/', default_repo)) ||
        length(unique(record$revision)) != 1L ||
        length(unique(record$tree)) != 1L ||
        !all(grepl('^[a-f0-9]{40}$', record$revision)) ||
        !all(grepl('^[a-f0-9]{40}$', record$tree)) ||
        !all(grepl('^[a-f0-9]{40}$', record$git_blob)) ||
        !all(grepl('^[a-f0-9]{64}$', record$sha256))) {
      fail('Invalid launcher source manifest. Results were left in place.')
    }
    paths <- file.path(root, names_all)
    if (!all(regular(paths)) || !identical(hash(paths), record$sha256)) {
      fail('Resume stopped. Script SHA-256 differs from the project manifest.')
    }
    record
  }

  prepare_snapshot <- function(origin) {
    if (!all(regular(origin$files)) || anyNA(origin$digest) ||
        !identical(hash(origin$files), origin$digest)) {
      fail('The verified GitHub snapshot changed during preflight.')
    }
    for (f in origin$files) {
      parse(file = f, encoding = 'UTF-8', keep.source = FALSE)
    }
    invisible(NULL)
  }

  install_snapshot <- function(root, origin, previous = NULL) {
    files <- file.path(root, names_all)
    expected <- source_record(origin)
    if (!is.null(previous)) {
      if (!identical(previous, expected) ||
          !all(regular(files)) || !identical(hash(files), origin$digest)) {
        fail('Project files differ from the authenticated GitHub snapshot.')
      }
    } else {
      if (any(file.exists(files) | link(files)) ||
          file.exists(snapshot_manifest(root)) ||
          link(snapshot_manifest(root)) ||
          !all(file.copy(origin$files, files, overwrite = FALSE)) ||
          !identical(hash(files), origin$digest)) {
        fail('Cannot retain the verified scripts in the isolated project.')
      }
      publish_csv(expected, snapshot_manifest(root))
    }
    invisible(files)
  }

  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
  ## 5. Reserve the project and register provenance
  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
  publish_csv <- function(data, destination) {
    staged <- tempfile('.launcher-', tmpdir = dirname(destination))
    on.exit(unlink(staged), add = TRUE)
    write.csv(data, staged, row.names = FALSE, na = '', fileEncoding = 'UTF-8')
    if (!file.rename(staged, destination)) fail('Cannot publish run record: ',
      destination)
  }

  reserve <- function(root) {
    results <- file.path(root, 'Results_Dark_Triad')
    logs <- file.path(results, 'Launcher')
    if (any(link(c(results, logs)))) fail(
      'The results and launcher log paths must be local.')
    if (!dir.exists(logs)) dir.create(logs, recursive = TRUE, showWarnings =
      FALSE, mode = '0700')
    if (!dir.exists(logs)) fail('Cannot create the launcher log directory.')
    lock <- file.path(logs, '.launcher-lock')
    if (!dir.create(lock, showWarnings = FALSE, mode = '0700')) {
      fail('Project execution lock exists or cannot be acquired: ', lock,
           '. Inspect the owner before removing an abandoned lock.')
    }
    ready <- FALSE
    on.exit(if (!ready) unlink(lock, recursive = TRUE), add = TRUE)
    directory <- tempfile(paste0('run_', format(Sys.time(), '%Y%m%d_%H%M%S',
      tz = 'UTC'),
                                '_', Sys.getpid(), '_'), tmpdir = logs)
    owner <- file.path(lock, basename(directory))
    writeLines(c(paste('PID', Sys.getpid()), paste('UTC', utc()), directory),
      owner)
    if (!dir.create(directory, mode = '0700')) fail(
      'Cannot create a unique launcher run directory.')
    ready <- TRUE
    list(directory = directory, lock = lock, owner = owner)
  }

  validation_report <- function(workspace) {
    report <- get0('dd_validation_results', envir = workspace, inherits = FALSE)
    dimensions <- c('status', 'internal_consistency', 'historical_replication',
      'thesis_agreement',
                    'repository_portability', 'end_to_end_reproducibility',
                      'output_dir')
    fields_ok <- is.list(report) && all(vapply(report[dimensions], function(x) {
      is.character(x) && length(x) == 1L && !is.na(x) && nzchar(x)
    }, logical(1)))
    if (!fields_ok || !is.logical(report$validation_complete) ||
        length(report$validation_complete) != 1L || is.na(
          report$validation_complete) ||
        !is.data.frame(report$checks) || !all(c('status', 'required') %in%
          names(report$checks))) {
      fail('Step 12 did not provide a valid validation result.')
    }
    blocking <- any(report$checks$status == 'FAIL' |
                    (report$checks$status == 'NOT_TESTED' &
                      report$checks$required))
    if (isTRUE(report$validation_complete) && !identical(blocking, FALSE)) {
      fail('Step 12 reported complete validation with blocking checks.')
    }
    if (!dir.exists(report$output_dir)) fail(
      'Step 12 report directory is unavailable.')
    c(report[dimensions], list(validation_complete = isTRUE(
      report$validation_complete)))
  }

  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
  ## 6. Project-independent execution monitor
  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
  # Console output and durable logs use separate connections.
  console_text <- function(text) {
    text <- gsub('\033\\[[0-?]*[ -/]*[@-~]', '', text, perl = TRUE)
    gsub('[\001-\010\013-\037\177]', '', text)
  }

  console_write <- function(display, text) {
    cat(text, file = display$stream, sep = '')
    flush(display$stream)
    flush.console()
    display$bytes <- display$bytes + sum(nchar(text, type = 'bytes'))
    display$writes <- display$writes + 1L
  }

  console_wrap <- function(lines, width) {
    pieces <- lapply(lines[nzchar(lines)], function(line) {
      if (nchar(line, type = 'width') <= width) return(line)
      wrapped <- strwrap(line, width = width)
      unlist(lapply(wrapped, function(part) {
        segments <- character()
        while (nchar(part, type = 'width') > width) {
          head <- strtrim(part, width)
          segments <- c(segments, head)
          part <- substring(part, nchar(head) + 1L)
        }
        c(segments, part)
      }), use.names = FALSE)
    })
    unlist(pieces, use.names = FALSE)
  }

  elapsed_label <- function(seconds) {
    seconds <- as.integer(max(0, seconds))
    sprintf('%02d:%02d', seconds %/% 60L, seconds %% 60L)
  }

  relative_output <- function(root, directory) {
    prefix <- paste0(sub('/$', '', root), '/')
    if (startsWith(directory, prefix)) paste0('./', substring(directory,
      nchar(prefix) + 1L), '/') else directory
  }

  animation_logo <- c(
    " _                     _          ___     ___",
    r"(| |   __ _ _  _ _ _  __| |_  ___ | _ \   | _ \)",
    paste0("| |__/ _", intToUtf8(96),
           r"( | || | ' \/ _| ' \/ -_)|   / _ |   /)"),
    r"(|____\__,_|\_,_|_||_\__|_||_\___||_|_\(_)|_|_\)"
  )
  animation_art <- list(
    `19` = c(
      '          .-.', '        .+###:.', r"(       /%@@%#*-\)",
      '      |#@@@@#*:.|', r"(       \%##**=:/)", '        |=====|',
      '  .-.   |%@@*:|   .-.', r"( /@%#\  |%@@*:|  /@%#\)",
      '|%@@*:|=|=====|=|%@@*:|', rep('|%@@*:| |%@@*:| |%@@*:|', 3L),
      r"( \@#*/ = \@#*/ = \@#*/)", r"( /VVV\   /VVV\   /VVV\)",
      ' :***:   :***:   :***:', '  +*+    +***+    +*+',
      '   .      ***      .', '           *'
    ),
    `43` = c(
      '             .-.', '           .+###:.', r"(          /%@@%#*-\)",
      r"(         /%@@@%#*+:\)", rep('        |#@@@@%#*+:.|', 4L),
      r"(         \#%##**=-:/)", r"(          \=======/)",
      rep('          |%@@%#*:|', 3L), '          |=======|',
      '          |.     :|', '   .-.    |.     :|    .-.',
      r"(  /@%#\   |.     :|   /@%#\)", r"( /@@%#+\  |.     :|  /@@%#+\)",
      '|%@@%#*:| |.     :| |%@@%#*:|', '|%@@%#*:|=|_______|=|%@@%#*:|',
      '[+]%%#*:| [+]%%#[+] |%@@%#[+]', '[+]@%#*:| [+]@%#[+] |%@@%#[+]',
      rep('|%@@%#*:| |%@@%#*:| |%@@%#*:|', 6L),
      r"(|\@@%#*/| |\@@%#*/| |\@@%#*/|)",
      r"(| \@%#/ | | \@%#/ | | \@%#/ |)",
      r"(|  \%/  | |  \%/  | |  \%/  |)", '|   V   |=|   V   |=|   V   |',
      "'=======' '=======' '======='", r"( /v\V/v\   /v\V/v\   /v\V/v\)",
      '  *****     *****     *****', ' :*****:   :*****:   :*****:',
      '  +***+    :*****:    +***+', '  :*.*:     *****     :*.*:',
      '   +*+      +***+      +*+', '    *       :***:       *',
      '    .        *+*        .', '              *', '              .'
    )
  )
  animation_hex <- c(
    A = '#777a81', B = '#f2eee8', C = '#ffce85', D = '#b5b7bf', E = '#d2d2d4',
    F = '#d8d9dc', G = '#f3f1ec', H = '#b6b9c1', I = '#ffdb9d', J = '#fffaf0',
    K = '#9699a1', L = '#b5b7bc', M = '#68696e', N = '#fff8df', O = '#ffac52',
    P = '#ffd184', Q = '#ffe8b2', R = '#ed8034', S = '#ce6236', T = '#91482a'
  )
  animation_shadow <- c('A', 'K', 'H', 'F', 'G', 'J')
  animation_heat <- c('T', 'S', 'R', 'O', 'P', 'Q', 'N')
  animation_ramp <- strsplit(' .:-+*#%@', '', fixed = TRUE)[[1L]]
  animation_tau <- 2 * pi

  animation_surface <- function(x, y, big) {
    near <- function(center, radius) abs(x - center) < radius
    if (big) {
      (y == 2L & near(14L, 4L)) |
        (y == 3L & near(14L, 5L)) |
        (y >= 4L & y <= 7L & near(14L, 6L)) |
        (y >= 10L & y <= 12L & near(14L, 4L)) |
        (y >= 14L & y <= 18L & near(14L, 4L)) |
        (y == 16L & (near(4L, 2L) | near(24L, 2L))) |
        (y == 17L & (near(4L, 3L) | near(24L, 3L))) |
        (y %in% 18:19 & (near(4L, 4L) | near(24L, 4L))) |
        (y >= 22L & y <= 27L & (near(4L, 4L) | near(14L, 4L) | near(24L, 4L)))
    } else {
      (y == 2L & near(11L, 4L)) |
        (y == 3L & near(11L, 5L)) |
        (y %in% 6:7 & near(11L, 3L)) |
        (y == 7L & (near(3L, 2L) | near(19L, 2L))) |
        (y >= 8L & y <= 11L &
           (near(3L, 3L) | near(19L, 3L) | (y > 8L & near(11L, 3L))))
    }
  }
  animation_rocket_data <- function(height) {
    big <- height == 43L
    width <- if (big) 29L else 23L
    first <- if (big) 34L else 14L
    height <- if (big) 43L else 18L
    art <- animation_art[[if (big) '43' else '19']]
    art <- paste0(art, strrep(' ', width - nchar(art, type = 'width')))
    text <- do.call(rbind, strsplit(art, '', fixed = TRUE))
    colors <- matrix('D', height, width)
    colors[text %in% c('@', '%')] <- 'G'
    colors[text %in% c('#', '*', '/')] <- 'E'
    colors[text %in% c('.', ':', '-')] <- 'A'
    colors[first, ] <- 'I'
    colors[text == ' '] <- '.'
    x <- col(text) - 1L
    y <- row(text) - 1L
    skin <- which(y < first & animation_surface(x, y, big) &
                  text %in% animation_ramp)
    axis <- if (big) 14L else 11L
    space <- if (big) 10L else 8L
    motor <- floor((x[skin] - axis) / space + .5)
    motor[y[skin] < 6L & abs(x[skin] - axis) <= 6L] <- 0L
    list(big = big, width = width, first = first, text = text, colors = colors,
         skin = skin, y = y[skin], motor = motor,
         local = x[skin] - axis - motor * space,
         opacity = match(text[skin], animation_ramp) - 1L)
  }
  animation_rockets <- list(`19` = animation_rocket_data(19L),
                            `43` = animation_rocket_data(43L))

  animation_shade <- function(rocket, t) {
    local <- rocket$local
    distance <- t * if (rocket$big) 3.6 else 2.6
    spot <- distance - rocket$y + rocket$motor * .46 -
      .08 * local - .036 * local * local
    stripe <- animation_tau * spot / if (rocket$big) 10 else 7
    glint <- ((1 + cos(stripe)) * .5)^4
    trough <- ((1 + cos(stripe - 1.95)) * .5)^3
    grain <- .40 * sin(2.85 * spot + local * .83)
    highlight <- glint * 2.15 - trough * 1.82 + grain
    intensity <- pmax(1, pmin(8.5, rocket$opacity + highlight))
    marks <- animation_ramp[pmin(8L, floor(intensity + .5)) + 1L]
    ink <- pmax(0L, pmin(5L, floor((intensity - .6) * .57 +
                                    glint * .65 - trough * .33 + .5)))
    keys <- animation_shadow[ink + 1L]
    blank <- rocket$opacity == 0L
    reflective <- glint[blank] * (1 - local[blank] * .14)
    marks[blank] <- ifelse(reflective > .95, ':',
                          ifelse(reflective > .60, '.', ' '))
    keys[blank] <- ifelse(reflective > .95, 'K',
                         ifelse(reflective > .60, 'A', '.'))
    list(text = marks, colors = keys)
  }
  animation_exhaust <- function(rocket, t) {
    big <- rocket$big
    height <- if (big) 9L else 4L
    radius <- if (big) 3L else 2L
    centers <- if (big) c(4L, 14L, 24L) else c(3L, 11L, 19L)
    positions <- seq.int(-radius, radius)
    x <- rep(positions, each = height)
    y <- rep(seq_len(height) - 1L, times = length(positions))
    side <- abs(x)
    text <- matrix(' ', height, rocket$width)
    colors <- matrix('.', height, rocket$width)
    for (i in seq_along(centers)) {
      core <- i == 2L
      clock <- t + if (core) .05 else 0
      jet <- if (big) 7.8 else 5.7
      pulse <- .5 + .5 * cos(animation_tau * clock / 1.57)
      full <- if (big) if (core) 9 else 7 else if (core) 4 else 3.1
      len <- full * (.43 + .57 * pulse)
      level <- y / max(1, len - .3)
      wave <- jet * clock - y
      spark <- (1 + cos(animation_tau * wave / if (big) 4.7 else 3.3)) * .5
      width <- (radius + .12) * (1 - .88 * level)
      width <- pmax(.22, width + (.9 * (pulse - .55) + .23 * spark))
      width[y == 0L] <- if (big) 2.63 else 1.76
      edge <- width - side
      active <- level <= 1 & edge >= -.23
      marks <- rep('*', length(x))
      border <- side > 0L & edge < .4
      marks[border] <- ifelse(spark[border] > .67, '*',
                              ifelse(spark[border] > .3, '+', ':'))
      marks[side == 1L & edge >= .4 & level > .22 & spark < .16] <- '+'
      tail <- len - y < 1.17
      marks[tail] <- ifelse(spark[tail] > .51, '*', '.')
      heat <- 5.1 - 4.45 * level - .52 * side + 2.55 * (spark - .31) +
        (pulse - .35)
      keys <- animation_heat[pmax(0L, pmin(6L, floor(heat + .5))) + 1L]
      cell <- cbind(y[active] + 1L, centers[i] + x[active] + 1L)
      text[cell] <- marks[active]
      colors[cell] <- keys[active]
    }
    list(text = text, colors = colors)
  }

  animation_step <- function(index) {
    if (length(index) != 1L || is.na(index) || index < 1L) return('STEP --')
    sprintf('STEP %02d', as.integer(index) - 1L)
  }
  animation_field <- function(x, default = '--') {
    if (length(x) != 1L || is.na(x) || !nzchar(x)) return(default)
    gsub('[[:cntrl:]]', ' ', as.character(x))
  }
  animation_short <- function(x, width) {
    if (nchar(x, type = 'width') <= width) return(x)
    if (width <= 3L) return(strtrim(x, width))
    paste0(strtrim(x, width - 3L), '...')
  }
  animation_pair <- function(left, right, width) {
    left <- animation_short(left, width)
    remaining <- max(0L, width - nchar(left, type = 'width'))
    right <- animation_short(right, remaining)
    paste0(left, strrep(' ', remaining - nchar(right, type = 'width')), right)
  }
  animation_clock <- function(seconds) {
    if (length(seconds) != 1L || !is.finite(seconds)) return('--:--')
    seconds <- floor(max(0, seconds))
    sprintf('%02d:%02d', seconds %/% 60, seconds %% 60)
  }
  animation_decimal <- function(x) {
    ties <- (x - floor(x)) %in% c(.25, .75)
    x[ties] <- floor(x[ties] * 10 + .5) / 10
    sub('[.]0$', '', sprintf('%.1f', x))
  }
  animation_bar <- function(cells, start, used, width, label) {
    paste0('|', strrep(' ', start), strrep('*', used),
           strrep(' ', cells - start - used), '|',
           strrep(' ', width - cells - 2L - nchar(label)), label)
  }
  animation_progress <- function(completed, total, width) {
    cells <- if (width == 47L) 39L else 44L
    fraction <- if (total > 0) min(1, max(0, completed / total)) else 0
    percent <- 100 * fraction
    if (fraction < 1 && percent > 99.9) percent <- 99.9
    animation_bar(cells, 0L, floor(cells * fraction + 1e-8), width,
                  paste0(animation_decimal(percent), '%'))
  }
  animation_activity <- function(status, seconds, width) {
    cells <- if (width == 47L) 39L else 44L
    if (status == 'BUSY') {
      start <- floor((cells - 7L) * (.5 - .5 * cos(2.7 * seconds)) + .5)
      return(animation_bar(cells, start, 7L, width, status))
    }
    label_width <- width - cells - 2L
    if (nchar(status) > label_width) return(animation_pair('', status, width))
    animation_bar(cells, 0L, if (status == 'DONE') cells else 0L, width, status)
  }

  animation_directory <- function(path) {
    if (length(path) != 1L || is.na(path) || !nzchar(path)) return('')
    if (endsWith(path, '/')) path else paste0(path, '/')
  }

  animation_phase <- function(state) {
    if (isTRUE(state$finished)) return('final')
    if (identical(state$script, '--')) return('setup')
    'active'
  }

  animation_output <- function(state) {
    result_dir <- animation_field(state$result_dir,
                                   animation_field(state$local_results, ''))
    if (!nzchar(result_dir)) result_dir <- state$output_root
    folder <- animation_field(state$output$folder, '')
    files <- state$output$files
    phase <- animation_phase(state)
    if (phase == 'final') {
      count <- if (length(state$output_count)) state$output_count else 0L
      return(list(label = 'LOCAL OUTPUT DIRECTORY',
                  detail = paste(count, 'files'),
                  path = animation_directory(result_dir)))
    }
    if (phase == 'setup' || !length(files)) {
      return(list(label = 'LOCAL DESTINATION', detail = 'SELECTED',
                  path = animation_directory(result_dir)))
    }
    owner <- animation_field(state$output$label,
                             animation_step(state$output$index))
    directory <- if (nzchar(folder)) {
      file.path(result_dir, sub('/$', '', folder))
    } else result_dir
    list(label = 'LATEST LOCAL OUTPUT',
         detail = paste(owner, '|', length(files), 'files'),
         path = animation_directory(directory))
  }

  animation_panel <- function(h, state) {
    big <- h == 43L
    width <- if (big) 47L else 53L
    panel <- rep('', h)
    tones <- rep('default', h)
    split <- integer(h)
    write <- function(n, value, tone = 'default', at = 0L) {
      panel[n] <<- animation_short(value, width)
      tones[n] <<- tone
      split[n] <<- at
    }
    tab <- function(n, left, right, tone = 'lineitem') {
      write(n, animation_pair(left, right, width), tone,
            nchar(left, type = 'chars'))
    }
    draw <- function(first, values, tone = 'shine') {
      for (i in seq_along(values)) write(first + i - 1L, values[i], tone)
    }
    for (i in seq_along(animation_logo)) write(i, animation_logo[i], 'logo')
    write(5L, paste0(strrep(' ', 17L), 'Version 2.0'), 'lit')
    write(6L, animation_field(state$title, 'R script execution'))
    write(7L, animation_field(state$subtitle, ''))
    rule <- strrep('-', width)
    phase <- animation_phase(state)
    start <- phase == 'setup'
    final <- phase == 'final'
    status <- animation_field(state$status)
    seconds <- state$seconds
    if (length(seconds) != 1L || !is.finite(seconds)) seconds <- 0
    seconds <- max(0, seconds)
    step <- animation_field(state$label, animation_step(state$index))
    script <- animation_field(state$script)
    counts <- paste(state$completed, '/', state$total)
    first <- if (big) 14L else 8L
    rows <- first + if (big) c(0L, 1L, 3L, 4L, 5L, 6L) else 0:5
    if (start) {
      tab(rows[1L], 'SETUP', 'READY', 'gold')
      tab(rows[2L], 'Scripts', 'GitHub')
      src <- animation_field(state$source_data, 'OSF')
      tab(rows[3L], 'Source data', src)
      tab(rows[4L], 'Output storage', 'This computer')
    } else if (final) {
      tab(rows[1L], 'EXECUTION', animation_field(state$execution, status),
          'gold')
      tab(rows[2L], 'Scripts completed', counts)
      validation <- animation_field(state$validation_status, 'NOT RUN')
      tab(rows[3L], 'Scientific validation', validation)
      n <- if (length(state$reports_count)) state$reports_count else 0L
      tab(rows[4L], 'Validation reports', paste(n, 'files'))
      tab(rows[5L], 'Output storage', 'This computer')
      if (isTRUE(state$strict_rejection) ||
          (isTRUE(state$strict) && isTRUE(state$exit_code == 1L))) {
        tab(rows[6L], 'Strict validation', 'REJECTED (exit 1)', 'gold')
      }
    } else {
      tab(rows[1L], 'COMPUTATIONAL WORKFLOW', paste(counts, 'steps complete'),
          'gold')
      bar <- animation_progress(state$completed, state$total, width)
      write(rows[2L], bar, 'bar')
      tab(rows[3L], step, script, 'gold')
      write(rows[4L], animation_activity(status, seconds, width), 'bar')
      tab(rows[5L], 'Step time', animation_clock(seconds))
    }

    calls <- state$calls
    count <- if (is.data.frame(calls)) nrow(calls) else 0L
    if (big) {
      tab(9L, animation_field(state$repository),
          animation_field(state$revision), 'dim')
      tab(10L, animation_field(state$R_label),
          animation_field(state$platform), 'dim')
      write(12L, rule, 'rule')
      write(21L, rule, 'rule')
      if (start) {
        tab(22L, 'PROJECT DIRECTORY', 'LOCAL', 'gold')
        root <- animation_field(state$root, '')
        project <- if (nzchar(root)) basename(root) else '--'
        tab(23L, 'Folder', animation_directory(project))
        tab(24L, 'Source data', 'data_raw/')
        tab(25L, 'Results', 'Results_Dark_Triad/')
        tab(26L, 'Run logs', 'Results_Dark_Triad/Launcher/')
      } else {
        tab(22L, 'RECENT R CALLS', step, 'gold')
        if (count) {
          recent <- tail(calls, 5L)
          n <- nrow(recent)
          for (i in seq_len(n)) {
            time <- animation_clock(recent$seconds[i])
            name <- animation_field(recent$name[i])
            line <- paste0(if (i == n) '>> ' else '   ', time, '    ', name)
            write(22L + i, line, if (i == n) 'last_call' else 'dim')
          }
        } else write(23L, '   --', 'dim')
      }
    } else if (!start && !final) {
      latest <- if (count) animation_field(calls$name[count]) else '--'
      tab(13L, 'Last observed call', latest)
    }

    destination <- if (big) 30L else 15L
    write(destination - 1L, rule, 'rule')
    output <- animation_output(state)
    tab(destination, output$label, output$detail, 'gold')
    draw(destination + 1L, displayed_path(output$path, width, 4L))
    if (big && start) {
      tab(36L, 'SELECTED FOLDER', '', 'gold')
      selected <- animation_directory(state$destination)
      draw(37L, displayed_path(selected, width, 5L), 'dim')
      write(42L, '>> Ready to start', 'last_call')
    } else if (big && final) {
      tab(36L, 'VALIDATION REPORTS', '', 'gold')
      report <- animation_field(state$report_name)
      if (report != '--') {
        write(37L, 'Step12_Final_Validation/', 'dim')
        write(38L, report, 'dim')
      } else write(37L, '--', 'dim')
      tab(40L, 'RUN LOGS', '', 'gold')
      write(41L, if (nzchar(animation_field(state$run_log_dir, ''))) {
        'Launcher/'
      } else '--', 'dim')
    } else if (big && length(state$output$files)) {
      tab(36L, 'RECENT OUTPUT FILES', '', 'gold')
      files <- state$output$files
      folder <- animation_field(state$output$folder, '')
      if (nzchar(folder)) {
        under <- startsWith(files, folder)
        files[under] <- substring(files[under], nchar(folder) + 1L)
      }
      visible <- head(files, if (length(files) > 6L) 5L else 6L)
      draw(37L, visible, 'dim')
      if (length(files) > 6L) {
        write(42L, paste('...', length(files) - 5L, 'more'), 'dim')
      }
    }
    if (length(state$partial) && big) {
      label <- paste('UNVERIFIED LOCAL OUTPUT', length(state$partial), 'files')
      write(h, label, 'gold')
    }
    list(text = panel, tones = tones, split = split)
  }

  animation_panel_keys <- function(chars, tone, split) {
    n <- length(chars)
    x <- seq_len(n)
    keys <- switch(tone,
      logo = ifelse(x > 33L, 'C', 'B'),
      bar = ifelse(chars %in% c('*', '|'), 'C', 'I'),
      lineitem = ifelse(x > split, 'G', 'L'),
      last_call = ifelse(x <= 2L, 'C', 'G'),
      rep(c(default = 'B', lit = 'I', gold = 'C', dim = 'L', rule = 'M',
            shine = 'G')[[tone]], n))
    keys[chars == ' '] <- '.'
    keys
  }
  animation_lines <- function(cells) {
    do.call(paste0, as.data.frame(cells, optional = TRUE))
  }
  animation_frame <- function(h, t, state = animation_demo(t)) {
    big <- h == 43L
    rocket <- animation_rockets[[as.character(h)]]
    skin <- animation_shade(rocket, t)
    jets <- animation_exhaust(rocket, t)
    rocket$text[rocket$skin] <- skin$text
    rocket$colors[rocket$skin] <- skin$colors
    exhaust_rows <- seq.int(rocket$first + 1L, nrow(rocket$text))
    rocket$text[exhaust_rows, ] <- jets$text
    rocket$colors[exhaust_rows, ] <- jets$colors
    left <- paste0(animation_lines(rocket$text), '   ')
    left_ink <- paste0(animation_lines(rocket$colors), '...')
    if (!big) {
      indent <- nchar(left[1L], type = 'width')
      left <- c(left, strrep(' ', indent))
      left_ink <- c(left_ink, strrep('.', indent))
    }
    panel <- animation_panel(h, state)
    visible <- paste0(left, panel$text)
    fill <- 79L - nchar(visible, type = 'width')
    ink <- vapply(seq_len(h), function(i) {
      chars <- strsplit(panel$text[i], '', fixed = TRUE)[[1L]]
      keys <- animation_panel_keys(chars, panel$tones[i], panel$split[i])
      paste0(left_ink[i], paste0(keys, collapse = ''), strrep('.', fill[i]))
    }, character(1))
    accessible <- trimws(panel$text)
    accessible <- accessible[nzchar(accessible) &
                               !grepl('^[-]+$', accessible)]
    list(text = paste0(visible, strrep(' ', fill)), colors = ink,
         accessible = paste(accessible, collapse = '\n'), i = state$index,
         total = state$total)
  }
  # The preview uses a simulated project path and never creates that project.
  animation_demo_calls <- list(
    c('readLines()', 'format()', 'writeLines()'),
    c('utils::read.csv()', 'colSums()', 'aggregate()', 'utils::write.csv()'),
    c('list.files()', 'table()', 'writeLines()')
  )
  animation_demo_outputs <- list(
    list(index = 1L, folder = 'Example_Environment/',
         files = 'Example_Environment/01_Environment.txt'),
    list(index = 2L, folder = 'Example_Analysis/',
         files = paste0('Example_Analysis/',
                        c('01_Summary.csv', '02_Notes.txt'))),
    list(index = 3L, folder = 'Step12_Final_Validation/',
         files = paste0('Step12_Final_Validation/',
                        c('01_Checks.csv', '08_Final_Validation_Report.md')))
  )

  animation_demo <- function(t) {
    milliseconds <- round(min(18, max(0, t)) * 1000)
    total <- length(animation_demo_outputs)
    limits <- seq(3000L, by = 4000L, length.out = total + 1L)
    finished <- milliseconds >= tail(limits, 1L)
    index <- min(total, findInterval(milliseconds, limits))
    complete <- if (finished) total else max(0L, index - 1L)
    setup <- index == 0L
    elapsed <- if (setup) 0 else min(4000L, milliseconds - limits[index])
    names <- if (setup) character() else animation_demo_calls[[index]]
    calls <- data.frame(seconds = seq_along(names) * .75, name = names)
    calls <- calls[calls$seconds <= elapsed / 1000, , drop = FALSE]
    selected <- '/Example/Selected folder'
    root <- file.path(selected, 'Dark_Triad_001')
    result_dir <- file.path(root, 'Results_Dark_Triad')
    output <- if (complete) animation_demo_outputs[[complete]] else NULL
    count <- sum(lengths(lapply(animation_demo_outputs, `[[`, 'files')))
    reports <- animation_demo_outputs[[total]]$files
    list(index = max(1L, index), total = total, completed = complete,
         script = if (setup) '--' else sprintf('%02d_Step.R', index - 1L),
         status = if (finished) 'DONE' else 'BUSY', seconds = elapsed / 1000,
         calls = calls, output = output, output_root = './Results_Dark_Triad/',
         repository = 'SVK-85/faking-the-dark-triad', revision = 'demo',
         R_label = paste('R', getRversion()), platform = 'Demonstration',
         title = 'Faking Good and Faking Bad in Dark Triad Traits',
         subtitle = 'A Psychometric Network Analysis', root = root,
         destination = selected, result_dir = result_dir, source_data = 'OSF',
         finished = finished, execution = 'COMPLETE', output_count = count,
         validation_status = 'INCOMPLETE', reports_count = length(reports),
         report_name = basename(tail(reports, 1L)),
         run_log_dir = file.path(result_dir, 'Launcher', 'example-run'))
  }

  animation_ansi <- lapply(c('8', '16', '24', '256'), function(level) {
    rgb <- t(grDevices::col2rgb(animation_hex))
    if (level == '24') {
      code <- paste0('38;2;', rgb[, 1L], ';', rgb[, 2L], ';', rgb[, 3L])
    } else if (level == '256') {
      cube <- c(0L, 95L, 135L, 175L, 215L, 255L)
      grid <- as.matrix(expand.grid(b = cube, g = cube, r = cube))[, 3:1]
      gray <- (0:23) * 10L + 8L
      indexed <- rbind(grid, cbind(gray, gray, gray))
      code <- apply(rgb, 1L, function(v) {
        paste0('38;5;', which.min(rowSums(sweep(indexed, 2L, v)^2)) + 15L)
      })
    } else if (level == '16') {
      code <- c(90, 97, 33, 37, 37, 37, 97, 37, 93, 97, 37, 37, 90,
                93, 33, 33, 93, 33, 31, 31)
    } else {
      code <- c(37, 37, 33, 37, 37, 37, 37, 37, 33, 37, 37, 37, 37,
                33, 33, 33, 33, 33, 31, 31)
    }
    c(stats::setNames(paste0('\033[', code, 'm'), names(animation_hex)),
      '.' = '\033[39m')
  })
  names(animation_ansi) <- c('8', '16', '24', '256')
  animation_paint <- function(frame, colors) {
    palette <- animation_ansi[[as.character(colors)]]
    if (is.null(palette)) return(frame$text)
    vapply(seq_along(frame$text), function(i) {
      chars <- strsplit(frame$colors[i], '', fixed = TRUE)[[1L]]
      spans <- rle(chars)
      end <- cumsum(spans$lengths)
      start <- end - spans$lengths + 1L
      codes <- palette[spans$values]
      if (spans$values[1L] == '.') codes[1L] <- ''
      paste0(paste0(codes, substring(frame$text[i], start, end), collapse = ''),
             '\033[39m')
    }, character(1))
  }


  console_geometry <- function(pos = FALSE, tty = FALSE) {
    grid <- c(rows = NA_integer_, columns = getOption('width', 80L))
    manual <- getOption('darktriad.console.rows')
    if (length(manual) == 1L) grid[1L] <- suppressWarnings(as.integer(manual))
    if (tty && !pos && nzchar(Sys.which('stty'))) {
      arguments <- if (isatty(stdin())) 'size' else c('size', '<', '/dev/tty')
      size <- suppressWarnings(system2('stty', arguments, stdout = TRUE,
                                       stderr = TRUE))
      if (length(size) == 1L && grepl('^[0-9]+ +[0-9]+$', size)) {
        actual <- as.integer(strsplit(size, ' +')[[1L]])
        if (is.na(grid[1L])) grid[1L] <- actual[1L]
        if (actual[2L] > 1L) grid[2L] <- actual[2L]
      }
    }
    # An IDE can inherit LINES for an unrelated terminal.
    if (is.na(grid[1L]) && !pos && tty) {
      grid[1L] <- suppressWarnings(as.integer(Sys.getenv('LINES')))
    }
    if (!is.finite(grid[2L]) || grid[2L] < 2L) grid[2L] <- 80L
    grid
  }

  new_console <- function(mode) {
    pos <- interactive() && identical(Sys.getenv('POSITRON'), '1')
    term <- Sys.getenv('TERM')
    tty <- isatty(stdout()) && term != 'dumb'
    ansi <- (pos && isTRUE(getOption('cli.dynamic'))) ||
      (tty && grepl(paste0(
      '^(xterm|screen|tmux|vt[1-4]00|linux|ansi|rxvt|alacritty|',
      'wezterm|kitty)'), term))
    dark <- getOption('darktriad.console.background',
                      Sys.getenv('DARKTRIAD_CONSOLE_BACKGROUND'))
    known_dark <- isTRUE(dark == 'dark') ||
      (identical(dark, '') && grepl('(^|;)0$', Sys.getenv('COLORFGBG')))
    truecolor <- (pos && isTRUE(getOption('cli.default_num_colors') ==
                               256L^3)) ||
      Sys.getenv('COLORTERM') %in% c('truecolor', '24bit')
    native_gui <- interactive() &&
      (Sys.getenv('RSTUDIO') == '1' || .Platform$GUI %in% c('AQUA', 'Rgui'))
    display <- new.env(parent = emptyenv())
    display$stream <- stdout()
    display$pos <- pos
    display$tty <- tty
    display$style <- if (mode == 'static' || sink.number() > 0L) 'static' else
      if (mode == 'line' && (tty || interactive())) 'line' else
        if (native_gui && !pos) 'static' else
          if (ansi) 'multiline' else if (tty) 'line' else 'static'
    display$colors <- if (display$style != 'multiline' || !known_dark ||
        mode != 'auto' || nzchar(Sys.getenv('NO_COLOR'))) 0L else
      if (truecolor) 24L else if (grepl('256color', term)) 256L else 8L
    display$frame <- character()
    display$frame_colors <- character()
    display$layout <- ''
    display$length <- 0L
    display$milestone <- ''
    display$last <- -Inf
    display$started <- clock_seconds()
    display$updates <- 0L
    display$writes <- 0L
    display$bytes <- 0
    display
  }

  console_clear <- function(display, visible = Inf) {
    rows <- min(length(display$frame), visible)
    if (rows > 0L) {
      up <- function(n) paste0('\033[', n, 'A')
      clear <- paste(rep('\033[2K', rows), collapse = '\n')
      console_write(display, paste0('\r', up(rows), clear, '\r',
                                    if (rows > 1L) up(rows - 1L)))
      display$frame <- character()
    } else if (display$length > 0L) {
      console_write(display, paste0('\r', strrep(' ', display$length), '\r'))
      display$length <- 0L
    }
    display$frame <- character()
    display$frame_colors <- character()
    display$layout <- ''
    display$line <- NULL
  }

  # Paths are split losslessly. Concatenating the parts recovers the path.
  path_parts <- function(path, width) {
    parts <- regmatches(path, gregexpr('[^/]+/?|/', path))[[1L]]
    lines <- character()
    line <- ''
    for (part in parts) {
      if (nchar(paste0(line, part), type = 'width') > width) {
        if (nzchar(line)) lines <- c(lines, line)
        line <- ''
        while (nchar(part, type = 'width') > width) {
          head <- strtrim(part, width)
          lines <- c(lines, head)
          part <- substring(part, nchar(head) + 1L)
        }
      }
      line <- paste0(line, part)
    }
    c(lines, if (nzchar(line)) line)
  }

  displayed_path <- function(path, width, limit) {
    parts <- path_parts(path, width)
    if (length(parts) <= limit) return(parts)
    if (limit == 1L) return(tail(parts, 1L))
    if (limit == 2L) return(c('...', tail(parts, 1L)))
    leading <- (limit - 1L) %/% 2L
    c(head(parts, leading), '...', tail(parts, limit - leading - 1L))
  }

  print_path <- function(label, path, width) {
    cat(label, '\n', paste0('  ', path_parts(path, width - 2L), '\n'),
        sep = '')
  }

  panel_available <- function(display, grid) {
    rows <- grid[['rows']]
    if (display$style != 'multiline' || grid[['columns']] < 80L) return(0L)
    if (is.na(rows)) return(if (display$pos) 19L else 0L)
    if (rows >= 44L) 43L else if (rows >= 20L) 19L else 0L
  }

  # The result tree is observed at script boundaries, never per frame.
  monitored_files <- function(root) {
    if (!dir.exists(root) || link(root)) return(character())
    hidden <- function(x) grepl('^[.~]|[.](tmp|part|lock)$', x, ignore.case =
      TRUE)
    technical <- c('launcher', 'logs', 'log', 'staging', 'stage', 'tmp',
                   'temp', 'checkpoint', 'checkpoints', 'ripresa')
    pending <- ''
    found <- list()
    while (length(pending)) {
      path <- pending[1L]
      pending <- pending[-1L]
      branch <- if (nzchar(path)) file.path(root, path) else root
      if (!dir.exists(branch) || link(branch)) next
      names <- list.files(branch, all.files = FALSE)
      names <- names[!hidden(names)]
      relative <- if (nzchar(path)) file.path(path, names) else names
      full <- file.path(root, relative)
      present <- !link(full) & file.exists(full)
      directories <- dir.exists(full)
      keep <- which(present & directories & !tolower(names) %in% technical)
      pending <- c(pending, relative[keep])
      found[[length(found) + 1L]] <- relative[present & !directories &
        file_test('-f', full)]
    }
    sort(as.character(unlist(found, use.names = FALSE)))
  }

  monitored_snapshot <- function(root) {
    relative <- monitored_files(root)
    paths <- file.path(root, relative)
    meta <- file.info(paths, extra_cols = FALSE)
    digest <- rep(NA_character_, length(relative))
    # A small content fingerprint catches changes on coarse-clock volumes.
    candidates <- which(meta$size > 0 & meta$size <= 1024^2 & !link(paths))
    if (length(candidates)) digest[candidates] <- hash(paths[candidates])
    data.frame(file = relative, size = meta$size,
      modified = as.numeric(meta$mtime), changed = as.numeric(meta$ctime),
      sha256 = digest, stringsAsFactors = FALSE)
  }

  monitored_delta <- function(before, after) {
    at <- match(after$file, before$file)
    same <- function(x, y) (is.na(x) & is.na(y)) |
      (!is.na(x) & !is.na(y) & x == y)
    new <- is.na(at)
    changed <- !same(after$size, before$size[at]) |
      !same(after$modified, before$modified[at]) |
      !same(after$changed, before$changed[at]) |
      !same(after$sha256, before$sha256[at])
    after$change <- ifelse(new, 'NEW', 'UPDATED')
    after[new | changed, , drop = FALSE]
  }

  monitored_output <- function(index, files) {
    dirs <- strsplit(dirname(files), '/', fixed = TRUE)
    shortest <- min(lengths(dirs))
    shared <- character()
    for (depth in seq_len(shortest)) {
      segment <- vapply(dirs, `[`, character(1), depth)
      if (segment[1L] == '.' || length(unique(segment)) != 1L) break
      shared <- c(shared, segment[1L])
    }
    folder <- if (length(shared)) paste0(paste(shared, collapse = '/'), '/')
      else ''
    list(index = index, folder = folder, files = substring(files,
      nchar(folder) + 1L))
  }

  empty_calls <- function() data.frame(name = character(), seconds = numeric())

  monitor_opening <- function(n, metadata, relative) {
    c(list(index = 1L, total = n, completed = 0L, script = '--',
      status = 'BUSY', seconds = 0, calls = empty_calls(), output = NULL,
      output_root = relative, running = FALSE, profile = NULL), metadata)
  }

  monitor_new <- function(paths, root, output, log_dir, metadata, send) {
    monitor <- new.env(parent = emptyenv())
    monitor$scripts <- basename(paths)
    monitor$root <- output
    monitor$log_file <- file.path(log_dir, 'observed_outputs.csv')
    monitor$send <- send
    monitor$history <- list()
    monitor$state <- monitor_opening(length(paths), metadata,
                                    relative_output(root, output))
    monitor
  }

  monitor_begin <- function(monitor, index, profile = NULL) {
    monitor$baseline <- monitored_snapshot(monitor$root)
    monitor$started <- clock_seconds()
    monitor$state$index <- index
    monitor$state$script <- monitor$scripts[index]
    monitor$state$status <- 'BUSY'
    monitor$state$seconds <- 0
    monitor$state$running <- TRUE
    monitor$state$calls <- empty_calls()
    monitor$state$partial <- NULL
    monitor$state$profile <- profile
    monitor$send(monitor$state, FALSE)
    invisible(NULL)
  }

  monitor_source_returned <- function(monitor) {
    monitor$state$seconds <- clock_seconds() - monitor$started
    monitor$state$running <- FALSE
    monitor$send(monitor$state, FALSE)
    invisible(NULL)
  }

  monitor_finish <- function(monitor, status, confirmed = NULL) {
    if (monitor$state$running) {
      monitor$state$seconds <- clock_seconds() - monitor$started
      monitor$state$running <- FALSE
    }
    state <- monitor$state
    index <- state$index
    files <- monitored_delta(monitor$baseline, monitored_snapshot(
      monitor$root))
    state$status <- status
    verified <- status == 'DONE' &
      (is.null(confirmed) | files$file %in% confirmed)
    if (status == 'DONE') {
      state$completed <- state$completed + 1L
      if (any(verified)) {
        state$output <- monitored_output(index, files$file[verified])
      }
    } else state$partial <- files$file
    if (nrow(files)) {
      files$index <- index
      files$script <- state$script
      files$confirmed <- verified
      monitor$history[[length(monitor$history) + 1L]] <- files
      publish_csv(do.call(rbind, monitor$history), monitor$log_file)
    }
    monitor$state <- state
    monitor$send(state, FALSE)
    invisible(NULL)
  }

  monitor_static <- function(display, state, final = FALSE) {
    width <- min(79L, screen_grid(display)[['columns']])
    phase <- animation_phase(state)
    if (phase == 'setup') {
      row <- c('SETUP   READY', 'Scripts   GitHub', paste('Source data  ',
        animation_field(state$source_data, 'OSF')),
        'Output storage   This computer')
    } else if (phase == 'final') {
      row <- c(paste('EXECUTION', animation_field(state$execution,
        state$status)), sprintf('Scripts completed   %d / %d',
        state$completed, state$total), paste('Scientific validation',
        animation_field(state$validation_status, 'NOT RUN')),
        paste('Validation reports', if (length(state$reports_count)) {
          state$reports_count
        } else 0L, 'files'), 'Output storage   This computer')
      if (isTRUE(state$strict_rejection) ||
          (isTRUE(state$strict) && isTRUE(state$exit_code == 1L))) {
        row <- c(row, 'Strict validation   REJECTED (exit 1)')
      }
    } else {
      step <- sprintf('STEP %02d   %s', state$index - 1L, state$script)
      row <- c(paste(step, state$status, elapsed_label(state$seconds), sep =
        '   '), sprintf('COMPUTATIONAL WORKFLOW   %d / %d steps complete',
                        state$completed, state$total))
      if (nrow(state$calls)) {
        row <- c(row, paste('Last observed call', tail(state$calls$name, 1L)))
      }
    }
    output <- animation_output(state)
    row <- c(row, paste(output$label, output$detail, sep = '   '),
             path_parts(output$path, width))
    if (length(state$partial)) row <- c(row, sprintf('Partial files: %d',
                                                    length(state$partial)))
    console_write(display, paste0(console_wrap(row, width), collapse = '\n'))
    console_write(display, '\n')
    invisible(NULL)
  }

  monitor_paths <- function(monitor) {
    files <- unlist(lapply(monitor$history, `[[`, 'file'), use.names = FALSE)
    if (!length(files)) return(character())
    folders <- unique(dirname(files))
    folders <- folders[folders != '.']
    file.path(monitor$root, folders)
  }

  monitor_metadata <- function(repository = '', revision = '') {
    os <- Sys.info()[['sysname']]
    if (os == 'Darwin') os <- 'macOS'
    arch <- sub('^aarch64$', 'arm64', R.version$arch)
    list(repository = repository, revision = revision,
         R_label = paste('R', getRversion()), platform = paste(os, arch),
         title = 'Faking Good and Faking Bad in Dark Triad Traits',
         subtitle = 'A Psychometric Network Analysis')
  }

  clock_seconds <- function() unname(proc.time()[['elapsed']])


  # Sample active R computation without arming a timer during socket waits.
  # A script may replace the profiler. The launcher never restarts it.
  observer_start <- function(path) {
    if (is.null(path) || !nzchar(path) || file.exists(path)) return(FALSE)
    tryCatch({
      utils::Rprof(path, interval = 0.04, event = 'cpu')
      file.exists(path)
    }, error = function(error) FALSE)
  }

  observer_scope_name <- function(position) {
    paste0('LauncheR.monitor.scope.', position)
  }

  observer_silence <- function(expr) force(expr)

  observed_source <- function(file, workspace, profile = NULL,
                              position = NULL) {
    work <- function() {
      source(file, local = workspace, encoding = 'UTF-8', echo = FALSE,
             chdir = FALSE)
    }
    if (is.null(profile) || is.null(position)) return(work())
    scope <- new.env(parent = environment())
    name <- observer_scope_name(position)
    assign(name, work, envir = scope)
    # This names the outer monitor frame. Script expressions stay unchanged.
    do.call(name, list(), envir = scope)
  }

  observer_names <- function(line, marker) {
    spans <- gregexpr('"[^"[:cntrl:]]*"', line, perl = TRUE)
    frames <- regmatches(line, spans)[[1L]]
    frames <- substring(frames, 2L, nchar(frames) - 1L)
    if ('observer_silence' %in% frames) return(character())
    boundary <- tail(which(frames == marker), 1L)
    if (!length(boundary) || boundary <= 1L) return(character())
    inside <- frames[seq_len(boundary - 1L)]
    source <- tail(which(inside %in% c('source', 'base::source')), 1L)
    if (!length(source) || source <= 1L) return(character())
    inside <- inside[seq_len(source - 1L)]
    # Remove the evaluator frames supplied by source(), nearest the wrapper.
    while (length(inside) && tail(inside, 1L) %in%
           c('eval', 'eval.parent', 'withVisible')) {
      inside <- head(inside, -1L)
    }
    identifier <- '[A-Za-z.][A-Za-z0-9_.]*'
    qualified <- paste0('^(', identifier, ':{2,3})?', identifier, '$')
    names <- inside[grepl(qualified, inside, perl = TRUE)]
    # A sampled leaf and its entry frame are both actual active calls.
    unique(rev(c(head(names, 1L), tail(names, 1L))))
  }

  observer_reader <- function() {
    empty <- data.frame(name = character(), seconds = numeric())
    history <- empty
    previous <- character()
    file <- NULL
    scope <- NULL
    offset <- 0
    fragment <- raw()
    function(profile_path, seconds = NULL, position = NULL) {
      if (!identical(file, profile_path)) {
        file <<- profile_path
        offset <<- 0
        fragment <<- raw()
        scope <<- NULL
      }
      if (!identical(scope, position)) {
        scope <<- position
        history <<- empty
        previous <<- character()
      }
      if (is.null(file) || !nzchar(file) || is.null(scope)) return(empty)
      size <- file.size(file)
      if (is.na(size) || size <= offset) return(history)
      con <- tryCatch(file(file, 'rb'), error = function(error) NULL)
      if (is.null(con)) return(history)
      on.exit(close(con), add = TRUE)
      # Keep a delayed controller bounded while preserving the newest samples.
      from <- max(offset, size - 131072)
      truncated <- from != offset
      if (truncated) fragment <<- raw()
      seek(con, where = from)
      bytes <- readBin(con, 'raw', n = as.integer(size - from))
      offset <<- from + length(bytes)
      if (!length(bytes)) return(history)
      bytes <- c(fragment, bytes)
      endings <- which(bytes == as.raw(10L))
      if (!length(endings)) {
        fragment <<- bytes
        return(history)
      }
      ending <- tail(endings, 1L)
      fragment <<- tail(bytes, length(bytes) - ending)
      lines <- strsplit(rawToChar(bytes[seq_len(ending)]), '\n',
                        fixed = TRUE)[[1L]]
      if (truncated) lines <- tail(lines, -1L)
      marker <- observer_scope_name(scope)
      moment <- if (is.null(seconds)) 0 else max(0, seconds)
      for (line in lines) {
        if (!grepl(paste0('"', marker, '"'), line, fixed = TRUE)) next
        current <- observer_names(line, marker)
        if (!length(current) || identical(current, previous)) next
        previous <<- current
        observations <- data.frame(name = paste0(current, '()'),
                                   seconds = moment)
        history <<- tail(rbind(history, observations), 5L)
      }
      history
    }
  }

  # Rewrite only the changed columns on single-width ASCII rows. A row
  # containing Unicode is rendered as a whole to retain terminal alignment.
  replace_panel <- function(display, frame) {
    text <- frame$text
    colors <- if (display$colors) frame$colors else rep('', length(text))
    if (!length(display$frame)) {
      painted <- animation_paint(frame, display$colors)
      panel_update(display, paste0(paste(painted, collapse = '\r\n'),
                                    '\r\n'))
    } else {
      rows <- which(display$frame != text | display$frame_colors != colors)
      if (length(rows) && display$pos) {
        # Positron's console supports row replacement, not CSI C.
        painted <- animation_paint(list(text = text[rows],
          colors = frame$colors[rows]), display$colors)
        distance <- length(text) - rows + 1L
        panel_update(display, paste0('\r\033[', distance, 'A\033[2K', painted,
          '\r\033[', distance, 'B', collapse = ''))
      } else if (length(rows)) {
        left <- rep(1L, length(rows))
        right <- nchar(text[rows], type = 'chars')
        single <- nchar(text[rows], type = 'bytes') == right &
          nchar(display$frame[rows], type = 'bytes') == right
        for (i in which(single)) {
          row <- rows[i]
          columns <- which(charToRaw(text[row]) !=
                           charToRaw(display$frame[row]))
          if (display$colors) columns <- c(columns, which(
            charToRaw(colors[row]) != charToRaw(display$frame_colors[row])))
          left[i] <- min(columns)
          right[i] <- max(columns)
        }
        patch <- list(text = substring(text[rows], left, right),
                      colors = substring(colors[rows], left, right))
        painted <- animation_paint(patch, display$colors)
        down <- diff(c(rows, length(text) + 1L))
        panel <- paste0('\r\033[', length(text) - rows[1L] + 1L, 'A',
          paste0(ifelse(single, '', '\033[2K'),
                 ifelse(left > 1L, paste0('\033[', left - 1L, 'C'), ''),
                 painted, '\r\033[', down, 'B', collapse = ''))
        panel_update(display, panel)
      }
    }
    display$frame <- text
    display$frame_colors <- colors
    display$layout <- 'panel'
  }

  # Keep a single progress surface between events, including short consoles.
  screen_grid <- function(display) {
    now <- proc.time()[['elapsed']]
    if (display$tty && !display$pos && !is.null(display$grid) &&
        now - display$grid_at < 1) return(display$grid)
    display$grid_at <- now
    display$grid <- console_geometry(display$pos, display$tty)
    display$grid
  }

  write_line <- function(display, line) {
    if (length(display$frame)) console_clear(display)
    if (identical(line, display$line)) return(invisible(NULL))
    n <- nchar(line, type = 'width')
    pad <- strrep(' ', max(0, display$length - n))
    console_write(display, paste0('\r', line, pad, '\r'))
    display$length <- n
    display$line <- line
    display$layout <- 'line'
  }

  panel_update <- function(display, panel) {
    console_write(display, panel)
    display$updates <- display$updates + 1L
  }

  process_metrics <- function(pid) {
    tryCatch({
      handle <- ps::ps_handle(pid)
      memory <- ps::ps_memory_info(handle)[['rss']]
      cpu <- sum(ps::ps_cpu_times(handle)[c('user', 'system')])
      c(rss = unname(memory), cpu = cpu)
    }, error = function(e) c(rss = NA_real_, cpu = NA_real_))
  }

  display_metrics <- function(display, started, worker_pid = NA_integer_,
                              interval = NA_real_, polls = NA_integer_,
                              events = NA_integer_, reads = NA_integer_,
                              profile_bytes = NA_real_, final = FALSE) {
    current <- proc.time()
    elapsed <- current[['elapsed']] - started[['elapsed']]
    cpu <- sum((current - started)[c('user.self', 'sys.self')])
    grid <- if (is.null(display$grid)) screen_grid(display) else display$grid
    controller <- process_metrics(Sys.getpid())
    worker <- if (is.na(worker_pid)) c(rss = NA_real_, cpu = NA_real_) else
      process_metrics(worker_pid)
    data.frame(utc = utc(Sys.time()), final = final, style = display$style,
      mode_colors = display$colors, physical_rows = grid[['rows']],
      elapsed_sec = elapsed, physical_columns = grid[['columns']],
      cpu_sec = cpu, cpu_percent = if (elapsed > 0) 100 * cpu / elapsed else 0,
      controller_rss_bytes = controller[['rss']],
      worker_rss_bytes = worker[['rss']], worker_cpu_sec = worker[['cpu']],
      panel_updates = display$updates, console_writes = display$writes,
      terminal_bytes = display$bytes,
      updates_per_sec = if (elapsed > 0) display$updates / elapsed else 0,
      interval_sec = interval, ipc_polls = polls, ipc_events = events,
      profile_reads = reads, profile_bytes = profile_bytes)
  }

  render_view <- function(display, view, time = clock_seconds() -
                            display$started, finished = FALSE) {
    grid <- screen_grid(display)
    width <- min(79L, max(1L, grid[['columns']] - 1L))
    layout <- panel_available(display, grid)
    visible <- if (is.na(grid[['rows']])) 19L else max(0L, grid[['rows']] - 1L)
    if (layout && length(display$frame) != layout) console_clear(display,
                                                                visible)
    if (layout) {
      frame <- animation_frame(layout, time, view)
      if (all(nchar(frame$text, type = 'width') == 79L)) {
        replace_panel(display, frame)
      } else layout <- 0L
    }
    if (!layout) {
      if (length(display$frame)) console_clear(display, visible)
      if (display$style == 'line' && !finished) {
        label <- sprintf('%d/%d   %s   %s   %s', view$completed, view$total,
          view$script, view$status, elapsed_label(view$seconds))
        write_line(display, strtrim(label, width))
      } else {
        marker <- paste(view$index, view$status, view$completed,
                        nrow(view$calls) > 0L, finished)
        if (!identical(marker, display$milestone)) {
          if (display$length > 0L) console_write(display, '\n')
          display$length <- 0L
          monitor_static(display, view, final = finished)
          display$milestone <- marker
        }
      }
    }
    if (finished) {
      if (display$length > 0L) console_write(display, '\n')
      display$frame <- character()
      display$frame_colors <- character()
      display$length <- 0L
      display$line <- NULL
    }
    invisible(NULL)
  }


  stage_console <- function(path) {
    # Record original printed detail outside the progress surface.
    raw <- tempfile('.step-console-', tmpdir = dirname(path))
    connection <- file(raw, open = 'wt', encoding = 'UTF-8')
    sink(connection)
    function() {
      sink()
      close(connection)
      on.exit(unlink(raw), add = TRUE)
      contents <- readLines(raw, warn = FALSE, encoding = 'UTF-8')
      if (length(contents)) cat(paste0(console_text(contents), '\n'),
        file = path, append = TRUE, sep = '')
    }
  }

  # Project policy is deliberately separate from observation and rendering.
  step_directory <- function(root, id) {
    labels <- c(
      'Computational_Environment', 'Data_Import_and_Provenance',
      'Variable_Registry_and_Codebook',
        'Descriptive_Statistics_and_Reliability',
      'Correlation_and_Covariance_Matrices', 'Multigroup_GGM',
        'Model_Comparisons',
      'Expected_Influence', 'Network_Visualization', 'Expected_Influence_M3',
      'Bootstrap_Stability', 'Wald_Tests', 'Final_Validation'
    )
    file.path(root, 'Results_Dark_Triad', paste0('Step', id, '_',
      labels[as.integer(id) + 1L]))
  }

  expected_outputs <- function(id) {
    cells <- c('Self_Honest', 'Self_FakeGood', 'Self_FakeBad',
               'Other_Honest', 'Other_FakeGood', 'Other_FakeBad')
    groups <- c('Totale', 'Self', 'Other', 'Honest', 'FakeGood', 'FakeBad',
      cells)
    models <- c('M1', 'M2', 'M3', 'M6')
    reports <- c('Self_report', 'Informant_report')
    profiles <- c('Honest', 'Faking_good', 'Faking_bad')
    networks <- c('M1_Comune', paste0('M2_', reports), paste0('M3_', profiles),
                  paste0('M6_', rep(reports, each = length(profiles)), '_',
                    profiles))
    figure_paths <- c(sprintf('Figura_%02d_%s', seq_along(models), models),
                      file.path('Reti_singole', networks))
    switch(id,
      '00' = c('1.Step00_Computational_Environment.rds',
               '2.Step00_Computational_Environment.txt',
               '3.Step00_Package_Versions.txt',
                 '4.Step00_Installed_Packages.csv'),
      '01' = c('1.Step01_Imported_Data.rds', '2.Step01_Source_Provenance.csv',
               '3.Step01_Group_Counts.csv', '4.Step01_Item_Blocks.csv',
               '5.Step01_OSF_Manifest.csv'),
      '02' = c('1.Step02_Variable_Registry.csv',
        '2.Step02_Empirical_Score_Map.csv',
               '3.Step02_DD_Item_Key.csv', '4.Step02_DD_Table1_Checks.csv',
               '5.Step02_DD_Category_Counts.csv', '6.Step02_Study_Checks.csv'),
      '03' = c('01_Item_per_cella.csv', '02_Sottoscale_per_cella.csv',
        '03_Campione.csv',
               '04_Sottoscale.csv', '05_Item.csv', '06_Sintesi_M_DS.csv',
               '07_Profili_item_M_DS.csv', '08_Categorie_vuote.csv'),
      '04' = c('01_Diagnostica.csv', '02_Controllo_M6.csv',
        '03_Correlazioni.csv',
               'avvisi_policoriche.csv', 'diagnostica.csv', paste0('Cov_',
                 cells, '.csv'),
               paste0('Partial_M6_', cells, '.csv'), paste0('Pearson_', groups,
                 '.csv'),
               paste0('Policorica_', groups, '.csv')),
      '05' = c('01_Fit.csv', '02_Tests.csv', '03_Omega.csv', '04_Design.csv',
               '06_RQ2_Alternative.csv'),
      '06' = c('08_Confronti_Holm_APA.csv', '09_Confronti_Holm.csv'),
      '07' = file.path('tutti', c('01_DD_EI.csv', '02_DD_EI.pdf')),
      '08' = c('Coordinate.csv', 'Pesi_delle_12_reti.csv', paste0(figure_paths,
        '.pdf'),
               paste0(figure_paths, '.png')),
      '09' = c('01_EI_M3.csv', '02_Pesi_M3.csv', '03_Confronto_replica.csv',
               '04_Stime_aggregate.rds', '05_EI_M3.pdf',
               sprintf('Figura_%d_%s.png', 5:7, profiles)),
      '10' = c('01_Repliche.csv', '02_Stabilita_per_quota.csv', '03_CS_EI.csv',
               '04_CS_EI.pdf', sprintf('Figura_%d_%s.png', 8:10, profiles)),
      '11' = c('01_Riepilogo.csv', '02_Wald_congiunti.csv', '03_Edges_198.csv',
               '04_EI_36.csv', '05_Tutti_i_contrasti_locali_234.csv',
               '06_Tutti_i_contrasti_locali_p_sotto_05.csv', '07_Stime_M3.csv',
               '08_Edges_ricorrenti_tutte_le_stime.csv', '09_Sessione.txt'),
      '12' = c('01_File_Manifest.csv', '02_Validation_Checks.csv',
               '03_Cross_Step_Consistency.csv',
                 '04_Thesis_Tables_Validation.csv',
               '05_Thesis_Figures_Validation.csv', '06_Dependencies.csv',
               '07_Validation_Summary.csv', '08_Final_Validation_Report.md',
               '09_Session_Info.txt'),
      character()
    )
  }

  output_snapshot <- function(path) {
    id <- sub('^Step([0-9]{2})_.*$', '\\1', basename(path))
    expected <- expected_outputs(id)
    if (identical(id, '10')) {
      checkpoint <- file.path(path, 'Ripresa')
      if (dir.exists(checkpoint) && !link(checkpoint)) {
        blocks <- list.files(checkpoint, pattern = '^blocco_[0-9]{5}[.]rds$')
        expected <- c(expected, file.path('Ripresa', c('configurazione.rds',
          blocks)))
      }
    }
    files <- file.path(path, expected)
    info <- file.info(files, extra_cols = FALSE)
    local <- !link(files) & !link(dirname(files)) & !link(path) & !link(dirname(
      path))
    good <- which(local & !info$isdir & info$size > 0 & file.access(files,
      4L) == 0L)
    data.frame(size = info$size[good], modified = as.numeric(info$mtime[good]),
               changed = as.numeric(info$ctime[good]), row.names = expected[
                 good])
  }

  png_envelope <- function(path) {
    bytes <- readBin(path, 'raw', n = file.size(path))
    start <- as.raw(c(137, 80, 78, 71, 13, 10, 26, 10, 0, 0, 0, 13,
                      73, 72, 68, 82))
    end <- as.raw(c(0, 0, 0, 0, 73, 69, 78, 68, 174, 66, 96, 130))
    length(bytes) >= 45L && identical(head(bytes, 16L), start) &&
      any(bytes[17:20] != as.raw(0)) && any(bytes[21:24] != as.raw(0)) &&
      identical(tail(bytes, 12L), end)
  }

  inspect_pdf <- function(path) {
    bytes <- readBin(path, 'raw', n = file.size(path))
    if (!identical(head(bytes, 5L), charToRaw('%PDF-')) ||
        !length(grepRaw('%%EOF', tail(bytes, 1024L), fixed = TRUE))) {
      fail('Incomplete PDF envelope.')
    }
    pdfinfo <- unname(Sys.which('pdfinfo'))
    if (nzchar(pdfinfo)) {
      info <- suppressWarnings(system2(pdfinfo, shQuote(path), stdout = TRUE,
                                      stderr = TRUE, env = 'LC_ALL=C'))
      count <- grep('^Pages: +[0-9]+$', info, value = TRUE)
      if (!is.null(attr(info, 'status')) || length(count) != 1L) {
        fail('Could not read the PDF page count.')
      }
      return(as.integer(sub('^Pages: +', '', count)))
    }
    rscript <- file.path(R.home('bin'), 'Rscript')
    expression <- paste0(
      'if (!requireNamespace("pdftools", quietly = TRUE)) quit(status=2L); ',
      'cat(pdftools::pdf_info(commandArgs(TRUE)[1L])$pages)')
    info <- suppressWarnings(system2(rscript,
      c('--vanilla', '-e', shQuote(expression), shQuote(path)),
      stdout = TRUE, stderr = TRUE))
    code <- attr(info, 'status')
    if (identical(code, 2L)) return(NA_integer_)
    if (!is.null(code) || length(info) != 1L || !grepl('^[0-9]+$', info)) {
      fail('Could not read the PDF page count.')
    }
    as.integer(info)
  }

  bootstrap_export <- function(file, workspace) {
    ext <- tools::file_ext(file)
    if (ext == 'png') {
      if (!png_envelope(file)) fail('Invalid PNG header, size or end marker.')
    } else if (ext == 'pdf') {
      pages <- inspect_pdf(file)
      if (is.na(pages)) return('PDF envelope checked; page count unavailable')
      if (pages != 3L) fail(sprintf('Expected 3 PDF pages; found %d.', pages))
      return('PDF checked: 3 pages')
    } else {
      stability <- get('dd_m3_stability_results', envir = workspace,
                       inherits = FALSE)
      tab <- utils::read.csv(file, fileEncoding = 'UTF-8',
                             stringsAsFactors = FALSE)
      valid <- switch(basename(file),
        '01_Repliche.csv' = {
          is.logical(tab$valida) && !anyNA(tab$valida) &&
            identical(tab$id, seq_len(nrow(tab))) &&
            sum(tab$valida) == stability$cs$validi[1L] &&
            sum(!tab$valida) == stability$cs$falliti[1L]
        },
        '02_Stabilita_per_quota.csv' = {
          identical(dim(tab), dim(stability$curva)) &&
            identical(names(tab), names(stability$curva)) &&
            identical(tab$rete, stability$curva$rete)
        },
        '03_CS_EI.csv' = {
          identical(dim(tab), dim(stability$cs)) &&
            identical(names(tab), names(stability$cs)) &&
            identical(tab$rete, stability$cs$rete)
        }, FALSE)
      if (!isTRUE(valid)) fail('CSV does not match the bootstrap result.')
    }
    ''
  }

  inspect_output <- function(id, path, previous_snapshot, workspace,
                             progress, audit) {
    expected <- expected_outputs(id)
    current <- output_snapshot(path)
    if (is.null(previous_snapshot)) previous_snapshot <- current[FALSE, ,
      drop = FALSE]
    previous <- previous_snapshot[match(rownames(current), rownames(
      previous_snapshot)), , drop = FALSE]
    # File times detect republished files even when their bytes and sizes are
    # identical.
    replaced <- which(is.na(previous$size) | current$size != previous$size |
                        current$modified != previous$modified |
                          current$changed != previous$changed)
    fresh <- rownames(current)[replaced]
    files <- intersect(expected, fresh)
    if (id == '10') {
      order <- c('csv', 'png', 'pdf')
      files <- files[base::order(match(tools::file_ext(files), order))]
    }
    for (index in seq_along(files)) {
      file <- files[index]
      if (id == '10') {
        verified <- tryCatch(bootstrap_export(file.path(path, file), workspace),
                             error = identity)
        if (inherits(verified, 'error')) {
          fail('Export verification failed: ', file, '. ',
               conditionMessage(verified))
        }
        if (nzchar(verified)) audit(verified)
      }
      progress(index)
    }
    missing <- setdiff(expected, rownames(current))
    unchanged <- setdiff(intersect(expected, rownames(current)), fresh)
    types <- table(factor(toupper(tools::file_ext(files)),
                          levels = c('CSV', 'PNG', 'PDF', 'RDS', 'TXT', 'MD')))
    types <- stats::setNames(as.integer(types), names(types))
    types <- types[types > 0L]
    status <- 'Export unverified'
    if (length(missing)) status <- 'Export incomplete'
    if (length(files) && length(files) < length(expected)) status <-
      'Partial export'
    if (length(expected) && length(files) == length(expected)) status <- 'Saved'
    warnings <- c(if (length(missing)) sprintf('%d expected files missing',
      length(missing)),
                  if (length(unchanged)) sprintf('%d existing files unchanged',
                    length(unchanged)))
    checkpoints <- integer()
    if (identical(id, '10')) {
      blocks <- grep('^Ripresa/blocco_', rownames(current), value = TRUE)
      checkpoints <- c(new = sum(blocks %in% fresh), reused = sum(!blocks %in%
        fresh),
                       configuration = as.integer(
                         'Ripresa/configurazione.rds' %in% rownames(current)))
    }
    list(status = status, types = types, checkpoints = checkpoints,
      files = files,
         detail = paste(warnings, collapse = ' | '))
  }

  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
  ## 7. Execute the plan in one shared R workspace
  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
  execute <- function(root, plan, config) {
    original <- getwd()
    run <- NULL
    waiting_at_pause <- FALSE
    old <- options(darktriad.offline = TRUE, darktriad.supplements = FALSE,
                   darktriad.step09.figures_only = FALSE,
                     darktriad.step10.figures_only = FALSE,
                   darktriad.validation.strict = config$strict,
                   darktriad.osf_zip = character(),
                   darktriad.validation.repo = '',
                   darktriad.validation.ref = plan$origin$revision)
    on.exit({
      # A signal during a blocked stdin read can unwind past the R handler.
      if (waiting_at_pause && !file.exists(file.path(logs,
        'run_outcome.csv'))) {
        try(suspendInterrupts({
          steps$status[steps$status == 'PENDING'] <- 'NOT_RUN'
          diagnostic <- 'Interrupted by user while waiting for input.'
          save_report(outcome_record('INTERRUPTED', FALSE, diagnostic))
          message(diagnostic)
        }), silent = TRUE)
      }
      options(old)
      try(setwd(original), silent = TRUE)
      if (!is.null(run) && file.exists(run$owner)) unlink(run$lock, recursive =
        TRUE)
    }, add = TRUE)
    suspendInterrupts(run <- reserve(root))
    verify_project(root)
    if (!identical(read_snapshot(root), source_record(plan$origin))) {
      fail('The snapshot changed before analysis.')
    }
    logs <- run$directory
    run_id <- basename(logs)
    workspace <- new.env(parent = parent.env(globalenv()))
    total <- length(plan$paths)
    steps <- data.frame(step = sprintf('%02d', seq_len(total) - 1L), script =
      config$required,
      status = rep('PENDING', total), duration_sec = NA_real_, started_utc = '',
        finished_utc = '',
      warnings = 0L, diagnostic = '', stringsAsFactors = FALSE)
    manifest <- source_record(plan$origin)
    publish_csv(manifest, file.path(logs, 'source_manifest.csv'))
    started <- Sys.time()
    display <- new_console('static')
    on.exit(try(console_clear(display), silent = TRUE), add = TRUE)
    console_log <- file.path(logs, 'scientific_console.log')
    message_log <- file.path(logs, 'scientific_messages.log')
    writeLines(c(paste('Run', run_id), paste('UTC', utc(started)), paste('Root',
      root),
                 paste('Source', plan$origin$label), paste('Requested ref',
                   plan$origin$ref),
                 paste('Revision', plan$origin$revision), R.version.string,
                   R.version$platform),
               file.path(logs, 'run_metadata.txt'), useBytes = TRUE)
    setwd(root)
    revision <- plan$origin$revision
    results_dir <- file.path(root, 'Results_Dark_Triad')
    metadata <- monitor_metadata(config$repository, substr(revision, 1L, 12L))
    metadata$destination <- plan$selected
    metadata$root <- root
    metadata$local_results <- metadata$result_dir <- results_dir
    metadata$source_data <- plan$data_source
    metadata$run_log_dir <- logs
    relay <- getOption('darktriad.console.relay')
    send <- if (is.function(relay)) relay else function(state, final) {
      render_view(display, state, finished = final)
    }
    monitor <- monitor_new(plan$paths, root, results_dir, logs, metadata, send)
    channel <- getOption('darktriad.monitor.channel')
    profile <- if (is.function(relay) && length(channel)) {
      file.path(dirname(channel), 'workflow.profile')
    } else NULL
    if (length(profile) && !observer_start(profile)) profile <- NULL
    print_width <- min(79L, console_geometry(display$pos, display$tty)[2L])
    print_lines <- function(lines) {
      cat(paste0(console_wrap(lines, print_width), '\n'), sep = '')
    }
    cat('\n', section, '\n', sep = '')
    print_lines(c(R.version.string, paste('Source repository',
      plan$origin$label), paste('Source revision', revision),
      'Source acquisition | Verified GitHub snapshot',
      'Data acquisition | Authors’ OSF link or verified local CSV',
      paste('Execution mode', if (config$strict) 'Strict' else 'Ordinary'),
      if (is.function(getOption('darktriad.console.relay'))) {
        'Monitor | Separate R session'
      } else paste('Console display', display$style,
                   if (display$colors > 0L) '| Color' else '| Monochrome'),
      paste('Scripts selected', total), paste('Run ID', run_id)))
    print_path('Local project directory', root, print_width)
    active <- NA_integer_
    validation <- NULL
    strict_rejection <- FALSE
    stopped <- FALSE
    verified_files <- character()
    outcome_record <- function(outcome, technical_complete, diagnostic) {
      data.frame(run_id = run_id, outcome = outcome, technical_complete =
        technical_complete,
        through = sprintf('%02d', config$through), strict = config$strict,
          revision = plan$origin$revision,
        elapsed_sec = as.numeric(difftime(Sys.time(), started, units = 'secs')),
        validation_status = if (is.null(validation)) 'NOT_RUN' else
          validation$status,
        validation_complete = if (is.null(validation)) NA else
          validation$validation_complete,
        reports = if (is.null(validation)) '' else validation$output_dir,
        diagnostic = diagnostic)
    }
    save_report <- function(result) {
      publish_csv(steps, file.path(logs, 'step_status.csv'))
      if (!is.null(validation)) publish_csv(as.data.frame(validation),
        file.path(logs, 'validation.csv'))
      writeLines(capture.output(sessionInfo()), file.path(logs,
        'sessionInfo.txt'), useBytes = TRUE)
      publish_csv(result, file.path(logs, 'run_outcome.csv'))
    }
    presentation <- function(expr, fallback = NULL) {
      tryCatch(expr, error = function(e) {
        report <- paste('Display diagnostic:', console_text(conditionMessage(
          e)))
        cat(report, '\n', file = file.path(logs, 'display.log'), append = TRUE)
        fallback
      })
    }
    elapsed_workflow <- function() {
      as.numeric(difftime(Sys.time(), started, units = 'secs'))
    }
    problem <- tryCatch({
      input <- NULL
      terminal_input <- FALSE
      prompt_relay <- getOption('darktriad.console.pause')
      if (config$pause && !is.function(prompt_relay) &&
          !interactive() && total > 1L) {
        if (.Platform$OS.type == 'unix' && isatty(stdin())) {
          # Use an independent terminal connection so the caller's stdin flags
          # stay intact.
          input <- tryCatch(suppressWarnings(file('/dev/tty', open = 'r',
                                                  blocking = FALSE,
                                                    raw = TRUE)),
                            error = function(e) NULL)
        }
        terminal_input <- !is.null(input)
        if (is.null(input)) input <- file('stdin', open = 'r')
        on.exit(close(input), add = TRUE)
      }
      for (i in seq_len(total)) {
        active <- i
        begun <- Sys.time()
        steps$status[i] <- 'RUNNING'
        steps$started_utc[i] <- utc(begun)
        publish_csv(steps, file.path(logs, 'step_status.csv'))
        id <- steps$step[i]
        directory <- step_directory(root, id)
        earlier <- output_snapshot(directory)
        presentation(monitor_begin(monitor, i, profile))
        script <- plan$paths[i]
        if (!regular(script) || !identical(hash(script), plan$digest[i])) {
          fail('Script changed after preflight: ', steps$script[i])
        }
        cat('\nSTEP ', id, ' | ', steps$script[i], '\n', file = console_log,
          sep = '', append = TRUE)
        run_step <- function(fetch_data) {
          if (fetch_data) {
            restore_osf <- use_published_osf_link()
            on.exit(restore_osf(), add = TRUE)
          }
          options(darktriad.offline = !fetch_data)
          close_stage <- stage_console(console_log)
          reset_discovery <- function() invisible(NULL)
          tryCatch({
            if (fetch_data) reset_discovery <- isolate_osf_discovery(workspace)
            withCallingHandlers(observed_source(script, workspace, profile, i),
              message = function(m) observer_silence({
                text <- console_text(conditionMessage(m))
                cat(utc(), ' STEP ', id, ' ', text, if (!endsWith(text,
                  '\n')) '\n',
                    file = message_log, sep = '', append = TRUE)
                if (is.function(relay)) tryInvokeRestart('muffleMessage')
              }),
              warning = function(w) observer_silence({
                steps$warnings[i] <<- steps$warnings[i] + 1L
                cat(utc(), ' STEP ', id, ' ', console_text(conditionMessage(w)),
                  '\n',
                    file = file.path(logs, 'warnings.log'), sep = '', append =
                      TRUE)
                if (getOption('warn', 0L) == 1L) {
                  presentation(console_clear(display))
                }
              }))
            NULL
          }, error = identity, finally = {
            reset_discovery()
            options(darktriad.offline = TRUE)
            presentation(close_stage())
          })
        }
        fetch_data <- id == '01' && !verify_dataset(root)
        step_error <- run_step(fetch_data)
        missing_source <- fetch_data && inherits(step_error, 'error') &&
          identical(conditionMessage(step_error), paste0(
            'No verified source found. Place the original file in ',
            'data_raw/2022_DT_Faking_Data.csv')) && !verify_dataset(root)
        select_csv <- getOption('darktriad.console.dataset')
        if (missing_source && is.function(select_csv)) {
          chosen <- select_csv()
          if (nzchar(chosen)) {
            copy_dataset(root, chosen)
            fetch_data <- FALSE
            monitor$state$source_data <- 'Verified local CSV'
            presentation(monitor$send(monitor$state, FALSE))
            cat(utc(), ' STEP 01 OSF unavailable; verified local CSV selected.',
              '\n', file = message_log, sep = '', append = TRUE)
            step_error <- run_step(FALSE)
          } else step_error <- simpleError('Dataset selection cancelled.')
        }
        presentation(monitor_source_returned(monitor))
        deliberate <- steps$step[i] == '12' && config$strict &&
          inherits(step_error, 'error') && identical(conditionMessage(
            step_error),
            base::paste0(
              'Step 12 did not establish complete validation. ',
              'Diagnostics were published.'))
        if (!is.null(step_error) && !deliberate) stop(step_error)
        if (id == '01') verify_dataset(root, required = TRUE)
        if (fetch_data) {
          files <- file.path(directory, '5.Step01_OSF_Manifest.csv')
          report <- utils::read.csv(files, colClasses = 'character')
          if (!identical(report$source[report$id == '8t4zh'], 'download')) {
            fail('Step 01 did not record an authenticated OSF download.')
          }
        }
        if (steps$step[i] == '12') {
          validation <- validation_report(workspace)
          strict_rejection <- config$strict && !isTRUE(
            validation$validation_complete)
          if (deliberate && !strict_rejection) stop(step_error)
        }
        if (!regular(script) || !identical(hash(script), plan$digest[i])) {
          fail('Script changed during execution: ', steps$script[i])
        }
        setwd(root)
        audit <- function(text) {
          cat(utc(), ' STEP ', id, ' ', text, '\n',
              file = file.path(logs, 'export_checks.log'), sep = '',
              append = TRUE)
        }
        output <- inspect_output(id, directory, earlier, workspace,
                                 function(index) invisible(NULL), audit)
        if (!identical(output$status, 'Saved')) {
          fail('Step ', id, ' output verification failed. ', output$detail)
        }
        steps$status[i] <- 'COMPLETED'
        steps$finished_utc[i] <- utc()
        steps$duration_sec[i] <- elapsed_workflow() -
          as.numeric(difftime(begun, started, units = 'secs'))
        active <- NA_integer_
        publish_csv(steps, file.path(logs, 'step_status.csv'))
        confirmed <- file.path(basename(directory), output$files)
        verified_files <- union(verified_files, confirmed)
        presentation(monitor_finish(monitor, 'DONE', confirmed))
        if (config$pause && i < total) {
          console_clear(display)
          prompt <- 'Press Enter to continue (q to stop): '
          waiting_at_pause <- TRUE
          if (is.function(prompt_relay)) answer <- prompt_relay(prompt) else
          if (interactive()) answer <- readline(prompt) else {
            cat(prompt)
            flush.console()
            repeat {
              answer <- readLines(input, n = 1L, warn = FALSE)
              if (length(answer) || !terminal_input) break
              Sys.sleep(0.05)
            }
            if (!length(answer)) fail('No input available for --pause.')
          }
          waiting_at_pause <- FALSE
          if (tolower(trimws(answer)) %in% c('q', 'quit')) { stopped <-
            TRUE; break }
        }
      }
      if (!stopped && !identical(hash(plan$paths), plan$digest)) fail(
        'A selected script changed after preflight.')
      NULL
    }, interrupt = identity, error = identity)

    interrupted <- inherits(problem, 'interrupt')
    detail <- if (interrupted) 'Interrupted by user.' else if (!is.null(
      problem)) conditionMessage(problem) else ''
    if (!is.na(active)) {
      steps$status[active] <- if (interrupted) 'INTERRUPTED' else 'FAILED'
      steps$finished_utc[active] <- utc()
      steps$duration_sec[active] <- as.numeric(difftime(Sys.time(), begun,
        units = 'secs'))
      steps$diagnostic[active] <- detail
      if (identical(monitor$state$index, active) &&
          identical(monitor$state$status, 'BUSY') &&
          length(monitor$baseline)) {
        final_status <- if (interrupted) 'INTERRUPTED' else 'ERROR'
        presentation(monitor_finish(monitor, final_status))
      }
    }
    steps$status[steps$status == 'PENDING'] <- 'NOT_RUN'
    outcome <- if (interrupted) 'INTERRUPTED' else if (!is.null(
      problem)) 'ERROR' else
      if (stopped) 'STOPPED' else if (is.null(
        validation)) 'COMPLETED_PARTIAL' else
      if (isTRUE(validation$validation_complete)) 'COMPLETED_VALIDATED' else
        'COMPLETED_INCOMPLETE'
    if (strict_rejection && !nzchar(detail)) detail <-
      'Strict validation is incomplete.'
    result <- outcome_record(outcome,
      is.null(problem) && !stopped && all(steps$status == 'COMPLETED'), detail)
    present <- intersect(verified_files, monitored_files(results_dir))
    sizes <- file.size(file.path(results_dir, present))
    present <- present[!is.na(sizes) & sizes > 0]
    saved <- length(present)
    reports <- if (is.null(validation)) character() else intersect(
      present, file.path('Step12_Final_Validation', expected_outputs('12')))
    result$verified_files <- saved
    result$validation_report_files <- length(reports)
    suspendInterrupts(save_report(result))
    presentation(writeLines(results_dir, file.path(logs,
      'output_directory.txt'), useBytes = TRUE))
    final <- monitor$state
    final$finished <- TRUE
    final$completed <- sum(steps$status == 'COMPLETED')
    final$running <- FALSE
    final$execution <- if (isTRUE(result$technical_complete)) 'COMPLETE' else
      if (interrupted) 'INTERRUPTED' else if (!is.null(problem)) 'ERROR' else
        'INCOMPLETE'
    final$validation_status <- if (is.null(validation)) result$validation_status
      else if (isTRUE(validation$validation_complete)) 'COMPLETE' else
        'INCOMPLETE'
    final$validation_result <- result$validation_status
    final$reports_count <- length(reports)
    final$output_count <- saved
    final$strict_rejection <- strict_rejection
    final$run_log_dir <- logs
    final$report_name <- if ('08_Final_Validation_Report.md' %in%
      basename(reports)) '08_Final_Validation_Report.md' else ''
    presentation(monitor$send(final, TRUE))
    console_clear(display)
    n_logs <- length(list.files(logs, all.files = FALSE))
    print_lines(c('WORKFLOW SUMMARY', paste('Execution', outcome),
      sprintf('Completed steps %d/%d', sum(steps$status == 'COMPLETED'),
              total),
      paste('Elapsed time', elapsed_label(result$elapsed_sec)),
      paste('Scientific validation', result$validation_status),
      paste('Verified scientific files', saved),
      paste('Launcher logs', n_logs, 'files')))
    print_path('LOCAL OUTPUT DIRECTORY', results_dir, print_width)
    folders <- monitor_paths(monitor)
    for (folder in folders) print_path('Output folder', folder, print_width)
    print_path('Run record', logs, print_width)
    if (!is.null(validation)) {
      dims <- validation[c('internal_consistency', 'historical_replication',
        'thesis_agreement',
                        'repository_portability', 'end_to_end_reproducibility')]
      print_lines(paste(names(dims), unlist(dims), sep = ': '))
      print_lines(paste('Validation complete:',
                        isTRUE(validation$validation_complete)))
      print_lines('Validation details are in the Step 12 output folder.')
    }
    if (!is.null(problem)) fail(detail)
    if (strict_rejection) fail(
      'Strict validation is incomplete. Reports were preserved.')
    invisible(list(outcome = result, workspace = workspace, validation =
      validation,
                   steps = steps, log_dir = logs))
  }

  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
  ## 8. Coordinate the launcher entry points
  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
  locate <- function() {
    if (interactive()) return(FALSE)
    for (frame in rev(sys.frames())) {
      path <- get0('ofile', envir = frame, inherits = FALSE)
      if (is.character(path) && length(path) == 1L && !is.na(path)) {
        return(FALSE)
      }
    }
    length(grep('^--file=', commandArgs(FALSE))) > 0L
  }

  prepare_run <- function(config) {
    run <- config$mode == 'run'
    if (run || config$resume || nzchar(config$output)) {
      explicit <- if (nzchar(config$output)) config$output else NULL
      selected <- select_destination(explicit)
      if (is.null(selected)) return(NULL)
      if (run) print_path('LOCAL DESTINATION', selected, 79L)
    } else selected <- NULL

    previous <- NULL
    if (config$resume) {
      root <- resolve_destination(selected, TRUE)
      verify_project(root)
      previous <- read_snapshot(root)
      if (config$ref != 'main' && config$ref != previous$revision[1L]) {
        fail('The requested commit differs from this project’s revision.')
      }
      config$ref <- previous$revision[1L]
    }

    prerequisites(config, acquisition_only = config$mode == 'list')
    stage <- tempfile('launcher-acquire-')
    if (!dir.create(stage, mode = '0700')) fail('Cannot stage GitHub sources.')
    on.exit(unlink(stage, recursive = TRUE), add = TRUE)
    origin <- acquire_revision(config$ref, stage)
    prepare_snapshot(origin)
    if (!is.null(previous) && !identical(previous, source_record(origin))) {
      fail('This project does not match the authenticated GitHub snapshot.')
    }

    if (!run) {
      cat('Source: ', origin$label, '\n', 'Revision: ', origin$revision, '\n',
          sep = '')
      for (i in seq_along(names_all)) {
        if (config$mode == 'list') {
          label <- if (names_all[i] %in% config$required) 'selected' else
            'not selected'
          cat(sprintf('  %-12s %s\n', label, names_all[i]))
        } else cat(' OK ', names_all[i], '  ', origin$digest[i], '\n', sep = '')
      }
      if (config$mode == 'check') {
        if (config$resume && config$through >= 1L) verify_dataset(root)
        cat('Preflight completed. No analysis was run.\n')
      }
      return(invisible(list(revision = origin$revision,
                            manifest = source_record(origin))))
    }

    if (!config$resume) root <- resolve_destination(selected, FALSE)
    verify_project(root)
    files <- install_snapshot(root, origin, previous)
    if (nzchar(config$dataset)) copy_dataset(root, config$dataset)
    includes_data <- config$through >= 1L
    has_data <- includes_data && verify_dataset(root)
    origin$files <- NULL
    plan <- list(paths = files[seq_along(config$required)],
      data_source = if (!includes_data) 'Not required' else if (has_data)
        'Verified local CSV' else 'OSF',
      digest = origin$digest[seq_along(config$required)],
      blobs = origin$blobs[seq_along(config$required)], origin = origin,
      selected = selected)
    print_path('Local project directory', root, 79L)
    print_path('Results will be written to',
               file.path(root, 'Results_Dark_Triad'), 79L)
    list(root = root, plan = plan, config = config)
  }

  copy_dataset <- function(root, input) {
    input <- path.expand(input)
    expected <-
      'd4893ea1a3622163385aa870409a7de89b1d9c5414e81a5d0a04a5b47adc586c'
    if (!regular(input) || !isTRUE(file.size(input) == 447666) ||
        !identical(hash(input), expected)) {
      fail('The explicit CSV differs from the original OSF file.')
    }
    if (verify_dataset(root)) return(invisible(NULL))
    destination <- file.path(root, 'data_raw', '2022_DT_Faking_Data.csv')
    folder <- dirname(destination)
    if ((!dir.exists(folder) && !dir.create(folder, mode = '0700')) ||
        link(folder)) fail('Cannot prepare the local data directory.')
    stage <- tempfile('.launcher-dataset-', tmpdir = folder)
    on.exit(unlink(stage), add = TRUE)
    if (!file.copy(input, stage, overwrite = FALSE) ||
        !identical(hash(stage), expected) || file.exists(destination) ||
        link(destination) || !file.rename(stage, destination)) {
      fail('Cannot store the verified CSV in the isolated project.')
    }
    invisible(NULL)
  }

  # The preview bypasses project discovery, input loading and analysis.
  choose_dataset <- function() {
    title <- 'Select the original Dark Triad CSV'
    cat('OSF did not provide the verified dataset.\n')
    cat('Select your authorized CSV or cancel to stop.\n')
    path <- NULL
    if (requireNamespace('rstudioapi', quietly = TRUE) &&
        rstudioapi::isAvailable() && rstudioapi::hasFun('selectFile')) {
      path <- dialog_path(function() rstudioapi::selectFile(
        caption = title, label = 'Select', filter = 'CSV files (*.csv)'))
    }
    if (is.null(path) && identical(Sys.info()[['sysname']], 'Darwin')) {
      path <- mac_picker(title, directory = FALSE)
    }
    if (is.null(path) && .Platform$OS.type == 'windows') {
      path <- dialog_path(function() getExportedValue('utils', 'choose.files')(
        caption = title, multi = FALSE))
    }
    display <- Sys.getenv(c('DISPLAY', 'WAYLAND_DISPLAY'))
    if (is.null(path) && any(nzchar(display))) {
      zenity <- Sys.which('zenity')
      if (nzchar(zenity)) path <- desktop_pick(zenity, c('--file-selection',
        '--title', shQuote(title)))
      if (is.null(path) && capabilities('tcltk')) {
        path <- dialog_path(function() tcltk::tk_choose.files(
          caption = title, multi = FALSE,
          filters = matrix(c('CSV files', '*.csv'), nrow = 1L)))
      }
    }
    if (is.null(path)) {
      prompt <- paste(title, '(Enter cancels) ')
      if (interactive()) path <- readline(prompt) else {
        cat(prompt)
        flush.console()
        path <- readLines(stdin(), n = 1L, warn = FALSE)
      }
    }
    if (!length(path) || is.na(path)) return('')
    if (grepl('[[:cntrl:]]', path)) fail('Invalid local CSV path.')
    path
  }

  preview_console <- function(mode) {
    display <- new_console(mode)
    on.exit(try(console_clear(display), silent = TRUE), add = TRUE)
    cat('LauncheR.R Version 2.0 | Demo only | 18 seconds\n')
    started <- proc.time()
    start <- started[['elapsed']]
    interval <- .08
    tick <- -1L
    repeat {
      tick <- as.integer(max(tick + 1L, floor((clock_seconds() - start) /
                                             interval)))
      time <- min(18, tick * 80L / 1000)
      render_view(display, animation_demo(time), time, finished = time == 18)
      if (time == 18) break
      delay <- start + (tick + 1L) * interval - clock_seconds()
      if (display$style == 'static') delay <- min(.5, 18 - time)
      if (delay > 0) Sys.sleep(delay)
    }
    invisible(display_metrics(display, started))
  }

  live_child <- function(engine, root, plan, config, settings, channel) {
    options(settings)
    sequence <- 0L
    publish <- function(x) {
      tmp <- paste0(channel, '.part')
      saveRDS(x, tmp, compress = FALSE)
      if (!file.rename(tmp, channel)) stop('Cannot publish progress.')
    }
    reported <- FALSE
    relay <- function(view, final) {
      tryCatch(publish(list(view = view, final = final)), error = function(e) {
        if (!reported) message('Monitor channel unavailable; work continues.')
        reported <<- TRUE
      })
      invisible(NULL)
    }
    request <- function(event) {
      sequence <<- sequence + 1L
      response <- file.path(dirname(channel), paste0('answer-', sequence))
      publish(c(event, list(sequence = sequence)))
      while (!file.exists(response)) Sys.sleep(.1)
      readRDS(response)
    }
    pause <- function(prompt) request(list(pause = prompt))
    select_csv <- if (isTRUE(config$offer_dataset)) function() {
      request(list(select_dataset = TRUE))
    } else NULL
    options(darktriad.console.relay = relay, darktriad.console.pause = pause,
            darktriad.console.dataset = select_csv,
            darktriad.monitor.channel = channel)
    tryCatch({
      result <- engine(root, plan, config)
      if (config$live) result$workspace <- NULL
      if (is.environment(result$workspace)) {
        # Restore the caller's search path after transport.
        parent.env(result$workspace) <- emptyenv()
      }
      result
    }, error = function(e) list(failure = conditionMessage(e)))
  }

  run_monitor <- function(worker, job, display, root, opening, record = NULL) {
    dir <- tempfile('r-workflow-monitor-')
    if (!dir.create(dir, mode = '0700')) fail('Cannot open progress channel.')
    channel <- file.path(dir, 'progress.rds')
    output <- file.path(dir, 'console.txt')
    errors <- file.path(dir, 'messages.txt')
    proc <- NULL
    interrupt_worker <- function() {
      if (is.null(proc) || !proc$is_alive()) return(invisible(NULL))
      try(proc$interrupt(), silent = TRUE)
      deadline <- clock_seconds() + 5
      while (proc$is_alive() && clock_seconds() < deadline) Sys.sleep(.05)
      if (proc$is_alive()) try(proc$kill_tree(), silent = TRUE)
      invisible(NULL)
    }
    on.exit({
      interrupt_worker()
      try(console_clear(display), silent = TRUE)
      unlink(dir, recursive = TRUE)
    }, add = TRUE)
    environment(worker) <- baseenv()
    proc <- callr::r_bg(worker, args = c(job, list(channel)),
      libpath = .libPaths(), stdout = output, stderr = errors,
      supervise = TRUE, user_profile = FALSE, system_profile = FALSE,
      wd = root)
    try(console_write(display, paste0(
      'LauncheR.R Version 2.0 | Local run | Ctrl+C to stop\n')), silent = TRUE)
    latest <- list(view = opening, final = FALSE)
    started <- proc.time()
    start <- started[['elapsed']]
    received <- start
    stamp <- NULL
    paused <- 0L
    input <- NULL
    on.exit(if (!is.null(input)) close(input), add = TRUE)
    draw <- TRUE
    reader <- observer_reader()
    calls <- empty_calls()
    log_dir <- NULL
    diagnostics <- character()
    polls <- events <- reads <- 0L
    next_poll <- next_read <- next_frame <- next_metrics <- start
    frame_interval <- .2
    traffic <- render_cost <- 0

    diagnostic <- function(error) {
      diagnostics <<- tail(c(diagnostics, paste(utc(), console_text(
        conditionMessage(error)))), 20L)
    }
    clear <- function() tryCatch(console_clear(display), error = diagnostic)
    bind_log <- function(path) {
      if (is.character(path) && length(path) == 1L && !is.na(path) &&
          dir.exists(path)) log_dir <<- path
    }
    metrics <- function(final = FALSE) {
      if (is.null(log_dir)) return(invisible(NULL))
      tryCatch({
        profile <- latest$view$profile
        bytes <- if (length(profile)) file.size(profile) else 0
        row <- display_metrics(display, started, proc$get_pid(),
          frame_interval, polls, events, reads, bytes, final)
        row$step <- latest$view$script
        row$status <- latest$view$status
        path <- file.path(log_dir, 'console_display_live.csv')
        exists <- file.exists(path)
        utils::write.table(row, path, append = exists, col.names = !exists,
          row.names = FALSE, sep = ',', na = '', fileEncoding = 'UTF-8')
        if (final) publish_csv(row, file.path(log_dir, 'console_display.csv'))
        if (length(diagnostics)) {
          cat(paste0(diagnostics, '\n'), sep = '', append = TRUE,
            file = file.path(log_dir, 'console_display.log'))
          diagnostics <<- character()
        }
      }, warning = diagnostic, error = diagnostic)
      invisible(NULL)
    }
    on.exit(metrics(TRUE), add = TRUE, after = FALSE)
    poll <- function(now, can_pause = TRUE) {
      polls <<- polls + 1L
      index <- file.info(channel, extra_cols = FALSE)[c('mtime', 'size')]
      if (is.na(index$mtime) || identical(index, stamp)) return(FALSE)
      event <- tryCatch(readRDS(channel), error = function(e) NULL)
      if (is.null(event)) return(FALSE)
      stamp <<- index
      events <<- events + 1L
      if (length(event$view)) {
        if (!identical(latest$view$index, event$view$index)) {
          calls <<- empty_calls()
          next_read <<- now
        }
        latest <<- event
        received <<- now
        bind_log(event$view$run_log_dir)
        return(TRUE)
      }
      if (!can_pause || !isTRUE(event$sequence > paused)) return(FALSE)
      clear()
      if (isTRUE(event$select_dataset)) {
        answer <- tryCatch(choose_dataset(), error = function(e) {
          diagnostic(e)
          ''
        })
        if (!is.character(answer) || length(answer) != 1L || is.na(answer)) {
          answer <- ''
        }
      } else {
        if (interactive()) answer <- readline(event$pause) else {
          cat(event$pause)
          flush.console()
          if (is.null(input)) input <<- file('stdin', open = 'r')
          answer <- readLines(input, n = 1L, warn = FALSE)
        }
        if (!length(answer)) fail('No input available for --pause.')
      }
      response <- file.path(dir, paste0('answer-', event$sequence))
      saveRDS(answer, paste0(response, '.part'))
      if (!file.rename(paste0(response, '.part'), response)) {
        fail('Could not send monitor response.')
      }
      paused <<- event$sequence
      FALSE
    }
    current_view <- function(now, sample = FALSE) {
      view <- latest$view
      if (isTRUE(view$running)) view$seconds <- view$seconds + now - received
      if (sample) {
        reads <<- reads + 1L
        calls <<- tryCatch(reader(view$profile, view$seconds, view$index),
          error = function(e) {
            diagnostic(e)
            empty_calls()
          })
      }
      view$calls <- calls
      view
    }
    show_view <- function(view, now, final = FALSE) {
      if (!draw) return(invisible(NULL))
      error <- tryCatch({
        render_view(display, view, now - start, finished = final)
        NULL
      }, error = identity)
      if (!is.null(error)) {
        diagnostic(error)
        clear()
        display$style <- 'static'
        display$colors <- 0L
        display$milestone <- ''
        draw <<- tryCatch({
          render_view(display, view, now - start, finished = final)
          TRUE
        }, error = function(e) {
          diagnostic(e)
          FALSE
        })
      }
      invisible(NULL)
    }
    interrupted <- tryCatch({
      while (proc$is_alive()) {
        now <- clock_seconds()
        if (now >= next_poll) {
          if (poll(now)) next_frame <- now
          next_poll <- clock_seconds() + .12
        }
        now <- clock_seconds()
        if ((draw || is.function(record)) && now >= next_read) {
          view <- current_view(now, sample = TRUE)
          if (is.function(record)) tryCatch(record(view, now - start),
                                            error = diagnostic)
          next_read <- now + if (display$style == 'static') .4 else .24
        }
        if (draw && now >= next_frame && !isTRUE(latest$final)) {
          before <- display$bytes
          show_view(current_view(now), now)
          cost <- clock_seconds() - now
          traffic <- .75 * traffic + .25 * (display$bytes - before)
          render_cost <- .75 * render_cost + .25 * cost
          target <- if (display$pos) 9000 else 16000
          fastest <- if (display$pos) .20 else .13
          frame_interval <- if (display$style == 'multiline') {
            min(.55, max(fastest, traffic / target, 4 * render_cost))
          } else .45
          next_frame <- now + frame_interval
        } else if (isTRUE(latest$final) || !draw) next_frame <- Inf
        if (!is.null(log_dir) && now >= next_metrics) {
          metrics()
          next_metrics <- now + 10
        }
        wake <- min(next_poll, next_frame,
          if (draw || is.function(record)) next_read else Inf,
          if (length(log_dir)) next_metrics else Inf)
        delay <- wake - clock_seconds()
        if (delay > 0) Sys.sleep(delay)
      }
      NULL
    }, interrupt = identity)
    if (inherits(interrupted, 'interrupt')) {
      suspendInterrupts({
        interrupt_worker()
        poll(clock_seconds(), can_pause = FALSE)
        view <- current_view(clock_seconds(), sample = draw)
        if (!(isTRUE(latest$final) && view$status == 'DONE')) {
          view$status <- 'INTERRUPTED'
          view$running <- FALSE
        }
        latest$view <- view
        show_view(view, clock_seconds(), final = TRUE)
        try(console_write(display, '\nInterrupted by user.\n'), silent = TRUE)
      })
      stop(interrupted)
    }
    poll(clock_seconds(), can_pause = FALSE)
    result <- tryCatch(proc$get_result(), error = identity)
    if (!inherits(result, 'error')) bind_log(result$log_dir)
    clear()
    for (log in c(output, errors)) {
      if (!file.exists(log)) next
      if (!is.null(log_dir)) try(file.copy(log, file.path(log_dir,
        if (identical(log, output)) 'worker_stdout.txt' else
          'worker_stderr.txt'), overwrite = TRUE), silent = TRUE)
      tryCatch({
        connection <- file(log, 'rb')
        start_at <- max(0, file.size(log) - 32768)
        seek(connection, start_at)
        lines <- tryCatch(readLines(connection, warn = FALSE,
          encoding = 'UTF-8'), finally = close(connection))
        if (start_at) lines <- c('Earlier lines are in the worker log.',
                                tail(lines, -1L))
        if (length(lines)) console_write(display, paste0(
          console_text(lines), '\n', collapse = ''))
      }, error = diagnostic)
    }
    if (isTRUE(latest$final)) {
      now <- clock_seconds()
      show_view(current_view(now, sample = draw), now, final = TRUE)
    }
    if (inherits(result, 'error')) {
      cause <- result$parent
      if (!inherits(cause, 'error')) cause <- result
      fail(conditionMessage(cause))
    }
    if (length(result$failure)) fail(result$failure)
    if (is.environment(result$workspace)) {
      parent.env(result$workspace) <- parent.env(globalenv())
    }
    invisible(result)
  }

  live_console <- function(root, plan, config, display) {
    settings <- options()
    pass <- names(settings) %in% c('darktriad.bootstrap.cores', 'width',
                                   'warn', 'mc.cores', 'timeout')
    worker <- live_child
    config$offer_dataset <- interactive() || isatty(stdin())
    job <- list(execute, root, plan, config, settings[pass])
    metadata <- monitor_metadata(default_repo, substr(plan$origin$revision,
      1L, 12L))
    metadata$destination <- plan$selected
    metadata$root <- root
    metadata$local_results <- metadata$result_dir <- file.path(root,
      'Results_Dark_Triad')
    metadata$source_data <- plan$data_source
    opening <- monitor_opening(length(config$required), metadata,
                               './Results_Dark_Triad/')
    run_monitor(worker, job, display, root, opening)
  }

  run_launcher <- function() {
    args <- if (locate()) commandArgs(trailingOnly = TRUE) else
      getOption('darktriad.launcher.args', character())
    config <- parse_config(args)
    if (config$mode == 'help') return(invisible(show_help()))
    if (config$mode == 'demo') return(preview_console(config$display))
    libraries <- .libPaths()
    on.exit(.libPaths(libraries), add = TRUE)
    user_lib <- launcher_library()
    if (dir.exists(user_lib)) .libPaths(c(user_lib, libraries))
    run <- prepare_run(config)
    if (is.null(run) || config$mode != 'run') return(invisible(run))
    result <- live_console(run$root, run$plan, run$config,
                           new_console(config$display))
    if (isTRUE(result$outcome$technical_complete)) {
      offer_output_directory(file.path(run$root, 'Results_Dark_Triad'))
    }
    invisible(result)
  }

  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
  ## 9. START | Run the complete saved launcher
  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
  run_launcher()
})
