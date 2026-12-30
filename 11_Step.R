#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
#                                ┏┓┏┳┓┏┓┏┓  ┓┓                                 #
#                                ┗┓ ┃ ┣ ┃┃  ┃┃                                 #
#                                ┗┛ ┻ ┗┛┣┛  ┻┻                                 #
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
#             Joint and local Wald tests for M3 network contrasts              #
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#

local({
  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  ## 11.1 Resolve project paths and validate the Step 09 aggregate
  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  workspace <- parent.env(environment())
  resolve_root <- function() {
    configured <- get0("project_root_dir", envir = workspace, inherits = FALSE)
    if (!is.null(configured)) return(configured)
    for (frame in rev(sys.frames())) {
      path <- get0("ofile", envir = frame, inherits = FALSE)
      if (is.character(path) && length(path) == 1L && !is.na(path) &&
          basename(path) == "11_Step.R" && file.exists(path)) {
        return(dirname(path))
      }
    }
    argument <- grep("^--file=", commandArgs(), value = TRUE)
    if (length(argument)) {
      path <- gsub("~+~", " ", sub("^--file=", "", argument[1L]), fixed = TRUE)
      if (basename(path) == "11_Step.R" && file.exists(path))
        return(dirname(path))
    }
    getwd()
  }
  root <- normalizePath(resolve_root(), winslash = "/", mustWork = TRUE)
  results <- file.path(root, "Results_Dark_Triad")
  previous <- file.path(results, "Step09_Expected_Influence_M3")
  target <- file.path(results, "Step11_Wald_Tests")
  input <- file.path(previous, "04_Stime_aggregate.rds")
  is_link <- function(path) {
    link <- Sys.readlink(path)
    !is.na(link) & nzchar(link)
  }
  stopifnot(
    "The configured Step 09 or 11 directory differs from the project." =
      identical(previous, get0("output_dir_09", envir = workspace,
                                inherits = FALSE, ifnotfound = previous)) &&
      identical(target, get0("output_dir_11", envir = workspace,
                              inherits = FALSE, ifnotfound = target)),
    "Step 11 requires the validated, local Step 09 aggregate." =
      file.exists(input) && !dir.exists(input) &&
      !any(is_link(c(results, previous, input, target)))
  )

  # 11.1.1 Check the network, item and parameter order
  aggregate <- readRDS(input)
  edges <- aggregate$pesi
  ei <- aggregate$ei
  V <- aggregate$V
  A <- aggregate$A
  w <- edges$peso
  codes <- c("Honest", "FakeGood", "FakeBad")
  conditions <- c("Honest", "Faking good", "Faking bad")
  n <- c(281L, 281L, 272L)
  items <- paste0("DD", seq_len(12L))
  endpoints <- t(utils::combn(seq_along(items), 2L))
  edge_labels <- paste(endpoints[, 1L], endpoints[, 2L], sep = "-")
  ids <- as.character(edges$id)
  stopifnot(
    "The Step 09 aggregate does not contain 198 ordered, unique edges." =
      identical(names(aggregate), c("ei", "pesi", "V", "A")) &&
      nrow(edges) == 198L && identical(edges$rete, rep(codes, each = 66L)) &&
      identical(edges$item1, rep(items[endpoints[, 1L]], 3L)) &&
      identical(edges$item2, rep(items[endpoints[, 2L]], 3L)) &&
      all(is.finite(edges$id) & edges$id > 0 & edges$id == floor(edges$id)) &&
      !is.unsorted(edges$id, strictly = TRUE) && all(is.finite(w) & abs(w) < 1),
    "The Step 09 EI profiles have unexpected networks, item order or sizes." =
      nrow(ei) == 36L && identical(ei$rete, rep(codes, each = 12L)) &&
      identical(ei$item, rep(items, 3L)) && all(ei$n == rep(n, each = 12L)) &&
      all(is.finite(ei$EI))
  )

  # 11.1.2 Verify the robust standard errors, incidence and original EI
  stopifnot(
    "The robust covariance matrix is not aligned or symmetric." =
      identical(dim(V), c(198L, 198L)) &&
      identical(dimnames(V), list(ids, ids)) &&
      all(is.finite(V)) && isSymmetric(V, tol = 1e-10) &&
      all(diag(V) > 0) && all(is.finite(edges$se_MLR) & edges$se_MLR > 0)
  )
  min_eigen <- min(eigen(V, symmetric = TRUE, only.values = TRUE)$values)
  stopifnot("The robust covariance matrix is not positive definite." =
              min_eigen > 0 && all(diag(chol(V)) > 0))
  se_error <- max(abs(sqrt(diag(V)) - edges$se_MLR))
  rebuilt_A <- t(vapply(seq_len(nrow(ei)), function(i) {
    as.numeric(edges$rete == ei$rete[i] &
                 (edges$item1 == ei$item[i] | edges$item2 == ei$item[i]))
  }, numeric(length(w))))
  stopifnot(
    "The Step 09 incidence matrix is not aligned with the edge IDs." =
      identical(dim(A), c(36L, 198L)) && all(A == rebuilt_A) &&
      all(rowSums(A) == 11) && all(colSums(A) == 2),
    "The Step 09 standard errors do not match the robust covariance." =
      se_error < 1e-7
  )
  ei_error <- max(abs(drop(A %*% w) - ei$EI))
  stopifnot("The Step 09 EI does not match the signed incident weights." =
              ei_error < 1e-9)
  for (k in seq_along(codes)) {
    omega <- matrix(0, 12L, 12L)
    omega[endpoints] <- w[edges$rete == codes[k]]
    omega <- omega + t(omega)
    selected <- ei$rete == codes[k]
    stopifnot(
      all(diag(chol(diag(12L) - omega)) > 0),
      max(abs(rowSums(omega) - ei$EI[selected])) < 1e-9,
      all(rank(-ei$EI[selected], ties.method = "min") == ei$rango[selected])
    )
  }

  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  ## 11.2 Compute joint and local Huber-White Wald contrasts
  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  pairs <- t(utils::combn(seq_along(codes), 2L))
  comparisons <- paste(conditions[pairs[, 1L]], "vs", conditions[pairs[, 2L]])
  method <- "Wald MLR, lineare"
  critical <- stats::qnorm(.975)

  # 11.2.1 Build the contrast separately for each ordered pair of conditions
  contrast_measure <- function(D, labels, measure) {
    q <- length(labels)
    points <- matrix(drop(D %*% w), nrow = q)
    covariance <- D %*% V %*% t(D)
    tests <- lapply(seq_len(nrow(pairs)), function(k) {
      first <- pairs[k, 1L]
      second <- pairs[k, 2L]
      i <- (first - 1L) * q + seq_len(q)
      j <- (second - 1L) * q + seq_len(q)
      L <- D[i, , drop = FALSE] - D[j, , drop = FALSE]
      d <- drop(L %*% w)
      H <- L %*% V %*% t(L)

      # 11.2.2 Cross-check against the two condition
      # estimates and covariance blocks
      difference_error <- max(abs(d - (points[, first] - points[, second])))
      block_H <- covariance[i, i] + covariance[j, j] -
        covariance[i, j] - covariance[j, i]
      covariance_error <- max(abs(H - block_H))
      ranks <- c(L = qr(L)$rank, H = qr(H)$rank)
      stopifnot(
        "An M3 contrast or its covariance has unexpected rank." =
          all(ranks == q),
        isSymmetric(H, tol = 1e-9), difference_error < 1e-10,
        covariance_error < 1e-10, all(is.finite(diag(H)) & diag(H) > 0)
      )

      # 11.2.3 Compare Cholesky and direct Wald statistics, and both local tails
      W <- sum(backsolve(chol(H), d, transpose = TRUE)^2)
      wald_error <- abs(W - drop(crossprod(d, solve(H, d))))
      se <- sqrt(diag(H))
      z <- d / se
      p <- 2 * stats::pnorm(-abs(z))
      tail_error <- max(abs(p - stats::pchisq(z^2, 1L, lower.tail = FALSE)))
      stopifnot(wald_error < 1e-7, tail_error < 1e-10)
      joint_p <- stats::pchisq(W, q, lower.tail = FALSE)
      list(
        joint = data.frame(
          confronto = comparisons[k], indice = measure, chi2_Wald = W,
          gl = q, p = joint_p, p_sotto_05 = joint_p < .05, metodo = method
        ),
        local = data.frame(
          confronto = comparisons[k], indice = measure, elemento = labels,
          prima = conditions[first], seconda = conditions[second],
          valore_1 = points[, first], valore_2 = points[, second], delta = d,
          SE_MLR = se, IC95_inf = d - critical * se,
          IC95_sup = d + critical * se,
          z = z, chi2_Wald = z^2, gl = 1L, p = p, p_sotto_05 = p < .05,
          metodo = method
        ),
        check = c(ranks, difference = difference_error,
                  covariance = covariance_error,
                  Wald = wald_error, tail = tail_error)
      )
    })
    list(
      joint = do.call(rbind, lapply(tests, function(x) x$joint)),
      local = do.call(rbind, lapply(tests, function(x) x$local)),
      checks = do.call(rbind, lapply(tests, function(x) x$check)),
      estimates = data.frame(indice = measure, elemento = labels,
                             Honest = points[, 1L], Faking_good = points[, 2L],
                             Faking_bad = points[, 3L])
    )
  }

  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  ## 11.3 Assemble the eight numeric exports in their historical order
  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  edge_results <- contrast_measure(diag(198L), edge_labels, "Edges")
  ei_results <- contrast_measure(A, items, "EI")
  joint <- rbind(edge_results$joint, ei_results$joint)
  joint <- joint[order(match(joint$confronto, comparisons),
                       match(joint$indice, c("Edges", "EI"))), ]
  local_results <- rbind(edge_results$local, ei_results$local)
  local_results <-
    local_results[order(match(local_results$confronto, comparisons),
                         match(local_results$indice, c("EI", "Edges")),
                         -local_results$delta), ]
  edge_rows <- local_results[local_results$indice == "Edges", ]
  ei_rows <- local_results[local_results$indice == "EI", ]
  selected <- local_results[local_results$p_sotto_05, ]
  estimates <- rbind(edge_results$estimates, ei_results$estimates)
  recurring <-
    names(which(table(edge_rows$elemento[edge_rows$p_sotto_05]) > 1L))
  summary <- do.call(rbind, lapply(comparisons, function(comparison) {
    x <- selected[selected$confronto == comparison, ]
    e <- x$elemento[x$indice == "Edges"]
    i <- x$elemento[x$indice == "EI"]
    data.frame(confronto = comparison, n_edges = length(e),
               edges = paste(e, collapse = ", "), n_EI = length(i),
               EI = paste(i, collapse = ", "))
  }))
  stopifnot(
    identical(as.integer(table(factor(local_results$confronto, comparisons))),
              rep(78L, 3L)),
    nrow(edge_rows) == 198L, nrow(ei_rows) == 36L, nrow(joint) == 6L,
    !anyDuplicated(local_results[c("confronto", "indice", "elemento")]),
    all(local_results$p_sotto_05 == (local_results$p < .05)),
    all((local_results$IC95_inf > 0 | local_results$IC95_sup < 0) ==
          local_results$p_sotto_05),
    all(vapply(split(local_results$delta,
                    list(local_results$confronto, local_results$indice)),
               function(x) all(diff(x) <= 0), logical(1))),
    max(abs(as.matrix(estimates[estimates$indice == "EI", 3:5]) -
            matrix(ei$EI, 12L))) < 1e-9
  )
  tables <- list(
    "01_Riepilogo.csv" = summary,
    "02_Wald_congiunti.csv" = joint,
    "03_Edges_198.csv" = edge_rows,
    "04_EI_36.csv" = ei_rows,
    "05_Tutti_i_contrasti_locali_234.csv" = local_results,
    "06_Tutti_i_contrasti_locali_p_sotto_05.csv" = selected,
    "07_Stime_M3.csv" = estimates,
    "08_Edges_ricorrenti_tutte_le_stime.csv" =
      edge_rows[edge_rows$elemento %in% recurring, ]
  )
  checks <- rbind(edge_results$checks, ei_results$checks)
  session <- c(
    "Step 11 | Exploratory M3 Wald contrasts",
    paste("Run UTC:", format(Sys.time(), tz = "UTC", usetz = TRUE)),
    paste0(
      "Input: Results_Dark_Triad/Step09_Expected_Influence_M3/",
      "04_Stime_aggregate.rds"
    ),
    paste("Input MD5:", unname(tools::md5sum(input))),
    "Covariance: verified Step 09 Huber-White MLR covariance",
    "Local tests: two-sided raw p < .05; pointwise 95% confidence intervals",
    sprintf("Minimum covariance eigenvalue: %.17g", min_eigen),
    sprintf("Maximum SE and EI input checks: %.17g, %.17g", se_error, ei_error),
    paste("Contrast and covariance ranks (Edges then EI):",
          paste(checks[, "L"], checks[, "H"], sep = "/", collapse = ", ")),
    paste("Maximum independent differences (d, H, Wald, local p):",
          paste(formatC(apply(checks[, 3:6], 2L, max), digits = 17L,
                        format = "g", decimal.mark = "."), collapse = ", ")),
    sprintf("Six joint tests; %d of %d local contrasts with raw p < .05",
            nrow(selected), nrow(local_results)),
    "", capture.output(utils::sessionInfo())
  )

  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  ## 11.4 Validate the temporary exports and publish the complete set
  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  write_precise_csv <- function(data, path) {
    wire <- as.data.frame(lapply(data, function(x) {
      if (is.double(x)) {
        formatC(x, digits = 17L, width = 1L, format = "g", decimal.mark = ".")
      } else x
    }), check.names = FALSE, stringsAsFactors = FALSE)
    utils::write.table(
      wire, path, sep = ",", dec = ".", row.names = FALSE, qmethod = "double",
      quote = which(vapply(data, is.character, logical(1))),
      fileEncoding = "UTF-8", na = ""
    )
    utf8_columns <- utils::read.csv(
      path, fileEncoding = "UTF-8", check.names = FALSE,
      colClasses = "character", na.strings = character()
    )
    stopifnot(identical(as.list(utf8_columns), lapply(wire, as.character)))
    types <- vapply(data, typeof, character(1))
    types[types == "double"] <- "numeric"
    reloaded <- utils::read.csv(
      path, fileEncoding = "UTF-8", check.names = FALSE, colClasses = types,
      na.strings = character(), numerals = "no.loss"
    )
    # Some R builds parse a correctly rounded 17-digit decimal one ULP away.
    matches <- vapply(names(data), function(column) {
      expected <- data[[column]]
      actual <- reloaded[[column]]
      if (!is.double(expected)) return(identical(actual, expected))
      all(is.finite(actual) &
            abs(actual - expected) <= 4 * .Machine$double.eps * abs(expected))
    }, logical(1))
    if (!all(matches)) {
      stop("CSV round-trip failed for ", basename(path), call. = FALSE)
    }
  }

  publish <- function() {
    filenames <- c(names(tables), "09_Sessione.txt")
    stage <- tempfile(".step11-", tmpdir = results)
    if (!dir.create(stage, mode = "0700")) stop("Cannot stage Step 11 outputs.")
    on.exit(unlink(stage, recursive = TRUE), add = TRUE)
    for (file in names(tables)) {
      write_precise_csv(tables[[file]], file.path(stage, file))
    }
    report <- file.path(stage, "09_Sessione.txt")
    writeLines(enc2utf8(session), report, useBytes = TRUE)
    stopifnot(identical(readLines(report, encoding = "UTF-8"),
                        enc2utf8(session)),
              all(file.size(file.path(stage, filenames)) > 0))

    lock <- file.path(results, ".step11-wald-publish")
    if (!dir.create(lock, mode = "0700", showWarnings = FALSE)) {
      stop("Cannot obtain the Step 11 publication lock.", call. = FALSE)
    }
    on.exit(unlink(lock, recursive = TRUE), add = TRUE)

    # A validated new directory can be published in a single rename.
    if (!file.exists(target) && !is_link(target)) {
      if (!file.rename(stage, target)) stop("Cannot publish Step 11 outputs.")
      return(invisible(NULL))
    }
    dest <- file.path(target, filenames)
    stopifnot(dir.exists(target), !any(is_link(c(target, dest))),
              !any(dir.exists(dest)))
    existing <- which(file.exists(dest))
    backup <- NULL
    if (length(existing)) {
      backup <- tempfile("Step11_Wald_Tests_previous-", tmpdir = results)
      if (!dir.create(backup, mode = "0700"))
        stop("Cannot retain prior Step 11 outputs.")
    }
    displaced <- installed <- integer()
    done <- FALSE
    on.exit({
      if (!done) {
        unlink(dest[installed])
        if (length(displaced) &&
            !all(file.rename(file.path(backup, filenames[displaced]),
                             dest[displaced]))) {
          warning("Recover previous Step 11 outputs from ",
                  backup, call. = FALSE)
        }
      }
    }, add = TRUE, after = FALSE)
    for (i in existing) {
      if (!file.rename(dest[i], file.path(backup, filenames[i]))) {
        stop("Cannot retain ", filenames[i], call. = FALSE)
      }
      displaced <- c(displaced, i)
    }
    for (i in seq_along(filenames)) {
      if (!file.rename(file.path(stage, filenames[i]), dest[i])) {
        stop("Cannot publish ", filenames[i], call. = FALSE)
      }
      installed <- c(installed, i)
    }
    done <- TRUE
    if (!is.null(backup))
      message("Step 11 | Previous files retained in ", backup)
  }
  publish()
  assign("dd_m3_wald_results", list(
    joint = joint, edges = edge_rows, ei = ei_rows, local = local_results,
    selected = selected, estimates = estimates, summary = summary,
    checks = checks, output_dir = target
  ), envir = workspace)
  print(summary[, c("confronto", "n_edges", "n_EI")], row.names = FALSE)
  message("Step 11 | 6 joint tests | 234 local contrasts | ",
          nrow(selected), " raw p < .05 | 9 files.")
})
