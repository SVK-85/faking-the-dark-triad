#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
#                                ┏┓┏┳┓┏┓┏┓  ┓┏┓                                #
#                                ┗┓ ┃ ┣ ┃┃  ┃┃┫                                #
#                                ┗┛ ┻ ┗┛┣┛  ┻┗┛                                #
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
#               Bootstrap stability of Expected Influence in M3                #
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#

# Full workflow: source("10_Step.R", encoding = "UTF-8") from the project root.
# Rebuild only Figures 8-10 from the three Step 10 CSVs:
# Rscript --vanilla 10_Step.R --figures-only
# In Positron, the equivalent temporary option is darktriad.step10.figures_only.

local({
  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  ## 10.1 Resolve local inputs and outputs
  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  workspace <- parent.env(environment())
  root <- normalizePath(
    get0("project_root_dir", envir = workspace, inherits = FALSE,
         ifnotfound = getwd()),
    winslash = "/", mustWork = TRUE
  )
  results <- file.path(root, "Results_Dark_Triad")
  previous <- file.path(results, "Step09_Expected_Influence_M3")
  target <- file.path(results, "Step10_Bootstrap_Stability")
  figures_only <- "--figures-only" %in% commandArgs(trailingOnly = TRUE) ||
    isTRUE(getOption("darktriad.step10.figures_only", FALSE))
  csv_names <- c("01_Repliche.csv",
                 "02_Stabilita_per_quota.csv", "03_CS_EI.csv")
  png_names <- c("Figura_8_Honest.png", "Figura_9_Faking_good.png",
                 "Figura_10_Faking_bad.png")
  pdf_name <- "04_CS_EI.pdf"
  graphics_names <- c(pdf_name, png_names)
  output_files <- c(csv_names, graphics_names)
  drops <- c(.05, .10, .15, .20, .25, .30, .40, .50, .60, .75)
  attempts <- 200L
  seed_base <- 40700L
  networks <- c("Honest", "FakeGood", "FakeBad")
  sample_n <- c(281L, 281L, 272L)
  colours <- c("#0072B2", "#D55E00", "#008660")

  is_link <- function(path) {
    link <- Sys.readlink(path)
    !is.na(link) & nzchar(link)
  }
  stopifnot(
    "Use local files and directories for Step 10." =
      !any(is_link(c(results, target,
                     file.path(target, c("Ripresa", output_files))))),
    "Step 10 requires ggplot2 >= 3.4.0." =
      requireNamespace("ggplot2", quietly = TRUE) &&
      utils::packageVersion("ggplot2") >= "3.4.0"
  )

  # Historical M3 specification, per-replica kernel and CS summaries.
  rq_items <- paste0("DD", seq_len(12))
  rq_reti <- c("Honest", "FakeGood", "FakeBad")
  rq_celle <- paste(rep(c("Self", "Other"), each = 3),
                    rep(rq_reti, 2), sep = "_")
  rq_n <- c(143L,147L,132L,138L,134L,140L)
  rq_blocchi <- rep(1:3, 2)
  rq_sha <- "d4893ea1a3622163385aa870409a7de89b1d9c5414e81a5d0a04a5b47adc586c"

  rq_check <- function(cond, msg) {
    if (!isTRUE(cond)) stop(msg, call. = FALSE)
  }
  rq_csv <- function(x, file) {
    utils::write.csv(x, file, fileEncoding = "UTF-8",
                     row.names = FALSE, na = "")
  }
  rq_dati <- function(percorso) {
    rq_check(file.exists(percorso) &&
             identical(unname(tools::sha256sum(percorso)), rq_sha),
             "CSV diverso dall'originale verificato. Controllare lo Step 00.")
    d <- utils::read.csv(percorso, check.names = FALSE, fileEncoding = "UTF-8",
                         row.names = NULL,
                         stringsAsFactors = FALSE, fill = FALSE)
    rq_check(nrow(d) == 834L && ncol(d) == 187L && !anyNA(d$ResponseId) &&
               !anyDuplicated(d$ResponseId) && all(rq_items %in% names(d)),
             "Dimensioni o identificativi non coerenti con lo Step 00.")
    x <- d[rq_items]
    x$cell <- paste(d$SelfOther, d$Instructions, sep = "_")
    x <- x[order(match(x$cell, rq_celle)), , drop = FALSE]
    rownames(x) <- NULL
    rq_check(identical(unique(x$cell), rq_celle) && !anyNA(x) &&
             all(table(factor(x$cell, levels = rq_celle)) == rq_n) &&
             all(vapply(x[rq_items], is.numeric, logical(1))) &&
             all(as.matrix(x[rq_items]) %in% 1:5),
             "Controllo delle sei celle fallito.")
    x
  }

  # I codici da 2 a 199 identificano pesi condivisi.
  # Nessun vincolo su mu e delta.
  rq_omega <- function() {
    lab <- array(0L, c(12L, 12L, 6L))
    for (g in seq_along(rq_celle)) {
      lab[,,g][lower.tri(diag(12))] <- 1L +
      seq_len(66L) + (rq_blocchi[g] - 1L)*66L
    }
    lab
  }

  rq_stima <- function(x, completa = TRUE) {
    arg <- list(data = x, vars = rq_items, omega = rq_omega(), delta = "diag",
                meanstructure = TRUE, estimator = "MLR", optimizer = "nlminb",
                storedata = TRUE,
                baseline_saturated = completa, verbose = FALSE)
    g <- if ("groupvar" %in% names(formals(psychonetrics::varcov)))
      "groupvar" else "groups"
    arg[[g]] <- "cell"
    m <- do.call(psychonetrics::ggm, arg)
    # Per il CS bastano le stime puntuali.
    # Ogni replica ristima tutti i parametri.
    psychonetrics::runmodel(m, addMIs = FALSE,
                            addfit = completa, addSEs = completa,
                            addInformation = completa, verbose = FALSE)
  }

  rq_valida <- function(m, n) {
    rq_check(isTRUE(m@computed) && isTRUE(m@optim$convergence == 0L) &&
             is.finite(m@objective) && m@objective < 1e20,
             "M3 non convergente.")
    rq_check(identical(m@sample@groups$label, rq_celle) &&
             identical(m@sample@variables$label, rq_items) &&
             identical(as.integer(m@sample@groups$nobs), as.integer(n)),
             "Ordine o numerosità delle celle e degli item errati.")
    rq_check(identical(m@robust$label, "MLR") &&
             identical(m@robust$se, "robust.huber.white"),
             "Configurazione MLR mancante.")
    rq_check(length(m@modelmatrices) == 6L &&
             all(vapply(m@modelmatrices, function(z)
                        isTRUE(z$proper), logical(1))),
             "Matrice implicata non ammissibile.")
    p <- m@parameters
    id <- function(nome) unique(p$par[p$matrix == nome & p$par > 0L])
    z <- p[p$matrix == "omega", , drop = FALSE]
    rq_check(length(id("mu")) == 72L && length(id("delta")) == 72L &&
             length(id("omega")) == 198L &&
             nrow(z) == 396L && all(z$par > 0L) &&
             setequal(p$par[p$par > 0L], seq_len(342L)) &&
             all(is.finite(p$est[p$par > 0L])),
             "Numero o stime dei parametri M3 errati.")
    z$i <- pmin(z$row, z$col)
    z$j <- pmax(z$row, z$col)
    z$blocco <- rq_blocchi[z$group_id]
    coppia <- paste(z$blocco, z$i, z$j)
    rq_check(!anyNA(coppia) && all(z$i < z$j) && all(table(z$par) == 2L) &&
             all(table(coppia) == 2L) &&
             !anyDuplicated(paste(z$group_id, z$i, z$j)) &&
             nrow(unique(data.frame(coppia, par = z$par))) == 198L,
             "I pesi non rispettano i vincoli Self/Other di M3.")
    w <- psychonetrics::getmatrix(m, "omega", threshold = FALSE, diag = FALSE)
    rq_check(identical(names(w), rq_celle),
             "Le matrici omega non hanno le sei etichette attese.")
    for (g in 1:6) {
      wg <- w[[g]]
      zz <- z[z$group_id == g, , drop = FALSE]
      rq_check(isSymmetric(unname(wg), tol = 1e-10) && all(diag(wg) == 0) &&
               max(abs(wg)) < 1 &&
               max(abs(wg[cbind(zz$i, zz$j)] - zz$est)) < 1e-8 &&
               max(abs(wg - w[[rq_blocchi[g]]])) < 1e-8,
               "Omega incoerente con M3.")
      chol(diag(12) - wg)
    }
    # Un solo esemplare per etichetta libera, senza
    # mediare fra le due prospettive.
    z <- z[!duplicated(z$par), ]
    z <- z[order(z$blocco, z$i, z$j), ]
    list(omega = setNames(w[1:3], rq_reti), z = z,
         ei = unname(unlist(lapply(w[1:3], rowSums), use.names = FALSE)))
  }

  rq_vcov <- function(m, z) {
    # getVCOV() può ripiegare silenziosamente su ML. Verifica diretta del ramo
    # robusto di psychonetrics 0.17.8.
    # Non si accettano SE diagonali come surrogato.
    ns <- asNamespace("psychonetrics")
    fun <- get0("getVCOV_robust", envir = ns, inherits = FALSE)
    rq_check(is.function(fun),
             "Verifica MLR non disponibile. Usare psychonetrics 0.17.8.")
    H <- fun(m)
    rq_check(!is.null(H) && all(dim(H) == c(342L,342L)) && all(is.finite(H)),
             "Non è disponibile la covarianza Huber-White richiesta da MLR.")
    V <- psychonetrics::getVCOV(m, approximate_SEs = FALSE)
    rq_check(max(abs(H-V)) < 1e-8,
             "getVCOV non coincide con la matrice robusta MLR.")
    V <- as.matrix(V[z$par, z$par, drop = FALSE])
    rq_check(all(is.finite(z$se)) && all(diag(V) > 0) &&
             max(abs(sqrt(diag(V))-z$se)) < 1e-7 &&
             max(abs(V-t(V))) < 1e-8,
             "Covarianza degli archi incoerente con gli SE robusti.")
    V <- (V+t(V))/2
    dimnames(V) <- list(as.character(z$par), as.character(z$par))
    V
  }

  rq_incidenza <- function(z) {
    A <- matrix(0, 36, 198)
    for (k in c("i","j")) {
      A[cbind(12L*(z$blocco-1L) + z[[k]], seq_len(nrow(z)))] <- 1
    }
    rq_check(all(rowSums(A) == 11) && all(colSums(A) == 2),
             "Incidenza non valida.")
    A
  }

  rq_cor_profili <- function(ei, originaria) {
    rq_check(length(ei) == 36L && length(originaria) == 36L &&
             all(is.finite(c(ei,originaria))), "Profilo EI non valido.")
    vapply(1:3, function(k) {
      ix <- 12L*(k-1L) + seq_len(12L)
      # cor0 di bootnet assegna 0 se uno dei due profili è costante.
      if (stats::sd(ei[ix]) == 0 || stats::sd(originaria[ix]) == 0) return(0)
      stats::cor(ei[ix], originaria[ix], method = "pearson")
    }, numeric(1L))
  }

  rq_caso <- function(job, modello, ei0) {
    set.seed(job$seed, kind = "L'Ecuyer-CMRG",
             normal.kind = "Inversion", sample.kind = "Rejection")
    attesi <- as.integer(round((1-job$drop) * rq_n))
    note <- character()
    elabora <- function() {
      # È bootstrap() SUL MODELLO che estrae entro le sei celle. Non usare qui
      # l'argomento bootstrap di ggm() e non unire Self e Other nel file dati.
      s <- psychonetrics::bootstrap(modello,
        replacement = FALSE, proportion = 1-job$drop,
           verbose = FALSE, storedata = TRUE, baseline_saturated = FALSE)
      x <- s@sample@rawdata
      rq_check(identical(s@sample@groups$label, rq_celle) &&
                 identical(as.integer(s@sample@groups$nobs), attesi) &&
                 identical(as.character(x$cell), rep(rq_celle, attesi)),
               "Ricampionamento non stratificato o ordine delle celle errato.")
      # Un item costante in una cella rende la stima
      # del parametro di scala inammissibile.
      indici <- split(seq_len(nrow(x)), factor(x$cell, levels = rq_celle))
      for (g in seq_along(indici)) {
        d <- as.matrix(x[indici[[g]], rq_items, drop = FALSE])
        if (any(apply(d, 2, function(v) max(v)==min(v)))) {
          stop("Item costante in ", rq_celle[g], call. = FALSE)
        }
      }
      # Ricostruiamo ggm dai dati estratti da psychonetrics per non riutilizzare
      # matrici di informazione o stime delle repliche precedenti.
      fit <- rq_stima(x[, c(rq_items, "cell"), drop = FALSE], completa = FALSE)
      ans <- rq_valida(fit, attesi)
      rq_cor_profili(ans$ei, ei0)
    }
    errore <- ""
    r <- tryCatch(withCallingHandlers(elabora(), warning = function(w) {
        txt <- conditionMessage(w)
        note <<- c(note, txt)
        if (grepl("might not have converged|penalty plateau|has not converged",
                  txt, ignore.case = TRUE))
          stop(txt, call. = FALSE)
        invokeRestart("muffleWarning")
      }), error = function(e) {
        errore <<- conditionMessage(e)
        rep(NA_real_, 3L)
      })
    data.frame(id = job$id, replica = job$replica, seed = job$seed,
               drop_nominale = job$drop, drop_totale = 1-sum(attesi)/sum(rq_n),
               Honest = r[1], FakeGood = r[2], FakeBad = r[3],
               valida = all(is.finite(r)), errore = gsub("[\r\n]+"," ",errore),
               avvisi = gsub("[\r\n]+"," ",
                             paste(unique(note), collapse = " | ")),
               stringsAsFactors = FALSE)
  }

  rq_curve <- function(log) {
    do.call(rbind, lapply(sort(unique(log$drop_nominale)), function(d) {
      x <- log[log$drop_nominale == d, , drop = FALSE]
      n <- as.integer(round((1-d)*rq_n))
      do.call(rbind, lapply(1:3, function(k) {
        v <- x[[rq_reti[k]]][x$valida]
        b <- length(v)
        s <- sum(v > 0.70)
        tot <- nrow(x)
        q <- if (b) stats::quantile(v, c(.025,.05,.5,.975),
          names=FALSE) else rep(NA_real_,4L)
        data.frame(rete = rq_reti[k], drop_nominale = d,
          drop = 1-(n[k]+n[k+3])/(rq_n[k]+rq_n[k+3]),
          n_self = n[k], n_other = n[k+3],
          previsti = tot, validi = b, falliti = tot-b, superano_070 = s,
          prob = if (b) s/b else NA_real_,
          limite_inf = s/tot, limite_sup = (s+tot-b)/tot,
          r_medio = if (b) mean(v) else NA_real_, q025 = q[1], q05 = q[2],
          mediana = q[3], q975 = q[4])
      }))
    }))
  }

  rq_cs <- function(curva) {
    # CS calcolato sul drop effettivo della singola
    # rete dopo gli arrotondamenti.
    # Per valutare gli insuccessi, calcoliamo anche i due estremi possibili.
    do.call(rbind, lapply(rq_reti, function(r) {
      d <- curva[curva$rete == r, , drop = FALSE]
      massimo <- function(p) if (all(is.na(p)))
        NA_real_ else max(c(0,d$drop[which(p > .95)]))
      cs <- massimo(d$prob)
      inf <- massimo(d$limite_inf)
      sup <- massimo(d$limite_sup)
      data.frame(rete = r, CS = cs, CS_min = inf, CS_max = sup,
                 al_limite_superiore = isTRUE(cs == max(d$drop)),
                 effetto_fallimenti = !isTRUE(inf == sup),
                 validi = sum(d$validi), falliti = sum(d$falliti))
    }))
  }

  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  ## 10.2 Validate the inputs and the full M3 estimate
  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  regular_file <- function(path) {
    file.exists(path) && !dir.exists(path) && !is_link(path)
  }

  validate_aggregate <- function(stored) {
    stopifnot(
      "Invalid Step 09 aggregate structure." =
        is.list(stored) &&
        identical(names(stored), c("ei", "pesi", "V", "A")) &&
        is.data.frame(stored$ei) && is.data.frame(stored$pesi) &&
        identical(names(stored$ei), c("rete", "n", "item", "EI", "rango")) &&
        identical(names(stored$pesi),
                  c("rete", "item1", "item2", "id", "peso", "se_MLR"))
    )
    ei <- stored$ei
    weights <- stored$pesi
    edge_ids <- as.character(weights$id)
    stopifnot(
      "Inconsistent networks or item order in the Step 09 RDS." =
        identical(ei$rete, rep(networks, each = 12L)) &&
        identical(ei$item, rep(rq_items, 3L)) &&
        identical(ei$n, rep(sample_n, each = 12L)) &&
        is.numeric(ei$EI) && all(is.finite(ei$EI)) && is.numeric(ei$rango) &&
        all(ei$rango == unlist(lapply(split(ei$EI,
          factor(ei$rete, levels = networks)),
          function(x) rank(-x, ties.method = "min")),
          use.names = FALSE)),
      "Inconsistent edge order or covariance in the Step 09 RDS." =
        length(edge_ids) == 198L &&
        !anyNA(edge_ids) && !anyDuplicated(edge_ids) &&
        is.numeric(weights$peso) &&
        all(is.finite(weights$peso) & abs(weights$peso) < 1) &&
        is.numeric(weights$se_MLR) &&
        all(is.finite(weights$se_MLR) & weights$se_MLR > 0) &&
        is.matrix(stored$V) && is.numeric(stored$V) &&
        all(is.finite(stored$V)) &&
        identical(dimnames(stored$V), list(edge_ids, edge_ids)) &&
        isSymmetric(stored$V) && all(diag(stored$V) > 0) &&
        max(abs(sqrt(diag(stored$V)) - weights$se_MLR)) < 1e-7,
      "Inconsistent incidence or reconstructed EI in the Step 09 RDS." =
        is.matrix(stored$A) && identical(dim(stored$A), c(36L, 198L)) &&
        all(stored$A %in% c(0, 1)) && all(rowSums(stored$A) == 11L) &&
        all(colSums(stored$A) == 2L) &&
        max(abs(drop(stored$A %*% weights$peso) - ei$EI)) < 1e-9
    )
    chol(stored$V)
    invisible(NULL)
  }

  validate_model <- function(model, dat, stored) {
    check <- rq_valida(model, rq_n)
    z <- check$z
    raw <- model@sample@rawdata
    weights <- stored$pesi
    stopifnot(
      "M3 does not use the verified optimizer or fit dimensions." =
        identical(model@optimizer, "nlminb") &&
        identical(model@optim$optimizer, "nlminb") &&
        isTRUE(model@fitmeasures$npar == 342L) &&
        isTRUE(model@fitmeasures$df == 198L),
      "The M3 case order differs from the verified original CSV." =
        identical(as.character(raw$cell), dat$cell) &&
        identical(unname(as.matrix(raw[rq_items])),
                  unname(as.matrix(dat[rq_items]))),
      "The M3 edge order or incidence matrix differs from the Step 09 RDS." =
        identical(weights$rete, networks[z$blocco]) &&
        identical(weights$item1, rq_items[z$i]) &&
        identical(weights$item2, rq_items[z$j]) &&
        identical(as.character(weights$id), as.character(z$par)) &&
        identical(stored$A, rq_incidenza(z)),
      "The M3 weights or EI differ from the Step 09 RDS." =
        max(abs(weights$peso - z$est)) < 1e-8 &&
        max(abs(check$ei - stored$ei$EI)) < 1e-9
    )
    V <- rq_vcov(model, z)
    stopifnot(
      "The Step 09 covariance or SEs differ from the full Huber–White estimate."
        = max(abs(V - stored$V)) < 1e-8 &&
          max(abs(z$se - weights$se_MLR)) < 1e-7
    )
    invisible(NULL)
  }

  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  ## 10.3 Resume or run the stratified case-dropping bootstrap
  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  fingerprint <- function(x) {
    unname(tools::sha256sum(bytes = serialize(x, NULL, version = 3L)))
  }

  save_checkpoint <- function(payload, path, provenance = NULL) {
    temporary <- tempfile(".writing-", tmpdir = dirname(path))
    on.exit(unlink(temporary, expand = FALSE), add = TRUE)
    saveRDS(list(payload = payload,
                 sha256 = fingerprint(list(provenance, payload))),
            temporary, version = 3L)
    rq_check(file.rename(temporary, path),
             paste("Could not save checkpoint", basename(path)))
  }

  read_checkpoint <- function(path, provenance = NULL) {
    rq_check(regular_file(path),
             paste("Invalid checkpoint file:", basename(path)))
    saved <- tryCatch(readRDS(path), error = function(e) {
      stop("Could not read checkpoint ", basename(path),
           ": ", conditionMessage(e), call. = FALSE)
    })
    if (is.list(saved) && "script" %in% names(saved)) {
      stop(
        paste0(
          "Historical checkpoints lack independent integrity ",
          "and provenance checks. "
        ),
        "Leave them in Ripresa and run Step 10 in a separate project copy.",
        call. = FALSE
      )
    }
    rq_check(is.list(saved) &&
             identical(names(saved), c("payload", "sha256")) &&
               identical(saved$sha256,
                         fingerprint(list(provenance, saved$payload))),
             paste("Checkpoint integrity check failed:", basename(path)))
    saved$payload
  }

  validate_block <- function(x, idx, schedule) {
    columns <- c("id", "replica", "seed", "drop_nominale", "drop_totale",
                 networks, "valida", "errore", "avvisi")
    valid <- is.data.frame(x) && identical(names(x), columns) &&
      identical(x$id, idx) && identical(x$replica, schedule$replica[idx]) &&
      identical(x$seed, schedule$seed[idx]) &&
      identical(x$drop_nominale, schedule$drop_nominale[idx]) &&
      identical(x$drop_totale, schedule$drop_totale[idx]) &&
      is.logical(x$valida) && !anyNA(x$valida) &&
      all(vapply(x[networks], is.double, logical(1))) &&
      is.character(x$errore) && !anyNA(x$errore) &&
      is.character(x$avvisi) && !anyNA(x$avvisi)
    if (valid) {
      r <- as.matrix(x[networks])
      accepted <- r[x$valida, , drop = FALSE]
      rejected <- r[!x$valida, , drop = FALSE]
      valid <- all(is.finite(accepted) & abs(accepted) <= 1) &&
        all(is.na(rejected) & !is.nan(rejected)) &&
        identical(nzchar(x$errore), !x$valida)
    }
    rq_check(valid,
      paste("Checkpoint job or result data are inconsistent at ID", idx[1L]))
  }

  worker_kernel <- function() {
    members <- c("rq_items", "rq_reti", "rq_celle",
                 "rq_n", "rq_blocchi", "rq_check",
                 "rq_omega", "rq_stima", "rq_valida",
                 "rq_cor_profili", "rq_caso")
    values <- mget(members, envir = environment(worker_kernel),
                   inherits = FALSE)
    kernel <- new.env(parent = baseenv())
    for (name in members) {
      value <- values[[name]]
      if (is.function(value)) environment(value) <- kernel
      kernel[[name]] <- value
    }
    kernel$setNames <- stats::setNames
    kernel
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

  prepare_bootstrap <- function(aggregate_sha) {
    kernel <- worker_kernel()
    algorithm <- lapply(as.list(kernel, sorted = TRUE), function(x) {
      if (!is.function(x)) return(x)
      parse(text = deparse(x, control = "keepInteger"),
            keep.source = FALSE)[[1L]]
    })
    id <- seq_len(length(drops) * attempts)
    schedule <- data.frame(id = id, replica = (id - 1L) %% attempts + 1L,
                           seed = seed_base + id,
                           drop_nominale = rep(drops, each = attempts))
    schedule$drop_totale <- vapply(schedule$drop_nominale, function(d) {
      1 - sum(as.integer(round((1 - d) * rq_n))) / sum(rq_n)
    }, numeric(1L))
    batches <- split(id, (id - 1L) %/% 25L)
    dir_ck <- file.path(target, "Ripresa")
    config <- file.path(dir_ck, "configurazione.rds")
    paths <- file.path(dir_ck, sprintf("blocco_%05d.rds", seq_along(batches)))
    context <- list(
      algorithm = "darktriad.m3.case-dropping.v1",
      kernel = fingerprint(algorithm),
      data = rq_sha, step09 = aggregate_sha, R = R.version.string,
      platform = R.version$platform,
      psychonetrics = as.character(utils::packageVersion("psychonetrics")),
      seed = seed_base, rng = c("L'Ecuyer-CMRG", "Inversion", "Rejection"),
      attempts = attempts, drops = drops,
      block_size = 25L, schedule = fingerprint(schedule)
    )
    found <- list.files(dir_ck, pattern = "^blocco_.*[.]rds$")
    rq_check(all(found %in% basename(paths)),
             "Ripresa contains unscheduled checkpoint blocks.")
    configured <- file.exists(config) || is_link(config)
    if (configured) {
      saved <- read_checkpoint(config)
      if (is.list(saved) && legacy_algorithm(saved[["algorithm"]])) {
        context$algorithm <- saved[["algorithm"]]
      }
      rq_check(identical(context, saved),
               paste("Incompatible checkpoint configuration.",
                     "Use a separate project copy."))
    } else {
      rq_check(!length(found),
               "Ripresa contains checkpoint blocks without configuration.")
    }
    provenance <- fingerprint(context)
    present <- file.exists(paths) | is_link(paths)
    chunks <- vector("list", length(paths))
    for (k in which(present)) {
      chunks[[k]] <- read_checkpoint(paths[k], provenance)
      validate_block(chunks[[k]], batches[[k]], schedule)
    }

    list(kernel = kernel, schedule = schedule,
         batches = batches, dir_ck = dir_ck,
         config = config, paths = paths,
         context = context, provenance = provenance,
         configured = configured, present = present, chunks = chunks)
  }

  run_bootstrap <- function(model, stored, plan, cores) {
    schedule <- plan$schedule
    batches <- plan$batches
    chunks <- plan$chunks
    if (!plan$configured) {
      if (!dir.exists(plan$dir_ck)) {
        rq_check(dir.create(plan$dir_ck, mode = "0700"),
                 "Could not create Ripresa.")
      }
      save_checkpoint(plan$context, plan$config)
    }
    worker_data <- list2env(list(model = model, ei = stored$ei$EI),
                            parent = plan$kernel)
    worker <- eval(quote(function(job) rq_caso(job, model, ei)), worker_data)
    cluster <- NULL
    if (cores > 1L && any(!plan$present)) {
      cluster <- parallel::makePSOCKcluster(cores)
      on.exit(parallel::stopCluster(cluster), add = TRUE)
      setup_worker <- function(libraries, task) {
        .libPaths(libraries)
        stopifnot(requireNamespace("psychonetrics", quietly = TRUE))
        assign("step10_worker", task, envir = .GlobalEnv)
        TRUE
      }
      environment(setup_worker) <- baseenv()
      parallel::clusterCall(cluster, setup_worker, .libPaths(), worker)
    }
    for (k in seq_along(batches)) {
      idx <- batches[[k]]
      if (!plan$present[k]) {
        jobs <- lapply(idx, function(i) {
          list(id = i, replica = schedule$replica[i], seed = schedule$seed[i],
               drop = schedule$drop_nominale[i])
        })
        rows <- if (is.null(cluster)) lapply(jobs, worker) else
          parallel::clusterApplyLB(cluster, jobs, "step10_worker")
        chunks[[k]] <- do.call(rbind, rows)
        validate_block(chunks[[k]], idx, schedule)
        save_checkpoint(chunks[[k]], plan$paths[k], plan$provenance)
        message(sprintf("Step 10 | %d/%d attempts | valid in batch: %d/%d",
                        max(idx), nrow(schedule),
                        sum(chunks[[k]]$valida), length(idx)))
      }
      if (k == 1L && !any(chunks[[k]]$valida)) {
        stop("No valid fit in the first batch. Check M3. ",
             chunks[[k]]$errore[1L], call. = FALSE)
      }
    }
    do.call(rbind, chunks)
  }

  fit_and_bootstrap <- function(stage) {
    aggregate_file <- file.path(previous, "04_Stime_aggregate.rds")
    original_file <- file.path(root, "data_raw", "2022_DT_Faking_Data.csv")
    stopifnot(
      "The configured Step 09 or 10 directory does not match the project." =
        identical(previous, get0("output_dir_09", envir = workspace,
                                  inherits = FALSE, ifnotfound = previous)) &&
        identical(target, get0("output_dir_10", envir = workspace,
                                inherits = FALSE, ifnotfound = target)),
      "Step 10 requires the verified local CSV and the Step 09 RDS." =
        regular_file(aggregate_file) && regular_file(original_file) &&
        !any(is_link(c(previous, dirname(original_file)))),
      "Step 10 requires the installed psychonetrics 0.17.8." =
        requireNamespace("psychonetrics", quietly = TRUE) &&
        utils::packageVersion("psychonetrics") == "0.17.8"
    )
    cores <- getOption("darktriad.bootstrap.cores", 2L)
    stopifnot("Use 1–25 local R processes for Step 10." =
                length(cores) == 1L && is.numeric(cores) &&
                cores %in% seq_len(25L))
    aggregate_sha <- unname(tools::sha256sum(aggregate_file))
    stored <- readRDS(aggregate_file)
    validate_aggregate(stored)
    dat <- rq_dati(original_file)
    plan <- prepare_bootstrap(aggregate_sha)
    available <- get0("dd_ggm_results", envir = workspace, inherits = FALSE)
    model <- if (is.list(available) && is.list(available$models))
      available$models$M3 else NULL
    if (!is.null(model)) {
      verified <- tryCatch({ validate_model(model, dat, stored); NULL },
                           error = identity)
      if (!is.null(verified)) {
        message("Step 10 | M3 in the active session could not be verified. ",
                conditionMessage(verified))
        model <- NULL
      }
    }
    if (is.null(model)) {
      message("Step 10 | Reconstructing the full M3 from the verified CSV.")
      model <- rq_stima(dat)
      validate_model(model, dat, stored)
    }
    rq_check(identical(aggregate_sha, unname(tools::sha256sum(aggregate_file))),
             "The Step 09 RDS changed during input verification.")
    message(paste0(
      "Step 10 | Verified 834 cases, 198 edges, 36 baseline EI and ",
      "Huber–White covariance."
    ))
    log <- run_bootstrap(model, stored, plan, as.integer(cores))
    curva <- rq_curve(log)
    cs <- rq_cs(curva)
    rq_csv(log, file.path(stage, csv_names[1L]))
    rq_csv(curva, file.path(stage, csv_names[2L]))
    rq_csv(cs, file.path(stage, csv_names[3L]))
    draw_figures(curva, input = stage, output = stage, pdf_file = pdf_name)
    if (any(!log$valida)) warning(sum(!log$valida),
      paste0(
        " repliche fallite. Leggere il registro e ",
        "i limiti relativi ai fallimenti."
      ), call. = FALSE)
    if (any(cs$effetto_fallimenti)) warning(
      "Le repliche fallite possono cambiare il CS. Esaminare CS_min e CS_max.",
      call. = FALSE)
    print(cs, row.names = FALSE)
    invisible(list(curva = curva, cs = cs))
  }

  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  ## 10.4 Reconstruct the central 95% of valid correlations from the log
  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  read_table <- function(folder, name) {
    utils::read.csv(file.path(folder, name), fileEncoding = "UTF-8",
                    stringsAsFactors = FALSE, na.strings = c("", "NA"))
  }

  # These bounds describe the distribution of r. The CS uses the original
  # strict r > .70 and proportion > .95 criteria, independently of the ribbon.
  prepare_curve <- function(log, summary, coefficients, k) {
    net <- networks[k]
    d <- summary[summary$rete == net, , drop = FALSE]
    d <- d[order(d$drop_nominale), , drop = FALSE]
    d$n_keep <- d$n_self + d$n_other
    stopifnot(
      "Unexpected case-dropping grid." =
        identical(d$drop_nominale, drops) && all(diff(d$n_keep) < 0) &&
        max(abs(d$drop - (1 - d$n_keep / sample_n[k]))) < 1e-9
    )
    d$low <- d$high <- NA_real_
    for (j in seq_along(drops)) {
      selected <- log$drop_nominale == drops[j] & log$valida
      r <- log[[net]][selected]
      if (length(r) < 2L || !all(is.finite(r)) || any(abs(r) > 1) ||
          d$previsti[j] != attempts || d$validi[j] != length(r) ||
          d$falliti[j] != attempts - length(r) ||
          d$superano_070[j] != sum(r > .70) ||
          abs(d$prob[j] - mean(r > .70)) > 1e-9 ||
          abs(d$r_medio[j] - mean(r)) > 1e-9) {
        stop("Inconsistent replications for ", net, " at drop ", drops[j], ".")
      }
      # The historical CSV reports type 7. The thesis uses type 6.
      bounds <- stats::quantile(r, c(.025, .975), type = 6, names = FALSE)
      d$low[j] <- bounds[1L]
      d$high[j] <- bounds[2L]
    }
    cs <- max(c(0, d$drop[d$prob > .95]))
    stopifnot(
      "Inconsistent CS or number of valid replicates." =
        abs(cs - coefficients$CS[k]) < 1e-9 &&
        sum(d$validi) == coefficients$validi[k] &&
        sum(d$falliti) == coefficients$falliti[k]
    )
    cs_label <- sub("^0", "",
                    formatC(cs, format = "f", digits = 3, decimal.mark = "."))
    d$series <- paste0("Expected Influence     CS(.70) = ", cs_label)
    message("Figure ", k + 7L, " | ", net, " | CS(.70) = ", cs_label)
    d
  }

  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  ## 10.5 Thesis Figures 8-10, matching their historical layout
  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  thesis_plot <- function(d, k, family = "Arial") {
    ggplot2::ggplot(d, ggplot2::aes(
      x = n_keep, y = r_medio, ymin = low, ymax = high,
      group = series, colour = series, fill = series
    )) +
      ggplot2::geom_ribbon(colour = NA, alpha = .10) +
      ggplot2::geom_line(linewidth = 1) +
      ggplot2::geom_point(size = 1.8) +
      ggplot2::theme_bw(base_size = 11, base_family = family) +
      ggplot2::labs(x = "Percentuale di partecipanti mantenuti",
                    y = "Correlazione media con il profilo iniziale") +
      ggplot2::ylim(-1, 1) +
      ggplot2::geom_hline(yintercept = 0) +
      ggplot2::scale_x_reverse(
        breaks = seq(.9, .1, by = -.1) * sample_n[k],
        labels = paste0(seq(90, 10, by = -10), "%"),
        limits = rev(range(d$n_keep))
      ) +
      ggplot2::scale_colour_manual(values = colours[k], name = NULL) +
      ggplot2::scale_fill_manual(values = colours[k], name = NULL) +
      ggplot2::theme(
        legend.position = "top",
        legend.text = ggplot2::element_text(size = 10.5),
        axis.text = ggplot2::element_text(size = 9.5, colour = "#303030"),
        axis.title.x = ggplot2::element_text(margin = ggplot2::margin(t = 8)),
        axis.title.y = ggplot2::element_text(margin = ggplot2::margin(r = 8)),
        plot.margin = ggplot2::margin(1, 6, 6, 3)
      )
  }

  save_png <- function(plot, path) {
    grDevices::png(path, width = 150, height = 125, units = "mm", res = 400,
                   bg = "white", type = if (capabilities("cairo")) "cairo" else
                     getOption("bitmapType"))
    on.exit(grDevices::dev.off(), add = TRUE)
    print(plot)
  }

  draw_figures <- function(curve, input, output, pdf_file) {
    log <- read_table(input, csv_names[1L])
    coefficients <- read_table(input, csv_names[3L])
    stopifnot(
      "The three Step 10 CSVs must refer to the same complete run." =
        nrow(curve) == 30L && identical(coefficients$rete, networks) &&
        all(networks %in% names(log)) &&
        is.logical(log$valida) && !anyNA(log$valida) &&
        identical(log$id, seq_len(attempts * length(drops))) &&
        all(log$seed == seed_base + log$id) &&
        identical(log$drop_nominale, rep(drops, each = attempts))
    )
    plots <- lapply(seq_along(networks), function(k) {
      d <- prepare_curve(log, curve, coefficients, k)
      thesis_plot(d, k)
    })
    for (k in seq_along(plots)) {
      save_png(plots[[k]], file.path(output, png_names[k]))
    }
    path <- file.path(output, pdf_file)
    if (capabilities("cairo")) {
      grDevices::cairo_pdf(path, width = 150 / 25.4, height = 125 / 25.4,
                           family = "Arial", onefile = TRUE)
    } else {
      grDevices::pdf(path, width = 150 / 25.4, height = 125 / 25.4,
                     family = "Helvetica", useDingbats = FALSE)
    }
    on.exit(grDevices::dev.off(), add = TRUE)
    for (plot in plots) {
      if (!capabilities("cairo")) {
        plot <- plot +
        ggplot2::theme(text = ggplot2::element_text(family = "Helvetica"))
      }
      print(plot)
    }
  }

  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  ## 10.6 Replace the requested outputs only after all devices close
  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  publish <- function(stage, files) {
    src <- file.path(stage, files)
    dest <- file.path(target, files)
    backups <- file.path(stage, paste0("previous-", files))
    stopifnot("Incomplete Step 10 exports." =
                all(file.size(src) > 0) &&
                !any(dir.exists(dest) | is_link(dest)))
    done <- FALSE
    on.exit({
      if (!done) {
        installed <- !file.exists(src)
        unlink(dest[installed], expand = FALSE)
        saved <- file.exists(backups)
        if (any(saved) && !all(file.rename(backups[saved], dest[saved]))) {
          warning("Retained previous Step 10 outputs in ", stage)
        }
      }
    }, add = TRUE)
    existing <- file.exists(dest)
    if (any(existing) && !all(file.rename(dest[existing], backups[existing]))) {
      stop("Could not back up previous Step 10 files.")
    }
    if (!all(file.rename(src, dest))) stop("Could not publish Step 10 files.")
    done <- TRUE
  }

  run_step <- function() {
    if (figures_only && !all(file.exists(file.path(target, csv_names)))) {
      stop("Figures only: all three CSVs are required in ", target)
    }
    if (!dir.exists(target)) dir.create(target, recursive = TRUE)
    stage <- file.path(target, ".step10-pending")
    if (!dir.create(stage, showWarnings = FALSE, mode = "0700")) {
      stop("Check for a running or interrupted Step 10 in ", stage)
    }
    complete <- FALSE
    on.exit({
      if (complete || !length(list.files(stage, pattern = "^previous-"))) {
        unlink(stage, recursive = TRUE, expand = FALSE)
      }
    }, add = TRUE)
    if (figures_only) {
      curve <- read_table(target, csv_names[2L])
      draw_figures(curve, input = target, output = stage, pdf_file = pdf_name)
      publish(stage, graphics_names)
    } else {
      stability <- fit_and_bootstrap(stage)
      publish(stage, output_files)
      stability$output_dir <- target
      assign("dd_m3_stability_results", stability, envir = workspace)
    }
    complete <- TRUE
    message(
      "Step 10 | Figures 8-10 | 3 PNGs at 400 dpi and 1 three-page PDF | ",
            target)
    invisible(NULL)
  }
  with_preserved_rng <- function() {
    kind <- RNGkind()
    seed <- get0(".Random.seed", envir = .GlobalEnv, inherits = FALSE)
    on.exit({
      do.call(RNGkind, as.list(kind))
      if (is.null(seed)) {
        if (exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)) {
          rm(".Random.seed", envir = .GlobalEnv)
        }
      } else {
        assign(".Random.seed", seed, envir = .GlobalEnv)
      }
    }, add = TRUE)
    run_step()
  }
  with_preserved_rng()
})
