#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
#                                ┏┓┏┳┓┏┓┏┓  ┏┓                                 #
#                                ┗┓ ┃ ┣ ┃┃  ┣┫                                 #
#                                ┗┛ ┻ ┗┛┣┛  ┗┛                                 #
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
#               Visualization of the twelve Dirty Dozen networks               #
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#

local({
  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  ## 8.1 Read the verified Step 05 weights and cell design
  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  # 8.1.1 Resolve and check the project paths in the current session
  workspace <- parent.env(environment())
  required <- c(
    "project_root_dir", "results_root_dir", "output_dir_05", "output_dir_08",
    "item_blocks", "dd_key"
  )
  present <- vapply(
    required, exists, logical(1), envir = workspace, inherits = FALSE
  )
  if (!all(present)) {
    stop("Run 00_Step.R to 07_Step.R in this R session.", call. = FALSE)
  }
  results <- file.path(project_root_dir, "Results_Dark_Triad")
  previous <- file.path(results, "Step05_Multigroup_GGM")
  target <- file.path(results, "Step08_Network_Visualization")
  paths <- file.path(previous, c("03_Omega.csv", "04_Design.csv"))
  single_dir <- file.path(target, "Reti_singole")
  is_link <- function(path) {
    link <- Sys.readlink(path)
    !is.na(link) & nzchar(link)
  }
  if (!identical(results, results_root_dir) ||
      !identical(previous, output_dir_05) ||
      !identical(target, output_dir_08) ||
      any(is_link(c(results, previous, target, single_dir, paths))) ||
      any(!file.exists(paths) | dir.exists(paths)) ||
      any(file.access(paths, 4L) != 0L) ||
      !dir.exists(target) || file.access(target, 3L) != 0L) {
    stop("Check the project paths and the Step 05 exports.", call. = FALSE)
  }

  # 8.1.2 Match the precision available to the historical function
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
  w <- read_csv(paths[1L])
  d <- read_csv(paths[2L])

  # 8.1.3 Keep the historical order, labels and group counts
  models <- c("M1", "M2", "M3", "M6")
  perspectives <- c("Self-report", "Informant-report")
  instructions <- c("Honest", "Faking good", "Faking bad")
  cells <- c(
    "Self_Honest", "Self_FakeGood", "Self_FakeBad",
    "Other_Honest", "Other_FakeGood", "Other_FakeBad"
  )
  labels <- list(
    M1 = "Sei condizioni", M2 = perspectives, M3 = instructions,
    M6 = paste(rep(perspectives, each = 3L), rep(instructions, 2L), sep = " × ")
  )
  blocks <- list(
    M1 = rep(1L, 6L), M2 = rep(1:2, each = 3L),
    M3 = rep(1:3, 2L), M6 = 1:6
  )
  sizes <- c(143L, 147L, 132L, 138L, 134L, 140L)
  items <- dd_key$item
  fields <- c("model", "cell", "omega_block", "item1", "item2", "weight")
  stopifnot(
    identical(items, item_blocks$DD), identical(items, paste0("DD", 1:12)),
    all(c("cell", "n", models) %in% names(d)),
    nrow(d) == 6L, setequal(cells, d$cell),
    all(fields %in% names(w)), nrow(w) == 1584L, !anyNA(w[fields]),
    setequal(w$model, models), setequal(w$cell, cells),
    all(is.finite(w$weight)), all(abs(w$weight) <= 1)
  )
  d <- d[match(cells, d$cell), ]
  stopifnot(all(d$n == sizes))
  w$i <- match(w$item1, items)
  w$j <- match(w$item2, items)
  stopifnot(!anyNA(w$i), !anyNA(w$j), all(w$i < w$j))
  w$id <- 12 * w$i + w$j

  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  ## 8.2 Verify the twelve networks and preserve the original geometry
  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  # 8.2.1 Verify all 66 pairs in each cell and compare shared weights
  networks <- stats::setNames(lapply(models, function(model) {
    stopifnot(all(d[[model]] == blocks[[model]]))
    lapply(seq_along(labels[[model]]), function(block) {
      members <- d$cell[d[[model]] == block]
      z <- w[w$model == model & w$omega_block == block, ]
      stopifnot(nrow(z) == length(members) * 66L, setequal(z$cell, members),
                !anyDuplicated(z[c("cell", "id")]), length(unique(z$id)) == 66L)
      edges <- z[z$cell == members[1L], ]
      stopifnot(nrow(edges) == 66L)
      aligned <- vapply(members, function(cell) {
        group <- z[z$cell == cell, ]
        group$weight[match(edges$id, group$id)]
      }, numeric(66L))
      spread <- max(apply(aligned, 1L, function(edge) diff(range(edge))))
      if (!is.finite(spread) || spread >= 1e-8) {
        stop("Shared weights differ in ", model, " / ", labels[[model]][block],
             ".", call. = FALSE)
      }
      edges <- edges[order(abs(edges$weight), edges$id), ]
      list(edges = edges, label = labels[[model]][block],
           n = sum(d$n[d[[model]] == block]), spread = spread)
    })
  }), models)
  stopifnot(all(lengths(networks) == c(1L, 2L, 3L, 6L)))

  # 8.2.2 Use the historical fixed layout based on the M1 spring layout
  xy <- cbind(
    x = c(-11.4, 4.6, 22.6, -54.9, -61.1, -87, -50.3, 5.9, 87, 72.8, 74, 24.7),
    y = c(59.6, 13.3, 59.7, 37.7, -24.3, 1.4,
          -60, -58.1, 4.9, 35.2, -33.7, -14.7)
  )
  rownames(xy) <- items

  # 8.2.3 Deflect paths close to an intervening node using the fixed layout
  edge_path <- function(i, j) {
    a <- xy[i, ]
    v <- xy[j, ] - a
    length_path <- sqrt(sum(v^2))
    tangent <- v / length_path
    normal <- c(-tangent[2L], tangent[1L])
    others <- sweep(xy[-c(i, j), ], 2, a)
    x <- drop(others %*% tangent)
    y <- drop(others %*% normal)
    near <- which(x > 0 & x < length_path & abs(y) < 10.3)
    if (!length(near)) return(xy[c(i, j), , drop = FALSE])
    t <- seq(0, length_path, length.out = 151)
    offset <- rep(0, length(t))
    for (k in near) {
      shift <- -sign(y[k]) * (10.3 - abs(y[k]))
      offset <- offset + shift * exp(-.5 * ((t - x[k]) / 10)^2)
    }
    offset[c(1L, length(t))] <- 0
    sweep(outer(t, tangent) + outer(offset, normal), 2, a, "+")
  }
  edge_paths <- vector("list", 144L)
  for (i in 1:11) {
    for (j in (i + 1L):12) {
      edge_paths[[12 * i + j]] <- edge_path(i, j)
    }
  }

  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  ## 8.3 Draw the original panels, palettes and legends
  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  # 8.3.1 Apply a common colour and width scale to every estimated edge
  fill <- c("#F7D780", "#B8E5DC", "#D6CEFB")
  border <- c("#8C6417", "#206C65", "#5A4993")
  ink <- "#142130"
  tint <- function(weight) {
    colour <- if (weight > 0) "#144FAD" else "#C33321"
    s <- .115 + .885 * min(1, abs(weight) / .40)^.88
    v <- (255 * (1 - s) + grDevices::col2rgb(colour) * s) / 255
    grDevices::rgb(v[1L], v[2L], v[3L])
  }
  line_width <- function(weight) .17 + 6.85 * abs(weight)
  draw_edge <- function(x, y, weight) {
    if (weight != 0) {
      graphics::lines(
        x, y, col = tint(weight), lwd = line_width(weight) / .75,
        lty = if (weight > 0) 1 else "32", lend = "round", ljoin = "round"
      )
    }
  }
  draw_text <- function(x, y, label, pt = 10, bold = FALSE, h = .5,
                        colour = ink, italic = FALSE) {
    graphics::text(
      x, y, label, adj = c(h, .5), cex = pt / 12, col = colour,
      font = if (bold) 2L else if (italic) 3L else 1L
    )
  }
  draw_circle <- function(x, y, r, subscale, outline = .72) {
    graphics::symbols(
      x, y, circles = rep(r, length(x)), inches = FALSE, add = TRUE,
      bg = fill[subscale], fg = border[subscale], lwd = outline / .75
    )
  }
  draw_network <- function(network, cx, cy, scale) {
    z <- network$edges
    for (k in seq_len(nrow(z))) {
      p <- edge_paths[[z$id[k]]]
      draw_edge(cx + scale * p[, 1L], cy + scale * p[, 2L], z$weight[k])
    }
    x <- cx + scale * xy[, 1L]
    y <- cy + scale * xy[, 2L]
    r <- min(14.8, 8.00 * scale^.85)
    graphics::symbols(
      x, y, circles = rep(r + .55, 12L), inches = FALSE, add = TRUE,
      bg = "white", fg = NA
    )
    draw_circle(x, y, r, rep(1:3, each = 4L), .75 * max(1, sqrt(scale)))
    draw_text(x, y, 1:12, min(15.5, 9.3 * scale^.73), TRUE, colour = "#101925")
  }

  # 8.3.2 Draw the subscale, sign and line-width keys
  draw_legend <- function() {
    graphics::segments(0, 47, 424, 47, lwd = .7, col = "#A5ADB6")
    mx <- c(14, 167, 300)
    draw_circle(mx, rep(32, 3L), 4.45, 1:3)
    draw_text(
      mx + 9, 32, c("Machiavellismo (1–4)", "Psicopatia (5–8)",
                    "Narcisismo (9–12)"), 9.6, h = 0
    )
    draw_edge(c(9, 30), c(12, 12), .32)
    draw_text(36, 12, "Positiva", 9.4, h = 0)
    draw_edge(c(89, 110), c(12, 12), -.32)
    draw_text(116, 12, "Negativa", 9.4, h = 0)
    draw_text(178, 12, "Peso assoluto", 9.3, h = 0)
    for (k in 1:3) {
      x <- 248 + (k - 1) * 58
      v <- c(.10, .30, .50)[k]
      graphics::segments(
        x, 12, x + 20, 12, col = "#48596B", lwd = line_width(v) / .75,
        lend = "round"
      )
      draw_text(x + 26, 12, sprintf(".%02d", round(100 * v)), 9.3, h = 0)
    }
  }
  draw_label <- function(x, y, network, pt = 10.4, n_only = FALSE) {
    prefix <- if (n_only) "" else network$label
    parts <- c(prefix, if (n_only) "(" else "  (",
               if (network$n == 834) "N" else "n",
               paste0(" = ", network$n, ")"))
    fonts <- c(2L, 1L, 3L, 1L)
    sizes <- c(pt, rep(pt - .35, 3L))
    widths <- vapply(1:4, function(i) {
      graphics::strwidth(parts[i], cex = sizes[i] / 12, font = fonts[i])
    }, numeric(1))
    pos <- x - sum(widths) / 2 + c(0, cumsum(widths)[1:3])
    for (i in which(nzchar(parts))) {
      draw_text(pos[i], y, parts[i], sizes[i], h = 0,
                italic = fonts[i] == 3L, bold = fonts[i] == 2L)
    }
  }

  # 8.3.3 Place the panels and condition labels in the original order
  heights <- c(M1 = 351, M2 = 503, M3 = 504, M6 = 519)
  draw_model <- function(model) {
    r <- networks[[model]]
    h <- heights[[model]]
    if (model == "M1") {
      draw_network(r[[1L]], 212, 199, 2.035)
    } else if (model == "M2") {
      for (b in 1:2) {
        top <- h - (b - 1) * 228
        draw_label(212, top - 10, r[[b]], 11)
        draw_network(r[[b]], 212, top - 121, 1.414)
      }
    } else if (model == "M3") {
      for (b in 1:3) {
        cy <- h - 75 - (b - 1) * 152
        draw_text(95, cy + 10, r[[b]]$label, 11.8, TRUE)
        draw_label(95, cy - 7, r[[b]], 11.05, n_only = TRUE)
        draw_network(r[[b]], 268, cy, 1.024)
      }
    } else {
      for (b in 1:6) {
        cx <- if (b <= 3) 104 else 320
        top <- h - 157 * ((b - 1) %% 3)
        draw_label(cx, top - 9, r[[b]], 9.4)
        draw_network(r[[b]], cx, top - 85, .948)
      }
    }
    draw_legend()
  }

  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  ## 8.4 Export the figures and the two underlying tables
  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  # 8.4.1 Use the original dimensions in PDF points and PNG at 600 ppi
  use_cairo <- isTRUE(capabilities("cairo"))
  export_figure <- function(base, width, height, draw) {
    for (type in c("pdf", "png")) {
      path <- paste0(base, ".", type)
      if (type == "pdf") {
        if (use_cairo) {
          grDevices::cairo_pdf(
            path, width = width / 72, height = height / 72,
            family = "Arial", pointsize = 12, bg = "white"
          )
        } else {
          grDevices::pdf(
            path, width = width / 72, height = height / 72,
            family = "Helvetica", pointsize = 12, bg = "white",
            useDingbats = FALSE, encoding = "WinAnsi.enc"
          )
        }
      } else {
        grDevices::png(
          path, width = width / 72, height = height / 72, units = "in",
          res = 600L,
          type = if (use_cairo) "cairo" else getOption("bitmapType"),
          pointsize = 12, bg = "white"
        )
      }
      tryCatch({
        graphics::par(
          mar = rep(0, 4), oma = rep(0, 4), xaxs = "i", yaxs = "i", xpd = NA,
          family = if (use_cairo) "Arial" else "sans"
        )
        graphics::plot.new()
        graphics::plot.window(c(0, width), c(0, height))
        draw()
      }, finally = grDevices::dev.off())
    }
  }

  # 8.4.2 Keep the file names, panel order and table schemas of the original
  coordinates <- data.frame(item = 1:12, xy)
  edges <- do.call(rbind, lapply(models, function(model) {
    do.call(rbind, lapply(networks[[model]], function(network) {
      z <- network$edges
      data.frame(
        modello = model, rete = network$label, n = network$n,
        item_1 = z$i, item_2 = z$j, correlazione_parziale = z$weight
      )
    }))
  }))
  stopifnot(nrow(edges) == 792L)

  write_outputs <- function(folder) {
    for (i in seq_along(models)) {
      model <- models[i]
      base <- sprintf("Figura_%02d_%s", i, model)
      export_figure(file.path(folder, base), 424, heights[[model]],
                    function() draw_model(model))
      for (network in networks[[model]]) {
        label <- if (model == "M1") "Comune" else
          gsub("[^a-zA-Z0-9]+", "_", network$label)
        stem <- file.path(folder, "Reti_singole", paste0(model, "_", label))
        export_figure(stem, 424, 382, function() {
          draw_label(212, 368, network, 12)
          draw_network(network, 212, 201, 2.10)
          draw_legend()
        })
      }
      message(base, " | Networks: ", length(networks[[model]]), " | 66 edges")
    }
    utils::write.csv(coordinates, file.path(folder, "Coordinate.csv"),
                     row.names = FALSE, fileEncoding = "UTF-8")
    utils::write.csv(edges, file.path(folder, "Pesi_delle_12_reti.csv"),
                     row.names = FALSE, fileEncoding = "UTF-8")
  }

  # 8.4.3 Stage all outputs and retain previous files until validation
  archive_results <- function() {
    folder <- tempfile(".networks-", tmpdir = target)
    if (!dir.create(folder, mode = "0700")) {
      stop("Cannot prepare the Step 08 exports.", call. = FALSE)
    }
    previous_files <- character()
    dest <- files <- character()
    replacing <- FALSE
    complete <- FALSE
    on.exit({
      if (!complete) {
        if (replacing) unlink(dest[!file.exists(files)], expand = FALSE)
        saved <- file.exists(previous_files)
        if (any(saved)) file.rename(previous_files[saved], dest[saved])
      }
      if (!complete && any(file.exists(previous_files))) {
        warning("Recover the previous results from ", folder, call. = FALSE)
      } else {
        unlink(folder, recursive = TRUE, expand = FALSE)
      }
    }, add = TRUE)

    stopifnot(dir.create(file.path(folder, "Reti_singole")))
    write_outputs(folder)
    relative_files <- list.files(folder, recursive = TRUE)
    files <- file.path(folder, relative_files)
    stopifnot(
      length(relative_files) == 34L,
      sum(endsWith(relative_files, ".pdf")) == 16L,
      sum(endsWith(relative_files, ".png")) == 16L,
      sum(endsWith(relative_files, ".csv")) == 2L,
      all(file.size(files) > 0)
    )
    for (name in c("Coordinate.csv", "Pesi_delle_12_reti.csv")) {
      table <- if (name == "Coordinate.csv") coordinates else edges
      observed <- read_csv(file.path(folder, name), colClasses = "character")
      stopifnot(identical(as.list(observed), lapply(table, as.character)))
    }
    if (!dir.exists(single_dir) && !dir.create(single_dir)) {
      stop("Cannot prepare the Step 08 single-network directory.",
           call. = FALSE)
    }
    dest <- file.path(target, relative_files)
    if (any(is_link(dest) | dir.exists(dest))) {
      stop("A Step 08 output path is a link or directory.", call. = FALSE)
    }
    previous_files <- file.path(folder, paste0("previous-", seq_along(dest)))
    existing <- file.exists(dest)
    if (any(existing) &&
        !all(file.rename(dest[existing], previous_files[existing]))) {
      stop("Cannot retain the previous Step 08 results.", call. = FALSE)
    }
    replacing <- TRUE
    if (!all(file.rename(files, dest))) {
      stop("Cannot replace all Step 08 results.", call. = FALSE)
    }
    complete <- TRUE
  }
  archive_results()

  # 8.4.4 Publish the underlying tables for inspection in Positron
  shared <- list(
    coordinates = coordinates, edges = edges,
    shared_weight_delta = max(vapply(unlist(networks, recursive = FALSE),
                                     function(x) x$spread, numeric(1))),
    output_dir = target
  )
  assign("dd_network_figures", shared, envir = workspace)
  cat("Step 08 | 12 networks | 792 edges | 16 PDF | 16 PNG at 600 ppi | 2 CSV",
      "\n")
})
