# Renders the frames for the /mosaic/ walkthrough with ggmosaic2.
#   Rscript _scripts/mosaic-frames.R
# Run from the site root. Writes assets/img/mosaic/{light,dark}/:
#   s<k>.webp     step k at rest, with counts printed in the tiles
#   t1-<ff>.webp  the move from step 1 (observed) to step 2 (expected), tiles only
# Steps, all of the Hair x Eye table (HairEyeColor summed over Sex):
#   0 Hair only (spine plot of one variable), tiles labelled with the Hair totals
#   1 observed: tiles sized and labelled by the observed counts
#   2 independence: tiles sized and labelled by the expected counts
#   3 observed, shaded by Pearson residuals from independence
# Between steps 1 and 2 the table is interpolated only to draw the motion;
# no counts are shown while the tiles move.
suppressPackageStartupMessages(library(ggmosaic2))
pdf(NULL)  # layouts are measured off-screen; no stray Rplots.pdf

HE  <- margin.table(HairEyeColor, c(1, 2))
hec <- as.data.frame(HE)
E   <- as.table(outer(rowSums(HE), colSums(HE)) / sum(HE))
dimnames(E) <- dimnames(HE)

out    <- if (length(commandArgs(TRUE))) commandArgs(TRUE)[1] else "assets/img/mosaic"
n_move <- 18
W <- 6.2; H <- 5.6; RES <- 200

themes <- list(
  # pos_line / neg_line: the residual outlines on the shaded step. Light mode
  # keeps ggmosaic2's own (darkblue, darkred); dark mode uses lighter versions
  # so they show against the dark page.
  light = list(ink = "#141617", sub = "#5f6366", tile = "#d3d6d9", line = "#929292", mid = "white",
               low = "#b2182b", high = "#2166ac", pos_line = "darkblue", neg_line = "darkred"),
  dark  = list(ink = "#ececec", sub = "#a3a8ab", tile = "#3a3e40", line = "#777777", mid = "#2b2e30",
               low = "#d6604d", high = "#4393c3", pos_line = "#86b8de", neg_line = "#ea8a76")
)

base_theme <- function(th) {
  theme_mosaic(base_size = 12) +
    theme(plot.background = element_rect(fill = "transparent", colour = NA),
          panel.background = element_rect(fill = "transparent", colour = NA),
          text = element_text(colour = th$ink),
          axis.text = element_text(colour = th$sub),
          legend.position = "none",
          # Room on the right for the table's Total column, which sits above it
          plot.margin = margin(5.5, 40, 5.5, 5.5))
}

txt <- function(values, digits, th, contrast = FALSE)
  geom_mosaic_text(display_values = values, format_digits = digits, size = 3.6,
                   colour = th$ink, auto_contrast = contrast)

# Two-variable plot: `tab` gives the tile areas (and printed values) unless shaded.
plot_two <- function(tab, th, counts = TRUE, digits = 0, shade = FALSE) {
  p <- ggplot(hec, aes(x = product(Eye, Hair), weight = Freq))
  if (shade) {
    p <- p + mosaic_settings(expected = "independence") +
      geom_mosaic(linewidth = 0.6) +   # ggmosaic2's residual outlines (recoloured in save())
      scale_fill_residual(limits = c(-4, 4), low = th$low, mid = th$mid, high = th$high)
    if (counts) p <- p + geom_mosaic_text(display_values = "observed", format_digits = 0, size = 3.6)
  } else {
    p <- p + mosaic_settings(expected = tab, area = "expected") +
      geom_mosaic(fill = th$tile, colour = th$line, linetype = "solid", linewidth = 0.6)
    if (counts) p <- p + txt("expected", digits, th)
  }
  p + labs(x = "Hair", y = "Eye") + base_theme(th)
}

# One-variable spine plot (Hair only), with no Eye axis yet.
plot_hair <- function(th) {
  ggplot(hec, aes(x = Hair, weight = Freq)) +
    geom_mosaic(fill = th$tile, colour = th$line, linewidth = 0.6) +
    txt("observed", 0, th) +
    labs(x = "Hair", y = NULL) + base_theme(th) +
    theme(axis.text.y = element_blank())
}

# Draw `p` with the layout (margins, axis space) of `ref`, so the panel sits in
# the same place in every frame.
# Residual outlines in this theme's colours (ggmosaic2 draws darkblue/darkred).
recolour <- function(b, th) {
  d <- b$data[[1]]
  d$colour[d$colour == "darkblue"] <- th$pos_line
  d$colour[d$colour == "darkred"] <- th$neg_line
  b$data[[1]] <- d
  b
}

save <- function(p, file, ref, th = NULL) {
  b <- ggplot_build(p)
  if (!is.null(th)) b <- recolour(b, th)
  g <- ggplot_gtable(b); r <- ggplotGrob(ref)
  g$widths <- r$widths; g$heights <- r$heights
  ragg::agg_png(sub("webp$", "png", file), width = W, height = H, units = "in", res = RES, background = "transparent")
  grid::grid.newpage(); grid::grid.draw(g); invisible(dev.off())
}

ease <- function(u) ifelse(u < .5, 2 * u^2, 1 - (-2 * u + 2)^2 / 2)

for (nm in names(themes)) {
  th <- themes[[nm]]; dir <- file.path(out, nm)
  dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  unlink(list.files(dir, full.names = TRUE))
  ref <- plot_two(HE, th)
  save(plot_hair(th), file.path(dir, "s0.webp"), ref)
  save(plot_two(HE, th), file.path(dir, "s1.webp"), ref)
  save(plot_two(E, th, digits = 1), file.path(dir, "s2.webp"), ref)
  save(plot_two(HE, th, shade = TRUE), file.path(dir, "s3.webp"), ref, th)
  for (f in seq_len(n_move)) {
    u <- ease(f / (n_move + 1))
    save(plot_two((1 - u) * HE + u * E, th, counts = FALSE), file.path(dir, sprintf("t1-%02d.webp", f)), ref)
  }
}

# mosaic.json, read by the page:
#   cols  the table's column edges, as fractions of the image width, so each
#         Hair column of the table sits over its column of tiles (the Hair
#         widths are the same in every step). Measured from the rendered
#         Hair-only frame: label area | 4 Hair columns | Total.
#   tiles  for each step, every tile's box as fractions of the image
#         [left, top, right, bottom, hair, eye] (indices into HE's dimnames;
#         eye = -1 in the Hair-only step), for the hover labels on the plot.
#   light, dark  the shaded tiles' fill and outline colours (and which
#         outlines are dashed), so the residual table looks like the plot. Index = Hair * 4 + Eye (table order of HE).
col_edges <- function(png_file) {
  img <- png::readPNG(png_file)
  row <- img[round(dim(img)[1] * 0.25), , ]          # above the printed counts
  tile <- grDevices::col2rgb(themes$light$tile)[, 1] / 255
  on <- row[, 4] > 0.5 & abs(row[, 1] - tile[1]) < 0.02 & abs(row[, 2] - tile[2]) < 0.02
  r <- rle(on); ends <- cumsum(r$lengths); starts <- ends - r$lengths + 1
  runs <- cbind(starts, ends)[r$values & r$lengths > 5, , drop = FALSE]
  stopifnot(nrow(runs) == nrow(HE))
  gap <- mean(runs[-1, 1] - runs[-nrow(runs), 2])
  w <- dim(img)[2]
  edges <- c(0, runs[1, 1] - gap / 2, (runs[-1, 1] + runs[-nrow(runs), 2]) / 2,
             runs[nrow(runs), 2] + gap / 2, w)
  round(edges / w, 4)
}
cell_fills <- function(th) {
  d <- recolour(ggplot_build(plot_two(HE, th, shade = TRUE)), th)$data[[1]]
  key <- paste(d$.mosaic_x1, d$.mosaic_x2)
  want <- as.vector(t(outer(rownames(HE), colnames(HE), function(h, e) paste(e, h))))
  i <- match(want, key)
  list(fill = d$fill[i], alpha = unique(d$alpha),
       line = vapply(d$colour[i], function(x) do.call(grDevices::rgb, c(as.list(grDevices::col2rgb(x)[, 1]), maxColorValue = 255)), ""),
       dash = as.integer(d$linetype[i] == "dashed"))
}
json <- vapply(names(themes), function(nm) {
  f <- cell_fills(themes[[nm]])
  sprintf('"%s": {"alpha": %s, "fill": [%s], "line": [%s], "dash": [%s]}', nm, f$alpha,
          paste0('"', f$fill, '"', collapse = ", "), paste0('"', f$line, '"', collapse = ", "), paste(f$dash, collapse = ", "))
}, "")
# Tile boxes: ggmosaic2's tile coordinates (0-1 in the panel), placed on the
# image by matching the outermost tiles to their pixels in the rendered frame.
tile_boxes <- function(p, png_file) {
  img <- png::readPNG(png_file)
  near <- function(col, tol) {
    k <- grDevices::col2rgb(col)[, 1] / 255
    img[, , 4] > 0.5 & abs(img[, , 1] - k[1]) < tol & abs(img[, , 2] - k[2]) < tol & abs(img[, , 3] - k[3]) < tol
  }
  ext <- function(m) { r <- which(rowSums(m) > 0); c <- which(colSums(m) > 0); c(min(c) - 1, max(c), min(r) - 1, max(r)) }
  fill <- ext(near(themes$light$tile, 0.01))                         # inside the outlines
  outer <- ext(near(themes$light$tile, 0.01) | near(themes$light$line, 0.05))  # to their outer edge
  # Tile edges run along the middle of the outlines; boxes reach their outer edge.
  mid <- (fill + outer) / 2; pad <- mean(abs(outer - fill)) / 2
  px <- mid[1:2]; py <- mid[3:4]
  d <- layer_data(p, 1)
  dx <- range(c(d$xmin, d$xmax)); dy <- range(c(d$ymin, d$ymax))
  fx <- function(x, s = 0) round((px[1] + (x - dx[1]) / diff(dx) * diff(px) + s * pad) / dim(img)[2], 4)
  fy <- function(y, s = 0) round((py[1] + (dy[2] - y) / diff(dy) * diff(py) + s * pad) / dim(img)[1], 4)
  two <- ".mosaic_x2" %in% names(d)
  hair <- match(if (two) d$.mosaic_x2 else d$.mosaic_x1, rownames(HE)) - 1
  eye <- if (two) match(d$.mosaic_x1, colnames(HE)) - 1 else rep(-1, nrow(d))
  paste0("[", paste(sprintf("[%s, %s, %s, %s, %d, %d]", fx(d$xmin, -1), fy(d$ymax, -1), fx(d$xmax, 1), fy(d$ymin, 1), hair, eye),
                    collapse = ", "), "]")
}
lt <- themes$light; ldir <- file.path(out, "light")
step_tiles <- c(tile_boxes(plot_hair(lt), file.path(ldir, "s0.png")),
                tile_boxes(plot_two(HE, lt), file.path(ldir, "s1.png")),
                tile_boxes(plot_two(E, lt, digits = 1), file.path(ldir, "s2.png")))
step_tiles <- c(step_tiles, step_tiles[2])   # step 3: the observed tiles, shaded

cols <- col_edges(file.path(out, "light", "s0.png"))
writeLines(paste0('{"cols": [', paste(cols, collapse = ", "), '], "tiles": [', paste(step_tiles, collapse = ", "), '], ',
                  paste(json, collapse = ", "), "}"),
           file.path(out, "mosaic.json"))

# PNG -> WebP (lossless keeps the flat colours and text crisp)
pngs <- list.files(out, "\\.png$", recursive = TRUE, full.names = TRUE)
for (f in pngs) {
  system2("cwebp", c("-quiet", "-lossless", "-z", "9", shQuote(f), "-o", shQuote(sub("png$", "webp", f))))
  file.remove(f)
}
cat(length(pngs), "frames written to", out, "\n")
