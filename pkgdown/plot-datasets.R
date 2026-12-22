# Run from the package root with Rscript --vanilla pkgdown/plot-datasets.R
pkgload::load_all()

plot_datasets <- function() {
  ragg::agg_png(
    "man/figures/README-datasets.png",
    width = 1800,
    height = 1140,
    res = 180,
    background = "#F7F9FC"
  )
  on.exit(dev.off())
  par(mfrow = c(2, 3), mar = c(0.6, 0.8, 2.2, 0.8), oma = rep(0.5, 4), cex = 1)

  panel <- function(df, title, xy = 1:2, size = 0.8) {
    plot(
      df[[xy[1]]],
      df[[xy[2]]],
      col = df$color,
      pch = 16,
      cex = size,
      asp = 1,
      axes = FALSE,
      ann = FALSE
    )
    mtext(title, side = 3, line = 0.3, font = 2, cex = 1.8, col = "#172D44")
  }

  set.seed(42)
  panel(grid_data(11), "Grid", size = 1.05)
  panel(helix(300), "Helix")
  panel(subset_clusters_data(160, big_sdev = 5), "Clusters")
  panel(swiss_roll(450), "Swiss roll")
  panel(s_curve(550, noise = 0.055), "S-curve", xy = c(1, 3), size = 0.55)
  panel(trefoil_data(180), "Trefoil")
}

plot_datasets()
