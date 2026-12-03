packages <- c("blockmodeling", "dBlockmodeling", "kmBlock", "StochBlock")
output <- file.path("dist", "assets")
dir.create(output, recursive = TRUE, showWarnings = FALSE)

for (pkg in packages) {
  demo <- new.env()
  plot_file <- tempfile(fileext = ".pdf")
  grDevices::pdf(plot_file)
  tryCatch(source(file.path("examples", paste0(pkg, ".R")), local = demo),
           finally = grDevices::dev.off())
  unlink(plot_file)
  if (pkg == "dBlockmodeling") {
    stopifnot(is.finite(demo$fit$vaf), length(demo$fit$RP) == nrow(demo$nyt),
              length(demo$fit$CP) == ncol(demo$nyt))
  } else {
    stopifnot(length(blockmodeling::clu(demo$fit)) == nrow(demo$net))
    if (pkg == "StochBlock") {
      stopifnot(is.finite(demo$fit$ICL))
    }
    if (pkg == "kmBlock") {
      hero_network <- demo$net
    }
  }
  message(pkg, " quick start passed")
}

n <- nrow(hero_network)
grDevices::png(file.path(output, "example-network.png"), width = 576, height = 576,
               bg = "#edf4ef")
graphics::par(mar = rep(0, 4), xaxs = "i", yaxs = "i")
graphics::image(t(hero_network[n:1, ]), axes = FALSE, xlab = "", ylab = "",
                col = c("#edf4ef", "#23695d"), zlim = c(0, 1), useRaster = TRUE)
graphics::abline(h = 0.5, v = 0.5, col = "#87a89e", lwd = 2)
grDevices::dev.off()
