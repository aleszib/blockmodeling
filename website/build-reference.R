options(warn = 1)
args <- commandArgs(trailingOnly = TRUE)
if (length(args) != 1L) {
  stop("Usage: Rscript build-reference.R <path to blockmodeling-github>")
}
repo <- normalizePath(args[[1]], winslash = "/", mustWork = TRUE)
packages <- c("blockmodeling", "dBlockmodeling", "kmBlock", "StochBlock")
dist <- fs::dir_create("dist")
scratch <- fs::dir_create(tempfile("blockmodeling-docs-"))

for (pkg in packages) {
  message("Building pkgdown documentation for ", pkg)
  source <- file.path(repo, "pkg", pkg)
  stage <- fs::dir_copy(source, file.path(scratch, pkg))
  if (pkg == "blockmodeling") {
    # pkgdown expects one textVersion per entry. Work on the staging copy only.
    citation_file <- file.path(stage, "inst", "CITATION")
    lines <- readLines(citation_file, encoding = "UTF-8")
    lines <- sub("textVersion= paste(autText,",
                 'textVersion= paste(paste(autText, collapse = "; "),',
                 lines, fixed = TRUE)
    writeLines(lines, citation_file, useBytes = TRUE)
  }
  description <- read.dcf(file.path(stage, "DESCRIPTION"))
  origin <- "https://github.com/aleszib/blockmodeling/"
  override <- list(
    destination = "docs",
    template = list(bootstrap = 5, bslib = list("primary" = "#164d4c")),
    navbar = list(
      structure = list(left = c("portal", "reference"), right = c("search", "github")),
      components = list(
        portal = list(text = "All packages", href = "../../index.html"),
        github = list(text = "Source", href = paste0(origin, "tree/main/pkg/", pkg))
      )
    ),
    repo = list(url = list(
      home = paste0(origin, "tree/main/pkg/", pkg),
      source = paste0(origin, "blob/main/pkg/", pkg, "/"),
      issue = paste0(origin, "issues/"),
      user = "https://github.com/"
    ))
  )
  base_url <- Sys.getenv("PAGES_BASE_URL")
  if (nzchar(base_url)) {
    override$url <- paste0(sub("/+$", "", base_url), "/pkg/", pkg, "/")
  }
  status <- system2(file.path(R.home("bin"), "R"),
                    c("CMD", "INSTALL", "-l", shQuote(.libPaths()[1]), shQuote(stage)),
                    stdout = FALSE)
  if (status != 0L) stop("Could not install local package ", pkg)
  stopifnot(identical(as.character(packageVersion(pkg)), unname(description[1, "Version"])))
  pkgdown::build_site(stage, examples = FALSE, install = FALSE,
                     new_process = FALSE, preview = FALSE, override = override)
  fs::dir_create(file.path(dist, "pkg"))
  fs::dir_copy(file.path(stage, "docs"), file.path(dist, "pkg", pkg), overwrite = TRUE)
}
