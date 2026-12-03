# Blockmodeling R packages

This repository contains the source code and imported R-Forge history for
eight R packages. Each package has its own directory under `pkg/`.
See the [project website](https://aleszib.github.io/blockmodeling/) for package documentation and quick starts.

## Install from GitHub

Run the commands below to install packages from this GitHub repository.

Install [remotes](https://remotes.r-lib.org/reference/install_github.html)
once. The packages contain compiled code and require a toolchain for building
R packages from source. On Windows, install the
[Rtools version that matches your R installation](https://cran.r-project.org/bin/windows/Rtools/).
On macOS, see the [R development tools](https://cran.r-project.org/bin/macosx/tools/).
On Debian or Ubuntu, building `kmBlock` or `StochBlock` and their dependencies
from source also requires the BLAS and LAPACK development libraries
(`libblas-dev` and `liblapack-dev`).

```r
install.packages("remotes")
repo <- "aleszib/blockmodeling"
```

### Main packages

Run only the calls for the packages you need. To use the version of
`blockmodeling` from this repository with `kmBlock` or `StochBlock`, install
`blockmodeling` first.

```r
remotes::install_github(repo, subdir = "pkg/blockmodeling")
remotes::install_github(repo, subdir = "pkg/dBlockmodeling", force = TRUE)
remotes::install_github(repo, subdir = "pkg/kmBlock", force = TRUE)
remotes::install_github(repo, subdir = "pkg/StochBlock", force = TRUE)
```

Keep `force = TRUE` for the packages in the last three calls. When
`blockmodeling` is already installed from the same commit, `remotes` can
skip those calls because the repository and the `blockmodeling` package
have the same name.

The calls use the GitHub repository's default branch. To install from a
specific branch, tag, or commit, pass it as `ref`.
