# Blockmodeling R packages

This repository contains the source code and imported R-Forge history for
eight R packages. Each package has its own directory under `pkg/`.
The former project website is in [www/](www/).

## Install from GitHub

After the repository is published on GitHub, replace `OWNER` below with the
GitHub user or organization that owns it. If the hosted repository has a
different name, update `repo` accordingly. Each call installs the package
from the specified subdirectory.

Install [remotes](https://remotes.r-lib.org/reference/install_github.html)
once. The packages contain compiled code and require a toolchain for building
R packages from source. On Windows, install the
[Rtools version that matches your R installation](https://cran.r-project.org/bin/windows/Rtools/).
On macOS, see the [R development tools](https://cran.r-project.org/bin/macosx/tools/).

```r
install.packages("remotes")
repo <- "OWNER/blockmodeling"
```

### Main packages

Run only the calls for the packages you need. To use the version of
`blockmodeling` from this repository with `kmBlock` or `StochBlock`, install
`blockmodeling` first.

```r
remotes::install_github(repo, subdir = "pkg/blockmodeling")
remotes::install_github(repo, subdir = "pkg/dBlockmodeling")
remotes::install_github(repo, subdir = "pkg/kmBlock")
remotes::install_github(repo, subdir = "pkg/StochBlock")
```

### Historical and experimental packages

Use these packages when reproducing older work or working with experimental
code. They may require a compatible R and dependency setup. `kmBlockOld` and
`StochBlockTest` also depend on `blockmodeling`.

```r
remotes::install_github(repo, subdir = "pkg/blockmodelingOld")
remotes::install_github(repo, subdir = "pkg/blockmodelingVer036")
remotes::install_github(repo, subdir = "pkg/kmBlockOld")
remotes::install_github(repo, subdir = "pkg/StochBlockTest")
```

The calls use the GitHub repository's default branch. To install from a
specific branch, tag, or commit, pass it as `ref`.
