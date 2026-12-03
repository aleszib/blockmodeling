# Build the documentation website

GitHub Actions rebuilds and publishes the [website](https://aleszib.github.io/blockmodeling/) after relevant changes on `main`.

To build the site locally, use a dedicated R library with `pkgdown` and the four packages' dependencies. You also need Pandoc, Python 3 and a toolchain for compiling R packages (Rtools on Windows). From this directory, run:

```sh
Rscript --vanilla build-reference.R ..
Rscript --vanilla check-examples.R
python build-portal.py ..
python -m http.server 8000 --bind 127.0.0.1 --directory dist
```

Open `http://127.0.0.1:8000/` to browse the site and use pkgdown search. The generated `dist/` directory is uploaded by Actions.
