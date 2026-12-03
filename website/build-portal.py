"""Render the shared portal from the package sources and tested examples."""

import argparse
from html import escape
from pathlib import Path
import re
import shutil


PACKAGES = {
    "blockmodeling": (
        "Generalized and classical blockmodeling",
        "Fit blockmodels to valued networks, including multirelational and multilevel networks. Compute equivalence measures and plot partitioned matrices.",
        "A small weighted network",
        "Fit a homogeneity blockmodel to simulated values. The example returns cluster assignments and plots the matrix ordered by the estimated groups.",
        "optRandomParC",
        "https://doi.org/10.1016/j.socnet.2006.04.002",
    ),
    "dBlockmodeling": (
        "Deterministic methods for signed and two-mode networks",
        "Use specialized procedures for networks with positive and negative ties, and for binary or valued one-mode and two-mode data.",
        "A two-mode network",
        "Use the package’s Turning Point Project data. The model partitions rows and columns separately and reports variance accounted for.",
        "tmklm",
        "https://doi.org/10.1111/bmsp.12192",
    ),
    "kmBlock": (
        "K-means-like blockmodeling",
        "Group nodes in one-mode or linked networks using a k-means-like criterion. For linked networks, specify the size and the number of clusters of each node set.",
        "A binary network",
        "Fit a two-group model to the simulated adjacency matrix shown above. For linked data, see the second example in the function reference.",
        "kmBlockORPC",
        "https://doi.org/10.1016/j.socnet.2019.10.006",
    ),
    "StochBlock": (
        "Stochastic blockmodeling",
        "Fit a probabilistic blockmodel to one-mode or linked networks with classification expectation maximization (CEM).",
        "A probabilistic model for binary ties",
        "Fit the same simulated network using a stochastic model. Inspect the estimated partition and integrated classification likelihood (ICL).",
        "stochBlockORP",
        "https://doi.org/10.1016/j.socnet.2022.02.001",
    ),
}


def package_card(package, version, subtitle, description):
    sparse_link = ('\n        <li><a href="https://www.dlib.si/details/URN%3ANBN%3ASI%3Adoc-OU7NSTWS">Sparse networks paper</a></li>'
                   if package == "blockmodeling" else "")
    return f'''<article class="card">
      <div class="card-header"><h3>{package}</h3><span class="version">v{escape(version)}</span></div>
      <p><strong>{escape(subtitle)}</strong><br>{escape(description)}</p>
      <ul class="card-links">
        <li><a href="pkg/{package}/reference/index.html" aria-label="{package} reference">Reference</a></li>
        <li><a href="#example-{package}" aria-label="{package} example">Example</a></li>
        <li><a href="https://cran.r-project.org/package={package}" aria-label="{package} on CRAN">CRAN</a></li>{sparse_link}
      </ul>
    </article>'''


def example_card(package, title, description, function, paper, code):
    opened = " open" if package == "blockmodeling" else ""
    reference = f"pkg/{package}/reference/{function}.html"
    return f'''<details class="example" id="example-{package}"{opened}>
      <summary>{package} · {escape(title)}</summary>
      <p>{escape(description)}</p>
      <pre tabindex="0" aria-label="{package} R example"><code>{escape(code.rstrip())}</code></pre>
      <ul class="card-links">
        <li><a href="examples/{package}.R" download>Download R script</a></li>
        <li><a href="{reference}"><code>{function}()</code> help</a></li>
        <li><a href="{paper}">Methods paper</a></li>
        <li><a href="pkg/{package}/authors.html#citation">Citation</a></li>
        <li><a href="https://github.com/aleszib/blockmodeling/blob/main/pkg/{package}/CHANGES">Changes</a></li>
      </ul>
    </details>'''


def build(repo, root):
    readme = (repo / "README.md").read_text(encoding="utf-8")
    r_blocks = re.findall(r"^\x60\x60\x60r\n(.*?)^\x60\x60\x60$", readme, flags=re.S | re.M)
    install_blocks = [block.rstrip() for block in r_blocks if 'install.packages("remotes")' in block
                      or "remotes::install_github(" in block]
    if len(install_blocks) != 2:
        raise ValueError("Expected the two GitHub installation code blocks in README.md")

    output = root / "dist"
    (output / "examples").mkdir(parents=True, exist_ok=True)
    shutil.copytree(root / "site" / "assets", output / "assets", dirs_exist_ok=True)
    cards, examples = [], []
    for name, (subtitle, description, title, guide, function, paper) in PACKAGES.items():
        metadata = (repo / "pkg" / name / "DESCRIPTION").read_text(encoding="utf-8")
        version = re.search(r"^Version:\s*(\S+)", metadata, re.M).group(1)
        cards.append(package_card(name, version, subtitle, description))
        script = root / "examples" / f"{name}.R"
        shutil.copyfile(script, output / "examples" / script.name)
        examples.append(example_card(name, title, guide, function, paper, script.read_text(encoding="utf-8")))

    page = (root / "site" / "index.html").read_text(encoding="utf-8")
    for token, value in {"PACKAGES": "\n".join(cards), "EXAMPLES": "\n".join(examples),
                         "INSTALL": escape("\n\n".join(install_blocks))}.items():
        page = page.replace("{{" + token + "}}", value)
    (output / "index.html").write_text(page, encoding="utf-8", newline="\n")


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("repo", type=Path, help="path to the blockmodeling-github checkout")
    build(parser.parse_args().repo, Path(__file__).resolve().parent)
