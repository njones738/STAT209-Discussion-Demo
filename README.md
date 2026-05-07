# STAT209-Discussion-Demo

Demo repo for a presentation given in STAT 209 — Spring Quarter 2026.

## Contents

- `Demo_script.R` — main demo script. Walks through creating, documenting, building, and installing the `somePackageName` package with `devtools` / `usethis`.
- `somePackageName/` — source directory for the demo R package built during the walkthrough.
- `somePackageName_0.0.0.9000.tar.gz` — pre-built source tarball of the package (for fallback / direct install).

## Running the Demo

Open and step through [`Demo_script.R`](./Demo_script.R) in RStudio (or your R environment of choice). Update the `fold_pth` variable near the top to match the location of this repo on your machine.

## Installing the Package

The demo builds and installs `somePackageName` from source as part of the walkthrough. If you'd rather skip the build steps — or if something fails mid-demo — you can install directly from the included tarball:

```r
install.packages(
  "somePackageName_0.0.0.9000.tar.gz",
  repos = NULL,
  type  = "source"
)
```

Run this from the repo directory, or pass the full path to the `.tar.gz` file.
