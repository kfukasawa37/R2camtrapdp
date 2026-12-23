# Contributing to R2camtrapdp

Thank you for your interest in R2camtrapdp! Bug reports, questions,
documentation fixes and code contributions are all welcome.

## Reporting bugs and requesting features

Please open an issue at <https://github.com/kfukasawa37/R2camtrapdp/issues>.

For bug reports, it helps a lot if you include:

- a minimal reproducible example (ideally made with the
  [reprex](https://reprex.tidyverse.org/) package), using a small or
  synthetic dataset rather than your full data;
- the Camtrap DP version you are targeting (e.g. `"1.0.2"`), and whether you
  use the camera-trap or bioacoustics schema variant;
- the error message or validation output;
- the output of `sessionInfo()` (and your Python / `frictionless` version if
  the problem involves `validate_frictionless()`).

Please check existing issues first to avoid duplicates.

## Getting help

If you have a question about how to use the package, please open an issue
as well. Questions in English or Japanese are both fine.
Before asking, you may find answers in the README and the package vignettes
(`browseVignettes("R2camtrapdp")`).

## Contributing code or documentation

Small fixes such as typos can be submitted directly as a pull request.
For larger changes, please open an issue first so that we can discuss the
approach before you invest time in it.

1. Fork the repository and create a branch from `main`.
2. Install the development dependencies:
   `devtools::install_dev_deps()`.
3. Make your changes.
   - Documentation is generated with roxygen2: edit the `#'` comments in
     `R/`, then run `devtools::document()`. Do not edit files in `man/` by
     hand.
   - Add or update tests in `tests/testthat/` for any change in behaviour.
   - Add a short entry describing user-visible changes to the top of
     `NEWS.md`.
4. Run `devtools::check()` and make sure it finishes without errors or
   warnings.
5. Open a pull request against `main` and describe what you changed and
   why, referring to the related issue if there is one.

The maintainers will review the pull request and may suggest changes.
By contributing, you agree that your contribution will be licensed under
the MIT license of this package.
