# Release checklist

Use this list to reproduce a local source release. Publishing to GitHub
and submitting to CRAN are separate maintainer actions.

## 1. Review the source

- Confirm the package name, version, authors, maintainer email, license,
  dependencies and supported R versions in `DESCRIPTION`.
- Review `NEWS.md`, the exported functions in `NAMESPACE` and every example.
  Check the [CRAN policies](https://cran.r-project.org/web/packages/policies.html)
  and the current [Writing R Extensions](https://cran.r-project.org/doc/manuals/r-release/R-exts.html).
- Use a clean checkout and a local development library. The repository
  includes source only. Never commit compiler states or machine addresses.
- Confirm new experiments include a reproducible script and a reference
  computation. Record the machine and R version with fresh measurements.

## 2. Run the tests

Follow [the contributor guide](CONTRIBUTING.md) to install the checkout,
run the comparison suite and exercise the native library fixture.
Include a current Windows, Linux and macOS installation with working
Rtinycc support. Check the oldest supported R and R-devel too. The
workflow under `.github/workflows/` can run this matrix when hosted.

Test save and restore in different R processes. For a cross-platform
test, run the first command on the writer and the second on the reader
with a copy of the same file. Only load an RDS from a trusted source.

```sh
Rscript --vanilla tools/dev/check-session.R --write programs.rds
Rscript --vanilla tools/dev/check-session.R --read programs.rds
```

Run [benchmarks](benchmarks/README.md) on an idle host. After both
platforms have supplied their summary and trial CSVs, use
`Rscript --vanilla tools/dev/update-timings.R` to check the ratios and
refresh the tables. Regenerate and review the documentation.

```sh
Rscript --vanilla tools/dev/render-docs.R
Rscript --vanilla tools/dev/check-readme.R
Rscript --vanilla tools/dev/check-links.R
Rscript --vanilla tools/dev/handbook.R
```

## 3. Check one source archive

From the repository root, build once. Use that same tarball on every
test host, with a different check directory on each. Replace the version
in the following commands when making a later release.

```sh
R CMD build .
R CMD check --as-cran r2tinycc_0.1.0.tar.gz
R CMD INSTALL r2tinycc_0.1.0.tar.gz
Rscript --vanilla tools/dev/check-installed.R
```

- Inspect the archive with `utils::untar("r2tinycc_0.1.0.tar.gz", list = TRUE)`.
  It should contain the R files, runtime headers, examples, help, comparison
  suite and rendered vignettes. Repository-only materials are excluded by
  `.Rbuildignore`.
- The installed package test checks all six vignettes, five scripts and
  UTF-8 input from a directory containing spaces. In a clean session run
  `library(r2tinycc)`, `example(compile_r)` and
  `browseVignettes("r2tinycc")`. Verify the PDF from the check directory.
- Resolve errors and warnings and account for every note. Record the
  actual results in `cran-comments.md` and [validation](docs/validation.md).
  The initial submission note is expected for a new package.
- Inspect `git diff --check` and `git status --short`. Verify that every
  intended file is tracked before preparing a local release revision.

## 4. Prepare the handoff

The package source tarball is the input for R installation and CRAN
review. A repository ZIP is useful for GitHub or development and includes
the guides and maintenance scripts. Create the latter from the reviewed
revision.

```sh
git archive --format=zip --prefix=r2tinycc/ -o r2tinycc-source.zip HEAD
```

Provide the handbook, reference PDF and checksums alongside the archives.
Review the local report before submitting. If the project is published,
add the real public repository URL and issue tracker to `DESCRIPTION` and
repeat the source checks. Keep release tags and submission records aligned
with the exact reviewed revision.
