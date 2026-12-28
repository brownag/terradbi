# Contributing to terradbi

## Report an issue

Include a minimal R example, the expected and actual results, and `sessionInfo()`. For database or raster-driver issues, include the database engine, extension, and GDAL versions where relevant. Use synthetic data and omit credentials and connection strings containing secrets.

## Make a change

- Use terra's public R interfaces at the package boundary. Keep DBI drivers optional and avoid adding database dependencies to terra.
- Update roxygen documentation when changing the public API. Run `Rscript -e 'roxygen2::roxygenise()'` from the package root and review the generated help and namespace changes.
- Add a focused regression case when fixing behavior that existing tests do not cover. Use temporary files or databases; the PostGIS suites use mock DBI connections. If you also verify against a live database, record that separately.
- Use focused Conventional Commits that describe the change. Keep goal, plan, and wave numbers out of package commit messages.

## Validate locally

Install the dependencies in `DESCRIPTION`, including `RSQLite` and `duckdb` for their test coverage. The CI workflow lists the Linux system dependencies for the spatial libraries.

Build and check the source tarball from the package root:

```sh
R CMD build .
version="$(Rscript --vanilla -e 'cat(read.dcf("DESCRIPTION", fields = "Version"))')"
R CMD check --as-cran --no-manual "terradbi_${version}.tar.gz"
```

For a focused test while developing, install the checkout into an isolated library and run the relevant script in a fresh R process:

```sh
lib="$(mktemp -d)"
R CMD INSTALL -l "$lib" .
R_LIBS="$lib" Rscript --vanilla tests/validation-branches.R
```

### Run the live PostGIS checks

These opt-in checks need Docker, Bash, `timeout`, and a terra build with the
GDAL `PostGISRaster` driver. From the package root, install terradbi and
RPostgres into an isolated library and run:

```sh
lib="$(mktemp -d)"
R_LIBS="$lib" Rscript --vanilla -e 'install.packages("RPostgres", lib = Sys.getenv("R_LIBS"), repos = "https://cloud.r-project.org")'
R CMD INSTALL -l "$lib" .
R_LIBS="$lib" bash tools/run-postgis-live.sh
```

The runner uses a pinned PostGIS image, a dynamic loopback port, and synthetic
credentials. It prints the component versions and assertion results and
removes its container and anonymous volume on exit. The default package
checks do not run the live harness.

## Prepare a release

Update `Version` in `DESCRIPTION` and promote the development section in `NEWS.md` to the release version. Commit those changes together, then build and check from a clean Git export of that commit. Confirm `Status: OK` and verify that the expected test scripts ran before integrating the release.
