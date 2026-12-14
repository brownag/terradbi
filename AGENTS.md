# terradbi

`terradbi` is an R companion package for using DBI connections with terra's spatial API.

## Quick start

- Build from the package root: `R CMD build .`
- Check the source tarball: `R CMD check terradbi_<version>.tar.gz`
- Regenerate package documentation and namespace after changing roxygen directives: `Rscript -e 'roxygen2::roxygenise()'`

## Find things

- `DESCRIPTION`: package metadata and dependencies.
- `NAMESPACE`: generated imports, exports, and method registrations.
- `R/`: R methods and database adapters.
- [Design baseline](docs/terra-dbi-baseline.md): source proposals and trade-offs for the terra–DBI interface.

## Workflows

- Keep implementation commits in this repository. `planning/` is a separate Git repository ignored by the package repository; run planning Git commands with `git -C planning`.
- Use change-focused commit messages in this repository. Do not reference goal, plan, or wave numbers.

## Infrastructure

- Use terra's public R interfaces at the package boundary. Keep database drivers optional and avoid adding database dependencies to terra.

## References

- Use the `plan-wave` and `wave-orchestration` skills for planning and execution.
