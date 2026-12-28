# terradbi agent guide

## Quick start

- Use [CONTRIBUTING.md](CONTRIBUTING.md) for documentation generation, validation commands, and release gates.
- Use [README.md](README.md) for supported operations and user examples.

## Find things

- `R/`: terra method definitions and database adapters. Start at the method-named file and follow its backend dispatch.
- `R/dbi-helpers.R`: shared connection, layer, CRS, and serialization helpers.
- `DESCRIPTION`: package metadata and dependency declarations.
- `NAMESPACE` and `man/`: generated registrations and help.
- `tests/`: standalone scripts named by feature or backend.
- `.github/workflows/R-CMD-check.yaml`: CI configuration.

## Workflows

- Keep package changes in this repository. `planning/` is a separate Git repository ignored by the package repository; run planning Git commands with `git -C planning`.
- Use the `plan-wave` and `wave-orchestration` skills for planning and execution.

## References

- [Design baseline](docs/terra-dbi-baseline.md): source proposals and trade-offs for the terra–DBI interface.
