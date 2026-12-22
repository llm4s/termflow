# Contributing

## Prereqs

- JDK 21+
- sbt

## Common commands

- Format: `sbt scalafmtAll`
- CI-equivalent local check: `sbt ciCheck`
- Scalafix rewrite: `sbt scalafixAll`
- Tests: `sbt test`
- Library coverage report: `sbt coverageLib`
- Pre-PR gate (format, scalafix, tests, coverage, sample smoke): `sbt prePR`
- Publish locally (for integration testing): `sbt publishLocal`

## Docs site

The pages in `docs/` are built with [mdBook](https://rust-lang.github.io/mdBook/)
0.5.x (`brew install mdbook` on macOS). To preview them without the link check:

```bash
MDBOOK_OUTPUT='{"html":{}}' mdbook serve --open
```

A plain `mdbook build` also checks links between pages, and needs
[`mdbook-linkcheck2`](https://github.com/marxin/mdbook-linkcheck2) on your `PATH`.
It has no macOS download, but the `Docs site` workflow runs it on every pull
request that changes `docs/`. The versions CI uses are in `.github/workflows/docs.yml`.

It does not report links to missing sections (`#anchors`). A script does, also in
the workflow; to run it on your machine (Python 3):

```bash
MDBOOK_OUTPUT='{"html":{}}' mdbook build
./scripts/check_docs_anchors.py book
```

## Scala 3 Style

- Use `enum` for closed sets of variants.
- Use `given` / `using` for context parameters.
- Use `extension` methods instead of implicit classes.
- Do not add implicit conversions; prefer explicit `Tui` construction (for example, `model.tui`).
