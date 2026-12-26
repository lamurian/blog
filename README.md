# blog

Source of Aly Lamuri's portfolio site, built with Hugo (extended, 0.173.1) and
deployed to GitHub Pages.

## Build locally

```sh
go run ./cmd/sync   # fetch external content and write the generated files
hugo server
```

## Deploy

The `pages` workflow runs on every push to `master` and on every pull request.
It builds and checks the site; only a run on `master` deploys, never a pull
request.

The site does not rebuild by itself when the notes, CV or research change in
their own repositories. To rebuild, open Actions, choose "pages", then "Run
workflow", and keep the branch `master`. On another branch the run only builds
and checks.

## Documentation

- Specification: [docs/spec.md](docs/spec.md)
- Plan: [docs/plan.md](docs/plan.md)
