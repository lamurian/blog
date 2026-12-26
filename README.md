# blog

Source of Aly Lamuri's portfolio site, built with Hugo and deployed to
GitHub Pages.

## Build locally

[mise](https://mise.jdx.dev) installs the tools (Hugo extended and Go) at the
versions pinned in `mise.toml`, and runs the tasks:

```sh
mise trust && mise install   # once per clone
mise run dev                 # sync, then serve locally with live reload
mise run build               # sync, then build into public/
```

| Task | Does |
|---|---|
| `sync` | fetches external content and writes the generated files |
| `dev` | runs `sync`, then the local server |
| `build` | runs `sync`, then builds into `public/` |
| `test` | vets and tests the Go code |
| `check` | checks the site built in `public/` |

Extra arguments go to the command: `mise run dev --port 8080`.

## Dependencies

Renovate (`renovate.json`) updates the tools in `mise.toml`, the Go modules and
the workflow's actions. Minor and patch updates merge by themselves once the
`pages` workflow passes, which deploys the site; major updates wait for a
person. After changing a tool's version by hand, run `mise lock`.

The workflow pins each action by commit hash. Keep the version comment after the
hash (`# v7.0.1`): Renovate reads it and stops updating an action without one.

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
