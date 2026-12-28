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
| `r-setup` | installs the R packages (once per clone, only to render) |
| `render` | runs the R code of the lecture chapters (only after changing one) |
| `covers` | draws the covers of the lecture courses (after `r-setup`) |
| `favicon` | converts `static/favicon.svg` to the other icon files (only after changing it) |
| `sync` | fetches external content and writes the generated files |
| `dev` | runs `sync`, then the local server |
| `build` | runs `sync`, then builds into `public/` |
| `test` | vets and tests the Go code |
| `check` | checks the site built in `public/` |

Extra arguments go to the command: `mise run dev --port 8080`.

## Lectures

A chapter is a directory in `content/lectures/<course>/`. You write two files;
the rest is generated and committed, so building the site needs neither R nor
Quarto.

| File | Is |
|---|---|
| `index.qmd` | the chapter: text and R code, written by hand |
| `slides.yaml` | its slides, written by hand |
| `index.md`, `figures/`, `chunks.json` | written by `mise run render`; do not edit |

After changing a chapter, the data or the settings (`_quarto.yml`, `quarto/`,
`renv.lock`), render and commit the result:

```sh
mise run render                                             # every chapter
mise run render content/lectures/biostatistics/intro          # one chapter
```

`mise run test` fails when a chapter was not rendered after such a change.

mise fetches R and Quarto for this task. Once per clone, and after `renv.lock`
changes, install the R packages:

```sh
mise run r-setup
```

mise pins the tools, renv the packages. The figures are drawn in Inter when it is
installed (`quarto/fonts.conf`); without it their text widths differ.

**Courses.** A course's `_index.md` holds what its pages and cards show: in
`params`, a `subtitle`, a `coverNote` under the picture if it shows simulated or outside
data, and `parts`, which groups the chapters in reading order and gives each the
`question` it answers and the `data` it uses. A new chapter must be added to
`parts`, or the build stops. `data` lists keys of `data/lectures/datasets.yaml`,
which names each data set and says whether it is real, simulated or invented; the
chapter page shows them under its title. What a chapter makes up itself is
written beside it as `simulated` or `invented`.

```yaml
params:
  subtitle: What can 303 patients tell us?
  parts:
    - title: Getting to know the patients
      chapters:
        - { dir: intro, question: What does a typical patient look like?, data: [heart] }
```

The covers, `assets/illustrations/<course>.svg`, are drawn, most from the data, by
`illustrations/covers.R` and committed: `mise run covers`.

**Chapters.** Data shared by the courses is in `content/lectures/data/`. A file that
only one course uses can go to `content/lectures/<course>/files/` instead: a change
there asks for a new render of that course, not of all. Write
numbers in sentences as inline R, so that they follow the data. Name a chunk that
the slides use: a figure with `#| label: fig-name`, anything else with
`#| chunk: name`. A figure needs `fig-cap` and `fig-alt`. Set a seed before anything random.

**Components.** The code of the chunks and what they printed fold away by
themselves, into one "R code" line at the end of each section. Fenced divs in
`index.qmd` make a walkthrough, a key number, a takeaway or a folded "Going
deeper" box. Their syntax, and when to use which, is in
[docs/lectures.md](docs/lectures.md#components).

**Slides.** Hugo turns `slides.yaml` into a deck at `slide/` under the chapter.
A mistake in the file stops the build and names the slide.

```yaml
subtitle: Shown on the title slide
slides:
  - layout: split          # statement, content (default), figure or split
    heading: The average lies
    body: |                # Markdown; "|" keeps the backslashes of \( \)
      Four of five patients are below \(\bar{x}\).
    steps: true            # show the list items one by one
    chunk: five            # a named chunk of index.qmd
    show: [code, output]   # code, output, figure (default)
    notes: |               # for the speaker; anyone can read them in the page source
      Ask who the mean describes.
```

Instead of `chunk`, a slide can take a drawn picture: `image` and `alt`. Numbers
typed in the text of a slide are not checked; compare them with the chapter.

In a deck, S opens the speaker notes. For a PDF, add `?print-pdf` to the address
and print from Chrome.

## Favicon

The icon is a braille cell, `⠔`: an asterisk in braille, and the shell's
wildcard. Its six dots stand for statistics, data science, interoperability,
architecture, psychology and philosophy.

Edit only `static/favicon.svg`. Then run `mise run favicon` and commit the three
icon files.

## Dependencies

Renovate (`renovate.json`) updates the tools in `mise.toml`, the Go modules and
the workflow's actions. Minor and patch updates merge by themselves once the
`pages` workflow passes, which deploys the site; major updates wait for a
person. After changing a tool's version by hand, run `mise lock`.

The workflow pins each action by commit hash. Keep the version comment after the
hash (`# v7.0.1`): Renovate reads it and stops updating an action without one.

Renovate does not see these; update them by hand:

- reveal.js, in `assets/reveal/`: copy `reveal.js`, `reveal.css`, `plugin/notes.js`
  and `LICENSE` from the npm package, and set `VERSION`.
- Quarto and R, in the `render` and `r-setup` tasks of `mise.toml`. Keep R at the
  version in `renv.lock`.
- ImageMagick and librsvg, in the `favicon` task of `mise.toml`.
- The R packages: `renv::update()`, then `renv::snapshot()`.

## Deploy

The `pages` workflow runs on every push to `master` and on every pull request.
It builds and checks the site; only a run on `master` deploys, never a pull
request.

The site does not rebuild by itself when the notes, CV or research change in
their own repositories. To rebuild, open Actions, choose "pages", then "Run
workflow", and keep the branch `master`. On another branch the run only builds
and checks.

## Documentation

- Writing lectures: reader, story, data, components and style: [docs/lectures.md](docs/lectures.md)
- References for the statistics course: [docs/statistics-references.md](docs/statistics-references.md)
- References for the data visualization course: [docs/dataviz-references.md](docs/dataviz-references.md)
- References for the health economics course: [docs/health-econ-references.md](docs/health-econ-references.md)
- References for the psychology course: [docs/stats-in-psych-references.md](docs/stats-in-psych-references.md)
- References for the community epidemiology course: [docs/comm-epid-references.md](docs/comm-epid-references.md)
- References for the course on health informatics: [docs/interoperability-references.md](docs/interoperability-references.md)
- References for the course on digital health: [docs/digital-health-references.md](docs/digital-health-references.md)
- References for the course on health systems: [docs/health-system-references.md](docs/health-system-references.md)
- References for the time series course: [docs/time-series-references.md](docs/time-series-references.md)
- References for the survival analysis course: [docs/survival-analysis-references.md](docs/survival-analysis-references.md)
- References for the causal inference course: [docs/causal-inference-references.md](docs/causal-inference-references.md)
- References for the Bayesian statistics course: [docs/bayesian-statistics-references.md](docs/bayesian-statistics-references.md)
- Specification: [docs/spec.md](docs/spec.md)
- Plan: [docs/plan.md](docs/plan.md)
