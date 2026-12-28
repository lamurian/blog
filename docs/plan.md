# Portfolio revamp: plan

Requirements live in `docs/spec.md`. This file says who builds what, in which
order, and how each piece is proven done.

- Default branch: `master`. Working branch: `revamp`.
- Domain: `https://aly.lamuri.my.id/` (decision 25)
- Pinned versions: Hugo extended 0.173.1, Go 1.27.5.

## Facts found in the sources (2026-12-25)

| Source | Fact | Effect on the plan |
|---|---|---|
| cognoscere | 1275 notes; none has a `publish` field | All 1275 are published as things stand |
| cognoscere | 3 `AGENTS.md` files share the slug `agents` | Slug collision rule (Decisions) |
| cognoscere | 6222 Markdown links, as `x.md` or `Resources/x.md`; 273 wikilinks; some targets do not exist | Resolve by file name; missing targets become plain text |
| cognoscere | 86 citation keys missing from `ref.bib` (185 uses) | Warnings in the sync summary |
| cognoscere | About 44 notes use `$` for math, about 141 only for currency | Sync converts math to `\(...\)`; `$` is never a Hugo delimiter |
| cognoscere | Third-party email addresses in 2 notes | Sync redacts every email address |
| cognoscere | 1168 tag spellings, with case variants (`indonesia`, `Indonesia`) | Slugify all tags |
| citizen-science | Tag `case-series-review-v0.1.1` and its PDF exist; author file holds an email | Used as configured |
| caddie | Locations are sometimes `N/A`; entries exist with and without blank lines | Parser and templates handle both |
| blog-content | 12 lecture pages, 19 slide decks; 7 sessions have a deck and no page | Stub pages (Decisions) |
| blog | Slide decks load their CSS, JS and figures from `index_files/` | Move those files, or the decks break |
| blog-content | `authors/` holds a personal email; `home/` is widgets of an older theme | Not carried into the new `content/` |

## Conventions

- `OUT` is a directory outside the repository.
- **FIXBUILD**: `hugo --gc --minify --panicOnWarning --config hugo.toml,testdata/fixture.toml -d $OUT`
- **VIEWPORT**: `node $TOOLS/viewport.mjs $OUT <url>...`, a script the
  orchestrator writes before wave 1 and keeps outside the repository. It loads
  each URL at 390px and 1280px with JavaScript off, saves screenshots, and exits
  non-zero if the page scrolls horizontally.
- **GO**: `go vet ./... && go test ./...`

## Contracts

These let templates and the sync tool be built in parallel. T03 turns them into
fixtures. A task that needs a change here stops and reports.

### Generated content

`content/notes/_index.md`, `content/research/_index.md`: `title` only. Intro
copy for generated sections comes from `params.sections.<name>.intro` in
`hugo.toml`.

`content/notes/<slug>.md`: YAML frontmatter, body with links resolved.

```yaml
title: string
description: string
date: 2026-06-02T23:54:46Z
tags: [slugified]
math: true                 # only when the note has math
params:
  kind: note
  author: pi               # omitted when absent
  editor: lam              # omitted when absent
  backlinks: [{title: string, slug: string}]                  # sorted by title
  references: [{key: string, text: string, url: string}]      # order of first use
```

Links to other notes are written as `/notes/<slug>/`; the link render hook adds
the base path. A citation renders as `[[n](#ref-<key>)]`; the template gives
reference `n` the id `ref-<key>`.

`content/research/<repo>/_index.md`: `title`, `layout: line`, and under `params`:
`kind: research-line`, `repo_url`, `question`, `in_preparation: [title]`.

`content/research/<repo>/<manuscript>.md`: the body is the abstract.

```yaml
title: string
date: 2026-12-03
tags: [slugified]
params:
  kind: research
  status: in review        # analysis | preprint | in review | published
  license: CC BY 4.0
  authors: [{name: string, affiliations: [string], roles: [string]}]  # roles only for Aly
  highlights: [string]     # omitted when absent
  reproduce: string        # omitted when not configured
  venue: string            # citation.container-title only
  doi: string
  repo_url: string
  tag_url: string
  pdf_url: string
  version: 0.1.1
```

`data/generated/`:

- `studies.json`: `[{repo, title, question, url, manuscripts: [{title, status, url}]}]`,
  `in preparation` entries have no `url`.
- `notes.json`: `{total, notes: [{title, slug, description, date, tags}]}`,
  newest first, published notes only. `total` counts published notes.
- `cv.json`: `{sections: [{id, title, entries: [{title, org, location, date, authors, venue, bullets: [string]}]}], text: string}`.
  `text` is the finished plain-text CV, at most 80 columns.

### Go packages

`internal/pipeline` (T02) defines:

```go
type Env struct {
    Config *config.Config
    Fetch  Fetcher            // Dir(ctx, repo, ref string, kind RefKind) (dir, sha string, err error)
                              // ref "HEAD" with RefBranchOK is the default branch
    Out    *Writer            // refuses paths outside the three output roots
    Warn   func(source, msg string)
    Info   func(source, msg string)   // counts; Run already reports repo, ref and commit
}
type Source interface { Name() string; Run(ctx context.Context, env *Env) error }
```

`cmd/sync/main.go` runs registered sources in name order. Each source adds itself
from its own file (`cmd/sync/studies.go`, `notes.go`, `cv.go`), and T05 supplies
the fetcher from `cmd/sync/fetch.go`, so `main.go` has one owner.

### Templates and CSS

- T01 supplies `baseof.html`, default `page.html` and `list.html`, the render
  hooks, and the partials `section.html` (label column plus content),
  `breadcrumb.html`, `tags.html`, `card.html`.
- `baseof.html` bundles `assets/css/{fonts,tokens,base,chroma}.css` and then every
  `assets/css/pages/*.css`. Each page task adds one file there and never edits
  shared CSS.
- Page scripts load through a `scripts` block, deferred.

## Tasks

| ID | Title | Wave | Owns | Depends on | Done when (short) |
|---|---|---|---|---|---|
| T00 | consolidate | 0 | whole repository except `docs/`; sole owner for the plan of `hugo.toml`, `.gitignore`, `.github/workflows/*`, `README.md` | none | no submodules or rendered output tracked; Hugo exits 0 with no deprecations |
| T01 | base-layout | 1 | `layouts/{baseof,page,list}.html`, `layouts/_markup/**`, `layouts/_partials/**`, `assets/css/*.css`, `assets/fonts/**`, `assets/katex/**` | T00 | strict build exits 0; viewport passes |
| T02 | sync-skeleton | 1 | `go.mod`, `go.sum`, `cmd/sync/main.go`, `cmd/sync/main_test.go`, `internal/config/**`, `internal/pipeline/**` | T00 | GO passes; `go run ./cmd/sync` exits 0 with no sources |
| T03 | fixtures | 1 | `testdata/**` | T00 | fixture site builds; JSON is valid |
| T04 | lecture-content | 1 | `content/lectures/**` | T00 | every old URL has an alias; no scripts left in lecture Markdown |
| T05 | source-fetch | 2 | `internal/fetch/**`, `cmd/sync/fetch.go` | T02 | GO passes; a branch name in a study is rejected |
| T06 | text-helpers | 2 | `internal/text/**` | T02 | GO passes; slug, frontmatter and redaction tables |
| T07 | citations | 2 | `internal/bib/**` | T02 | GO passes; parses the real `ref.bib` |
| T08 | math-convert | 2 | `internal/mathconv/**` | T02 | GO passes; currency untouched |
| T09 | home | 2 | `content/_index.md`, `layouts/index.html`, `assets/css/pages/home.css` | T01, T03 | nine sections in order; viewport passes |
| T10 | work | 2 | `content/work/**`, `layouts/work/**`, `assets/css/pages/work.css` | T01 | two case studies, seven sections each (six since decision 26; a third study since decision 27) |
| T11 | research-pages | 2 | `layouts/research/**`, `assets/css/pages/research.css` | T01, T03 | list, line and manuscript pages render |
| T12 | notes-pages | 2 | `layouts/notes/**`, `assets/css/pages/notes.css`, `assets/js/notes.js` | T01, T03 | index and note pages render; readable without JS |
| T13 | tag-pages | 2 | `layouts/tags/**`, `assets/css/pages/tags.css` | T01, T03 | tag pages grouped by kind |
| T14 | lecture-pages | 2 | `layouts/lectures/**`, `assets/css/pages/lectures.css` | T01, T04 | grouped by course; figures, math and slides links work |
| T15 | cv-pages | 2 | `content/cv/**`, `layouts/cv/**`, `assets/css/pages/cv.css` | T01, T03 | `/cv/` and `/cv.txt` built |
| T16 | sync-studies | 3 | `internal/studies/**`, `cmd/sync/studies.go` | T05, T06 | GO passes; output equals the fixtures |
| T17 | sync-notes | 3 | `internal/notes/**`, `cmd/sync/notes.go` | T05, T06, T07, T08 | GO passes; output equals the fixtures; unpublished text absent |
| T18 | sync-cv | 3 | `internal/cv/**`, `cmd/sync/cv.go` | T05, T06 | GO passes; output equals the fixtures; text within 80 columns |
| T19 | site-check | 3 | `internal/sitecheck/**` | T02 | GO passes; detects each planted fault |
| T20 | integration | 4 | `docs/checks.md` | all | every check in spec section 8 passes on real sources |

### Ownership check

Within every wave the globs above are disjoint. Shared files and their single
owner for the whole plan: `hugo.toml`, `.gitignore`, `.github/workflows/*` are
T00; `go.mod`, `go.sum` are T02; `layouts/baseof.html` and
`assets/css/tokens.css` are T01. Change requests go back to that owner as a
follow-up task. T00 runs alone, so its wide ownership overlaps nothing in its
wave. Checked by script on 2026-12-25: no overlaps, and every dependency is in an
earlier wave. Wave 2 has eleven tasks: at most four
subagents run at once, the rest wait.

## Task blocks

### T00 consolidate

- **Owns**: whole repository except `docs/`. **Depends on**: none.
- **Spec**: sections 3, 4 (paths), 7 (config).
- **Scope**:
  - Remove the three submodules; import `blog-content` at `976875e` with
    `git subtree add --prefix=content` and no squash.
  - Delete `content/home`, `content/authors`, `*.bak`, `netlify.toml`,
    `static/_redirects`, `static/talk`, `static/img`, `.Rprofile`, `index.Rmd`,
    the `blogdown/postref` shortcode, and the Netlify badge in `README.md`.
  - `content/note` becomes `content/lectures`. Figures used by a page move from
    `index_files/figure-html/` to `figures/` in its bundle; `src` values become
    `figures/<name>.png`.
  - Decks move to `static/lectures/<course>/<session>/slide/`. The files each
    deck references move from `index_files/` to `assets/`; its links follow.
  - Untrack rendered output and rewrite `.gitignore`, with generated paths
    anchored (`/content/notes/`, `/content/research/`, `/data/generated/`).
  - Write `hugo.toml`: existing `baseURL`; the `tags` taxonomy only; menu; raw
    HTML allowed; math passthrough for `\(..\)`, `\[..\]`, `$$..$$` and never a
    single `$`; class-based highlighting; `ignoreFiles` for `.Rmd`; sources and
    the study exactly as in spec section 7; `params.sections` intros; social
    links without email.
  - Write `.github/workflows/pages.yml`.
- **Done when**:
  - `test ! -e .gitmodules && test ! -e netlify.toml && git merge-base --is-ancestor 976875e HEAD` exits 0.
  - `git ls-files | grep -cE '(^|/)index_files/|^static/rmarkdown-libs/|^resources/|^public/|hugo_build.lock'` prints 0.
  - `grep -rl index_files content static` prints nothing.
  - A script lists every local `src`/`href` in `content/lectures` and in the 19
    decks; every target exists.
  - `hugo --gc --minify --logLevel info -d $OUT` exits 0; no line contains
    `deprecated`; the only `WARN` lines say no layout file was found.

### T01 base-layout

- **Owns**: `layouts/{baseof,page,list}.html`, `layouts/_markup/**`,
  `layouts/_partials/**`, `assets/css/*.css`, `assets/fonts/**`, `assets/katex/**`.
  **Depends on**: T00.
- **Spec**: sections 5, 8.
- **Scope**: tokens, self-hosted fonts with their licences, header prompt, nav,
  breadcrumb, footer, section partial, defaults, syntax colours. Link and image
  hooks route internal URLs through Hugo's URL functions. The passthrough hook
  renders math at build time; `baseof.html` loads KaTeX CSS only when `math: true`.
- **Done when**:
  - `hugo --gc --minify --panicOnWarning --baseURL https://example.org/blog/ -d $OUT/blog` exits 0.
  - `grep -rhoE '(href|src)="?/[^/][^" >]*' $OUT/blog --include=*.html | grep -v '/blog/' | grep -v '/slide/'` prints nothing.
  - No `<script>` and no third-party font or CSS URL in a non-slide page.
  - VIEWPORT passes for `/` and one lecture page; computed contrast of each text
    token on `paper` and `surface` is at least 4.5.

### T02 sync-skeleton

- **Owns**: `go.mod`, `go.sum`, `cmd/sync/main.go`, `cmd/sync/main_test.go`,
  `internal/config/**`, `internal/pipeline/**`. **Depends on**: T00.
- **Spec**: section 7 (intro, Config).
- **Scope**: module `github.com/lamurian/blog`; typed config from `hugo.toml` with
  clear errors for missing fields and for `version` together with `ref`; the
  pipeline contract; the writer, which clears and rewrites only the three output
  roots; the summary with warnings. Adds one TOML and one YAML library.
- **Done when**: GO passes, with tests for config errors, a refused path outside
  the roots (including `..` and symlinks) and byte-identical repeat output;
  `go run ./cmd/sync` exits 0 and reports zero sources.

### T03 fixtures

- **Owns**: `testdata/**`. **Depends on**: T00.
- **Spec**: section 7; the Contracts above.
- **Scope**: `testdata/sources/` holds small invented inputs (notes, `ref.bib`,
  `history/`, an OpenDraft repo with a released and a draft manuscript);
  `testdata/site/` holds the exact output expected from them; `testdata/fixture.toml`
  mounts that output. Includes one `publish: false` note containing
  `CANARY-UNPUBLISHED`, an email address, both link styles, a link to the
  unpublished note, an unknown citation, math beside currency, a colliding slug,
  and `N/A` locations. All people and studies are invented and marked as fixtures.
- **Done when**: `hugo --config hugo.toml,testdata/fixture.toml -d $OUT` exits 0;
  every `*.json` parses; `grep -r CANARY-UNPUBLISHED testdata/site` and
  `grep -rE '[^ ]+@[^ ]+\.[a-z]{2,}' testdata/site` print nothing.

### T04 lecture-content

- **Owns**: `content/lectures/**`. **Depends on**: T00.
- **Spec**: sections 3, 4, 6 (Lectures).
- **Scope**: frontmatter only keeps `title`, `description`, `date`, `weight`,
  `tags` (slugified), `math`, `slides`, `aliases`, `params.kind: lecture`.
  Unwrap math from backticks. Replace the interactive diagram in
  `03-hypothesis` with a static SVG drawn from its own source. Make absolute links
  to the old site relative. Add stub pages for the 7 sessions that only have a
  deck, titled from the deck, and a `neuro-ukrida` course page.
- **Done when**: with the build from T00, `/note/`, `/note/<course>/`,
  `/note/<course>/<session>/` and `/note/<course>/<session>/slide/` each exist as
  a redirect for all 3 courses and 19 sessions; `grep -rnE '<script|lamurian.rbind.io|^categories:' content/lectures --include='*.md'`
  prints nothing; no `` `\( `` or `` `$$ `` remains; lecture prose is otherwise
  unchanged (shown by `git diff --stat` and a prose diff).

### T05 source-fetch

- **Owns**: `internal/fetch/**`, `cmd/sync/fetch.go`. **Depends on**: T02.
- **Spec**: section 7 (Config, Studies 1).
- **Scope**: shallow git fetch into the user cache directory, no push URL, returns
  directory and commit. Study refs must be a tag or a 40-character SHA.
- **Done when**: GO passes using local temporary repositories: tag, SHA, branch
  allowed for notes and cv, branch rejected for studies, missing tag named in the
  error, second run reuses the cache.

### T06 text-helpers

- **Owns**: `internal/text/**`. **Depends on**: T02.
- **Spec**: section 7. **Scope**: slugify, frontmatter split and stable YAML
  output, email redaction to `[email removed]`, escaping of Hugo shortcode syntax.
- **Done when**: GO passes with table tests: `Citizen Science`, `llama.cpp`, `R`,
  accents; `[@key]`, `@scope/pkg` and `pkg@1.2.3` are not treated as emails.

### T07 citations

- **Owns**: `internal/bib/**`. **Depends on**: T02.
- **Spec**: section 7 (Notes, citations). **Scope**: parse BibTeX, resolve
  `[@a; @b]` outside code, format author, year, title, venue and DOI link, report
  unknown keys. Unknown keys stay as plain text.
- **Done when**: GO passes; `BIB=<cognoscere>/ref.bib go test ./internal/bib -run Real -v`
  reports 1266 or more parsed entries (or explains duplicates) and no braces or
  LaTeX commands in the formatted text.

### T08 math-convert

- **Owns**: `internal/mathconv/**`. **Depends on**: T02.
- **Spec**: sections 3 (KaTeX), 7. **Scope**: find real `$...$` math outside code,
  convert it to `\(...\)`, report whether a note has math, leave currency alone.
- **Done when**: GO passes with cases taken from real notes, including
  `$1.50 to $7 per dollar`, `$50,000/QALY`, `$\alpha$` and `$$...$$`.

### T09 home

- **Owns**: `content/_index.md`, `layouts/index.html`, `assets/css/pages/home.css`.
  **Depends on**: T01, T03.
- **Spec**: sections 1, 5, 6 (Home).
- **Done when**: FIXBUILD exits 0; the labels NAME, SYNOPSIS, DESCRIPTION, HISTORY,
  EXAMPLES, ENVIRONMENT, COMPATIBILITY, QUIRKS, SEE ALSO appear in that order; the
  `curl` host follows `--baseURL`; no copy is hard-coded in the template;
  VIEWPORT passes for `/`.

### T10 work

- **Owns**: `content/work/**`, `layouts/work/**`, `assets/css/pages/work.css`.
  **Depends on**: T01.
- **Spec**: section 6 (Work). **Sources**: READMEs of `konsulin-care/konsulin-app`,
  `konsulin-care/konsulin-api`, the `konsulin-care` profile, and `lamurian/caddie`.
- **Done when**: FIXBUILD exits 0; both pages show the seven sections in order;
  every figure under OUTCOMES is a `[PLACEHOLDER]`; the report maps each claim to a
  README line; VIEWPORT passes for `/work/` and both pages. Decision 26 later
  removed OUTCOMES.

### T11 research-pages

- **Owns**: `layouts/research/**`, `assets/css/pages/research.css`. **Depends on**: T01, T03.
- **Spec**: section 6 (Research).
- **Done when**: FIXBUILD exits 0; the manuscript page shows its sections in order
  with exactly one status marked current; HIGHLIGHTS and REPRODUCE disappear when
  absent; in-preparation titles are not links; VIEWPORT passes for the three page types.

### T12 notes-pages

- **Owns**: `layouts/notes/**`, `assets/css/pages/notes.css`, `assets/js/notes.js`.
  **Depends on**: T01, T03.
- **Spec**: section 6 (Notes). `/` focuses the filter box.
- **Done when**: FIXBUILD exits 0; the drafted/edited line appears only when both
  names exist; every backlink and `#ref-` target exists; with JavaScript off the
  filter box is hidden and tags and recent notes are readable; VIEWPORT passes for
  `/notes/` and a note.

### T13 tag-pages

- **Owns**: `layouts/tags/**`, `assets/css/pages/tags.css`. **Depends on**: T01, T03.
- **Spec**: sections 4, 6 (tags).
- **Done when**: FIXBUILD exits 0; a tag shared by two kinds shows one group per
  kind; VIEWPORT passes for `/tags/` and a tag.

### T14 lecture-pages

- **Owns**: `layouts/lectures/**`, `assets/css/pages/lectures.css`. **Depends on**: T01, T04.
- **Spec**: section 6 (Lectures).
- **Done when**: FIXBUILD exits 0; `/lectures/` lists 19 sessions under 3 courses in
  weight order; every figure and slides link resolves; math pages contain
  `class="katex"` and no raw `\(`; VIEWPORT passes for the list, a course and
  `10-cor` (wide tables scroll inside their own box).

### T15 cv-pages

- **Owns**: `content/cv/**`, `layouts/cv/**`, `assets/css/pages/cv.css`. **Depends on**: T01, T03.
- **Spec**: section 6 (CV).
- **Done when**: FIXBUILD exits 0; the seven sections appear in the spec's order;
  `$OUT/cv.txt` equals `text` in the fixture; `awk 'length>80'` on it prints
  nothing; `N/A` is not shown; VIEWPORT passes for `/cv/`.

### T16 sync-studies

- **Owns**: `internal/studies/**`, `cmd/sync/studies.go`. **Depends on**: T05, T06.
- **Spec**: section 7 (Studies).
- **Done when**: GO passes, including a byte comparison with `testdata/site` and
  tests for: missing `opendraft.yml` named in the error, `draft: true` rejected, no
  email in output, journal name absent, DOI plus container title gives "published".
  Against the real repo the citizen-science entry has 2 in-preparation titles.

### T17 sync-notes

- **Owns**: `internal/notes/**`, `cmd/sync/notes.go`. **Depends on**: T05, T06, T07, T08.
- **Spec**: section 7 (Notes).
- **Done when**: GO passes, including a byte comparison with `testdata/site`; tests
  prove the canary is absent and a link to it is plain text. Against the real repo:
  1275 notes minus those marked `publish: false`
  and those whose frontmatter is not valid YAML (2 today); two runs give no `diff -r`; no
  email address in `content/notes` or `data/generated`.

### T18 sync-cv

- **Owns**: `internal/cv/**`, `cmd/sync/cv.go`. **Depends on**: T05, T06.
- **Spec**: section 7 (CV) and caddie's `history/README.md`.
- **Done when**: GO passes, including a byte comparison with `testdata/site`;
  `**Lamuri A**` stays marked; `text` has no line over 80 columns (counted in
  characters); against the real repo the entry count equals the number of `###`
  headings in the seven files.

### T19 site-check

- **Owns**: `internal/sitecheck/**`. **Depends on**: T02.
- **Spec**: section 8. **Scope**: a test, skipped unless `SITE_DIR` is set, that
  checks a built site for broken internal links and anchors, email addresses
  outside hand-written `mailto:` links, links that escape `SITE_BASE`, and strings
  listed in `SITE_FORBID`.
- **Done when**: GO passes; unit tests with one planted fault per rule fail as expected.

### T20 integration

- **Owns**: `docs/checks.md` (the recorded results). **Depends on**: all.
- **Spec**: section 8. Defects become follow-up tasks for the owning task.
- **Done when**, on real sources, all exit 0:
  - GO; `go run ./cmd/sync` twice with identical output.
  - `hugo --gc --minify --panicOnWarning`, at the domain root and under `/blog/`.
  - `SITE_DIR=... SITE_BASE=... SITE_FORBID=... go test ./internal/sitecheck -count=1` for both builds.
  - VIEWPORT for one URL of each page type.
  - `git status --short` shows no generated file, and a clean clone builds.

## Decisions

Where the spec is silent, the simplest option was chosen.

1. **Slide decks** are kept as frozen HTML with their assets renamed from
   `index_files/` to `assets/`. They still need JavaScript, remark.js and MathJax
   from external hosts. Lecture pages themselves do not.
2. **Old deck URLs** (`/note/.../slide/`) redirect to the lecture page, which links
   to the deck. An alias can only point at a page.
3. **Deck-only sessions** (7) get a stub page: title, date, link to the deck.
4. **`static/talk/`** (about 223 MB, linked from no page) is removed from the tree and stays in
   git history. The spec gives it no place, and its decks need `index_files/`.
5. **Math** is rendered by Hugo at build time, so no KaTeX JavaScript is needed.
   Only KaTeX CSS and fonts load, on pages with `math: true`.
6. **Colliding note slugs** become `<directory>-<slug>`, for all colliding notes.
7. **Links to missing notes** become plain text, like links to unpublished ones.
8. **Emails in notes** become `[email removed]`, third parties included.
9. **In-preparation manuscripts** appear on the research line page and have no page.
10. **Tags** are lower-case slugs everywhere; old lecture `categories` are dropped.
11. **Raw HTML** is allowed in Markdown, because lecture tables need it. Notes are
    trusted because Aly owns the repository.
12. **Link and email checks** are a Go test, so the repository gains no other tool.
13. **RSS** stays off, as today.
14. **The Konsulin case study** uses the `konsulin-app`, `konsulin-api` and
    organisation profile READMEs; there is no `konsulin-care/konsulin` repository.
15. **`docs/mock/`** does not exist, so spec section 5 alone drives the design.
16. **The publish rule fails safe**: besides the boolean `false` the spec names, `no`
    and `off` keep a note private, and `Publish` in any capitals counts. A note
    without the field is published. A value that is not a clear yes or no, an empty
    one included, skips the note with a warning.
17. **Unpublished slugs** are also replaced inside code and plain text of published
    notes, whatever their capitals. A file name that a published note also has stays
    visible, and so do tags. Warnings never name an unpublished note.
18. **Exact transform rules** (slugs, links, citations, math, CV text) live in
    `testdata/README.md`; the fixtures beside it are the expected output.
19. **A study pinned by commit SHA** has no release, so it shows no PDF link.
20. **Notes with unreadable frontmatter** are skipped with a warning that names the
    file, because their `publish` flag cannot be read.
21. **External images and one video** in old lectures stay hotlinked, as they were.
22. **Code blocks marked `{r}` or `{python}`** become `r` and `python`, because Hugo
    cannot build the braces.
23. **Titles of unpublished notes** are removed as well, because the spec allows them
    nowhere in the site. A link label that is the note's title becomes
    `[unpublished note]`, and a title of two or more words is replaced wherever it
    stands, references included. A one-word title stays in running text, where it is
    an ordinary word. T17 also owns the notes rules and fixtures in `testdata/` for
    this change.
24. **Four changes after the final run**, approved by the user: a 404 page
    (`layouts/404.html`); the workflow runs `go vet`, `go test` and the site
    check, so a fault blocks the deployment; a CV date whose two ends are the
    same is shown once; and the home page's `curl` command has `-L`, because the
    plain address redirects. The `curl -L` differs from spec section 6 at the
    user's request.
25. **Manual run and new domain**, at the user's request: the workflow can be
    started by hand (`workflow_dispatch`), which deploys on `master` as a push
    does, so that changes in the source repositories can be published; and
    `baseURL` is `https://aly.lamuri.my.id/`. Spec sections 2 and 3 keep the old
    `baseURL`.
26. **Placeholders filled**: the owner filled in the 22 placeholders on
    2026-12-26. Neither case study has an Outcomes section, because no figures
    were given; this differs from spec section 6. The home page has no
    availability line.
27. **A third case study**, OpenDraft, added at the owner's request with copy
    they approved. It is listed between Konsulin and Caddie, and it has an
    Outcomes section; decision 26's "neither case study" refers to Konsulin and
    Caddie. Spec section 6 names two studies. The home page keeps its three
    cards.
28. **Lectures are rewritten**, at the owner's request, chapter by chapter. The
    neuroscience course is removed and its old addresses are gone. The other two
    courses follow one dataset, `content/lectures/data/heart.csv` (UCI Heart
    Disease, CC BY 4.0), from the first question to the last. For a rewritten
    chapter this replaces decisions 1, 2, 3 and 21: its text and figures come
    from `index.qmd` through Quarto and R, its deck from `slides.yaml` through
    Hugo and reveal.js, and nothing loads from another host. Results are
    committed, and a test fails when they are older than their sources. In that
    copy of the data `target` is reversed: all 303 rows match the original UCI
    file, where every `target` of 1 is a patient without heart disease.
29. **Every chapter is rebuilt**: ten of biostatistics and three of artificial
    intelligence. Four sessions are merged into others, and their old addresses
    redirect there: `07-par-meandiff-2` into `06-par-meandiff`,
    `09-nonpar-meandiff-2` into `08-nonpar-meandiff`, `11-lm` into `10-cor`, and
    `14-presenting` into `13-appraisal`. The frozen remark.js decks, the
    `slides` front matter param that linked them and their support in the site
    check are removed. This supersedes decisions 1 to 3; the old deck addresses
    still redirect to their chapters.
30. **A general course, and no numbers in names.** The artificial intelligence course
    was three sessions of a schedule made for one faculty. At the owner's request it
    is now a general course of eight chapters. It is titled "Artificial Intelligence",
    without "and Data Visualization", because one chapter in eight is on that. The
    courses move to `/lectures/artificial-intelligence/` and
    `/lectures/biostatistics/`, and chapter directories lose their numbers. Order
    comes from `weight` alone, in steps of 10. Chapter and deck addresses from before,
    including those in decisions 28 and 29, redirect to the chapters.
31. **A third course, on data visualization**, at the owner's request, in
    `content/lectures/dataviz/`: eight chapters on reporting data intuitively and
    transparently, with the same patients. The outline is in `docs/lectures.md`, the
    references in `docs/dataviz-references.md`. The chapter "Draw It Honestly" stays in
    the artificial intelligence course as a short primer, and the new course does not
    repeat its examples. All eight chapters are written; each links to the next.
32. **A course on statistics in psychology**, at the owner's request, in
    `content/lectures/stats-in-psych/`: sixteen practical chapters with the same patients
    and a psychologist; theory waits for a later course on statistics. The outline and the
    data are in `docs/lectures.md`, the references in `docs/stats-in-psych-references.md`.
    Only openly licensed or public domain questionnaire data are used. Seven R packages
    were added, so all chapters were rendered again; none changed.
33. **Lectures for readers without R**, at the owner's request. `/lectures/` shows the
    courses as cards, each with a picture, most drawn from its data (`mise run covers`). A
    course page lists its chapters as a path, in parts and with the question each one
    answers; that order and those questions live in the course's `_index.md`, and the
    build stops if a chapter is missing from it. Every chapter is rewritten in two
    layers: a main path of 1,500 to 2,000 words that needs no R or statistics, and
    folded "Going deeper" boxes with everything else. R stays the source of every number,
    but its code and printouts are folded into one "R code" line at the end of each
    section or box. Calculations are walked through in a "Work it out" box. Authors
    write these boxes as fenced divs, which `quarto/hugo.lua` turns into shortcodes. The
    rules are in `docs/lectures.md`. This replaces the rule that code is shown in the
    text. Text, figures and boxes share one column, wider than the 55 characters of
    the other sections. Addresses, data and results stay, except for the corrections
    named in the history of each chapter.
34. **Lecture dates**, at the owner's request: one Saturday a week in chapter order, from
    2022-03-05 (artificial intelligence), 2022-09-03 (data visualization), 2023-07-01
    (psychology) and 2024-07-06 (health economics). A course has the date of its first
    chapter. Biostatistics keeps its dates of 2020. Some chapters cite later sources.
35. **A course on community epidemiology**, at the owner's request, in
    `content/lectures/comm-epid/`: twenty-one chapters that leave the clinic for the
    villages of a simulated Indonesian district, from the basics to routine work. The
    outline and the data are in `docs/lectures.md`, the references in
    `docs/comm-epid-references.md`. Only openly licensed, public domain or simulated data
    are used: the Sicilian smoking ban (no licence found) and the Indonesian DHS (terms
    unclear) were left out. Data files are shared by all chapters, so all were rendered
    again; none changed. Dates: Saturdays from 2025-01-04.
36. **A course on statistics**, at the owner's request, in `content/lectures/statistics/`:
    twenty-two chapters from sampling variation to an analysis plan, second in order. It
    explains why methods work and when they break, and the other courses link to it. Time
    series, survival, causal inference and Bayesian analysis are overviews. The outline and
    the data are in `docs/lectures.md`, the references in `docs/statistics-references.md`.
    Three data files were added and no R package. Dates: Saturdays from 2020-10-31 to
    2021-03-27.
37. **Four courses that go on from it**, at the owner's request: `time-series`,
    `survival`, `causal` and `bayes`, fourteen chapters each, last in order. The statistics
    course keeps its four overviews, which now link to them. Counterfactual analysis is in
    `causal`; the version that forecasts a series past an event is in `time-series`
    (`intervention`, `excess`). The outlines and the data are in `docs/lectures.md`, the
    references in four files beside it. Eight data files were added, one of them simulated,
    and the packages `brms`, `rstan` and `loo`, so all chapters were rendered again. Dates:
    Saturdays, 2021-04-03 to 07-03, 2021-09-04 to 12-04, 2022-04-30 to 07-30, and 2022-09-17
    to 12-17; the last shares six Saturdays with data visualization.
38. **A course on health informatics and interoperability**, at the owner's request, in
    `content/lectures/interoperability/`: twenty-four chapters from what a bare number means
    to a record that another hospital can read. It was the last course (see 39), after Bayesian
    statistics, whose final page hands over to it. The
    outline and the data are in `docs/lectures.md`, the references in
    `docs/interoperability-references.md`. Its six files are in its own directory `files/`,
    on which only its chapters depend, so no other chapter had to be rendered again. The
    MIMIC-IV FHIR demo was left out (share-alike licence, large). `jsonlite` was already in
    `renv.lock`. Dates: every second Saturday from 2023-01-14 to 2023-12-02.
39. **A course on digital health systems and infrastructure**, at the owner's request, in
    `content/lectures/digital-health/`: twenty-four chapters from what digital health is to a plan
    for a province, with the European Health Data Space. It is the last course; the farewell
    to all courses moved to it from `interoperability/practice`. The outline and the data are in
    `docs/lectures.md`, the references in `docs/digital-health-references.md`. Its twelve files are
    in its own directory `files/`, so no other chapter had to be rendered again. Left out: the Global
    Digital Health Monitor (its export held four countries) and a World Bank file on Kenyan
    facilities (travel times, not equipment). Dates: Saturdays from 2024-01-06 to 04-27; from
    `borders` on 2025-06-07 to 07-12, after the regulation was published; the last chapter 2026-12-28.
40. **A course on health systems and policy analysis**, at the owner's request, in
    `content/lectures/health-system/`: twenty-two chapters from what a health system is to a vote on one
    policy, with system dynamics, discrete-event simulation, microsimulation and an agent-based model. It is
    the last course; the farewell to all courses moved to it from `digital-health/practice`. The outline and
    the data are in `docs/lectures.md`, the references in `docs/health-system-references.md`. Its files are in
    its own directory `files/`, so no other chapter had to be rendered again; no R package was added. Left out:
    WHO's index of service coverage (its terms of use are narrower than an open licence). Dates: Saturdays
    from 2024-05-04 to 06-29 and from 2024-10-12 to 2025-01-04, so that it pauses for health economics; the last
    shares its Saturday with the first of community epidemiology.
40. **The home page gets shape**, at the owner's request. Dimming the inactive sections
    was rejected for its contrast (body text 3.0:1). Instead: one opening block, ruled
    sections with sticky labels, HISTORY as a numbered path, EXAMPLES as three cards with
    ASCII covers (Konsulin, OpenDraft, research; Notes stays in the navigation),
    COMPATIBILITY as two cards without repeats, and QUIRKS as the owner's own, written
    as flags. No JavaScript was added.

## Risks

- `actions/configure-pages` fails until the Pages source is set to GitHub Actions,
  so the first workflow run needs that manual step.
- Importing `blog-content` with history carries old commits that contain a personal
  Gmail address. That repository and the current `config.toml` already expose it.
