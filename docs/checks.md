# Checks

Spec section 8, run on the real sources on 2026-12-25 (UTC). Versions: Hugo
0.173.1 extended and Go 1.27.5, both as pinned in `.github/workflows/pages.yml`.

`$OUT` is a new directory outside the repository, `$SITE` a build inside it,
`$TOOLS` the directory of the viewport and sweep scripts; both are kept outside
the repository.

## Sources

| Source | Ref | Commit |
|---|---|---|
| cognoscere | master | `eb5104c` |
| caddie | main | `07210e4` |
| citizen-science | case-series-review-v0.1.1 | `0b9e2fc` |
| citizen-science | default branch (titles in preparation) | `044df7c` |

## Results

| Check | Result |
|---|---|
| `go vet ./... && go test -count=1 ./...` | pass, 11 packages |
| `go run ./cmd/sync`, then `go run ./cmd/sync -root $OUT/root -cache $OUT/cache` | both exit 0; same summary; `diff -r` of the three output roots is empty, 1280 files |
| `hugo --gc --minify --panicOnWarning -d $OUT/site` | exit 0; 2476 pages, 42 aliases, 2822 files |
| the same with `--baseURL https://blog.test/blog/ -d $OUT/siteblog` | exit 0; same counts |
| `SITE_DIR=$SITE SITE_BASE=$BASE SITE_FORBID=$OUT/forbid.txt go test ./internal/sitecheck -count=1` | pass for `/` and `/blog/`: no broken link, address or forbidden string |
| `node $TOOLS/viewport.mjs $SITE <urls>`, `BASE=/blog` for the second build | pass: 17 URLs at 390px and 1280px, both builds |
| `node $TOOLS/sweep.mjs $SITE`, `BASE=/blog` for the second build | pass for both builds: 2474 pages at 390px and 1280px, 0 wider than the window (42 redirects and 19 slide decks left out) |
| `mailto:` links in the built sites | none |
| `git status --short` after sync and builds | empty |
| clean `git clone`, sync, build | exit 0, output identical to `$OUT/site` |

`forbid.txt` holds the file names and titles of the 2 skipped notes, because no
real note is marked private today.

## Later changes

The four changes of decision 24 in `docs/plan.md`, checked on 2026-12-25 (UTC)
with the same versions and source commits. The sweep, the private notes pass,
the two-root sync and the clean clone above were run before these changes.

| Check | Result |
|---|---|
| `gofmt -l .` | empty |
| `go vet ./... && go test -count=1 ./...` | pass, 11 packages |
| `go run ./cmd/sync` | exit 0; 46 CV entries |
| `cv.txt` before and after | 4 lines differ, all repeated years (`2016`, `2011`, `2008`, `2005`); longest line 80 |
| `hugo --gc --minify --panicOnWarning`, at the root and under `/blog/` | exit 0; 2477 pages (the 404 page is the new one), 42 aliases |
| site check, `SITE_BASE=/` and `/blog/` | pass |
| `viewport.mjs` for `/`, `/cv/`, `/404.html`, both builds | pass at 390px and 1280px |
| `404.html` served at `no/such/deep/page/`, JavaScript off, both builds | status 404, styled, no failed asset, all 6 links answer 200, no sideways scroll |
| `404.html` in `sitemap.xml` | not listed |
| `pages.yml` | parses; its test, sync, build and check steps, run by hand with base URLs `https://lamurian.rbind.io` (empty `base_path`) and `https://lamurian.github.io/blog` (`/blog`), exit 0; a broken link planted in the build makes the check step exit 1 |

The GitHub actions and the deploy have still not been run.

## Numbers

- Notes: 1273 published, 0 private, 2 skipped; 40 with math; 1156 tags.
- CV: 7 sections, 46 entries, 0 fields redacted.
- Research: 1 line, 1 manuscript page, 2 titles in preparation.
- Lectures: 3 courses, 19 sessions, 19 decks.
- Sync warnings, 121 lines:

| Kind | Lines |
|---|---|
| unknown citation key (84 keys in 70 notes) | 119 |
| cited keys duplicated in `ref.bib` (39 keys) | 1 |
| notes skipped, publish flag cannot be read (2 notes) | 1 |

## Private notes pass

This pass and the other checks below are from the first run, before a CSS-only
fix for long inline formulas; the results above are from the run after it.

No real note is private, so this pass marks some in a scratch copy of
cognoscere (never in the source): every 8th Markdown file of the three note
directories gets `publish: false`. A small local program, outside the
repository, runs the notes source on that copy.

- 160 notes marked; 1113 published, 2 skipped; both builds exit 0.
- Forbidden: 318 lines (160 file names, 158 titles of two or more words).
- 316 of the lines, all the titles among them, appear nowhere in either build.
- The other 2 lines match, and the rules allow both, so the site check command
  exits non-zero on each build (222 hits):
  - 221 hits: a name that published notes also have.
  - 1 hit: a one-word name that is an ordinary word in a published note
    (`testdata/README.md` keeps such a word).

## Other checks

- Without JavaScript: the viewport script loads with JavaScript off; formulas of
  a long note with math are visible. No page has a KaTeX error. Slide decks
  still need JavaScript, by design.
- `cv.txt`: at most 80 columns, identical to the text in `cv.json`, and all 228
  CV field strings are on both the CV page and in `cv.txt`.
- Addresses in files changed since `master`: only test-like strings
  (`internal/bib/bib_test.go:241`, `internal/text/redact.go:27`,
  `testdata/README.md:281`).
- Workflow: sync and build were run by hand in order; the pinned Hugo package
  downloads and passes its checksum. The GitHub actions and the deploy were not
  run.

## Open findings

- A build without a sync exits 0, but has no `cv.txt` and 90 broken links. The
  workflow syncs first and runs the site check.
- Deck sources are published: 19 `index.Rmarkdown` and 2 `.R` files.
- An inline formula of several chunks with one chunk wider than the screen can
  still make a note scroll; no note has one today.

## Placeholders

22 are left to fill. Searched: `content/` (not the generated directories),
`hugo.toml`, `layouts/` and `README.md`.

| File | Lines | Missing |
|---|---|---|
| `content/_index.md` | 75, 76, 82 | work arrangement, start date, contact channel |
| `content/work/konsulin.md` | 64-68 | participants, practitioners and clinics, assessments, FHIR resources, cleaning time |
| `content/work/konsulin.md` | 83-85 | Aly's role, team, dates |
| `content/work/caddie.md` | 17 | why Aly started Caddie |
| `content/work/caddie.md` | 53-57 | postings ranked, applications, interviews, time per application, users |
| `content/work/caddie.md` | 70-72 | Aly's role, other contributors, dates |
| `content/lectures/neuro-ukrida/_index.md` | 2 | course title |
| `hugo.toml` | 96 | one-line research question |

## Repeat

1. `go vet ./... && go test ./...`
2. `go run ./cmd/sync`, then sync again into `$OUT/root` and compare
   `content/notes`, `content/research` and `data/generated` with `diff -r`.
3. Build both ways as in the table.
4. Write the file name and title of every private or skipped note, one per line,
   to `$OUT/forbid.txt`. Do not commit it.
5. Run the site check on both builds, with `SITE_BASE=/` and `/blog/`.
6. Run the viewport script with one URL of each page type, and look at the
   screenshots.
7. Run the sweep script on both builds.
8. `git status --short`; then clone into `$OUT`, sync and build there.
