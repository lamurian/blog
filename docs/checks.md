# Checks

Spec section 8, run on the real sources on 2026-12-25 (UTC). Versions: Hugo
0.173.1 extended and Go 1.27.5, both as pinned in `.github/workflows/pages.yml`.

`$OUT` is a new directory outside the repository, `$SITE` a build inside it,
`$TOOLS` the directory of the viewport script (not part of the repository).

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
| `node $TOOLS/viewport.mjs $SITE <urls>`, `BASE=/blog` for the second build | pass: 16 URLs at 390px and 1280px, both builds |
| the same for `/404.html` | **fail**: the site has no 404 page |
| `mailto:` links in the built sites | none |
| `git status --short` after sync and builds | empty |
| clean `git clone`, sync, workflow build | exit 0, output identical to `$OUT/site` |

`forbid.txt` holds the file names and titles of the 2 skipped notes, because no
real note is marked private today.

## Numbers

- Notes: 1273 published, 0 private, 2 skipped; 40 with math; 1168 tags.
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

No real note is private, so this pass marks some in a scratch copy of
cognoscere (never in the source): every 8th Markdown file of the three note
directories gets `publish: false`. A small local program, outside the
repository, runs the notes source on that copy.

- 160 notes marked; 1113 published, 2 skipped; both builds exit 0.
- Forbidden: 318 lines (160 file names, 158 titles of two or more words).
- The site check **fails** for both builds with 222 hits from 2 of the 318 lines:
  - 221: a one-word file name that published notes also have. Accepted.
  - 1: a one-word file name that is also an ordinary word in a published note.
    The rules in `testdata/README.md` keep such a word.
- The other 316 lines appear nowhere.

## Other checks

- Without JavaScript: the viewport script loads with JavaScript off; formulas of
  a long note with math are visible. No page has a KaTeX error. Slide decks
  still need JavaScript, by design.
- `cv.txt`: at most 80 columns, identical to the text in `cv.json`, and all 228
  CV field strings are on both the CV page and in `cv.txt`.
- Build without a sync: Hugo exits 0 with no warning. The CV page says the CV is
  not available, there is no `cv.txt`, and the site check finds 88 broken links
  (to `/notes/` and `/research/`). Run the sync before every build.
- Addresses in files changed since `master`: only test-like strings
  (`internal/bib/bib_test.go:241`, `internal/text/redact.go:27`,
  `testdata/README.md:281`).
- Workflow: sync and build were run by hand in order; the pinned Hugo package
  downloads and passes its checksum. The GitHub actions and the deploy were not
  run. The workflow does not run the tests or the site check.

## Open findings

- No 404 page (no `layouts/404.html`).
- Deck sources are published: 19 `index.Rmarkdown` and 2 `.R` files.
- Placeholders still to fill: `content/_index.md` lines 75, 76 and 82, and
  `hugo.toml` line 96.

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
7. `git status --short`; then clone into `$OUT`, sync and build there.
