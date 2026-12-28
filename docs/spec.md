# Portfolio revamp: spec

Items in `[BRACKETS]` are placeholders: keep them visible, never invent a value.

## 1. Purpose

A personal site for Aly Lamuri, served from GitHub Pages on the domain the
site uses today (the existing `baseURL`). It is a digital
portfolio first. Readers, in priority order:

1. Employers hiring for digital health infrastructure roles.
2. Potential research and open-source collaborators.
3. Aly himself (notes, lectures).

Positioning: **digital health infrastructure engineer**. Agentic tooling is the
method and the proof, not the title.

Story the home page must tell, in this order:

1. No workplace shared a health data standard. Even within one study, each data
   update could arrive in a different format.
2. Pipelines broke on every change. Most time went to cleaning, little to
   analysis and reporting.
3. So the work moved upstream: standardise data at collection (Konsulin, FHIR),
   built with coding agents under human approval.

## 2. Decisions already made

| Topic | Decision |
|---|---|
| Generator | Hugo (extended), upgraded to the latest stable release, pinned in the deploy workflow |
| Hosting | GitHub Pages, deployed by GitHub Actions. Netlify is removed |
| Domain | Unchanged: keep the `baseURL` found in the current `config.toml` |
| Repos | One site repo. `cognoscere`, `caddie` and study repos stay separate and are read at build time |
| Theme | No theme. Own `layouts/` and `assets/`. Remove both theme submodules |
| Notes visibility | Opt-out: every note is published unless its frontmatter has `publish: false` |
| Draft manuscripts | Shown as "in preparation", title only |
| Sync tool language | Go, in this repo under `cmd/sync` |
| JavaScript | Site works fully without it, lecture slides apart. Search and keyboard shortcuts are enhancements |
| Analytics, comments, share buttons | None |

## 3. Repository consolidation

Current state: `lamurian/blog` with three submodules: `content`
(`lamurian/blog-content`), `themes/hello-friend-ng` (`lamurian/blog-theme`),
`themes/xmin`.

Target:

- Import `blog-content` into `content/` with history preserved
  (`git subtree add` or equivalent). Remove the submodule entry.
- Delete both theme submodules and `.gitmodules`.
- Stop tracking rendered output: `index_files/`, `resources/`, `public/`,
  `.hugo_build.lock`. Add them to `.gitignore`. The results of the lecture
  chapters are the exception: they are committed, so that building the site
  needs neither R nor Quarto.
- Upgrade Hugo to the latest stable release. Fix every deprecation the new
  version reports; the build must be warning-free.
- Replace Netlify with GitHub Pages: delete `netlify.toml` and the Netlify
  badge; add `.github/workflows/pages.yml` that installs the Hugo and
  Go pinned in `mise.toml` with mise, runs the sync and builds with
  `mise run build --baseURL "<Pages base URL>/"` (from
  `actions/configure-pages`), and deploys with `actions/deploy-pages` on pushes
  to the default branch only. Pull requests build but do not deploy.
- Do not add a `CNAME` file. Pointing the domain at Pages is a manual
  follow-up.
- Rename `config.toml` to `hugo.toml` and rewrite it for the new site, keeping
  the existing `baseURL`. Drop
  Disqus, sharing buttons, the `fr` language block, MathJax 2 (use KaTeX,
  loaded only on pages that set `math: true`).
- Do not archive, delete or push to any other repository.

Target layout:

```text
hugo.toml  go.mod  .github/workflows/pages.yml
cmd/sync/            Go tool: fetches external content, writes generated files
cmd/render/          Go tool: runs the R code of the lecture chapters
internal/...         Go packages for the tools and the site check, with tests
_quarto.yml  quarto/  renv.lock      how the chapters are rendered
layouts/  assets/  static/
content/
  _index.md          home (hand-written)
  work/              case studies (hand-written)
  research/          generated from study repos   (gitignored)
  notes/             generated from cognoscere    (gitignored)
  lectures/          courses, chapters and their data
  cv/                page shell; data generated
illustrations/       R script that draws the covers of the courses
assets/illustrations/  the covers, committed
data/generated/      studies, cv, notes index     (gitignored)
docs/spec.md  docs/plan.md
```

## 4. URLs

| URL | Content |
|---|---|
| `/` | Home, the story |
| `/work/`, `/work/<slug>/` | Case studies: `konsulin`, `caddie` |
| `/research/`, `/research/<repo>/`, `/research/<repo>/<manuscript>/` | Research lines and manuscripts |
| `/notes/`, `/notes/<slug>/` | Notes index and note pages |
| `/tags/`, `/tags/<tag>/` | One taxonomy shared by notes, research, lectures and work |
| `/lectures/`, `/lectures/<course>/`, `/lectures/<course>/<chapter>/` | All courses, one course, one chapter; its slides are at `slide/` under it |
| `/cv/`, `/cv.txt` | CV as HTML and as plain text |

Old URLs under `/note/...` must redirect to their new `/lectures/...` location
using Hugo `aliases` in frontmatter (GitHub Pages has no redirect file). So
must the addresses of sessions that were merged into another (decision 29 in
`docs/plan.md`). The addresses of the removed neuroscience course are gone.

## 5. Design

Concept: a Unix manual page as the structure. Every page is a stack of sections
with an uppercase label in a left column (about 148px) and content on the right.
Below about 640px the label stacks above the content.

Rules:

- Header prompt reads `aly@work:~$` followed by a block cursor.
- Nav: `work  research  notes  lectures  cv`.
- Breadcrumb as a path under the header: `~ / notes / <slug>`.
- No manual section numbers anywhere: never `(1)`, `(5)`, `(7)`.
- Links: no underline. Colour `turquoise-deep`, weight 600. Hover darkens.
- Cards and inputs: 8px radius, 1px hairline border, white surface.
- Touch targets at least 44px. Text contrast at least 4.5:1.
- Light theme only.
- The home covers may move: once, under 5 seconds, then on hover or focus. With
  reduced motion, or without support, they show the finished drawing.

Tokens (from Konsulin's `DESIGN_TOKENS.md`), as CSS custom properties:

| Token | Hex | Use |
|---|---|---|
| `charcoal-900` | `#161C26` | Headings, strong text, primary button |
| `charcoal-700` | `#484D54` | Body text |
| `charcoal-600` | `#686C72` | Muted text, metadata |
| `charcoal-400` | `#8D8F93` | Input borders |
| `charcoal-200` | `#DADBDB` | Hairlines |
| `paper` | `#FAFAF8` | Page background |
| `surface` | `#FFFFFF` | Cards |
| `turquoise` | `#0ABDC3` | Cursor, status dot, "current" markers and other marks that are not text |
| `turquoise-deep` | `#0F7981` | Links, section labels |

Type: JetBrains Mono (400, 500, 600, 700) for labels, nav, metadata, code.
Source Serif 4 (400, 600) for headings and body prose. Self-host both fonts.
Body prose 18 to 20px, line height about 1.55, measure at most 70 characters,
lectures apart.

Lectures add, within these rules (`assets/css/pages/lectures*.css`):

- Cards for courses and for the previous and next chapter, each one a single link.
- A numbered path of chapters: numbers in circles joined by a line.
- One family of boxes in chapters, told apart by a small mono label and quiet
  colour. Folded parts are native `<details>`, so no JavaScript is needed.
- One column: paragraphs, lists, headings, quotes, captions, boxes, figures,
  tables and code share one left and one right edge at every window size, on
  chapter pages and in the description and path of `/lectures/` and the courses.
  It is the content column of the page, about 70 to 75 characters a line on a
  wide screen. The course cards of `/lectures/` use the full page width.

If `docs/mock/` exists it holds HTML exports of the approved mock. Match it for
layout and spacing; this spec wins where they differ.

## 6. Pages

### Home (`content/_index.md` + `layouts/index.html`)

Sections, in order:

- **NAME**: `Aly Lamuri – Digital Health System Architect`, in the mono font,
  only the name bold.
- **SYNOPSIS**: `lamuri [--fhir] [--go] [--typescript] [--r] [--agents] <health-data-problem>`,
  the bracketed flags in `charcoal-600`.
- **DESCRIPTION**: headline "I design the infrastructure that standardises
  health data for research". One supporting paragraph. Buttons: "read the story"
  (anchor to HISTORY), "see the work" (`/work/`). Then `curl <site host>/cv.txt`
  (host taken from `baseURL`) and a status line with a pulsing dot:
  `Groningen, NL · open to digital health roles and research collaborations`,
  only the place on narrow screens.
- **HISTORY**: the three story beats from section 1, each with a short heading,
  as one numbered path.
- **EXAMPLES**: three cards of one shape: the Konsulin and OpenDraft case
  studies and one research line. Each has an ASCII cover, a kicker, a title and
  one sentence of at most about 70 characters.
- **ENVIRONMENT**: flags like QUIRKS: `--os` (GNU/Linux), `--language` (Go,
  TypeScript, R), `--standard` (FHIR, SNOMED CT), `--agent` (decide, delegate,
  verify, approve). No rules between the lines.
- **COMPATIBILITY**: two cards, "Hiring" and "Collaborating", each one sentence
  and one link. Nothing ENVIRONMENT already says.
- **QUIRKS**: Aly's own quirks, written as command flags, one line each, with no rules between them. No
  SEE ALSO section: the footer has the links.

NAME, SYNOPSIS and DESCRIPTION read as one block; a hairline sets off each later
section. A section's label stays in view while the section is read. No section
is dimmed: that would break the contrast rule.

Copy lives in `content/_index.md` frontmatter and body, not in templates.

### Work

Case study sections: NAME, PROBLEM, APPROACH, ARCHITECTURE, OUTCOMES,
HOW IT WAS BUILT, RELATED (tags). Write `konsulin` and `caddie` from their
public READMEs only. Outcome figures are `[PLACEHOLDERS]`.

### Research

- Research line page (`/research/<repo>/`): lists its manuscripts with status.
- Manuscript page: NAME (title), STATUS (analysis, preprint, in review,
  published; one marked current), AUTHORS (names and affiliations; Aly's CRediT
  roles), ABSTRACT, HIGHLIGHTS (if present), REPRODUCE (if configured), OUTPUTS
  (PDF of this version, DOI links, repository), RELATED (tags).
- A manuscript appears once. Preprint and journal article are versions of one
  entry, never two entries.

### Notes

- `/notes/`: intro, a filter box, tags with counts drawn as a horizontal bar
  list, most recent notes.
- `/tags/<tag>/`: everything carrying the tag, grouped by kind.
- Note page: title, description, date, "drafted by <author> · edited by
  <editor>" when both exist, body, TAGS, REFERENCED BY (backlinks from other
  published notes), references.

### Lectures and CV

- Lectures: six courses follow one story and one dataset (decisions 28 to 35
  in `docs/plan.md`). See `docs/lectures.md`. Three page types:
  - `/lectures/`: NAME, DESCRIPTION, then COURSES: a card each, ordered by the
    course's `weight`, with its cover, its place and number of chapters, title
    and subtitle. No chapter lists. The cards use the full page width: one to a
    row on a phone; on a wide screen two on the first row and three on the
    second.
  - Course: NAME, DESCRIPTION (cover in a frame as wide as the column,
    `coverNote` if any, introduction), then
    CHAPTERS: one numbered path under the titles of `params.parts`, each row the
    chapter's title and the question it answers. The build stops if a chapter is
    missing from `parts` or listed twice.
  - Chapter: NAME ("Chapter n of m" with a link to the course, title, date, link
    to the slides), DATA (the data sets the chapter lists in `params.parts`, each
    with its kind from `data/lectures/datasets.yaml`: real, simulated, invented or
    part real; the build stops on a chapter without a list or on an unknown
    key), STORY, TAGS, CONTINUE: cards to the previous and next
    chapter, the next one with its question; after the last chapter, the next
    course.
- A chapter is written in `index.qmd` and `slides.yaml`. Quarto and R compute
  its numbers, tables and figures, Hugo lays them out and builds its reveal.js
  deck. The code of the chunks and what they printed are folded ("R code"): one
  line at the end of each section, and one in each walkthrough or "Going deeper"
  box. Boxes written as fenced divs ("Work it out", a key number, a takeaway, "Going
  deeper") carry calculations and detail (`quarto/*.lua`,
  `layouts/_partials/lectures/`). Tables and figures show with their captions.
- CV: sections from caddie's `history/` in this order: employment,
  consultancies, education, research, teaching, publication, presentation.
  `/cv.txt` is the same content as plain text, at most 80 columns.

## 7. Content pipeline (`cmd/sync`)

One command, `go run ./cmd/sync`, run before `hugo`. It reads `hugo.toml`,
fetches sources into a cache directory, and writes only under
`content/research/`, `content/notes/` and `data/generated/`. It is
deterministic: the same inputs produce byte-identical output. It never writes
to a source repository.

### Config

```toml
[params.sources.notes]
repo = "https://github.com/lamurian/cognoscere"
ref  = "master"
dirs = ["Projects", "Areas", "Resources"]

[params.sources.cv]
repo = "https://github.com/lamurian/caddie"
ref  = "main"
path = "history"

[[params.studies]]
repo       = "https://github.com/konsulin-care/citizen-science"
manuscript = "case-series-review"
version    = "0.1.1"          # resolves the tag case-series-review-v0.1.1
status     = "in review"      # used until the repo carries a DOI
question   = "[ONE-LINE RESEARCH QUESTION]"
```

`ref` may replace `version` for repos without the tag convention; it must be a
tag or a full commit SHA. A branch name in a study entry is an error.

### Studies (OpenDraft repos)

1. Shallow-fetch the repo at the tag `<manuscript>-v<version>` (or `ref`).
2. Read `opendraft.yml`; find the manuscript by `id`; take its `path`.
3. Read `_frontmatter.yml` (title, date, keywords, license, `draft`,
   `citation`), `_author.yml` (authors, affiliations, roles), `_abstract.yml`,
   and `_journal.yml` if present (`highlights` only).
4. Also list the repo's other manuscripts at its default branch, as
   "in preparation" entries with title only.

Rules:

- A listed manuscript with `draft: true` at the pinned version is an error.
- Never output any email address.
- Never show the target journal from `_journal.yml` as the venue. A venue comes
  only from `citation.container-title`.
- Status: if `citation` has a DOI and `container-title`, "published"; else the
  `status` from `hugo.toml`.
- Trim the title (folded YAML). Render the abstract as Markdown.
- PDF link: `<repo>/releases/download/<tag>/<manuscript>.pdf`.
- Tags: slugify keywords (`Citizen Science` becomes `citizen-science`).

A repo without `opendraft.yml` (for example `namakala/medication-trend` today)
is a clear error naming the missing file, not a crash.

### Notes (cognoscere)

- Include every note unless its frontmatter has `publish: false`. A missing
  `publish` field means published.
- Keep frontmatter fields: `title`, `description`, `date`, `tags`, `author`,
  `editor`.
- Links: support both `[[wikilinks]]` and relative Markdown links. A link to an
  unpublished note becomes plain text, not a dead link.
- Backlinks: computed among published notes only.
- Citations: resolve `[@key]` against `ref.bib`; emit a references list per
  note. An unknown key is a warning listed in the tool's summary.
- The total count of notes may be shown; titles, slugs and text of notes marked
  `publish: false` must not appear anywhere in the built site.

### CV (caddie)

Parse `history/*.md` using the schema in caddie's `history/README.md`. Write
`data/generated/cv.json`. Authors in bold (`**Lamuri A**`) stay marked.

## 8. Quality bar

- `go vet ./...` and `go test ./...` pass.
- `hugo --gc --minify --panicOnWarning` exits 0.
- The built site has no broken internal links.
- No `@` email address appears in `public/` except in `mailto:` links written
  by hand in `content/`.
- Each page type renders at 390px and 1280px without horizontal scroll.
- Pages are readable with CSS only (no JavaScript), lecture decks apart.
- Every internal URL and asset goes through Hugo's URL functions, so the site
  works both at a domain root and under a subpath such as `/blog/`.

## 9. Out of scope

- Changes to any other repository. List them as follow-ups instead.
- Cross-repo rebuild triggers, ORCID or Crossref lookups, dark mode.
- DNS, repository and Pages settings, pushing to the default branch, deploying.
