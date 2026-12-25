# Fixtures

Everything here is invented. No person, study, result or reference is real.
"Aly Lamuri" appears only because the tool picks out his roles and keeps his
bold name in publications. `CANARY-UNPUBLISHED` marks text that must never
reach any output.

## Layout

| Path | Content |
|---|---|
| `sources/sync.toml` | Config for the sync tool, in the shape of `hugo.toml` |
| `sources/notes/` | Notes repository root: `Projects/`, `Areas/`, `Resources/`, `ref.bib` |
| `sources/cv/` | CV repository root: `history/` (`about.md` is not parsed) |
| `sources/study/` | `fixture-study` at tag `released-paper-v1.0.0` |
| `sources/study-published/` | `fixture-study` at tag `published-paper-v2.1.0` |
| `sources/study-main/` | `fixture-study` at its default branch |
| `site/` | Exact expected output, with paths relative to the repository root |
| `fixture.toml` | Hugo overlay that builds the site from `site/` |

The repositories are `https://github.com/example/fixture-{notes,cv,study}`.
Expected output per source: notes writes `content/notes/**` and
`data/generated/notes.json`; studies writes `content/research/**` and
`data/generated/studies.json`; cv writes `data/generated/cv.json`.
The sync tool asks for a repository's default branch with the ref `"HEAD"`.
Tests compare byte for byte. The notes source must warn about the unknown
citation keys `nosuchkey2020` and `alsomissing`, and once that 1 cited key is
duplicated in `ref.bib`, and that 2 notes are skipped:
`Resources/fixture-broken-note.md` and `Resources/fixture-unclear-flag.md`.

## Serialisation

All files are UTF-8 with LF line endings and exactly one trailing newline.

### Markdown files

`---`, the YAML, `---`, then the body with no extra blank line. Trailing
whitespace at the end of the body is reduced to one newline. `_index.md` files
have no body; their titles are `Notes`, `Research` and the repository name.

### YAML

- Key order is the order in the Contracts of `docs/plan.md`.
- Indentation is two spaces, also before the `- ` of a list item.
- Strings are always double-quoted, on one line. Escape `\` and `"`; write
  other characters as they are. Keys are never quoted.
- `date` and `math` are unquoted. Note dates are RFC 3339 UTC in seconds
  (offsets converted, fractions dropped, a plain date is midnight UTC).
  Manuscript dates are `YYYY-MM-DD`. `version` is a string.
- Lists are in block style.
- Empty strings and empty lists are omitted, as is `math` when false.

### JSON

Two-space indentation, no HTML escaping (`&`, `<`, `>` stay as they are).
Every key is present, with `""` or `[]` when empty. The one exception: an
`in preparation` manuscript in `studies.json` has no `url`.
(This is what Go's `json.Encoder` writes with `SetIndent("", "  ")` and
`SetEscapeHTML(false)`.)

## Slugs

Lower-case, drop accents, replace each run of characters outside `a-z0-9`
with one `-`, trim `-`. Tags are slugged and then deduplicated, keeping the
first occurrence. A tag whose slug is longer than 255 bytes is dropped with a
warning that names the note. A note slug comes from its file name. When two or
more published notes share a slug, each becomes `<directory>-<slug>`.

## Notes

- Kept frontmatter: `title`, `description`, `date`, `tags`, `author`, `editor`.
- Publish flag: the key is `publish`, compared after trimming Unicode spaces
  and ignoring case. A YAML boolean, or a string that, trimmed and ignoring
  case, is exactly `true`, `false`, `yes`, `no`, `on` or `off`, is a clear
  answer: false, `no` and `off` keep the note private. A missing field
  publishes. Any other value, an empty one (`publish:`, `~`, `null`) included,
  is not clear and makes the frontmatter unreadable.
- A leading BOM is dropped, and CRLF and CR become LF. To find frontmatter,
  blank space at the start of the file (U+200B and U+FEFF included) is skipped.
  The file has frontmatter if the line found there is `---` (spaces and tabs may
  follow), or `---`, a space or tab and more text. Anything else, `----` and
  `---foo` included, is no frontmatter.
- A note is skipped, because its `publish` flag cannot be read, when the file is
  not UTF-8, or when it has frontmatter that is unreadable:
  - the file's very first line is not `---` (only spaces or tabs may follow);
  - it is never closed, is not valid YAML or is not a mapping;
  - it has duplicate keys (two spellings of `publish` included), a merge key
    (`<<`) or a document marker inside;
  - it has a control character other than tab and line break, U+0085, U+2028,
    U+2029, U+FEFF, U+FFFE or U+FFFF;
  - it has a `publish` line that the parser does not return as a key, or a
    `publish` value that is not clear.
- A file without frontmatter is skipped too if one of its first 40 lines, before
  any heading (a line that starts with one to six `#` and a space), says no.
  Such a line, trimmed of spaces and ignoring case, is `publish`, `:` and
  `false`, `no` or `off`. Key and value may each be quoted, spaces may surround
  the `:`, and only spaces and a `#` comment may follow the value.
- The sync does not abort on a skipped note. One warning gives the number of
  skipped notes and their paths. Such a note counts as unpublished for links and
  for the leak rule.
- A note without a `date` has no `date` in YAML and `""` in `notes.json`.
- The body is byte-identical to the source apart from the changes below, made
  in this order: fence info strings, links, citations, math, email, shortcodes,
  unpublished names.
- Links, citations and math are not touched inside fenced code blocks and code
  spans. Indented (4-space) blocks are treated as prose. Email redaction,
  shortcode escaping and the removal of unpublished names apply everywhere.

### Fenced code

Only the info string of an opening line changes, and only if it contains `{`,
which Hugo often cannot build. An opening line is one that Markdown reads as
opening a fenced block, also inside block quotes and list items (`- ```{r}`),
indented at most 3 spaces in its container. A line indented 4 or more there is
prose.

The info string is what follows the fence characters and any spaces. Everything
before it, spaces included, stays. It becomes its language:

- the word it starts with, if `{`, a space or a comma ends that word;
- else the word right after its first `{`, if `}`, a space, a comma or the end
  of the line ends that word;
- else nothing.

A word is a letter followed by letters, digits, `_`, `+` or `-`. So `{r}`,
`{r, echo=FALSE}`, `r{x}` and `r {x}` become `r`, while `{.r}`, `{#id .python}`
and `{=html}` become empty.

### Links

- Forms: `[[target]]`, `[[target|label]]`, `[text](path.md)`. Other links stay.
- A destination with a scheme, or starting with `//` or `#`, is external and
  stays as written, even when it ends in `.md`.
- A target resolves as a path from the note's directory, then from the
  repository root, then by its file name (the last path segment). A file name
  that only one note has resolves to that note. A file name shared by several
  notes resolves as unpublished if one of them is unpublished, and as missing
  otherwise. `.md` is optional in wikilinks. A `#fragment`, if any, is kept
  (not covered by these fixtures).
- Published target: `[label](/notes/<slug>/)`. A wikilink without a label takes
  the target's title.
- Unpublished or missing target: the label or link text, as plain text, except
  as follows.
- A link to an unpublished note, wikilink or Markdown, whose label or link text
  is the note's title or file name becomes `[unpublished note]`, whether the
  title has one word or many. The two are compared as slugs, after decoding HTML
  entities (ignoring case and outer spaces if the slug is empty). Where several
  unpublished notes share the file name, each of them counts. Any other label
  stays, subject to the leak rule below. The title of a note is defined there.
- A wikilink without a label becomes `[unpublished note]` when its target is
  unpublished (its title and slug must not appear), and the target as written
  when it is missing.
- A wikilink label may hold one level of brackets (`[[a|[Draft] plan]]`).

### Citations

- A citation group is `[...]` on one line, with no brackets inside, containing
  `@`. Its items are split on `;` and trimmed. Adjacent groups (`[@a][@b]`) are
  separate groups.
- A group stays as written when a `\` escapes its `[`, when it follows another
  `[` directly (a wikilink), when `(` follows it directly, or when it sits inside
  brackets of the same paragraph (link text, an image's alternative text) whose
  closing `]` is followed directly by `(` or `[`. Nothing else protects it: in
  `[the [@a] source]`, a shortcut reference link defined elsewhere, and in
  `[@a][label]` it is a citation.
- An item that is `@key`, or starts with `@key, `, with a known key, becomes
  `[n](#ref-key)`, followed by `, text` if it has any. A key ends at whitespace,
  `,` or `;`. Every other item stays as text. Items are joined with `, ` inside
  one pair of brackets: `[@a, citing Smith 2020; see also B]` becomes
  `[[1](#ref-a), citing Smith 2020, see also B]`.
- Numbers follow first use in the note.
- A group with no known key in that position is left unchanged.
- An item that starts with an unknown `@key` is reported as an unknown key.

### References

- `text`: `Family G, Family G (YEAR). Title. Container.` Without a year, YEAR is
  `n.d.`. Without an author: `Title (YEAR). Container.`. Container is `journal`,
  else `booktitle`, else omitted. No period is added after `.`, `?` or `!`.
- `url`: `https://doi.org/<doi>` if there is a DOI, else the entry's `url` if it
  starts with `http://` or `https://`, ignoring case, else the key is omitted.
  From `doi`, a leading `http://doi.org/`, `https://doi.org/`,
  `http://dx.doi.org/`, `https://dx.doi.org/`, or `doi:` with the spaces after
  it, is removed, ignoring case. Without a `doi`, a `url` that is a bare DOI
  (`10.`, digits, `/`, ...) is the DOI.
- Authors are split on ` and ` outside braces. `Family, Given` becomes the
  family name and the initials of the given names. A name without a comma, or
  wholly in braces, is used whole. More than three authors: the first three,
  then `, et al.`. A last name `others` is not listed and also gives `, et al.`.
- Initials have no periods or spaces. Given names are split at spaces, hyphens
  and periods (`Mei-Lin` is `ML`, `J.K.` is `JK`).
- If a key appears twice, the first entry wins. One warning gives the number of
  duplicated keys that are cited; there is none when that number is 0.

#### LaTeX

`author`, `title`, `journal` and `booktitle` are decoded, and the result is NFC.
In `url` and `doi` only `\&`, `\%`, `\_`, `\$` and `\#` are decoded.

HTML entities (`&amp;`, `&lt;`, `&#39;`) in any field are decoded once, before
LaTeX. Only a complete reference that ends in `;` is decoded: `&sect=2` stays as
written.

1. Accents `\'` `` \` `` `\^` `\"` `\~` `\=` `\.` and `\c` `\v` `\u` `\H` `\k` `\r` give
   the accented Unicode letter, with the letter in braces or not, after a space
   or not (`\'a`, `\'{a}`, `{\'a}`, `\c{s}`, `\c s`). `\i` under an accent is
   `i`.
2. A letter accent written together with its letter (`\cs`) is that accent only
   if the two have a precomposed Unicode character.
3. `\ss` ß, `\o` ø, `\O` Ø, `\aa` å, `\AA` Å, `\l` ł, `\L` Ł, `\ae` æ, `\AE` Æ,
   `\oe` œ, `\OE` Œ, `\i` ı, `\j` ȷ, `\dj` đ, `\DJ` Đ, `\dh` ð, `\DH` Ð,
   `\th` þ, `\TH` Þ, `\ng` ŋ, `\textquoteleft` ‘, `\textquoteright` ’,
   `\textquotedblleft` “, `\textquotedblright` ”, `\textendash` –,
   `\textemdash` —, `\textregistered` ®, `\texttrademark` ™,
   `\textasciigrave` `` ` ``.
4. `\textsuperscript` turns the digits, `+` and `-` of its argument into Unicode
   superscripts and leaves other characters. Any other command is dropped and
   its argument kept. Spaces after a command named with letters belong to the
   command.
5. `\&`, `\%`, `\_`, `\$`, `\#` become the bare character. Any other backslash
   and symbol is dropped.
6. Remaining braces are removed. `---` is an em dash, `--` an en dash, ``` `` ```
   is “, `''` is ”, `~` a space. Runs of whitespace become one space, and the
   ends are trimmed.

### Math

A `$...$` pair is math when the opening `$` is followed by a non-space, the
closing `$` is preceded by a non-space and not followed by a digit or `$`, and
both are on one line. A `$` after a backslash is not a delimiter. The closing `$` is the next `$` on the line. A span that starts
with a digit, contains a space and has none of `\ ^ _ = {` is not math. When a
pair is not math, its second `$` may open another. A span that ends in an
unescaped `^` or `_`, or that holds a backtick, is not math. Math becomes
`\(...\)`. `$$...$$` stays. `math: true` is computed from the body outside code.

In a table row every unescaped `|` inside `$...$` or `\(...\)` math becomes
`\vert `, with a space after it. A span stays as written, and does not count as
math, when one of its `|` is in one of these places:

- a text argument: the first argument of `\text`, `\textbf`, `\textit`,
  `\textmd`, `\textnormal`, `\textrm`, `\textsf`, `\texttt`, `\textup`,
  `\emph`, `\mbox`, `\hbox`, `\fbox`, `\underbar`, `\angl`, `\clap`, `\llap`
  or `\rlap`, the second of `\colorbox` or `\raisebox`, or the third of
  `\fcolorbox` (math nested there with `$` or `\(` is math again);
- the column specification of `\begin{array}`, `{darray}` or `{subarray}`;
- anywhere after `\verb`.

A table is a header line, a delimiter row and the rows after them:

- The delimiter row is one or more cells separated by `|`, with an optional `|`
  at either end. A cell is one or more `-` with an optional `:` at either end,
  and may have spaces around it. The row has at least one `|` or `:`, does not
  start with `- `, is not quoted deeper than the header and is indented at most
  3 spaces in its container.
- The header is not empty, does not start with `#` (after any list marker), and
  has no more cells than the delimiter row. Its cells are counted after the `|`
  inside its math have been replaced.
- The rows go on, with or without a `|`, up to a blank line, a heading, a list
  item (a bullet, or number 1), a thematic break, a fence, a deeper block quote,
  or a line that starts with `<!--` or with a `div`, `p`, `table` or `details`
  tag.

### Other

- Every email address in a string that any source writes (bodies, frontmatter
  values, reference text, abstracts, highlights, and the CV before `text` is
  built) becomes `[email removed]`. An address is a match of `address` below, a
  Go regular expression in which `{at}`, `{dot}`, `{atom}` and `{label}` stand
  for the lines of those names:

  ```
  at      = (?:\\*@|&#0*64;|&#[xX]0*40;|&commat;)
  dot     = (?:\\*\.|&#0*46;|&#[xX]0*2[eE];|&period;)
  atom    = (?:[\p{L}\p{M}\p{N}_%+-]|\\+[_%+-]|{dot})+
  label   = (?:[\p{L}\p{M}\p{N}-]|\\+-)+
  address = (?:{atom}')*{atom}{at}(?:{label}{dot})+\p{L}[\p{L}\p{M}]+[\p{L}\p{M}\p{N}-]*
  ```

  One exemption: a match whose text after `at` starts with `^v?[0-9]+\.[0-9]+\.`
  is a version and stays, and the search goes on right after its `at`. So
  `[@key]`, `@scope/pkg`, `pkg@1.2.3` and `pkg@1.0.0-beta.next` are not
  addresses, while the `git@host` of an SSH remote is one.
- `{{< x >}}` becomes `{{</* x */>}}`, and `{{% x %}}` becomes `{{%/* x */%}}`.
  An opening `{{<` or `{{%` that is never closed, or not before the next
  opening, gets a zero-width space (U+200B) between its braces.
- `backlinks`: published notes that link here, once each, no self-links, sorted
  by title in byte order.
- `notes.json`: newest first, then by slug; notes without a date come last, by
  slug. `total` is the number of notes.

### Unpublished notes must not leak

An unpublished note here is one that its `publish` flag keeps private, or one
that is skipped.

**Where.** Replace in these strings of published notes, including their copies in
`backlinks` and `notes.json`: the whole body (code included), `title`,
`description`, `author`, `editor`, and reference `text` and `url`. Tags, slug
fields, dates and reference keys are not changed, and neither is the
`](/notes/<slug>/` of a link to a published note.

**Titles.** The title of a private note is its `title` value (the key compared
as for `publish`). The title of a skipped note is what follows the colon on the
first line, among the first 40, that starts with `title:` once trimmed of spaces,
ignoring case. Matching outer quotes are removed (`\"` and `\\` are unescaped
inside double quotes, `''` inside single ones). A skipped note without such a
line, or with `|` or `>` as the value, has no title.

**Names.** Each unpublished note gives these names:

- its file name without `.md`, exactly as on disk (`Fixture_Private Ledger`);
- its file-name slug, which is that file name slugged as under Slugs
  (`fixture-private-ledger`);
- the slug of its title, if that slug contains `-`.

An empty slug is not a name.

**Name exemption.** Test each name on its own. It is not replaced if, ignoring
case, it equals the file name without `.md`, or the file-name slug, of any
published note.

**What is replaced** of a name depends on whether the unpublished note's
file-name slug contains `-`; the slug of a title always counts as containing it.
If two notes give the same name, the first row wins.

| File-name slug | Occurrences replaced |
|---|---|
| contains `-` | `name` and `name.md`, anywhere |
| has no `-` | only `name.md`, `[[name]]`, `[[name\|label]]`, `[[name#heading]]` and `[[name#heading\|label]]`; the bare word is ordinary prose and stays |

Matching a name ignores case, in the name and in `.md`.

- For `name` and `name.md`, the characters before and after the occurrence must
  be outside `A-Z`, `a-z`, `0-9` and `-` (the start and end of the string count).
  A `.md` that follows the name is part of the occurrence when this holds after
  the `.md`.
- The four wikilink forms are matched with no spaces added inside the brackets.
  A directory ending in `/` may stand between `[[` and the name, and a `\` before
  the `|`. A heading has no `[`, `]`, `|` or line break; a label has no `]` or
  line break.

**Which titles.** A title is replaced wherever it stands if its slug contains
`-`, or if two or more of its space-separated parts hold a letter or digit. Any
other title is an ordinary word: it stays, except as a link label (under Links).

**Title exemption.** A title that equals the title of a published note, ignoring
case, is not replaced here. It still is as a link label.

**Matching a title** ignores case. Both the title (trimmed, email redacted) and
the string are read in this way first, so that a title is found however the
transforms or the author wrote it:

- a run of white space, line breaks included, is one space; block quote markers
  at the start of a line belong to the run; U+200B is dropped;
- straight and curly double quotes are equal, and so are straight and curly
  apostrophes;
- `--`, `–` and `-` are equal, `---` is `—`, and `...` is `…`, as Hugo's
  typographer shows them;
- a `\` before ASCII punctuation is dropped;
- `\(` and `\)` are `$`, `\vert ` is `|`, `{{</*` is `{{<`, `*/>}}` is `>}}`, and
  likewise for `%`;
- an HTML entity, and `%` with two hex digits of printable ASCII, is the
  character it stands for.

No letter or digit (Unicode) may stand directly before or after the occurrence.

**Visible text.** What a reader of the rendered page sees must not contain the
title. So each title is looked for a second time, with the title and the string
both reduced to their visible text. That reading leaves out, besides the above:

- runs of `*`, `~` and backticks; runs of `_` except between letters or digits;
  runs of two or more `=`. A single `*` followed by a space at the start of a
  line is a list marker and stays;
- such a mark, or `[` or `]`, together with a `\` that escapes it (except `\_`
  between letters or digits), and a `\` before a line break;
- HTML tags and comments; `br`, `p`, `div`, list and table tags read as a space;
- the `[`, `![` and `]` of links and images, with the `(destination)` or
  `[label]` after `]`;
- the citation number links the tool wrote, alone or as a whole group.

A title is looked for this way only if what remains of it still has two words or
a `-` in its slug. Both readings apply; the first also finds a title inside a
tag, an attribute or a URL.

**Pairs.** A replacement must not leave half of a code span, emphasis, link or
HTML element behind. Pairs are read block by block, never in fenced code. If
the replaced text holds one side of a pair and not the other, the other side is
removed as well: the mark, the tag, or the brackets and destination of a link.
A code span is instead closed before or reopened after `unpublished note`, so
that its other words stay code; if nothing but space would remain in it, it is
removed. A pair wholly around the replaced text, or wholly inside it, needs
nothing.

**Replacement.** Names, the `.md` of `name.md`, and titles become
`unpublished note`. A directory, brackets, heading and label around them stay
(`Resources/unpublished note`, `[[unpublished note#heading|label]]`). All
occurrences are found in the string as the transforms left it. Those that overlap
are replaced together by one `unpublished note`, so that a name or title inside a
longer one leaves no remainder.

**Warnings.** No warning or error contains the title, name, slug, path or text of
an unpublished note, with one exception: the path of a skipped note, so that the
owner can repair it.

## Studies

- The study config key `reproduce` (optional) fills `reproduce`.
- Several config entries for one repository make one research line. Its
  manuscripts keep config order, and its question is taken from the first entry
  that has one.
- `citation` in `_frontmatter.yml` has the Quarto shape (`type`,
  `container-title`, `doi`, `url`). `venue` is `container-title` and `doi` is
  `doi`, as written. With both, `status` is `published`; otherwise it is the
  config `status`. `citation.url` is not used.
- `_journal.yml` is optional.
- The research line's title and `studies.json` `repo` and `title` are the
  repository name. `url` values are site paths (`/research/<repo>/...`).
- `question` comes from the config. `title` is the manuscript title with
  whitespace collapsed. The body is the abstract.
- Authors keep file order. `name` is `given family`; `affiliations` are the
  affiliation names; `roles` are the identifiers as written, only for the author
  with family `Lamuri` and given `Aly`.
- `highlights` are at `format.<any>.journal.highlights` in `_journal.yml`; the
  first format in file order that has them wins. The journal name is never
  output.
- A study pinned with `ref` instead of `version` has no `version`. When `ref` is
  a tag, `tag_url` and `pdf_url` are as for a version. When it is a
  40-character SHA, `tag_url` is `<repo>/tree/<sha>` and `pdf_url` is omitted.
- Research lines in `studies.json` keep the config order of their first entry.
- `tag_url` is `<repo>/releases/tag/<tag>`; `version` is the config value.
- Configured manuscripts come first. The other manuscripts at the default
  branch follow in `opendraft.yml` order as `in preparation`, drafts included.
  A configured manuscript is never listed as `in preparation`.

## CV

- Sections in order: `employment`, `consultancies`, `education`, `research`,
  `teaching`, `publication`, `presentation`. `id` is the file name, `title` the
  `##` heading.
- A file is split into lines first. Then a tab becomes a space, and other
  control characters are removed.
- Blank lines are ignored. An entry starts at `###`. A bullet starts with `- `;
  an indented line after it continues it, joined with one space.
- The lines between the title and the bullets are:
  - `publication`, `presentation`: `venue`, `authors`, `date` (`authors` is the
    line as written).
  - others: `org`, `location`, `date`, or `org`, `date` when there are two.
- A line that is exactly `N/A` becomes `""`. All other text, dates and inline
  Markdown included, is kept as written, with one exception.
- A `date` whose two ends are the same, such as `2011 - 2011` or
  `May 2011 - May 2011`, is that one end (`2011`, `May 2011`). The dash is a
  hyphen or an en dash, with or without spaces. So `/cv/` and `/cv.txt` show it
  once.

### `text`

1. The first line is the site `title` from the config.
2. For each section: a blank line, then its title in capitals at column 0.
3. For each entry: a blank line, then each non-empty field on its own line,
   indented two spaces, in the order `title`, `authors`, `venue`, `org`,
   `location`, `date`.
4. Then each bullet as `  - text`.
5. Remove `**bold**` and `*italic*` markers, the carets of `^th^` and all
   backticks. Other characters are copied as they are.
6. Wrap greedily at 80 characters (runes, not bytes), breaking at spaces.
   Continuation lines are indented two spaces for fields and four for bullets.
   A word too long for a line is cut at 80.
7. No trailing spaces; the string ends with one newline.
