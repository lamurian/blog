---
title: "Fixture shared file name"
description: "Fixture note that names unpublished note by its file name."
date: 2026-04-04T04:04:04Z
tags:
  - "privacy"
params:
  kind: "note"
  backlinks:
    - title: "Fixture reference formats"
      slug: "fixture-reference-formats"
---
## Mentions

The file unpublished note is private, and so is unpublished note.
Inline code `unpublished note` is covered too.

```bash
cat Resources/unpublished note
```

A longer name such as fixture-private-plan-v2 is a different token and stays.

## Short names

A fixturediary is an ordinary word here and stays.

```text
unpublished note
Resources/unpublished note
[[unpublished note]]
[[unpublished note|my diary]]
```

A note that cannot be read is private too: [unpublished note].

## Capitals and file names

Capitals do not hide a name, and Afixture-private-plan is still another token.

```text
unpublished note
unpublished note
unpublished note
[[unpublished note|a label]]
Resources/unpublished note
unpublished note
unpublished note
```

## Shared names and headings

A file name that a published note also has stays.

```text
AGENTS.md
.pi/extensions/AGENTS.md
[[unpublished note#first entry|a label]]
```

## Titles

- A label that is the title: [unpublished note].
- A label that is the file name: [unpublished note].
- Another label stays: an internal plan.
- A title inside a label: see the unpublished note.

The unpublished note is described elsewhere. So says unpublished note.

| Title | Note |
|---|---|
| unpublished note | in a table |

```text
unpublished note
```

An almanac is an ordinary word here. As a label it goes: [unpublished note]
and [unpublished note].

The Fixture pipeline plan is also a published title and stays in prose, but not
as a label: [unpublished note].
