---
title: Fixture shared file name
description: Fixture note that names fixture-private-plan.md by its file name.
date: 2026-04-04T04:04:04Z
tags:
  - privacy
---
## Mentions

The file fixture-private-plan.md is private, and so is fixture-private-string.
Inline code `fixture-private-plan` is covered too.

```bash
cat Resources/fixture-private-plan.md
```

A longer name such as fixture-private-plan-v2 is a different token and stays.

## Short names

A fixturediary is an ordinary word here and stays.

```text
fixturediary.md
Resources/fixturediary.md
[[fixturediary]]
[[fixturediary|my diary]]
```

A note that cannot be read is private too: [[fixture-broken-note]].

## Capitals and file names

Capitals do not hide a name, and Afixture-private-plan is still another token.

```text
Fixture-Private-Plan.md
FIXTURE-PRIVATE-STRING
FixtureDiary.md
[[FIXTUREDIARY|a label]]
Resources/Fixture_Private Ledger.md
fixture_private ledger
Fixture-Private-Ledger
```

## Shared names and headings

A file name that a published note also has stays.

```text
AGENTS.md
.pi/extensions/AGENTS.md
[[fixturediary#first entry|a label]]
```

## Titles

- A label that is the title: [[fixture-private-plan|CANARY-UNPUBLISHED private plan]].
- A label that is the file name: [Fixture Private Plan](fixture-private-plan.md).
- Another label stays: [[fixture-private-plan|an internal plan]].
- A title inside a label: [see the CANARY-UNPUBLISHED private plan](fixture-private-plan.md).

The canary-unpublished
private PLAN is described elsewhere. So says CANARY-UNPUBLISHED broken: the
second colon makes this invalid YAML.

| Title | Note |
|---|---|
| CANARY-UNPUBLISHED capital flag | in a table |

```text
CANARY-UNPUBLISHED  quoted flag
```

An almanac is an ordinary word here. As a label it goes: [[fixturealmanac|Almanac]]
and [almanac](Resources/fixturealmanac.md).

The Fixture pipeline plan is also a published title and stays in prose, but not
as a label: [[fixture-private-twin|Fixture pipeline plan]].
