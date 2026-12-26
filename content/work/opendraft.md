---
title: "OpenDraft"
description: "An open standard and editor for academic writing: plain text, offline, and kept in Git."
weight: 15
tags: [data-standards, scientific-publishing, reproducibility, go, coding-agents]
params:
  kind: work
---

## Problem

Academic writing has no shared structure. Each paper keeps its authors,
affiliations, references and sections in its own way, inside a word processor
file or a publisher's form.

Mistakes surface late. A missing affiliation or a broken citation often turns up
only at submission, and the same details are typed again for each journal.

## Approach

OpenDraft gives every manuscript the same structure from the first draft, in a
format that stays easy to write.

- **Standard:** a published protocol defines what a manuscript must contain, so
  software can check it on every commit.
- **Easy to author:** text is Quarto Markdown, with one file per section. Authors
  and abstract are short YAML files, and references are BibTeX.
- **Offline:** drafts are stored on your own device. Write without a connection
  and push when you are back online.
- **Git first:** the repository is the source of truth. History, suggestions and
  review comments live beside the text.

You can write in the web editor or in any text editor. A manuscript stays
readable without OpenDraft.

## Architecture

<ol class="arch" aria-label="From author to Git repository">
<li><b>Author</b><span>Writes in the browser, or in a text editor with the command-line tool.</span></li>
<li><b>Web editor (TypeScript, installable)</b><span>Runs Git inside the browser and keeps drafts on the device.</span></li>
<li><b>Small Go server</b><span>Handles GitHub sign-in and pull requests. It stores no manuscripts.</span></li>
<li><b>Git repository</b><span>Holds the manuscript, its references and its reviews.</span></li>
</ol>

**Protocol:** an RDF vocabulary with SHACL rules. Each manuscript project records
the exact version it follows.

Repository: [konsulin-care/opendraft](https://github.com/konsulin-care/opendraft)<br>
Try it: [publish.konsulin.care](https://publish.konsulin.care)

## Outcomes

- I use it for my own research: three manuscripts on citizen science for mental
  health follow the OpenDraft structure.
- The first,
  ["Whose experience counts?"](/research/citizen-science/case-series-review/), is
  in review.
- The web editor is online, and the command-line tool is on npm.

## How it was built

OpenDraft was built with coding agents under human approval.

- **Tests first:** each feature starts with a failing test.
- **Decisions:** 30 architecture decision records explain why it works as it does.
- **CI:** checks tests, security, code complexity and the protocol files.
- **Next:** DOIs through Zenodo, and registries for finding publications.
- **Licence:** AGPL-3.0.

Role: founder<br>
Dates: August 2026 to present, in active development
