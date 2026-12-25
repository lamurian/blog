---
title: "Caddie"
description: "An AI-assisted job application workflow that stops for your approval before it submits anything."
weight: 20
tags: [coding-agents, go]
params:
  kind: work
---

## Problem

A job search means finding postings, tailoring a resume and cover letter to each,
filling forms and following up. An assistant can carry that load, but the
decision to apply stays with the applicant: a caddie carries the bag, knows the
course and advises on the shot, but the player takes the swing.

Motivation: [PLACEHOLDER: why Aly started Caddie]

## Approach

Caddie is a single Go binary plus an Agent Skill that any coding agent can load.
It:

- finds postings on EU job boards and organisation portals, ranks them against
  your history and preferences, and remembers what you rejected;
- writes a tailored resume and cover letter in which every claim traces back to
  your `history/` files, rendered to PDF with Quarto;
- fills forms in a sandboxed browser and stops for your approval before
  submitting;
- tracks follow-ups and deadlines.

It never submits on its own. Login walls and CAPTCHAs become a manual checklist,
and so does applying through an organisation portal.

## Architecture

<ol class="arch" aria-label="From request to result">
<li><b>You</b><span>Ask in plain words, such as "find jobs" or "apply &lt;slug&gt;".</span></li>
<li><b>Coding agent with the Caddie skill</b><span>Pi, Goose, Claude Code and others, driven remotely through Paseo.</span></li>
<li><b>caddie (one Go binary)</b><span>Driven by the agent; every command also works by hand. It uses:</span>
<ul>
<li><b>history/</b><span>The only source of facts for resumes and letters</span></li>
<li><b>Quarto</b><span>Renders the PDFs</span></li>
<li><b>Sandboxed browser</b><span>Runs in Docker; fills forms behind the submit gate</span></li>
</ul>
</li>
</ol>

Repository: [lamurian/caddie](https://github.com/lamurian/caddie)

## Outcomes

- Postings found and ranked: [PLACEHOLDER: number]
- Applications submitted with Caddie: [PLACEHOLDER: number]
- Interviews from those applications: [PLACEHOLDER: number]
- Time per application, before and after: [PLACEHOLDER: figures]
- People using Caddie: [PLACEHOLDER: number]

## How it was built

- **Status:** alpha. Every development phase is done: discovery on boards and
  portals, verified tailoring and rendering, the sandboxed browser with the
  submit gate, archiving and follow-ups.
- **Toolchain:** `mise install` sets up pinned Go, Quarto, linters and git hooks.
- **Checks:** `caddie verify` and `caddie keywords` check each resume draft, and
  `caddie validate` checks the configuration files against their schemas.
- **Agent workflow:** the agent loads the skill from the repository by itself.
  A scheduled search never applies.

Role: [PLACEHOLDER: Aly's role in Caddie]<br>
Team: [PLACEHOLDER: other contributors, if any]<br>
Dates: [PLACEHOLDER: start date and current stage]
