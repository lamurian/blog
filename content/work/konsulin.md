---
title: "Konsulin"
description: "Open-source infrastructure for participant-controlled longitudinal health data, built with FHIR."
weight: 10
tags: [fhir, go, interoperability, data-standards, mental-health, coding-agents]
params:
  kind: work
---

## Problem

None of my workplaces shared a health data standard. Even within one study, each
data update could arrive in a different format.

My pipelines broke on every change. Most of my time went to cleaning data, and
little to analysis and reporting.

## Approach

The work moved upstream: standardise data at collection.

Konsulin is open-source infrastructure for participant-controlled longitudinal
health data. It connects individuals, healthcare practitioners and researchers
through interoperable, privacy-preserving infrastructure, so that real-world data
can be collected, and real-world evidence generated, transparently. It is built
with open standards such as FHIR.

The project covers:

- psychometric instruments and assessments;
- exercises for self-compassion, mindfulness and mental health;
- appointments with psychologists;
- health records that follow FHIR R4;
- role-based access control.

## Architecture

The backend aims for a Clean Architecture pattern with an API gateway, the entry
point for all client applications.

<ol class="arch" aria-label="Request path, from client to data">
<li><b>Clients</b><span>Frontend, mobile apps and external integrators. The web app serves pages from Go (Chi, templ, HTMX); only the assessment page is a React app.</span></li>
<li><b>API gateway (Go, Chi)</b><span>Authentication with SuperTokens magic links, then role-based authorization with Casbin, then routing.</span></li>
<li><b>Data</b>
<ul>
<li><b>Blaze</b><span>FHIR R4 server; primary health data</span></li>
<li><b>Redis</b><span>Sessions and cache</span></li>
<li><b>PostgreSQL</b><span>SuperTokens only</span></li>
</ul>
</li>
</ol>

The backend can also run as a party in a federation: a separate gateway, hosted
by Konsulin, connects hospitals, clinics and researchers. Without it, the
backend runs on its own.

Repositories:

- [konsulin-app](https://github.com/konsulin-care/konsulin-app): the web app
- [konsulin-api](https://github.com/konsulin-care/konsulin-api): the API gateway

## Outcomes

- People using Konsulin: [PLACEHOLDER: number of participants]
- Practitioners and clinics: [PLACEHOLDER: number]
- Assessments completed: [PLACEHOLDER: number]
- FHIR resources stored: [PLACEHOLDER: number]
- Time spent on data cleaning, before and after: [PLACEHOLDER: figures]

## How it was built

Konsulin was built with coding agents under human approval.

- **Toolchain:** mise installs pinned tool versions.
- **Git hooks:** lefthook runs the git hooks in both repositories. In the API, a
  commit is checked for file hygiene, lint and formatting; a push also runs the
  tests, the API scenario suite and a vulnerability scan.
- **Tests:** the API has unit tests, scenarios against the real router and live
  end-to-end journeys in containers.
- **CI:** the API's CI enforces the same gates as its git hooks.
- **Licence:** AGPL-3.0, with commercial licences available.

Role: [PLACEHOLDER: Aly's role in Konsulin]<br>
Team: [PLACEHOLDER: team size and roles]<br>
Dates: [PLACEHOLDER: start date and current stage]
