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

1. **Clients**
   Frontend, mobile apps and external integrators. The web app serves pages from
   Go (Chi, templ, HTMX); only the assessment page is a React app.
2. **API gateway (Go, Chi)**
   Authentication with SuperTokens magic links, then role-based authorization
   with Casbin, then routing.
3. **Data**
   - **Blaze**
     FHIR R4 server; primary health data
   - **Redis**
     Sessions and cache
   - **PostgreSQL**
     SuperTokens only

The backend can also run as a party in a federation: a separate gateway, hosted
by Konsulin, connects hospitals, clinics and researchers. Without it, the
backend runs on its own.

Repositories:

- [konsulin-app](https://github.com/konsulin-care/konsulin-app): the web app
- [konsulin-api](https://github.com/konsulin-care/konsulin-api): the API gateway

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

* **Role:** founder
* **Team:** led by me, with open-source contributors
* **Dates:** June 2024 to present, in active development
