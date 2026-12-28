---
# The home page. All of its words are in this file: change the text between the
# quotes, keep the indentation.
# Keep each value inside its quotes. A double quote within the text is written \"
# The paragraph under the headline is at the bottom, after the last "---".
# The GitHub and LinkedIn links are in hugo.toml (params.social).
description: "Digital health infrastructure engineer. I build the infrastructure that standardises health data at the source."
params:
  name:
    label: "NAME"
    who: "Aly Lamuri"
    role: "Digital Health System Architect"

  synopsis:
    label: "SYNOPSIS"
    text: "lamuri [--fhir] [--go] [--typescript] [--r] [--agents] <health-data-problem>"

  intro:
    label: "DESCRIPTION"
    headline: "I design the infrastructure that standardises health data for research"
    story_button: "read the story"
    work_button: "see the work"
    # The site address and "cv.txt" are added after this word.
    cv_command: "curl -L"
    status: "Groningen, NL"
    # Left out on narrow screens.
    status_more: "open to digital health roles and research collaborations"

  history:
    label: "HISTORY"
    beats:
      - title: "No shared standard"
        text: "None of my workplaces shared a health data standard. Even within one study, each data update could arrive in a different format."
      - title: "Broken pipelines"
        text: "My pipelines broke on every change. Most of my time went to cleaning data, and little to analysis and reporting."
      - title: "Moving upstream"
        text: "So I moved the work upstream, to standardise data when it is collected, with Konsulin and FHIR. I build it with coding agents, and a human approves their work."

  examples:
    label: "EXAMPLES"
    konsulin:
      kicker: "case study"
      title: "Konsulin"
      text: "Health data, standardised at collection with FHIR."
    opendraft:
      kicker: "case study"
      title: "OpenDraft"
      text: "Academic writing as plain text, offline, kept in Git."
    research:
      kicker: "research"
      title: "Citizen science"
      text: "What separates success from failure in mental health?"

  environment:
    label: "ENVIRONMENT"
    flags:
      - flag: "--os"
        text: "GNU/Linux"
      - flag: "--language"
        text: "Go, TypeScript, R"
      - flag: "--standard"
        text: "FHIR, SNOMED CT"
      - flag: "--agent"
        text: "decide, delegate, verify, approve"

  compatibility:
    label: "COMPATIBILITY"
    cards:
      - title: "Hiring"
        text: "Remote digital health infrastructure roles."
        link: "read the CV"
        page: "cv/"
      - title: "Collaborating"
        text: "Health data standards and research, starting with FHIR."
        link: "message me on LinkedIn"
        # The name of a link in hugo.toml (params.social).
        social: "linkedin"

  quirks:
    label: "QUIRKS"
    flags:
      - flag: "--psychology"
        text: "Reads a data problem as a problem about people, too."
      - flag: "--philosophy"
        text: "Asks what a field means before asking how to store it."
      - flag: "--linux"
        text: "Runs GNU/Linux."
      - flag: "--plain-text"
        text: "Keeps work in text files and Git."
---

Building an open platform that standardises health data collection, so that less
time goes to cleaning it and more to analysis.
