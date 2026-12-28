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
    text: "aly lamuri — digital health infrastructure engineer"

  synopsis:
    label: "SYNOPSIS"
    text: "lamuri [--fhir] [--go] [--typescript] [--r] [--agents] <health-data-problem>"

  intro:
    label: "DESCRIPTION"
    headline: "Health data lives in silos. I build the infrastructure that standardises it at the source."
    story_button: "read the story"
    work_button: "see the work"
    # The site address and "cv.txt" are added after this word.
    cv_command: "curl -L"
    status: "Groningen, NL · open to digital health roles and research collaborations"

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
    rows:
      - name: "os"
        value: "GNU/Linux"
      - name: "languages"
        value: "Go, TypeScript, R"
      - name: "standards"
        value: "FHIR, SNOMED CT"
      - name: "agents"
        value: "decide, delegate, verify, approve"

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

  see_also:
    label: "SEE ALSO"
---

I am building towards health data that follows one standard from the moment it
is collected, so that less time goes to cleaning it and more to analysis and
reporting.
