---
# The home page. All of its words are in this file: change the text between the
# quotes, keep the indentation. Text in [BRACKETS] is still to be filled in.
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
      text: "Standardising health data at the point of collection, with FHIR."
    research:
      kicker: "research"
      # Used only when no research line has been generated.
      title: "Research lines"
      text: "Research questions and their manuscripts."
    notes:
      kicker: "notes"
      title: "Working notes"
      # {total} becomes the number of published notes.
      text: "Published notes: {total}"
      # Used only when the notes have not been generated.
      text_without_total: "Published notes."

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
    lists:
      - title: "For employers"
        items:
          - "Role: digital health infrastructure engineer."
          - "Stack: Go, TypeScript and R, with FHIR and SNOMED CT."
          - "Working style: coding agents do delegated work, which I verify and approve."
          - "Based in Groningen, NL. Work arrangement: [REMOTE, HYBRID OR ON SITE]."
          - "Available from: [START DATE]."
      - title: "For collaborators"
        items:
          - "Research: each manuscript is shown with its status. Drafts appear by title only."
          - "Open source: code is on GitHub, linked under SEE ALSO."
          - "Shared ground: health data standards, starting with FHIR."
          - "How to get in touch: [PREFERRED CONTACT CHANNEL]."

  quirks:
    label: "QUIRKS"
    lines:
      - "This page is dressed as a Unix manual page. The flags above are not real, so please do not pipe patient data into it."
      - "The site works with JavaScript turned off, apart from the lecture slides."

  see_also:
    label: "SEE ALSO"
---

I am building towards health data that follows one standard from the moment it
is collected, so that less time goes to cleaning it and more to analysis and
reporting.
