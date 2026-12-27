---
title: "Health Informatics and Interoperability"
date: 2023-01-14
weight: 110
params:
  kind: lecture
  subtitle: "Can another hospital read our folder?"
  coverNote: "The picture is a simulated network."
  parts:
    - title: "Why records do not travel"
      chapters:
        - dir: information
          question: "When does a number become information?"
        - dir: records
          question: "Where does one patient's record really live?"
        - dir: levels
          question: "The file arrived and opened. Why is every answer wrong?"
        - dir: exchange
          question: "How do many hospitals share records without a wire between every two?"
    - title: "The shape of a record"
      chapters:
        - dir: structure
          question: "How do you write a record that a machine cannot misread?"
        - dir: messages
          question: "What do two hospital computers say to each other?"
        - dir: resources
          question: "How do you send a part of a folder and not lose the rest?"
        - dir: requests
          question: "How does one system ask another for exactly what it needs?"
        - dir: profiles
          question: "How can a perfectly valid record say nothing at all?"
    - title: "The meaning of a record"
      chapters:
        - dir: classification
          question: "Who decides which drawer a diagnosis goes into?"
        - dir: terminology
          question: "How can six words for one disease become one thing to a computer?"
        - dir: laboratory
          question: "When are two laboratory results the same result?"
        - dir: mapping
          question: "What gets lost when one code is turned into another?"
        - dir: context
          question: "The code is right. Why is the record still wrong?"
    - title: "Many places, one question"
      chapters:
        - dir: identity
          question: "How do you know that two records belong to one person?"
        - dir: quality
          question: "Can data collected for care answer a question for research?"
        - dir: common-model
          question: "Can hospitals answer together without sharing a single patient?"
        - dir: aggregate
          question: "Why count by hand what the computer already knows?"
        - dir: metadata
          question: "What must a file say about itself to be used again?"
    - title: "Trust, use and practice"
      chapters:
        - dir: privacy
          question: "Is a file without names anonymous?"
        - dir: access
          question: "Who may open a record, and how would we know that they did?"
        - dir: decision-support
          question: "When does a computer's advice help, and when is it noise?"
        - dir: adoption
          question: "Why does a good system fail in a good hospital?"
        - dir: practice
          question: "What does it take to send one record properly?"
---

One of the 303 heart patients falls ill in another town, and nobody there can read our
folder. Twenty-four chapters go from what a bare number means to a record that another
hospital can open, understand and trust. You can start here without any knowledge of
computers or R; the R code behind every number is one click away, and every chapter has
slides.
