---
title: "Health Informatics and Interoperability"
date: 2023-01-14
weight: 120
params:
  kind: lecture
  subtitle: "Can another hospital read our folder?"
  coverNote: "The picture is a simulated network."
  parts:
    - title: "Why records do not travel"
      chapters:
        - dir: information
          question: "When does a number become information?"
          data: [heart, cleveland]
          invented: "other meanings for one number"
        - dir: records
          question: "Where does one patient's record really live?"
          data: [heart, registers, district]
        - dir: levels
          question: "The file arrived and opened. Why is every answer wrong?"
          data: [heart, cleveland]
        - dir: exchange
          question: "How do many hospitals share records without a wire between every two?"
          data: [registers]
          simulated: "100,000 visits to an imagined network"
    - title: "The shape of a record"
      chapters:
        - dir: structure
          question: "How do you write a record that a machine cannot misread?"
          data: [heart, hospitals, followup]
          invented: "a referral form, an identity number and two typing slips"
        - dir: messages
          question: "What do two hospital computers say to each other?"
          data: [heart, terms]
          simulated: "1,000 results sent over a faulty line"
          invented: "one laboratory message and its patient, and two other hospitals' versions of a result"
        - dir: resources
          question: "How do you send a part of a folder and not lose the rest?"
          data: [heart, terms, bundle]
        - dir: requests
          question: "How does one system ask another for exactly what it needs?"
          data: [heart, clinic]
          simulated: "1,000 readings sent over a line that loses replies"
          invented: "visit dates and one mistaken record"
        - dir: profiles
          question: "How can a perfectly valid record say nothing at all?"
          data: [heart]
    - title: "The meaning of a record"
      chapters:
        - dir: classification
          question: "Who decides which drawer a diagnosis goes into?"
          data: [heart, terms, weekly-deaths]
          simulated: "200 visits, coded by two coders"
          invented: "one patient's chart, and the fees"
        - dir: terminology
          question: "How can six words for one disease become one thing to a computer?"
          data: [terms, heart]
          invented: "36 ward notes and cases with a known right answer"
        - dir: laboratory
          question: "When are two laboratory results the same result?"
          data: [results, catalogue, terms]
        - dir: mapping
          question: "What gets lost when one code is turned into another?"
          data: [heart, cleveland, terms, hospitals]
        - dir: context
          question: "The code is right. Why is the record still wrong?"
          data: [terms, heart, mind]
          invented: "one woman's record and the notes of imaginary patients"
    - title: "Many places, one question"
      chapters:
        - dir: identity
          question: "How do you know that two records belong to one person?"
          data: [registers, district]
        - dir: quality
          question: "Can data collected for care answer a question for research?"
          data: [heart, cleveland, hospitals]
          invented: "the date and author of one correction note"
        - dir: common-model
          question: "Can hospitals answer together without sharing a single patient?"
          data: [cleveland, hospitals]
          invented: "one hospital's habit of using another unit"
        - dir: aggregate
          question: "Why count by hand what the computer already knows?"
          data: [cases, reports, villages, children]
        - dir: metadata
          question: "What must a file say about itself to be used again?"
          data: [heart, cleveland]
          invented: "three file names on a shared drive"
    - title: "Trust, use and practice"
      chapters:
        - dir: privacy
          question: "Is a file without names anonymous?"
          data: [district, villages]
        - dir: access
          question: "Who may open a record, and how would we know that they did?"
          data: [access]
        - dir: decision-support
          question: "When does a computer's advice help, and when is it noise?"
          data: [clinic]
          simulated: "lost units in a tenth of the visits"
        - dir: adoption
          question: "Why does a good system fail in a good hospital?"
          data: []
          simulated: "5,000 mornings at a clinic desk"
          invented: "the desk and its numbers"
        - dir: practice
          question: "What does it take to send one record properly?"
          data: [heart, terms]
          invented: "a name, an identity number, a birth date and a visit day for one patient"
---

A patient from our folder of heart records falls ill in another town, and the doctor
there cannot tell what its numbers mean. Twenty-four chapters go from a bare number
to a record that another hospital can open, understand and trust.
