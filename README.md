# Re-SearchTerms (FORRT Edition)

**Re-SearchTerms** is an interactive research tool for exploring, comparing, and
reflecting on the meanings of key terms used in open scholarship and research
practice.

This repository documents the **FORRT Edition of Re-SearchTerms**, which adapts
the original tool to ingest, process, and visualise definitions from the
**FORRT (Framework for Open and Reproducible Research Training) glossary**
(English).

This repository is provided for **documentation, transparency, and reproducibility**
purposes and may later be forked or integrated into FORRT’s official GitHub
organisation.

---

## Background

Re-SearchTerms was originally developed as part of a doctoral research project
investigating conceptual ambiguity and terminological inconsistency in research
practice and open science discourse. The tool is designed to support researchers,
educators, and students in critically examining how commonly used terms are
defined across sources and contexts.

The FORRT Edition represents an adaptation of Re-SearchTerms to a community-curated
glossary, enabling systematic and reproducible exploration of FORRT definitions
using natural language processing and network-based visualisation techniques.

---

## Scope of this repository

This repository **does not host the FORRT glossary itself** and is **not an official
FORRT repository**.

Instead, it serves to:
- document the structure and logic of the FORRT-adapted Re-SearchTerms pipeline
- provide a transparent reference implementation
- support review, discussion, and potential future adoption by the FORRT community

---

## Project components

The FORRT Edition of Re-SearchTerms is organised across the following repositories:

- **Data pipeline**  
  https://github.com/msleungyi/re-searchterms-data  
  Reproducible ingestion and preprocessing of the FORRT glossary (English),
  including text cleaning and feature extraction.

- **Shiny app (this repository)**  
   https://msleungyi.shinyapps.io/re-searchterms-forrt/
   An interactive Shiny application for exploring definitions, co-occurrence
  networks, similarity structures, and linguistic properties.

- **Documentation repository (this repository)**  
  Conceptual overview, methodological context, and links to all components.

---

## Data source

All definitions used in the FORRT Edition are sourced from the **FORRT glossary
(English)**, maintained by the FORRT community and hosted on GitHub.
Only English entries are currently ingested.

The ingestion pipeline is designed to be transparent, version-controlled, and
extensible, allowing future updates as the glossary evolves.

---

## Status

**In development**

This repository is currently used to:
- document the FORRT-adapted implementation of Re-SearchTerms
- support corpus updates and pipeline refactoring
- prepare materials for potential future integration into FORRT infrastructure

---

## Authorship and contributions

Re-SearchTerms was originally conceived and developed by **Anna Yi Leung** as part
of her doctoral dissertation on conceptual clarity and terminology in research
practice.

During the course of the doctoral project, the tool was refined and extended
through collaboration with additional contributors, who supported the
development of specific functionalities and improvements.

**Project leaders**
- Anna Yi Leung (Project Leader)
- Daniel Kristanto (Co-Project Leader)

**Developed and maintained by**  
- Anna Yi Leung

**Core contributor(s)**  
- Daniel Kristanto – refinement of app functionality and analytical features
- The remaining part of the list is to be updated.

The project is designed to support ongoing community contributions. All
additional contributions are transparently documented through GitHub’s version
history.

---

## License

Data and scripts are released under a **Creative Commons Attribution 4.0 (CC BY 4.0)** license unless otherwise stated.

---

*Last updated: 23rd of January, 2026*



## Citation

Citation information will be provided once this implementation reaches a stable
release.
