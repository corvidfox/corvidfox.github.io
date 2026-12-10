# Portfolio Website
 
Welcome! This repository contains my personal portfolio website, built with [Quarto](https://quarto.org/) and hosted through GitHub Pages.
 
The site showcases my work across epidemiology, computational biology, health informatics, data engineering, and business analytics. Projects highlight my technical contributions, analytical approaches, research deliverables, and lessons learned.

**[View Live Site](https://corvidfox.github.io/)**

## Purpose

This portfolio brings together academic research, professional work, and independent projects to demonstrate how I approach complex data problems across different domains.

Projects include:

- **Computational biology & epidemiology:** Epigenome-wide association studies (EWAS), meta-analysis, genomic annotation, and statistical methodology.
- **Health informatics & data engineering:** Record linkage, data integration, ETL workflows, and reproducible research pipelines.
- **Statistical analysis & research methods:** Study design, data harmonization, analytical workflows, and scientific reporting.
- **Dashboard development & business intelligence:** Interactive applications, SQL-driven analytics, data visualization, and stakeholder-oriented reporting.

Each project page provides context, methods, specific contributions, deliverables, and reflections where appropriate.

## Site Features

- **Filterable project browser:** Browse projects by research domain, methods, programming languages, deliverables, and tools.
- **Search & sorting:** Find relevant projects through keyword search and customizable sorting.
- **Responsive design:** Accessible layouts for desktop and mobile browsing.
- **Light & dark themes:** Custom SCSS styling built on Bootstrap.
- **Supporting materials:** Links to project repositories, analytical reports, and interactive applications where available.

## Structure

- **Homepage (`index.qmd`):** Background, experience, education, and research interests.
- **Projects (`projects/index.qmd`):** Searchable, filterable project listing.
- **Project Posts (`projects/posts/`):** Individual project descriptions and documentation.
- **Reports (`projects/reports/`):** Extended analytical reports and supporting materials.

Project pages are authored in Quarto (`.qmd`) with structured YAML metadata.

A Python script extracts project metadata into JSON, which is used by a custom JavaScript interface to generate project cards and provide interactive filtering.

## Deployment

The website is rendered using Quarto and deployed through GitHub Pages from the `docs/` directory.

Custom light and dark themes are implemented through SCSS overrides. The project browser uses HTML, CSS, and vanilla JavaScript, with Python handling metadata extraction.

