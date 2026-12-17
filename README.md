# Standardizing Density Factors for Volumetric Haul Weight Estimation in Alaska Groundfish Surveys

This repository contains the analysis code, figures, tables, and implementation worksheet for the NOAA Technical Memorandum:

> Friedman, S. T., G. R. Hoff, C. B. Anderson, P. G. Rojas, and E. A. Laman. 2026. *Standardizing density factors for volumetric haul weight estimation in Alaska groundfish surveys*. U.S. Dep. Commer., NOAA Tech. Memo.

## Overview

The NOAA Alaska Fisheries Science Center's (AFSC) bottom trawl surveys monitor the status of marine ecosystems and inform the management and conservation of Alaska fisheries. When a survey catch is very large, haul weight is determined volumetrically using taxon-specific density factors.

Using 20 years of North Pacific Observer Program data (2005–2024), this project evaluates temporal and regional variability in catch density across nine groundfish taxa/complexes in the Bering Sea (EBS), Gulf of Alaska (GOA), and Aleutian Islands (AI). Through candidate linear model selection and year-blocked cross-validation, we establish statistically justified, standardized density factors to improve volumetric catch weight precision, streamline catch processing, and reduce ergonomic strain on survey staff.

### Taxa Evaluated

- Arrowtooth/Kamchatka flounder (*Atheresthes* sp.)
- Atka mackerel (*Pleurogrammus monopterygius*)
- Dusky rockfish (*Sebastes variabilis*)
- Giant grenadier (*Albatrossia pectoralis*)
- Northern rockfish (*Sebastes polyspinis*)
- Northern/Southern rock sole (*Lepidopsetta* sp.)
- Pacific cod (*Gadus macrocephalus*)
- Pacific ocean perch (*Sebastes alutus*)
- Yellowfin sole (*Limanda aspera*)

------------------------------------------------------------------------

## Repository Structure

``` text
standardized_densities/
├── code/
│   ├── run.R           # Main analysis pipeline (data cleaning, modeling, CV, and output)
│   ├── functions.R     # Helper functions for candidate model fitting and year-blocked CV
│   ├── figures.R       # Generates publication-ready temporal and regional density plots
│   └── tables.R        # Generates formatted summary and model comparison tables
├── data/
│   ├── 31-12-2004 to 01-01-2025_Observer Density Data.xlsx
│   └── combined_flatfish_observer_density_data.xlsx
├── outputs/            # Generated figures and tables
├── worksheet/          # Implementation worksheet for applying the standardized density framework
└── README.md
```

------------------------------------------------------------------------

## Requirements & Usage

### Prerequisites

- **R** (version $\ge 4.1$ recommended)
- **R Packages:** Automatically installed/loaded via `pacman` in `code/run.R`:
  - CRAN: `tidyverse`, `janitor`, `readxl`, `lme4`, `broom.mixed`, `kableExtra`, `ggtext`
  - GitHub: `afsc-gap-products/gapindex`

### Running the Analysis

1.  Clone this repository:

    ``` bash
    git clone https://github.com/SarahFriedman-NOAA/standardized_densities.git
    cd standardized_densities
    ```

2.  Ensure the observer data `.xlsx` files are placed in the `data/` directory.

3.  Run the main script from the repository root:

    ``` r
    source("code/run.R")
    ```

    All figures and tables will be written to `outputs/`.

------------------------------------------------------------------------

## NOAA README

This repository is a scientific product and is not official communication of the National Oceanic and Atmospheric Administration, or the United States Department of Commerce. All NOAA GitHub project code is provided on an ‘as is’ basis and the user assumes responsibility for its use. Any claims against the Department of Commerce or Department of Commerce bureaus stemming from the use of this GitHub project will be governed by all applicable Federal law.

Any reference to specific commercial products, processes, or services by service mark, trademark, manufacturer, or otherwise, does not constitute or imply their endorsement, recommendation or favoring by the Department of Commerce. The Department of Commerce seal and logo, or the seal and logo of a DOC bureau, shall not be used in any manner to imply endorsement of any commercial product or activity by DOC or the United States Government.

------------------------------------------------------------------------

## NOAA License

Software code created by U.S. Government employees is not subject to copyright in the United States (17 U.S.C. §105).

The United States/Department of Commerce reserve all rights to seek and obtain copyright protection in countries other than the United States for Software authored in its entirety by the Department of Commerce. To this end, the Department of Commerce hereby grants to Recipient a royalty-free, nonexclusive license to use, copy, and create derivative works of the Software outside of the United States.
