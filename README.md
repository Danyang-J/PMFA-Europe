# PMFA Plastic Release Model for Europe

This repository contains the R code, input data, and results of a probabilistic material flow analysis (PMFA) model for 30 European countries: the EU-27, Norway, Switzerland, and the United Kingdom. The model covers 45 product categories in 11 product sectors and estimates macro- and microplastic emissions to soil and water for each country in 2020.

The model includes seven polymers: low-density polyethylene (LDPE), high-density polyethylene (HDPE), polypropylene (PP), polystyrene (PS), expanded polystyrene (EPS), polyvinyl chloride (PVC), and polyethylene terephthalate (PET).

## Background

The model is based on the plastic release model of Jiang and Nowack (2025). A simplified version with synthetic input data is available in [PMFA-Plastic-release-model](https://github.com/Danyang-J/PMFA-Plastic-release-model) and shows the data structure and workflow. This repository contains the full European model with country-specific input data.

A PMFA model needs two types of input data: input masses and transfer coefficients (TCs). A TC is the fraction of mass that goes from one compartment to the next. Both are described by probability distributions. In each Monte Carlo iteration, all parameters are sampled from their distributions and the mass balance is solved. The results are therefore distributions, which show the uncertainty of the inputs.

Results are calculated for each country and aggregated for all 30 countries. The aggregate is labelled `EU` in the outputs. The data sources and assumptions are described in the supporting information of the associated study.

## Repository structure

``` text
.
├── Code/                  R scripts (run 00_MasterScript.R)
├── Input/
│   └── FeedData.xlsx      All input masses and transfer coefficients
├── Results/
│   ├── Graphs/            Maps and figures
│   └── Tables/            Emission factors, emissions, end-of-life flows, and flow tables
├── Charts/                Flow charts (PDF and TeX)
├── LICENSE
└── README.md
```

## Model workflow

`Code/00_MasterScript.R` runs the whole model:

1.  `01_InputFormatting.R` reads the input masses and TCs, assigns their probability distributions, and normalizes the outgoing flows.
2.  `02_SpecialFlowsMod1.R` and `03_SpecialFlowsMod2.R` calculate TCs that need extra parameters, such as those for textiles and flushing.
3.  `04_Merging.R` combines the TCs for technosphere flows and emission flows into one matrix.
4.  `05_CalculationScript.R` solves the mass balance for each country and polymer with Monte Carlo simulation.
5.  Scripts `06`–`08` export emission factors, emissions, end-of-life flows, and the results for Europe.
6.  Scripts `09` create the figures: emission maps (`09.1`), heatmaps by polymer and product (`09.2`), country groups and GDP per capita (`09.3`), differences among countries and environmental compartments (`09.4`), emissions by product (`09.5`), and uncertainty (`09.6`).
7.  `10_DataForWriting.R` prepares the numbers reported in the study.
8.  Scripts `11` create the flow charts in `Charts/`.

The default number of Monte Carlo iterations is 10,000 (`SIM <- 10^4` in the master script).

## Requirements

The model runs in R and needs the following packages:

``` r
install.packages(c(
  "openxlsx", "trapezoid", "mc2d", "xlsx", "dplyr", "readr", "writexl",
  "stringr", "purrr", "tidyr", "ggplot2", "sf", "rnaturalearth",
  "rnaturalearthdata", "viridis", "patchwork", "scales", "ggpattern",
  "ggrepel", "cowplot", "sm"
))
```

The maps also need [rnaturalearthhires](https://github.com/ropensci/rnaturalearthhires). The `xlsx` package needs Java. To compile the flow charts from the TeX files, LaTeX is needed.

## Quick start

Clone the repository and run the master script from the repository root:

``` bash
git clone https://github.com/Danyang-J/PMFA-Europe.git
cd PMFA-Europe
Rscript Code/00_MasterScript.R
```

The scripts use paths relative to the repository root and create the output folders automatically. The run time depends on the computer and the number of iterations.

To use another input file, put it in `Input/` and change `excel.file <- "FeedData.xlsx"` in `Code/00_MasterScript.R`.

## Input data

`Input/FeedData.xlsx` contains all input parameters:

| Sheet | Content |
|----|----|
| `ReadMe` | Description of the sheets |
| `Input` | Input masses of production, manufacturing, and consumption |
| `MFA1` | TCs for technosphere flows: production and the distribution from product sectors to product categories |
| `MFA2` | TCs for technosphere flows: waste collection, treatment, and recycling |
| `EM1` | TCs for emission flows from pre- and post-consumer processes |
| `EM2` | TCs for emission flows during use, including littering and dumping |
| `EM3` | TCs for emission flows at end-of-life, including composting, wastewater treatment, sludge application, and air deposition |
| `Textiles` | Parameters for textile emissions |
| `Flushing` | Parameters for emissions through flushing |
| `Label` | Compartment names used in the figures |
| `GeoCode` | Country names, codes, and population |

## Outputs

| Folder | Content |
|----|----|
| `Results/Emissions/` | Monte Carlo results for each country and polymer (`.Rdata`, not included in the repository because of their size) |
| `Results/Tables/` | Emission factors, emissions, end-of-life flows, and flow tables |
| `Results/Graphs/` | Maps and figures, including emissions by product and uncertainty for each country |
| `Charts/` | Flow charts for each country and polymer, and for all polymers combined |

The flow chart for all 30 countries and polymers combined is [Charts/Chart_Aggregated_Plastic_EU.pdf](Charts/Chart_Aggregated_Plastic_EU.pdf).

## Citation

If you use this model, please cite the archived version:

> Jiang, D., & Nowack, B. (2026). *Plastic release model for 30 European countries based on probabilistic material flow analysis* (v1.0) [Software]. Zenodo. <https://doi.org/10.5281/zenodo.24824236>

The citation of the associated study will be added after publication. For the underlying model, please cite:

> Jiang, D., & Nowack, B. (2025). Reconciling plastic release: Comprehensive modeling of macro- and microplastic flows to the environment. *Environmental Pollution, 383*, 126800. <https://doi.org/10.1016/j.envpol.2025.126800>

``` bibtex
@article{jiang2025reconciling,
  title   = {Reconciling plastic release: Comprehensive modeling of macro- and microplastic flows to the environment},
  author  = {Jiang, Danyang and Nowack, Bernd},
  journal = {Environmental Pollution},
  volume  = {383},
  pages   = {126800},
  year    = {2025},
  doi     = {10.1016/j.envpol.2025.126800}
}
```

## License

This repository is licensed under the [Apache License 2.0](https://www.apache.org/licenses/LICENSE-2.0). See `LICENSE` for the full text.
