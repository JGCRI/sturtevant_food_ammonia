[![DOI](https://zenodo.org/badge/DOI/10.5281/zenodo.18432623.svg)](https://doi.org/10.5281/zenodo.18432623)

# sturtevant-etal_2027_CellReportsSustainability

**Global Food Security Impacts of Ammonia Market Shocks**

Jillian Sturtevant<sup>1</sup>, Page Kyle<sup>2</sup>, Xin Zhang<sup>1</sup>, Paul Wolfram<sup>2</sup>, Hassan Niazi<sup>2</sup>

<sup>1 </sup> Appalachian Laboratory, University of Maryland Center for Environmental Science (UMCES); <sup>2 </sup> Joint Global Change Research Institute, Pacific Northwest National Laboratory (JGCRI-PNNL)

\* corresponding author: pkyle@pnnl.gov

## Abstract

Using ammonia to mitigate CO<sub>2</sub> emissions from maritime shipping puts a pressure on global ammonia supply, whose impacts on food security have not been quantified. Ammonia is the prime source of nitrogen used in fertilizers. At the same time, ammonia demands for decarbonizing shipping fuels may exceed those for agriculture. This study uses GCAM to provide a first integrated quantitative analysis of the net impacts of simultaneous supply and demand shocks to ammonia markets globally, together and in isolation, across food and energy systems through the mid-21st century.

This repository contains key data files, model, and scripts used to support the analysis in the manuscript referenced below.

## Journal reference

TBD

## Repository Overview

The folder structure and scripts used in this analysis are described below. Each folder contains a `README.md` file with more details.

| Folders                  | Description                                                                                                                                                                                                                                |
| ------------------------ | ------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------ |
| [`data/`](/data/)       | Input data files used in the analysis. See [data readme](data/README.md) for more details                                                                                                                                                   |
| [`model/`](/model/)     | GCAM model used in the analysis. Should be cloned from the [GCAM repository](https://github.com/jpstur470/gcam-core). See [model](#model) for the version details and [model readme](model/README.md) for more information on the model setup |
| [`figures/`](/figures/) | Figures from analysis scripts in the repo. See [figures readme](figures/README.md) for more details                                                                                                                                         |

The main scripts and files used in the analysis are:

| Files                                          | Description                                                                             |
| ---------------------------------------------- | --------------------------------------------------------------------------------------- |
| [ `load.R`](load.R)                           | R script to extract GCAM output data using `rgcam` and load key environment variables |
| [ `figures.R`](figures.R)                     | R script to generate figures in the manuscript                                          |
| `food_ammonia.proj`                          | GCAM output data project file generated from `load.R` using `rgcam`                 |
| [ `queries_ammonia.xml`](queries_ammonia.xml) | XML file containing GCAM queries used in `load.R`                                     |

## Reproduce my experiment

For first-time users of GCAM, follow the guidance on [GCAM wiki](http://jgcri.github.io/gcam-doc/toc.html) to setup GCAM or for background knowledge.

### Model

| Model | Version | Repository Link                                                        | DOI                                                                                                        |
| ----- | ------- | ---------------------------------------------------------------------- | ---------------------------------------------------------------------------------------------------------- |
| GCAM  | v7.2    | https://github.com/jpstur470/gcam-core (branch: `gpk/paper/agu2024`) | [![DOI](https://zenodo.org/badge/DOI/10.5281/zenodo.11481167.svg)](https://doi.org/10.5281/zenodo.11481167) |
| R     | 4.5.1   | [https://cran.r-project.org/](https://cran.r-project.org/)              | -                                                                                                          |

### Steps

High-level steps to reproduce the analysis are:

1. Clone this repository:

```bash
git clone https://github.com/JGCRI/sturtevant_food_ammonia.git
```

You will **_not_** need raw GCAM model files to run the analysis scripts, but if you want to get them, initialize and update the submodules:

```bash
cd sturtevant_food_ammonia
git submodule update --init model/gcam-core
```

<details>

<summary>To regularly update the GCAM model</summary>
To stay up to date with the latest GCAM model changes, you can periodically run:

```bash
git submodule update --remote model/gcam-core
```

or manually update it by pulling changes in the folder by `cd model/gcam-core`, running `git pull`, and then returning to the root directory `cd ../../` and registering the submodule `git add model/gcam-core`.

</details>

2. Run [`figures.R`](figures.R) to generate figures in the manuscript
3. Run [`load.R`](load.R) to set up the R environment, install required packages, and load GCAM output data

   - Set `INSTALL_PACKAGES <- TRUE` in [`load.R`](load.R) to install required packages
   - Set `QUERY_GCAM <- TRUE` in [`load.R`](load.R) to re-query GCAM output data.
     - This requires GCAM output database to be present in [`outputs/database_basexdb`](./outputs/database_basexdb) folder. See [model readme](model/README.md) for instructions to run GCAM and generate the output database.

> Detailed instructions are in the `README.md` files in each folder (e.g., in [data](data/README.md), [model](model/README.md), and [figures](figures/README.md) folders).

### Outputs

GCAM output project `food_ammonia.proj` contains the relevant results of the analysis.

The raw GCAM output database will be in the [`outputs/database_basexdb`](./outputs/database_basexdb) folder and could be produced by running GCAM with instructions in the [model readme](model/README.md).

Analysis outputs `food_ammonia.proj` are generated by the [`load.R`](load.R) script. GCAM output database should be produced before running `load.R` with `QUERY_GCAM <- TRUE`.

## Contact

Open an issue on this repository by navigating to the [Issues tab](https://github.com/JGCRI/sturtevant_food_ammonia/issues) or contact the corresponding author.
