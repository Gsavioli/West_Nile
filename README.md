# West Nile Virus Risk Modeling in Switzerland

[![R](https://img.shields.io/badge/R-4.3%2B-blue.svg)](https://www.r-project.org/)
[![RStudio](https://img.shields.io/badge/RStudio-2023%2B-75AADB.svg)](https://www.rstudio.com/)
[![License: MIT](https://img.shields.io/badge/License-MIT-yellow.svg)](https://opensource.org/licenses/MIT)
[![Status](https://img.shields.io/badge/Status-Active-success.svg)]()
[![DOI](https://img.shields.io/badge/DOI-pending-lightgrey.svg)]()

Repository for the project on West Nile Risk-Mapping for Switzerland (Savioli, Zahri, Goepp, Guélat, Magouras). Project timeline: 2024-2025.

This repository contains the full pipeline used for modeling and analysing the epidemic risk of West Nile Virus (WNV) in Switzerland based on climate data, mosquito abundance, bird population, and elevation. The analysis is structured into modular R scripts and produces both historical and climate projection-based insights.

---

## Table of Contents

- [Repository Structure](#repository-structure)
- [Requirements](#requirements)
- [Reproducible Environment Setup](#reproducible-environment-setup)
- [Input Data](#input-data)
- [How to Run the Analysis](#how-to-run-the-analysis)
- [Outputs](#outputs)
- [Citation](#citation)
- [License](#license)
- [Contributing](#contributing)
- [Contact](#contact)
- [Affiliations](#affiliations)
- [Acknowledgements](#acknowledgements)

---

## Repository Structure

```
West_Nile/
|
├── scripts/
│   ├── 00_utils/                       # General functions and helpers
│   ├── 01_data_processing/             # Loading and pre-processing input data
│   ├── 02_R0_analysis/                 # Calculation of R0 values from input data
│   ├── 03_climate_change_analysis/     # Comparison of historical vs future scenarios
│   ├── 04_elevation_analysis/          # Spatial correlation with elevation
│   ├── 05_metadata/                    # Metadata preparation and summary
│   └── 06_sensitivity_analysis/        # Perform sensitivity analysis (Temperature and M/B ratio)
│   └── mosquito_population_model/      # Modelling the abundance of adult female mosquitoes
│
├── output/                             # Outputs of corresponding R scripts
│   ├── 02_R0_analysis/             
│   ├── 03_climate_change_analysis/
│   ├── 04_elevation_analysis/
│   ├── 05_metadata/                    # Store the metadata
│   └── 06_sensitivity_analysis/        # Store sensitivity analysis plots
│
├── LICENSE                             # License regulation for using and sharing this project
│
├── CITATION.cff                        # Citation metadata for GitHub
│
├── .Rprofile/renv.lock/West_Nile.Rproj # Files for reproducing R environment
│
└── README.md                           # You're reading it!
```

---

## Requirements

This project uses **R (≥ 4.3)** and the following R packages:
- `terra`, `sf`
- `dplyr`
- `ggplot2`, `rasterVis`, `RColorBrewer`
- `lubridate`
- `magick`
- `future`
- `exactextractr`
- `openxlsx`

You can install all required packages using the [`renv`](https://rstudio.github.io/renv/) method below for reproducibility.

---

## Reproducible Environment Setup

We use [`renv`](https://rstudio.github.io/renv/) to snapshot and restore the R environment.

### Step 1: Clone the repository

To clone the repository, install git bash and clone the repository into one of your local folders.

```bash
cd <your folder>
git clone https://github.com/Gsavioli/West_Nile.git
cd West_Nile
```

### Step 2: Open the R project

Open the `West_Nile.Rproj` project in **RStudio**. Run this line in the R console to initialize the environment:

```r
install.packages("renv")
renv::restore()
```

This will install all the packages required to run the scripts.

---

## Input Data

**Input data (NetCDF, rasters, etc.) are not stored on GitHub** due to size limits. Please place your raw data for use in the R0 model in a separate `data/` folder **at the root** of the repository with this structure:
Please note that in the structure below, the mosquito and temperature data files are created in the mosquito population model, and by processing raw data from MeteoSwiss, respectively.
Scripts for the mosquito model are found here: scripts/mosquito_population_model/
Scripts for processing temperature data are found here: scripts/01_data_processing/


```text
data/
│
├── processed/
│
├── raw/
│   ├── bird/
│       ├── amsel.tif
│       ├── elster.tif
│       ├── haussperling.tif
│       ├── nebelkrähe.tif
│       └── stockente.tif
│   ├── elevation/
│       └── DHM200.asc
│   ├── mosquito/
│       ├── culex_2000_2023_modified_larvae_threshold0999.nc
│       ├── culex_2025_2040_modified_larvae_threshold0999_RCP26.nc
│       ├── culex_2025_2040_modified_larvae_threshold0999_RCP45.nc
│       └── culex_2025_2040_modified_larvae_threshold0999_RCP85.nc
│   ├── swiss_borders/
│       ├── swissBOUNDARIES3D_1_5_TLM_HOHEITSGEBIET.cpg
│       ├── swissBOUNDARIES3D_1_5_TLM_HOHEITSGEBIET.dbf
│       ├── swissBOUNDARIES3D_1_5_TLM_HOHEITSGEBIET.prj
│       ├── swissBOUNDARIES3D_1_5_TLM_HOHEITSGEBIET.shp
│       ├── swissBOUNDARIES3D_1_5_TLM_HOHEITSGEBIET.shx
│       ├── swissBOUNDARIES3D_1_5_TLM_KANTONSGEBIET.cpg
│       ├── swissBOUNDARIES3D_1_5_TLM_KANTONSGEBIET.dbf
│       ├── swissBOUNDARIES3D_1_5_TLM_KANTONSGEBIET.prj
│       ├── swissBOUNDARIES3D_1_5_TLM_KANTONSGEBIET.shp
│       └── swissBOUNDARIES3D_1_5_TLM_KANTONSGEBIET.shx
│   ├── temperature/
│       ├── CH2018_2030_2040_avgr_RCP26.nc
│       ├── CH2018_2030_2040_avgr_RCP45.nc
│       ├── CH2018_2030_2040_avgr_RCP85.nc
│       ├── obs_temp_04_08.nc
│       ├── obs_temp_09_13.nc
│       ├── obs_temp_14_18.nc
│       └── obs_temp_19_23.nc
```

Where the subfolder `processed/` will contain the future pre-processed `raw/` data ready for the data analysis step.

Modify paths in `01_data_processing` scripts if your structure differs.

---

## How to Run the R0 Analysis

Before running the R0 analysis, the mosquito model should be run to provide a dataset with adult female mosquito abundance for each period of interest.
The script used for this can be found in scripts/mosquito_population_model/. 

Then, to run the full R0 analysis pipeline, follow the numerical order of the script folders. Each step builds upon the output of the previous one. You should:

**0. Start with the utility functions:**

All the utility functions related to each step are called one to another in each script.

**1. Preprocess input data:**

```r
source("scripts/01_data_processing/Elevation_Extract.R")
source("scripts/01_data_processing/Mosquito_Extract.R")
source("scripts/01_data_processing/Temperatures_Extract.R")
source("scripts/01_data_processing/Bird_Extract.R")
```

**2. Compute R0 values:**

```r
source("scripts/02_R0_analysis/R0_Summary_Script.R")
```

**3. Analyze climate change impact:**

```r
source("scripts/03_climate_change_analysis/R0_Climate_Change_Script.R")
```

**4. Run elevation correlation:**

```r
source("scripts/04_elevation_analysis/R0_Elevation_Script.R")
```

**5. Create metadata tables:**

```r
source("scripts/05_metadata/051_Metadata_Script.R")
source("scripts/05_metadata/052_Metadata_Analysis.R")
```

**6. Perform sensitivity analysis:**

```r
source("scripts/06_sensitivity_analysis/Sensitivity_Analysis_Script.R")
```

Each script writes intermediate results to the `output/` folder and uses the structure under `data/`.

---

## Outputs

- R0 rasters and figures in `output/02_R0_analysis/rasters/` and `output/02_R0_analysis/figures/` respectively
- Climate scenario comparisons rasters, tables and figures in `output/03_climate_change_analysis/rasters/`, `output/03_climate_change_analysis/tables/` and `output/03_climate_change_analysis/figures/` respectively
- Elevation analysis plots in `output/04_elevation_analysis/plots/`
- Metadata tables with the various R0 values per municipality (either canton or commune) in `output/05_metadata/`

---

## Citation

If you use this software or methodology in your research, please cite both the software repository and the manuscript.

### Citing the Software Repository

Click the **"Cite this repository"** button at the top of the GitHub page, or use the citations below:

#### BibTeX (Software)
```bibtex
@software{Savioli_West_Nile_2025,
  author = {Savioli, Giulia, Zahri, Reda and Goepp, Lilian},
  title = {Risk Mapping of West Nile Virus for Switzerland},
  year = {2026},
  url = {https://github.com/Gsavioli/West_Nile},
  version = {1.0.0}
}
```

#### APA (Software)
```
Savioli, G., Zahri, R. & Goepp, L. (2026). Risk Mapping of West Nile Virus for Switzerland (Version 1.0.0) [Computer software]. https://github.com/Gsavioli/West_Nile
```

### Citing the Manuscript (Preferred Citation)

#### BibTeX (Manuscript)
```bibtex
@article{Savioli_WNV_2026,
  author = {Savioli, Giulia and Zahri, Reda and Goepp, Lilian and Guélat, Jérôme and Magouras, Ioannis},
  title = {Risk Mapping of West Nile Virus for Switzerland},
  year = {2026},
  note = {Manuscript submitted for publication}
}
```

**Note:** Once the manuscript is published, this citation will be updated with journal details and DOI.

#### APA (Manuscript)
```
Savioli, G., Zahri, R., Goepp, L., Guélat, J., & Magouras, I. (2025). Risk Mapping of West Nile Virus for Switzerland. Manuscript submitted for publication.
```

---

## License

This project is licensed under the **MIT License** - see the [LICENSE](LICENSE) file for details.

### What this means:

- You can freely use, modify, and distribute this software
- You can use it in commercial projects
- You must include the original copyright notice and license
- **We kindly request that you cite this work in any publications or projects**

While the MIT License does not legally require citation, **academic integrity and research ethics require proper attribution**. Citations help:
- Support open science and reproducible research
- Give credit to the researchers who developed this work
- Help track the impact and applications of this methodology
- Enable other researchers to find and build upon this work

---

## Contributing

We welcome contributions! If you would like to improve this software:

1. Fork the repository
2. Create your feature branch (`git checkout -b feature/AmazingFeature`)
3. Commit your changes (`git commit -m 'Add some AmazingFeature'`)
4. Push to the branch (`git push origin feature/AmazingFeature`)
5. Open a Pull Request

Please ensure your contributions:
- Follow the existing code style
- Include appropriate documentation
- Are well-tested if adding new functionality

For major changes, please open an issue first to discuss what you would like to change.

---

## Contact

**Corresponding Author:** Giulia Savioli

- Email: giulia.savioli@unibe.ch
- Affiliation: University of Bern

For questions about the methodology, data, or collaboration opportunities, please contact the corresponding author.

---

## Affiliations

- **Federal Food Safety and Veterinary Office (FSVO)**, Liebefeld, Switzerland
- **Veterinary Public Health Institute**, Vetsuisse Faculty, University of Bern, Switzerland
- **Swiss Ornithological Institute**, Sempach, Switzerland

---

## Acknowledgements

We gratefully acknowledge:
- Swiss Ornithological Institute (Vogelwarte) for bird density data and guidance
- Federal Office of Meteorology and Climatology (MeteoSwiss) for climate data
- University of Applied Science and Arts of Southern Switzerland (SUPSI) for support
- Federal Office of Topography (Swisstopo) for geographical datasets
- All colleagues who provided insights and support during this project
