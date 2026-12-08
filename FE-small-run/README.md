# FE-small-run

This repository provides a minimalistic, reproducible R implementation illustrating the monitor-based feature engineering (FE) methodology for air temperature ($T_a$) predictors presented in:

> Briceno, J. D., Dorman, M., Barbalat, G., Colicino, E., Stafoggia, M., Lepeule, J., & Kloog, I. (2026). A New Hybrid Approach Applying Feature Engineering to Model High Resolution Air Temperature Across Israel. *International Journal of Climatology*. First published: 15 May 2026. https://doi.org/10.1002/joc.70386

## Methodological Scope & Prerequisites

This implementation focuses specifically on **monitor-based feature engineering and not on predictor imputation**. Please note the following starting conditions and scope details:

- **Pre-gridded monitor inputs:** The workflow starts from the stage where daily meteorological station observations have already been mapped onto a spatial grid representing the territory of interest (e.g., organized in `data/gridded_ta/2021/`).
- **Spatial domain raster:** A rectangular GeoTIFF raster (`.tif`) defining the spatial boundaries and grid geometry of the territory of interest must be present in `shapefiles-rasters_domains/`.
- **Methodological adaptations:** Minor implementation details in this repository have been adapted slightly relative to the original publication. Should you require clarification on these adaptations or assistance reproducing the workflow, please feel free to contact the author directly.

## Repository Structure

- **Reproducible R environment:** Configured via `FE-small-run.Rproj`, `.Rprofile`, and `renv.lock`.
- **Pipeline scripts:** Sequential feature engineering scripts in the root directory and modular helper functions in `code/`.
- **Preserved directory layout:** Data and output folders (`data/`, `dataframes/`, `IDW/`, `k_nearest_neighbors/`, and `shapefiles-rasters_domains/`) are tracked via `.gitkeep` placeholders, while large datasets and spatial layers are excluded through `.gitignore`.

## Data Availability & Contact

Because input datasets, spatial rasters, and intermediate outputs are large, they are not hosted directly in this repository. **The underlying data files can be transmitted upon request if necessary** to support reproduction of the workflow. For data requests or technical inquiries regarding the adapted methodology, please reach out to **Juan David Briceno**.

## Getting Started

cd /c/Users/juan-david/Documents/JuanDavidBriceno/France/research

cat << 'EOF' > ./FE-small-run/README.md
# FE-small-run

This repository provides a minimalistic, reproducible R implementation illustrating the monitor-based feature engineering (FE) methodology for air temperature ($T_a$) predictors presented in:

> Briceno, J. D., Dorman, M., Barbalat, G., Colicino, E., Stafoggia, M., Lepeule, J., & Kloog, I. (2026). A New Hybrid Approach Applying Feature Engineering to Model High Resolution Air Temperature Across Israel. *International Journal of Climatology*. First published: 15 May 2026. https://doi.org/10.1002/joc.70386

## Methodological Scope & Prerequisites

This implementation focuses specifically on **monitor-based feature engineering and not on predictor imputation**. Please note the following starting conditions and scope details:

- **Pre-gridded monitor inputs:** The workflow starts from the stage where daily meteorological station observations have already been mapped onto a spatial grid representing the territory of interest (e.g., organized in `data/gridded_ta/2021/`).
- **Spatial domain raster:** A rectangular GeoTIFF raster (`.tif`) defining the spatial boundaries and grid geometry of the territory of interest must be present in `shapefiles-rasters_domains/`.
- **Methodological adaptations:** Minor implementation details in this repository have been adapted slightly relative to the original publication. Should you require clarification on these adaptations or assistance reproducing the workflow, please feel free to contact the author directly.

## Repository Structure

- **Reproducible R environment:** Configured via `FE-small-run.Rproj`, `.Rprofile`, and `renv.lock`.
- **Pipeline scripts:** Sequential feature engineering scripts in the root directory and modular helper functions in `code/`.
- **Preserved directory layout:** Data and output folders (`data/`, `dataframes/`, `IDW/`, `k_nearest_neighbors/`, and `shapefiles-rasters_domains/`) are tracked via `.gitkeep` placeholders, while large datasets and spatial layers are excluded through `.gitignore`.

## Data Availability & Contact

Because input datasets, spatial rasters, and intermediate outputs are large, they are not hosted directly in this repository. **The underlying data files can be transmitted upon request if necessary** to support reproduction of the workflow. For data requests or technical inquiries regarding the adapted methodology, please reach out to **Juan David Briceno**.

## Getting Started

1. Open `FE-small-run.Rproj` in RStudio.
2. Restore the exact R package environment from `renv.lock` by running `renv::restore()` in the R console.
3. Place the required gridded monitor files and boundary `.tif` raster into their corresponding directories and execute the scripts in sequential order:
   - `feature_engineering_of_Ta_in_R-1.dataframes_for_distance_matrix.R`
   - `feature_engineering_of_Ta_in_R-2.distance_matrix.R`
   - `feature_engineering_of_Ta_in_R-3.IDW_matrix.R`
   - `feature_engineering_of_Ta_in_R-4.feature_generation.R`

> **Cross-Validation Tip:** If you plan to use this methodology to cross-validate your models, do not re-run the entire pipeline from the beginning (distance matrix, neighbor distances, etc.). Instead, modify the IDW dataframe directly by setting the distance to a very large scalar value (effectively $\infty$) for the monitors you wish to exclude in each CV fold.
