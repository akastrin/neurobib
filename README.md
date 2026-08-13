# neurobib

## From Clipping to Coiling and Beyond: Mapping the Evolution and Future Directions of Intracranial Aneurysm Research

This repository contains the accompanying R code and raw data for the bibliometric and co-word analysis presented in the paper:

> **From Clipping to Coiling and Beyond: Mapping the Evolution and Future Directions of Intracranial Aneurysm Research**

---

## Repository Contents

| File | Description |
|------|-------------|
| `aneurysm_bibliometrics.RData` | Raw data used in the analysis (bibliographic records and derived metrics) |
| `aneurysm_bibliometrics.R` | Executable R script to reproduce all results, figures, and tables from the study |

---

## Requirements

- **R** (version 4.0 or higher recommended)
- Required R packages:
  - [`bibliometrix`](https://www.bibliometrix.org/)
  - `ggplot2`
  - `dplyr`
  - `tidyr`
  - `igraph`

Install missing packages with:

```r
install.packages(c("bibliometrix", "ggplot2", "dplyr", "tidyr", "igraph"))
```

---

## Reproducing the Results

1. Clone or download this repository.
2. Open R or RStudio and set the working directory to the repository root.
3. Load the raw data:

```r
load("aneurysm_bibliometrics.RData")
```

4. Run the analysis script:

```r
source("aneurysm_bibliometrics.R")
```

All figures and tables will be generated in the working directory.

---

## Data

The `aneurysm_bibliometrics.RData` file contains bibliographic records retrieved from the Web of Science database for the topic of intracranial aneurysms. The data were used to perform:

- Bibliometric analysis (publication trends, authorship, citations)
- Co-word analysis (keyword co-occurrence networks)
- Thematic mapping

---

## Citation

If you use this code or data, please cite the original paper:

> *From Clipping to Coiling and Beyond: Mapping the Evolution and Future Directions of Intracranial Aneurysm Research* (manuscript in preparation / under review).

---

## License

This project is released under the [MIT License](LICENSE).