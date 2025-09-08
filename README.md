# Network Centralization Measures in R

This repository provides a set of **normalized measures of network centralization** implemented in **R**, along with analysis scripts for canonical and perturbed graph families. The measures are based on formal definitions from the network science literature and are implemented using the [`igraph`](https://igraph.org/r/) package.

---

## Repository Contents

- **`centralization_measures.R`**  
  Core implementations of centralization measures:
  - ABH: Assortativity-Based Hubness  
  - ECD: Eigenvector Centrality Dispersion  
  - NBC: Normalized Betweenness Centralization  
  - NCC: Normalized Closeness Centralization  
  - NDC: Normalized Degree Centralization  
  - NDE: Normalized Degree Entropy  
  - NDV: Normalized Degree Variance  
  - NGC: Normalized Gini Coefficient  
  - NHD: Normalized Degree Hubness  
  - NHT: Normalized Hub Formation Tendency  
  - NNC: Normalized Natural Connectivity  

- **`centralization_analysis.R`**  
  Applies all measures to **Star**, **Ring**, and **Complete** graphs (sizes n = 2–100).  
  Exports results as `centralization_analysis.pdf`.

- **`centralization_analysis_perturbed.R`**  
  Applies all measures to **perturbed** versions of the canonical graphs (sizes n = 4–100).  
  Exports results as `centralization_analysis_perturbed.pdf`.

---

## Requirements

These scripts require **R** with the following packages:

- [igraph](https://cran.r-project.org/package=igraph)  
- [ggplot2](https://cran.r-project.org/package=ggplot2)  
- [dplyr](https://cran.r-project.org/package=dplyr)

If not installed, the scripts will install them automatically.

---

## Usage

### 1. Clone the repository
```bash
git clone https://github.com/your-username/your-repo-name.git
cd your-repo-name

source("centralization_measures.R")

library(igraph)
g <- make_star(10)      # Example graph
NHD(g)                  # Normalized Degree Hubness
NGC(g)                  # Normalized Gini Coefficient

source("centralization_analysis.R")
# Results saved to centralization_analysis.pdf

source("centralization_analysis_perturbed.R")
# Results saved to centralization_analysis_perturbed.pdf


---

Would you like me to make this README **minimal and clean** (just description + usage), or keep it **detailed** like above (with all measures listed, repository structure, etc.)?
