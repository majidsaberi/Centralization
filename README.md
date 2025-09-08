Network Centralization Measures in R

This repository provides a set of normalized measures of network centralization implemented in R, along with scripts to evaluate their behavior on canonical and perturbed graph families. The measures are based on formal definitions from the network science literature and are implemented using the igraph
 package.

📂 Repository Structure

centralization_measures.R
Implements a collection of normalized centralization measures, including degree-, betweenness-, closeness-, entropy-, variance-, Gini-, hubness-, and connectivity-based metrics.

centralization_analysis.R
Applies all measures to Star, Ring, and Complete graphs for network sizes from n = 2 to 100. Results are visualized and exported as a PDF (centralization_analysis.pdf).

centralization_analysis_perturbed.R
Applies all measures to perturbed versions of the canonical graphs (one edge rewired/removed) for n = 4 to 100. Results are exported as centralization_analysis_perturbed.pdf.

📊 Implemented Measures

The following normalized centralization measures are included:

ABH – Assortativity-Based Hubness

ECD – Eigenvector Centrality Dispersion

NBC – Normalized Betweenness Centralization

NCC – Normalized Closeness Centralization

NDC – Normalized Degree Centralization

NDE – Normalized Degree Entropy

NDV – Normalized Degree Variance

NGC – Normalized Gini Coefficient

NHD – Normalized Degree Hubness

NHT – Normalized Hub Formation Tendency

NNC – Normalized Natural Connectivity

⚙️ Requirements

These scripts are written in R and depend on the following packages:

igraph

ggplot2

dplyr

If not installed, the scripts will attempt to install them automatically.

🚀 Usage

Clone this repository:

git clone https://github.com/your-username/your-repo-name.git
cd your-repo-name


Run the centralization measures in R:

source("centralization_measures.R")

library(igraph)
g <- make_star(10)      # Example graph
NHD(g)                  # Compute Normalized Degree Hubness
NGC(g)                  # Compute Normalized Gini Coefficient


Analyze canonical graphs:

source("centralization_analysis.R")
# Exports plots to centralization_analysis.pdf


Analyze perturbed graphs:

source("centralization_analysis_perturbed.R")
# Exports plots to centralization_analysis_perturbed.pdf

📄 Citation

If you use these implementations or analyses, please cite:

Saberi M, Samin A. Evaluating global measures of network centralization: axiomatic and numerical assessments. 2025.

👨‍💻 Author

Majid Saberi
University of Michigan
📧 majidsa@umich.edu
