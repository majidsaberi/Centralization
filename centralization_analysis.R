# =========================================================
# Centralization Analysis of Canonical Graphs in R
# =========================================================
#
# Author: Majid Saberi
# Affiliation: University of Michigan
# Contact: majidsa@umich.edu
#
# Date: 2025-09-08
#
# Description:
# This script evaluates and visualizes a set of normalized 
# network centralization measures for three canonical graph 
# families—Star, Ring, and Complete graphs—across network 
# sizes from n = 2 to n = 100.
#
# The centralization measures are implemented in the 
# companion script "centralization_measures.R" and sourced here. 
# The results are plotted using ggplot2 and exported to a 
# single PDF file ("centralization_measures.pdf").
#
# ---------------------------------------------------------
# Graph Families Analyzed:
# ---------------------------------------------------------
# - Star Graph: hub-and-spoke topology
# - Ring Graph: cycle topology
# - Complete Graph: all-to-all connectivity
#
# ---------------------------------------------------------
# Included Measures:
# ---------------------------------------------------------
# - ABH: Assortativity-Based Hubness
# - NHT: Normalized Hub Formation Tendency
# - ECD: Eigenvector Centrality Dispersion
# - NBC: Normalized Betweenness Centralization
# - NCC: Normalized Closeness Centralization
# - NDC: Normalized Degree Centralization
# - NDE: Normalized Degree Entropy
# - NHD: Normalized Degree Hubness
# - NDV: Normalized Degree Variance
# - NGC: Normalized Gini Coefficient
# - NNC: Normalized Natural Connectivity
#
# ---------------------------------------------------------
# How to Use:
# ---------------------------------------------------------
# 1. Place this script and "centralization_measures.R"
#    in the same working directory.
#
# 2. Run this script in R:
#    source("centralization_analysis.R")
#
# 3. The script will compute all measures for n = 2:100 
#    and export three plots (Star, Ring, Complete graphs)
#    into a single PDF file:
#    "Centralization-NodeSize.pdf"
#
# ---------------------------------------------------------
# Citation:
# ---------------------------------------------------------
# If you use these implementations or analyses, please cite:
#
# Saberi M, Samin A. Evaluating global measures of network 
# centralization: axiomatic and numerical assessments. 2025.
#
# =========================================================

# Set working directory
setwd("your folder")

# Load core functions
source("centralization_measures.R")

# Check and install required packages if not already installed
if (!requireNamespace("ggplot2", quietly = TRUE)) {
  install.packages("ggplot2")
}
if (!requireNamespace("dplyr", quietly = TRUE)) {
  install.packages("dplyr")
}

library(ggplot2)
library(dplyr)

# =========================================================
# 1. Storage Setup
# =========================================================

ABH_mat <- NHT_mat <- ECD_mat <- 
  NBC_mat <- NCC_mat <- NDC_mat <- 
  NDE_mat <- NHD_mat <- NDV_mat <- 
  NGC_mat <- NNC_mat <- matrix(ncol = 3, nrow = 100)

# =========================================================
# 2. Generate Graphs and Compute Measures
# =========================================================

for (n in 4:100) {
  g_ring <- make_ring(n)                        # Ring (circle)
  g_star <- make_star(n, mode = "undirected")   # Star graph
  g_comp <- make_full_graph(n, directed = FALSE) # Complete graph
  
  ABH_mat[n,] <- c(ABH(g_star), ABH(g_ring), ABH(g_comp))
  NHT_mat[n,] <- c(NHT(g_star), NHT(g_ring), NHT(g_comp))
  ECD_mat[n,] <- c(ECD(g_star), ECD(g_ring), ECD(g_comp))
  NBC_mat[n,] <- c(NBC(g_star), NBC(g_ring), NBC(g_comp))
  NCC_mat[n,] <- c(NCC(g_star), NCC(g_ring), NCC(g_comp))
  NDC_mat[n,] <- c(NDC(g_star), NDC(g_ring), NDC(g_comp))
  NDE_mat[n,] <- c(NDE(g_star), NDE(g_ring), NDE(g_comp))
  NHD_mat[n,] <- c(NHD(g_star), NHD(g_ring), NHD(g_comp))
  NDV_mat[n,] <- c(NDV(g_star), NDV(g_ring), NDV(g_comp))
  NGC_mat[n,] <- c(NGC(g_star), NGC(g_ring), NGC(g_comp))
  NNC_mat[n,] <- c(NNC(g_star), NNC(g_ring), NNC(g_comp))
  
  print(n)
}

# By definition: NNC = 0 for complete graphs
NNC_mat[,3] <- 0

# =========================================================
# 3. Plotting
# =========================================================


# Define 12 distinct colors
colors <- c("red", "blue", "green", "orange", "purple", "brown", 
            "pink", "cyan", "magenta", "darkgreen", "gold", "black")

pdf("centralization_analysis.pdf",width = 5,height = 4.5)
# Star Graph
# Create full results data
results <- data.frame(
  n = rep(seq(100), 11),
  measure_type = c(rep("ABH",100),rep("NHT",100),rep("ECD",100),rep("NBC",100),rep("NCC",100),
                   rep("NDC",100),rep("NDE",100),rep("NHD",100),rep("NDV",100),rep("NGC",100),rep("NNC",100)),
  cent = c(ABH_mat[,1],NHT_mat[,1],ECD_mat[,1],NBC_mat[,1],NCC_mat[,1],
           NDC_mat[,1],NDE_mat[,1],NHD_mat[,1],NDV_mat[,1],NGC_mat[,1],NNC_mat[,1])
)

# Identify measures where all values from index 5 onward are 1 or NA
constant_measures <- results %>%
  group_by(measure_type) %>%
  mutate(row_index = row_number()) %>%
  filter(row_index >= 5) %>%
  summarise(all_one_or_na = all(is.na(cent) | cent == 1)) %>%
  filter(all_one_or_na) %>%
  pull(measure_type)

# Data to be used for actual plotting
plot_data <- results %>%
  filter(!(measure_type %in% constant_measures))

# Create dummy data for constant measures (just one point per measure)
dummy_data <- results %>%
  filter(measure_type %in% constant_measures) %>%
  group_by(measure_type) %>%
  slice(1) %>%                # Take just one point to show in legend
  mutate(cent = NA)            # Invisible point

# Combine for plotting (actual + dummy for full legend)
plot_data_full <- bind_rows(plot_data, dummy_data)

# Create annotation text
constant_label <- paste(paste(constant_measures, collapse = " / "), "= 1")

# Plot
pp <- ggplot(plot_data_full, aes(x = n, y = cent, color = measure_type, shape = measure_type)) +
  geom_line(size = .8, na.rm = TRUE) +             # only real lines drawn
  geom_point(size = 2, na.rm = TRUE) +             # only real points drawn
  scale_shape_manual(values = seq_along(unique(results$measure_type))) +
  labs(
    x = "Number of Nodes (n)",
    y = "Centralization",
    color = "Measure",
    shape = "Measure",
    title = "Star Graph"
  ) +
  theme_minimal() +
  theme(plot.title = element_text(hjust = 0.5, face = "bold", size = 12))+
  ylim(-0.05, 1.05) +
  #  xlim(4, 100) +
  scale_x_log10(breaks = c(5, seq(10,100,10)), labels = c("5", "10", "20","","","50","","","","", "100"),limits = c(4, 100), minor_breaks = NULL) +
  annotate("text", x = 100, y = 1.05, label = constant_label, hjust = 1, vjust = 1, size = 3)

# Show plot
print(pp)

#Ring

# Create full results data
results <- data.frame(
  n = rep(seq(100), 11),
  measure_type = c(rep("ABH",100),rep("NHT",100),rep("ECD",100),rep("NBC",100),rep("NCC",100),
                   rep("NDC",100),rep("NDE",100),rep("NHD",100),rep("NDV",100),rep("NGC",100),rep("NNC",100)),
  cent = c(ABH_mat[,2],NHT_mat[,2],ECD_mat[,2],NBC_mat[,2],NCC_mat[,2],
           NDC_mat[,2],NDE_mat[,2],NHD_mat[,2],NDV_mat[,2],NGC_mat[,2],NNC_mat[,2])
)

# Identify measures where all values from index 5 onward are 1 or NA
constant_measures <- results %>%
  group_by(measure_type) %>%
  mutate(row_index = row_number()) %>%
  filter(row_index >= 5) %>%
  summarise(all_one_or_na = all(is.na(cent) | cent == 0)) %>%
  filter(all_one_or_na) %>%
  pull(measure_type)

# Data to be used for actual plotting
plot_data <- results %>%
  filter(!(measure_type %in% constant_measures))

# Create dummy data for constant measures (just one point per measure)
dummy_data <- results %>%
  filter(measure_type %in% constant_measures) %>%
  group_by(measure_type) %>%
  slice(1) %>%                # Take just one point to show in legend
  mutate(cent = NA)            # Invisible point

# Combine for plotting (actual + dummy for full legend)
plot_data_full <- bind_rows(plot_data, dummy_data)

# Create annotation text
constant_label <- paste(paste(constant_measures, collapse = " / "), "= 0")

# Plot
pp <- ggplot(plot_data_full, aes(x = n, y = cent, color = measure_type, shape = measure_type)) +
  geom_line(size = .8, na.rm = TRUE) +             # only real lines drawn
  geom_point(size = 2, na.rm = TRUE) +             # only real points drawn
  scale_shape_manual(values = seq_along(unique(results$measure_type))) +
  labs(
    x = "Number of Nodes (n)",
    y = "Centralization",
    color = "Measure",
    shape = "Measure",
    title = "Ring Graph"
  ) +
  theme_minimal() +
  theme(plot.title = element_text(hjust = 0.5, face = "bold", size = 12))+
  ylim(-0.05, 1.05)+
  scale_x_log10(breaks = c(5, seq(10,100,10)), labels = c("5", "10", "20","","","50","","","","", "100"),limits = c(4, 100), minor_breaks = NULL) +
  annotate("text", x = 4, y = -0.05, label = constant_label, hjust = 0, vjust = 0, size = 3)

# Show plot
print(pp)

##Complete

# Create full results data
results <- data.frame(
  n = rep(seq(100), 11),
  measure_type = c(rep("ABH",100),rep("NHT",100),rep("ECD",100),rep("NBC",100),rep("NCC",100),
                   rep("NDC",100),rep("NDE",100),rep("NHD",100),rep("NDV",100),rep("NGC",100),rep("NNC",100)),
  cent = c(ABH_mat[,3],NHT_mat[,3],ECD_mat[,3],NBC_mat[,3],NCC_mat[,3],
           NDC_mat[,3],NDE_mat[,3],NHD_mat[,3],NDV_mat[,3],NGC_mat[,3],NNC_mat[,3])
)

# Identify measures where all values from index 5 onward are 1 or NA
constant_measures <- results %>%
  group_by(measure_type) %>%
  mutate(row_index = row_number()) %>%
  filter(row_index >= 5) %>%
  summarise(all_one_or_na = all(is.na(cent) | cent == 0)) %>%
  filter(all_one_or_na) %>%
  pull(measure_type)

# Data to be used for actual plotting
plot_data <- results %>%
  filter(!(measure_type %in% constant_measures))

# Create dummy data for constant measures (just one point per measure)
dummy_data <- results %>%
  filter(measure_type %in% constant_measures) %>%
  group_by(measure_type) %>%
  slice(1) %>%                # Take just one point to show in legend
  mutate(cent = NA)            # Invisible point

# Combine for plotting (actual + dummy for full legend)
plot_data_full <- bind_rows(plot_data, dummy_data)

# Create annotation text
constant_label <- paste(paste(constant_measures, collapse = " / "), "= 0")

# Plot
pp <- ggplot(plot_data_full, aes(x = n, y = cent, color = measure_type, shape = measure_type)) +
  geom_line(size = .8, na.rm = TRUE) +             # only real lines drawn
  geom_point(size = 2, na.rm = TRUE) +             # only real points drawn
  scale_shape_manual(values = seq_along(unique(results$measure_type))) +
  labs(
    x = "Number of Nodes (n)",
    y = "Centralization",
    color = "Measure",
    shape = "Measure",
    title = "Complete Graph"
  ) +
  theme_minimal() +
  theme(plot.title = element_text(hjust = 0.5, face = "bold", size = 12))+
  ylim(-0.05, 1.05)+
  scale_x_log10(breaks = c(5, seq(10,100,10)), labels = c("5", "10", "20","","","50","","","","", "100"),limits = c(4, 100), minor_breaks = NULL) +
  annotate("text", x = 4, y = -0.05, label = constant_label, hjust = 0, vjust = 0, size = 3)

# Show plot
print(pp)

dev.off()

