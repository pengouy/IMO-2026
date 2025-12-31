# Load required packages
required_packages <- c("tidyverse", "scales", "RColorBrewer")
new_packages <- required_packages[!(required_packages %in% installed.packages()[,"Package"])]
if (length(new_packages) > 0) install.packages(new_packages, dependencies = TRUE)
library(tidyverse)
library(scales)
library(RColorBrewer)

# Set paths and create output directory
data_dir <- "/figure2/"
output_dir <- file.path(data_dir)
dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)

# Get target CSV files
target_files <- list.files(data_dir, pattern = "^(Class|Family|Genus|Order)_Group\\.csv$", full.names = TRUE)

# Publication plot settings
pub_theme <- theme_bw() +
  theme(
    text = element_text(family = "Arial", size = 12, color = "black"),
    axis.title.x = element_text(margin = margin(t = 10)),
    axis.title.y = element_text(margin = margin(r = 10)),
    axis.text.x = element_text(angle = 45, hjust = 1, vjust = 1, color = "black"),
    axis.text.y = element_text(color = "black"),
    legend.title = element_text(size = 11, face = "bold"),
    legend.text = element_text(size = 10),
    legend.background = element_blank(),
    legend.position = "right",
    panel.grid = element_blank(),
    panel.border = element_rect(color = "black", linewidth = 0.8),
    plot.margin = margin(10, 10, 10, 10, "pt")
  )

# Batch process files and generate PDF plots
for (file in target_files) {
  file_basename <- tools::file_path_sans_ext(basename(file))
  
  df <- read_csv(file, show_col_types = FALSE, na = c("", "NA", "N/A")) %>%
    mutate(across(c(Adult, Young, Adult_FMT), as.numeric)) %>%
    replace(is.na(.), 0)
  
  # Generate colors based on Taxonomy count (max 27)
  n_taxa <- nrow(df)
  all_colors <- c(brewer.pal(8, "Set1"), brewer.pal(8, "Set2"), brewer.pal(12, "Set3"))
  plot_colors <- head(all_colors, n_taxa)
  
  df_long <- df %>%
    pivot_longer(cols = c(Adult, Young, Adult_FMT), names_to = "Group", values_to = "Relative_Abundance")
  
  p <- ggplot(df_long, aes(x = Group, y = Relative_Abundance, fill = Taxonomy)) +
    geom_col(position = "stack", width = 0.8, color = "black", linewidth = 0.1) +
    scale_fill_manual(name = "Taxonomy", values = plot_colors) +
    scale_y_continuous(labels = percent_format(accuracy = 1), expand = c(0, 0)) +
    labs(x = "Group", y = "Relative Abundance (%)") +
    pub_theme
  
  output_file <- file.path(output_dir, paste0(file_basename, "_stacked_bar_plot.pdf"))
  ggsave(output_file, plot = p, width = 12, height = 8, units = "in", bg = "white")
  
  cat(paste("Generated plot:", output_file, "\n"))
}

cat(paste("\nBatch processing completed. Plots saved in:", output_dir, "\n"))