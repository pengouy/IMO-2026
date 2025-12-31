rm(list=ls())
setwd("figure4/")
library(dplyr)
library(reshape2)
library(ggplot2)

# data files
data_files <- c(
  "Adult-vs-Young_VolcanoplotData.csv",
  "Adult-vs-Young-FMT_VolcanoplotData.csv",
  "Young-FMT-vs-Young_VolcanoplotData.csv"
)

# Batch generate volcano plots for each file
for (file in data_files) {
  # 1. Read data
  df <- read.csv(file, header = TRUE)
  
  # 2. Add Trend column based on criteria
  df <- df %>%
    mutate(Trend = case_when(
      Log2FC >= 1.2 & Qvalue < 0.05 & VIP >= 1 ~ "Up",
      Log2FC <= -1.2 & Qvalue < 0.05 & VIP >= 1 ~ "Down",
      TRUE ~ "NonSig"
    ))
  
  # 3. Generate volcano plot 
  p <- df %>% 
    ggplot() +
    geom_point(aes(x = Log2FC, y = -log10(Qvalue), 
                   colour = Trend, size = VIP), alpha = 0.6) +
    scale_color_manual(values = c("#4393C3", "#d2dae2", "#D6604D")) +
    geom_vline(xintercept = c(-1.2, 1.2), lty = 4, col = "black", lwd = 0.8) +
    geom_hline(yintercept = -log10(0.05), lty = 4, col = "black", lwd = 0.8) +
    labs(x = "Log2(Fold Change)", y = "-Log10(QValue)") +
    theme_bw() +
    theme(legend.position = "right", legend.title = element_blank()) +
    labs(size = "VIP score", colour = "Trend")
  
  # 4. Define output filename
  output_file <- gsub("_VolcanoplotData\\.csv", "_volcano_plot.pdf", file)
  
  # 5. Save the plot
  ggsave(output_file, p, width = 8, height = 6.5)
  
  # Progress hint
  cat(paste("Generated plot:", output_file, "\n"))
}