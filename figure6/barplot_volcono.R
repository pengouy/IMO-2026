rm(list=ls())

setwd("figure6/")
library(dplyr)
library(reshape2)
library(ggplot2)
library(ggrepel)

df0 <- read.csv("VolcanoplotData.csv", header = T)
head(df0)

df <- df0 %>% 
  mutate(Trend = ifelse(log2.FC. >= 1 & p.ajusted <= 0.05 & VIP >= 1, "Up",
                        ifelse(log2.FC. <= -1 & p.ajusted <= 0.05 & VIP >= 1, "Down", "Non-sig")))

### barplot
pdf("diffMetabolites_barplot.pdf", width = 2.8, height = 5)
barplot(table(df$Trend)[c("Down","Up")],
        col = c("#4393C3", "#D6604D"),
        ylim = c(0, 70))
text(x = 0.72, y = table(df$Trend)[1]*1.05, labels = table(df$Trend)[1])
text(x = 1.90, y = table(df$Trend)[3]*1.05, labels = table(df$Trend)[3])
dev.off()

top3 <- df %>%
  dplyr::filter(Trend == "Up") %>%
  dplyr::top_n(3, log2.FC.)
bot3 <- df %>%
  dplyr::filter(Trend == "Down") %>%
  dplyr::top_n(-3, log2.FC.)


p <-  df %>% 
  ggplot() +
    geom_point(aes(log2.FC., -log10(p.ajusted), 
                   colour = Trend,  size = VIP), alpha=0.6) +
    scale_color_manual(values=c("#4393C3", "#d2dae2", "#D6604D")) +
    
    # line
    geom_vline(xintercept=c(-log2(2), log2(2)),lty=4,col="black",lwd=0.8) +
    geom_hline(yintercept = -log10(0.05),lty=4,col="black",lwd=0.8) +
    
    # axis
    labs(x="log2(fold change)",
         y="-log10 (p-value)") +
    theme_bw()+
    
    # legend
    theme(plot.title = element_text(hjust = 0.5), 
          legend.position = "right", 
          legend.title = element_blank(),
          axis.text = element_text(size = 12),
          axis.title = element_text(size = 15)) +
    
    labs(x = "Log2(Fold Change)", y = "-Log10(p.ajusted)", 
         colour = "Trend") +

    geom_label_repel(data = top3,
                     aes(x = log2.FC., y = -log10(p.ajusted), label = name)) +

    geom_label_repel(data = bot3,
                     aes(x = log2.FC., y = -log10(p.ajusted), label = name))

ggsave("volcano_plot.pdf", p, width = 6.5, height = 5.5)

