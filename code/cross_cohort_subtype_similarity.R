# ============================================================
# Cross-cohort subtype similarity analysis (BABRI vs ADNI)
#
# This script:
# 1) Computes mean regional atrophy patterns for each subtype
#    in BABRI and ADNI cohorts
# 2) Aligns ROI labels across datasets
# 3) Calculates correlation between subtype-specific patterns
# 4) Visualizes cross-cohort similarity using heatmaps

# ============================================================

library(readxl)
library(ggplot2)
library(reshape2)
library(dplyr)
library(ggseg)
library(patchwork)
library(ggpubr)
set.seed(1)
# Load BABRI dataset
 df <- read_excel("zdataandstage.xlsx", sheet = 1)


# Restrict to valid stage range
 df <- df %>% filter(ml_stage >= 0 & ml_stage <= 54)


ml_subtypes <- c(0, 1, 2, 3)

# Initialize mean pattern dataframe for BABRI
mean_df <- data.frame(colname=numeric(82))

for (subtype in ml_subtypes) {
    subset_df <- df[df$ml_subtype == subtype , ]
    mean_values <- colMeans(subset_df[, 211:292], na.rm = TRUE)
    col_name <- paste("main_Subtype", subtype, sep = "_")
    mean_df[[col_name]] <- mean_values
}


mean_df$colname=colnames(subset_df[, 211:292])

mean_df$colname=gsub("_volume", "", mean_df$colname)
mean_df=mean_df[c(-7,-14),]
mean_df$colname[1]="Left-Thalamus-Proper"
mean_df$colname[7]="Right-Thalamus-Proper"
mean_df$colname[1:12]=gsub("_", "-", mean_df$colname[1:12])
colnames(mean_df)[1]="label"





# ============================================================
# ADNI cohort processing
# ============================================================
# Load ADNI dataset
 df <- read_excel("adnicnandzdataandstagecog.xlsx", sheet = 1)
target_cols <- c(
  "Left_Thalamus", "Left_Caudate", "Left_Putamen", "Left_Pallidum", 
  "Left_Hippocampus", "Left_Amygdala",  
  "Right_Thalamus", "Right_Caudate", "Right_Putamen", "Right_Pallidum", 
  "Right_Hippocampus", "Right_Amygdala", 
  "lh_bankssts_volume", "lh_caudalanteriorcingulate_volume", "lh_caudalmiddlefrontal_volume", 
  "lh_cuneus_volume", "lh_entorhinal_volume", "lh_fusiform_volume", 
  "lh_inferiorparietal_volume", "lh_inferiortemporal_volume", "lh_isthmuscingulate_volume", 
  "lh_lateraloccipital_volume", "lh_lateralorbitofrontal_volume", "lh_lingual_volume", 
  "lh_medialorbitofrontal_volume", "lh_middletemporal_volume", "lh_parahippocampal_volume", 
  "lh_paracentral_volume", "lh_parsopercularis_volume", "lh_parsorbitalis_volume", 
  "lh_parstriangularis_volume", "lh_pericalcarine_volume", "lh_postcentral_volume", 
  "lh_posteriorcingulate_volume", "lh_precentral_volume", "lh_precuneus_volume", 
  "lh_rostralanteriorcingulate_volume", "lh_rostralmiddlefrontal_volume", "lh_superiorfrontal_volume", 
  "lh_superiorparietal_volume", "lh_superiortemporal_volume", "lh_supramarginal_volume", 
  "lh_frontalpole_volume", "lh_temporalpole_volume", "lh_transversetemporal_volume", 
  "lh_insula_volume", "rh_bankssts_volume", "rh_caudalanteriorcingulate_volume", 
  "rh_caudalmiddlefrontal_volume", "rh_cuneus_volume", "rh_entorhinal_volume", 
  "rh_fusiform_volume", "rh_inferiorparietal_volume", "rh_inferiortemporal_volume", 
  "rh_isthmuscingulate_volume", "rh_lateraloccipital_volume", "rh_lateralorbitofrontal_volume", 
  "rh_lingual_volume", "rh_medialorbitofrontal_volume", "rh_middletemporal_volume", 
  "rh_parahippocampal_volume", "rh_paracentral_volume", "rh_parsopercularis_volume", 
  "rh_parsorbitalis_volume", "rh_parstriangularis_volume", "rh_pericalcarine_volume", 
  "rh_postcentral_volume", "rh_posteriorcingulate_volume", "rh_precentral_volume", 
  "rh_precuneus_volume", "rh_rostralanteriorcingulate_volume", "rh_rostralmiddlefrontal_volume", 
  "rh_superiorfrontal_volume", "rh_superiorparietal_volume", "rh_superiortemporal_volume", 
  "rh_supramarginal_volume", "rh_frontalpole_volume", "rh_temporalpole_volume", 
  "rh_transversetemporal_volume", "rh_insula_volume"
)

# Restrict to valid stage range
 df <- df %>% filter(ml_stage >= 0 & ml_stage <= 54)

ml_subtypes <- c(0, 1, 2, 3)

# Initialize mean pattern dataframe for ADNI
mean_dfadni <- data.frame(colname=numeric(80))
for (subtype in ml_subtypes) {
  subset_df <- df[df$ml_subtype == subtype , ]
  mean_values <- colMeans(subset_df[, target_cols], na.rm = TRUE)
  col_name <- paste("main_Subtype", subtype, sep = "_")
  mean_dfadni[[col_name]] <- mean_values
}
mean_dfadni$colname=colnames(subset_df[, target_cols])
mean_dfadni$colname=gsub("_volume", "", mean_dfadni$colname)
# mean_dfadni=mean_dfadni[c(-7,-14),]
mean_dfadni$colname[1]="Left-Thalamus-Proper"
mean_dfadni$colname[7]="Right-Thalamus-Proper"
mean_dfadni$colname[1:12]=gsub("_", "-", mean_dfadni$colname[1:12])
colnames(mean_dfadni)[1]="label"





theme_niwot <- function(){
  theme_classic()+
    theme(
      text = element_text(family = "sans"),
      axis.text = element_text(size = 10), 
      axis.title = element_text(size = 10),
      axis.title.x = element_text(margin = margin(t = 8)),
      axis.title.y= element_text(margin = margin(r = 8)),
      axis.line.x = element_line(color="black"), 
      axis.line.y = element_line(color="black"),
      panel.border = element_blank(),
      panel.grid.major.x = element_blank(),                                          
      panel.grid.minor.x = element_blank(),
      panel.grid.minor.y = element_blank(),
      panel.grid.major.y = element_blank(),  
      plot.margin = unit(c(0.1, 0.1, 0.1, 0.1), units = , "cm"),#c(0.5, 0.5, 0.5, 0.5)
      plot.title = element_text(size = 10, vjust = 0, hjust = 0.5),
      legend.text = element_text(size=10,family = "sans"),
    )
}


a=mean_df[,2:5]
b=mean_dfadni[,2:5]


# Compute cross-cohort subtype correlation matrix
mat <- cor(as.matrix(a), as.matrix(b))

rownames(mat) <- paste("Subtype", 0:3)
colnames(mat) <- paste("Subtype", 0:3)

df <- melt(mat)
names(df) <- c("BABRI cohort", "ADNI cohort", "r")
df$row_id <- as.numeric(factor(df$`BABRI cohort`, levels = rownames(mat)))
df$col_id <- as.numeric(factor(df$`ADNI cohort`, levels = colnames(mat)))
diag_df <- df[df$row_id == df$col_id, ]

# Plot cross-cohort similarity heatmap
p1=ggplot(df, aes(x = `ADNI cohort`, y = `BABRI cohort`, fill = r)) +
  geom_tile()+
  geom_text(aes(label = sprintf("%.2f", r)), size = 3.5) +
  geom_tile(data = diag_df, fill = NA, color = "black", size = 1.2)+
  theme_minimal(base_size = 13) +
  # theme_niwot()+
  theme(
    panel.grid = element_blank(),
    axis.text.x = element_text(angle = 45, hjust = 1, vjust = 1),
    axis.title.x = element_text(margin = margin(t = 8)),
    axis.title.y= element_text(margin = margin(r = 8)),
    text = element_text(family = "sans")
  )+
  scale_fill_gradient2(
    low = "#015493",     # 
    mid = "white",       # 0
    high = "#bf1d2d",    # 
    midpoint = 0,        # 0
    limits = c(-1, 1), # 
    breaks = c(-1,-0.5, 0, 0.5, 1),
    labels = c("-1","-0.5", "0", "0.5", "1"))+
  guides(fill = guide_colorbar(direction = "horizontal"))


p1




# Save output figure
pdf("cross_cohort_subtype_similarity.pdf", width = 6, height = 4)
p1
dev.off()





