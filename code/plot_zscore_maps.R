# ============================================================
# Brain map visualization of Z-scores (FreeSurfer outputs)
#
# This script:
# 1) Loads Z-score data exported from the main pipeline
# 2) Computes ROI-wise summary statistics (mean, sd)
# 3) Visualizes cortical and subcortical patterns using ggseg
#
# Dependencies: readxl, ggplot2, reshape2, dplyr, ggseg, patchwork, ggpubr
# ============================================================

library(readxl)
library(ggplot2)
library(reshape2)
library(dplyr)
library(ggseg)
library(patchwork)
library(ggpubr)
set.seed(1)  # Set seed for reproducibility
# Load input data (Z-scores and stages)
df <- read_excel("zdataandstage.xlsx", sheet = 1)

# Select ROI columns for volume-based analysis
roi_data <- df[, 211:292]
# Convert to long format for summarization
df_long <- melt(roi_data, variable.name = "ROI", value.name = "Volume")

# Compute mean and SD for each ROI
summary_stats <- df_long %>%
  group_by(ROI) %>%
  summarise(mean = mean(Volume, na.rm = TRUE),
            sd = sd(Volume, na.rm = TRUE), .groups = "drop")

# Split subcortical and cortical ROIs
subcortical=summary_stats[1:14,]
cortical=summary_stats[15:82,]
subcortical=subcortical[c(-7,-14),]

subcortical$ROI=gsub("_", "-", subcortical$ROI)
subcortical$ROI[1]="Left-Thalamus-Proper"
subcortical$ROI[7]="Right-Thalamus-Proper"
colnames(subcortical)[1]="label"

cortical$ROI=gsub("_volume", "", cortical$ROI)
colnames(cortical)[1]="label"

# Custom ggseg theme for publication-quality plots
theme_niwot <- function(){
  theme_brain2()+
    theme(
      text = element_text(family = "sans"),
      panel.border = element_blank(),
      legend.title = element_text(size = 12, hjust = 0.5,color="black",angle = 90, vjust = 0.5),
      legend.text =  element_text(size = 10,hjust = 0.5,color="black"),
      legend.title.position = "left"
    )  
}

cortical
sizep=0.5
# new_row <- data.frame(label = "lh_corpuscallosum", mean = 0.4,sd=1)
# cortical=rbind(cortical,new_row)

# Plot cortical map (both hemispheres)
p1=ggplot(cortical) +
  geom_brain(atlas=dk,
             size=sizep,
             position = position_brain(hemi ~ side),
             colour="black",
             aes(fill = mean,)
  )+
  theme_niwot()+
  theme(legend.position = "bottom")+
  scale_fill_gradientn(
    colours = c("grey95", "#69C2A4", "#F0E185", "#EB7A77"),
    limits = c(0, 0.5),
    breaks = c( 0, 0.5),
    labels = c("0","0.5"),
    na.value="grey95")+
  labs(fill="z")#+guides(color = guide_none(),fill = guide_none())

p2=ggplot(cortical) +
  geom_brain(atlas=dk,
             size=sizep,
             hemi = "right",
             colour="black",
             aes(fill = mean,)
  )+
  theme_niwot()+
  theme(legend.position = "right")+
  scale_fill_gradientn(
    colours = c("grey95", "#69C2A4", "#F0E185", "#EB7A77"),
    limits = c(0, 0.5),
    breaks = c( 0, 0.1,0.2, 0.3,0.4,0.5),
    labels = c("0.0","0.1","0.2" ,"0.3","0.4","0.5"),
    na.value="grey95")+
  labs(fill="z score")+guides(color = guide_none(),fill = guide_none())

# Plot subcortical map
p3=ggplot(subcortical) +
  geom_brain(atlas=aseg,
             size=sizep,
             side="coronal",
             # hemi = "left",
             aes(fill = mean,)
  )+
  theme_niwot()+
  theme(legend.position = "right")+
  scale_fill_gradientn(
    colours = c("grey95", "#69C2A4", "#F0E185", "#EB7A77"),
    limits = c(0, 0.5),
    breaks = c( 0, 0.1,0.2, 0.3,0.4,0.5),
    labels = c("0.0","0.1","0.2" ,"0.3","0.4","0.5"),
    na.value="grey95")+
  labs(fill="z")+guides(color = guide_none(),fill = guide_none())

pp1=(p1|p3)
# pp1=ggarrange(p1,p3,row = 1,ncol=2)
pp1



# ============================================================
# Thickness-based analysis
# ============================================================
roi_data <- df[, 141:209]
# Convert to long format for summarization
df_long <- melt(roi_data, variable.name = "ROI", value.name = "Volume")

# Compute mean and SD for each ROI
summary_stats <- df_long %>%
  group_by(ROI) %>%
  summarise(mean = mean(Volume, na.rm = TRUE),
            sd = sd(Volume, na.rm = TRUE), .groups = "drop")
summary_stats=summary_stats[-35,]
cortical=summary_stats

cortical$ROI=gsub("_thickness", "", cortical$ROI)
colnames(cortical)[1]="label"

# Custom ggseg theme for publication-quality plots
theme_niwot <- function(){
  theme_brain2()+
    theme(
      text = element_text(family = "sans"),
      panel.border = element_blank(),
      legend.title = element_text(size = 12, hjust = 0.5,color="black",angle = 90, vjust = 0.5),
      legend.text =  element_text(size = 10,hjust = 0.5,color="black"),
      legend.title.position = "left"
    )  
}

cortical

# new_row <- data.frame(label = "lh_corpuscallosum", mean = 0.4,sd=1)
# cortical=rbind(cortical,new_row)

t1 = ggplot(cortical) +
  geom_brain(atlas = dk,
             size = sizep,
             position = position_brain(hemi ~ side),
             colour = "black",
             aes(fill = mean)) +
  theme_niwot() +
  theme(legend.position = "bottom") +
  scale_fill_gradientn(
    colours = c("#56B4E9", "grey95", "#69C2A4", "#F0E185", "#EB7A77"),
    values = scales::rescale(c(-0.25, 0, 0.15, 0.35, 0.55)),
    limits = c(-0.25, 0.55),
    breaks = c(-0.25, 0.55),
    labels = c("-0.25", "0.55"),
    na.value = "grey95"
  ) +
  labs(fill = "z") 

# t2=ggplot(cortical) +
#   geom_brain(atlas=dk,
#              size=sizep,
#              hemi = "right",
#              colour="black",
#              aes(fill = mean,)
#   )+
#   theme_niwot()+
#   theme(legend.position = "right")+
#   scale_fill_gradientn(
#     colours = c("grey95", "#69C2A4", "#F0E185", "#EB7A77"),
#     limits = c(-0.25, 0.55),
#     breaks = c( -0.25, -0.05,0.15, 0.35,0.55),
#     labels = c("-0.25","-0.05"," 0.15" ," 0.35"," 0.55"),
#     na.value="grey95")+
#   labs(fill="z score")+guides(color = guide_none(),fill = guide_none())

tt1=t1
tt1

# pp2=ggarrange(t1,t2,row = 1,ncol=2)
# 

# ggarrange(pp1,tt1,row = 2,ncol=1)


# Save combined figure to PDF
pdf("brain_zscore_maps.pdf", width = 17, height = 8)
pp1|tt1
dev.off()











