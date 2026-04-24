# ============================================================
# Subtype visualization and reproducibility analysis
#
# This script:
# 1) Reorders subtype labels for consistency
# 2) Computes mean Z-score maps for each subtype
# 3) Visualizes cortical and subcortical patterns (ggseg)
# 4) Evaluates reproducibility across datasets (correlation)
#
# Input: zdataandstage.xlsx
# Output: brain maps and correlation heatmaps (PDF)
# ============================================================

library(readxl)
library(ggplot2)
library(reshape2)
library(dplyr)
library(ggseg)
library(patchwork)
library(ggpubr)
set.seed(1)  # Ensure reproducibility
# Load input dataset
df <- read_excel("zdataandstage.xlsx", sheet = 1)

# Define subtype indices
ml_subtypes <- c(0, 1, 2, 3)

# Initialize dataframe to store mean values for each subtype
mean_df <- data.frame(colname=numeric(82))

# Compute mean Z-scores for each subtype
for (subtype in ml_subtypes) {
    subset_df <- df[df$ml_subtype == subtype , ]
    mean_values <- colMeans(subset_df[, 211:292], na.rm = TRUE)
    col_name <- paste("main_Subtype", subtype, sep = "_")
    mean_df[[col_name]] <- mean_values
}

for (subtype in ml_subtypes) {
  subset_df <- df[df$val1ml_subtype == subtype , ]
  mean_values <- colMeans(subset_df[, 211:292], na.rm = TRUE)
  col_name <- paste("val1_Subtype", subtype, sep = "_")
  mean_df[[col_name]] <- mean_values
}

for (subtype in ml_subtypes) {
  subset_df <- df[df$val2ml_subtype == subtype , ]
  mean_values <- colMeans(subset_df[, 211:292], na.rm = TRUE)
  col_name <- paste("val2_Subtype", subtype, sep = "_")
  mean_df[[col_name]] <- mean_values
}

mean_df$colname=colnames(subset_df[, 211:292])

mean_df$colname=gsub("_volume", "", mean_df$colname)
mean_df=mean_df[c(-7,-14),]
mean_df$colname[1]="Left-Thalamus-Proper"
mean_df$colname[7]="Right-Thalamus-Proper"
mean_df$colname[1:12]=gsub("_", "-", mean_df$colname[1:12])
colnames(mean_df)[1]="label"
subcortical=mean_df[1:12,]
cortical=mean_df[13:80,]



# Custom plotting theme for brain maps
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
sizep=0.8
figureleft=list()
figureright=list()
figureaseg=list()

limit = c(-3.2, 3.2)
breakss = c( -3.2,  3.2)
label = c("-3.2",  "3.2")
lowcolor='#015493'
highcolor="#bf1d2d"
nacolor="white"

# Loop through subtypes and generate brain maps
for (i in 2:13){
  cortical$forplot=cortical[,i]
  subcortical$forplot=subcortical[,i]
  print(i)

  figureleft[[i-1]]=ggplot(cortical) +
    geom_brain(atlas=dk,
               size=sizep,
               hemi = "left",
               colour="black",
               aes(fill = forplot,)
    )+
    theme_niwot()+
    theme(legend.position = "right")+
    scale_fill_gradient2(
      low = lowcolor,
      mid=nacolor,
      high = highcolor,
      midpoint = 0,
      limits =limit,
      breaks = breakss,
      labels = label,
      na.value=nacolor)+
    guides(color = guide_none(),fill = guide_none())
  
  figureright[[i-1]]=ggplot(cortical) +
    geom_brain(atlas=dk,
               size=sizep,
               hemi = "right",
               colour="black",
               aes(fill = forplot,)
    )+
    theme_niwot()+
    theme(legend.position = "right")+
    scale_fill_gradient2(
      low = lowcolor,
      mid=nacolor,
      high = highcolor,
      midpoint = 0,
      limits =limit,
      breaks = breakss,
      labels = label,
      na.value=nacolor)+
    guides(color = guide_none(),fill = guide_none())
  
  figureaseg[[i-1]]=ggplot(subcortical) +
    geom_brain(atlas=aseg,
               size=sizep,
               side="coronal",
               colour="black",
               aes(fill = forplot,)
    )+
    theme_niwot()+
    theme(legend.position = "right")+
    scale_fill_gradient2(
      low = lowcolor,
      mid=nacolor,
      high = highcolor,
      midpoint = 0,
      limits =limit,
      breaks = breakss,
      labels = label,
      na.value=nacolor)+
    guides(color = guide_none(),fill = guide_none())
}

# Combine left, subcortical, and right hemisphere plots
figure=list()
for (ii in 1:12){
  figure[[ii]]=figureleft[[ii]]|figureaseg[[ii]]|figureright[[ii]]
}
# figure[[1]]/figure[[2]]
p1=ggarrange(figure[[1]],figure[[2]],figure[[3]],figure[[4]],nrow = 4,ncol=1)
p2=ggarrange(figure[[5]],figure[[6]],figure[[7]],figure[[8]],nrow = 4,ncol=1)
p3=ggarrange(figure[[9]],figure[[10]],figure[[11]],figure[[12]],nrow = 4,ncol=1)


# ============================================================
# Correlation analysis between discovery and validation cohorts
# ============================================================
# Custom plotting theme for brain maps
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
b=mean_df[,6:9]
c=mean_df[,c(10:13)]

# Compute correlation between discovery and validation set 1
mat <- cor(as.matrix(a), as.matrix(b))
rownames(mat) <- paste("Subtype", 0:3)
colnames(mat) <- paste("Subtype", 0:3)

df <- melt(mat)
names(df) <- c("Discovery", "Validation 1", "r")
df$row_id <- as.numeric(factor(df$Discovery, levels = rownames(mat)))
df$col_id <- as.numeric(factor(df$`Validation 1`, levels = colnames(mat)))
diag_df <- df[df$row_id == df$col_id, ]

p1=ggplot(df, aes(x = `Validation 1`, y = Discovery, fill = r)) +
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
    low = "#015493",   
    mid = "white",     
    high = "#bf1d2d",   
    midpoint = 0,        
    limits = c(-0.5, 1), 
    breaks = c(-0.5, 0, 0.5, 1),
    labels = c("-0.5", "0", "0.5", "1"))+
  guides(fill = guide_colorbar(direction = "horizontal"))



# Compute correlation between discovery and validation set 2
mat <- cor(as.matrix(a), as.matrix(c))
rownames(mat) <- paste("Subtype", 0:3)
colnames(mat) <- paste("Subtype", 0:3)
df <- melt(mat)
names(df) <- c("Discovery", "Validation 2", "r")
df$row_id <- as.numeric(factor(df$Discovery, levels = rownames(mat)))
df$col_id <- as.numeric(factor(df$`Validation 2`, levels = colnames(mat)))
diag_df <- df[df$row_id == df$col_id, ]

p2=ggplot(df, aes(x = `Validation 2`, y = Discovery, fill = r)) +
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
    low = "#015493",     
    mid = "white",       
    high = "#bf1d2d",   
    midpoint = 0,        
    limits = c(-0.5, 1), 
    breaks = c(-0.5, 0, 0.5, 1),
    labels = c("-0.5", "0", "0.5", "1"))+
  guides(fill = guide_colorbar(direction = "horizontal"))

# Save correlation plots
pdf("subtype_reproducibility.pdf", width = 8, height = 4.5)
ggarrange(p1,p2,nrow =1, ncol = 2,align = "hv",common.legend = TRUE, legend = "bottom"  )
dev.off()





