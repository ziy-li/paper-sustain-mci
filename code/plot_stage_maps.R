# ============================================================
# Stage-wise brain map visualization
#
# This script:
# 1) Reorders subtype labels
# 2) Computes mean Z-scores across stages within each subtype
# 3) Visualizes stage progression patterns using ggseg
# 4) Generates cortical and subcortical maps
#
# Input: zdataandstage.xlsx
# Output: stage-wise brain maps (PDF)
# ============================================================

library(readxl)
library(ggplot2)
library(reshape2)
library(dplyr)
library(ggseg)
library(patchwork)
library(ggpubr)
set.seed(1)  # Ensure reproducibility
# Load dataset
 df <- read_excel("zdataandstage.xlsx", sheet = 1)

table(df$ml_subtype)
# Define subtypes
ml_subtypes <- c(1, 2, 3)
# Define stage intervals
ml_stages <- list(c(1, 2), c(3, 4), c(5, 6), c(7, 8), c(9,54))

# Initialize dataframe for storing stage-wise means
mean_df <- data.frame(colname=numeric(82))

# Compute mean values per subtype and stage
for (subtype in ml_subtypes) {
  for (stage in ml_stages) {
    stage_filter <- df$ml_stage >= stage[[1]] & df$ml_stage <= stage[[2]]
    subset_df <- df[df$ml_subtype == subtype & stage_filter, ]
    mean_values <- colMeans(subset_df[, 211:292], na.rm = TRUE)
    col_name <- paste("Subtype", subtype, "Stage", ifelse(is.list(stage), paste(stage[[1]], collapse="-"), stage), sep = "_")
    # mean_values <- as.vector(mean_values)
    mean_df[[col_name]] <- mean_values
    
  }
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

# Custom ggseg theme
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
sizep=0.25
figureleft=list()
figureright=list()
figureaseg=list()

limit = c(0.5, 3.5)
breakss = c( 0.5,  3.5)
label = c("0",  "3.5")
lowcolor='#AFD4EA'
color="#073573"
nacolor="grey95"
# Generate brain maps across stages
for (i in 2:16){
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
    scale_fill_gradient(
      low = lowcolor,  
      high = color,     
      limits = limit,
      breaks = breakss,
      labels = label,
      na.value=nacolor)#+
    #guides(color = guide_none(),fill = guide_none())
  
  
  cortical$forplot=cortical[,i]
  subcortical$forplot=subcortical[,i]
  print(i)
  
  figureright[[i-1]]=ggplot(cortical) +
    geom_brain(atlas=dk,
               size=sizep,
               hemi = "right",
               colour="black",
               aes(fill = forplot,)
    )+
    theme_niwot()+
    theme(legend.position = "right")+
    scale_fill_gradient(
      low = lowcolor,  
      high = color,     
      limits = limit,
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
    scale_fill_gradient(
      low = lowcolor,  
      high = color,     
      limits = limit,
      breaks = breakss,
      labels = label,
      na.value=nacolor)+
    guides(color = guide_none(),fill = guide_none())
}

# Combine plots
figure=list()
for (ii in 1:15){
  figure[[ii]]=figureleft[[ii]]|figureaseg[[ii]]|figureright[[ii]]
}

sizepp=32
fp1=ggarrange(figure[[1]],figure[[2]],figure[[3]],figure[[4]],figure[[5]],nrow = 5,ncol=1)
fp1=annotate_figure(fp1,
                top = text_grob("S1 MTL", 
                                color = "#7e99f4",  # 设置为您想要的蓝色
                                face = "bold",      # 加粗
                                size = sizepp,
                                x = 0.5,      # 水平位置在正中间 (0是左, 1是右)
                                hjust = 0.5)          # 字体大小
)


fp2=ggarrange(figure[[6]],figure[[7]],figure[[8]],figure[[9]],figure[[10]],nrow = 5,ncol=1)
fp2=annotate_figure(fp2,
                    top = text_grob("S2 Thalamus", 
                                    color = "#7ab656",  # 设置为您想要的蓝色
                                    face = "bold",      # 加粗
                                    size = sizepp,
                                    x = 0.5,      # 水平位置在正中间 (0是左, 1是右)
                                    hjust = 0.5)          # 字体大小
)
fp3=ggarrange(figure[[11]],figure[[12]],figure[[13]],figure[[14]],figure[[15]],nrow = 5,ncol=1)
fp3=annotate_figure(fp3,
                    top = text_grob("S3 Cortical", 
                                    color = "#cc7c71",  # 设置为您想要的蓝色
                                    face = "bold",      # 加粗
                                    size = sizepp,
                                    x = 0.5,      # 水平位置在正中间 (0是左, 1是右)
                                    hjust = 0.5)          # 字体大小
)

# Save stage-wise visualization
pdf("stage_progression_maps.pdf", width = 15, height = 30)
ggarrange(fp1,fp2,fp3,nrow = 3,ncol=1)
dev.off()