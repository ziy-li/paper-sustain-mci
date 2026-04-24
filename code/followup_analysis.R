# ============================================================
# Follow-up subtype consistency and stage progression analysis
#
# This script:
# 1) Evaluates consistency between baseline and follow-up subtype assignments
# 2) Visualizes subtype transition matrix as a heatmap
# 3) Computes overall assignment accuracy
# 4) Analyzes stage progression rates within consistent subtype subjects
# 5) Generates violin and boxplots for stage change distribution
#
# Input: date.xlsx
# Output: subtype_transition_heatmap + stage progression plots
# ============================================================

library(readxl)
library(dplyr)
library(stringr)
library(ggplot2)
library(gghalves)
library(ggpp)
library(reshape2)
library(patchwork)
library(ggpubr)

theme_niwot <- function(){
  theme_bw() +
    theme(text = element_text(family = "sans"),
          axis.text = element_text(size = 14), 
          axis.title = element_text(size = 14),
          axis.title.x = element_text(margin = margin(t = 10)),
          axis.text.y = element_text(color="black",),#face = "bold"
          axis.text.x = element_text(color="black",),
          axis.line.x = element_line(color="black"), 
          axis.line.y = element_line(color="black"),
          panel.border = element_blank(),
          panel.grid.major.x = element_blank(),                                          
          panel.grid.minor.x = element_blank(),
          panel.grid.minor.y = element_blank(),
          panel.grid.major.y = element_blank(),  
          plot.margin = unit(c(1, 1, 1, 1), units = , "cm"),
          plot.title = element_text(size = 18, vjust = 1, hjust = 0.5),
          legend.text = element_text(size = 12),          
          legend.title = element_blank(),                              
          legend.position = c(0.95, 0.15), 
          legend.key = element_blank(),
          legend.background = element_rect(color = "black", 
                                           fill = "transparent", 
                                           size = 2, linetype = "blank"))
}



# --- 2)  ---
excel_path   <- "date.xlsx"          # Excel 
sheet        <- 1                    # 
baseline_col <- "ml_subtype"   # Y
followup_col <- "ml_subtypefollow"   # X

# --- 3)  &  ---
# Load dataset
 df <- read_excel(excel_path, sheet = sheet)
# Normalize subtype labels
norm_subtype <- function(x){
  x <- as.character(x)
  x <- str_squish(x)                 # 
  x <- ifelse(x == "", NA, x)        # 
  x
}
df <- df %>%
  mutate(
    baseline = norm_subtype(.data[[baseline_col]]),
    followup = norm_subtype(.data[[followup_col]])
  )

df <- df %>% filter(!is.na(baseline) & !is.na(followup))

# 
lvls <- sort(unique(c(df$baseline, df$followup)))
df <- df %>%
  mutate(
    baseline = factor(baseline, levels = lvls),
    followup = factor(followup, levels = lvls)
  )

# --- 4)  YX  ---
# Build baseline vs follow-up contingency matrix
M <- table(Y_baseline = df$baseline, X_followup = df$followup)

# =
# Compute accuracy
correct <- sum(diag(M))
total   <- sum(M)
acc     <- correct / total


M<- as.matrix(M)
colnames(M)=c("Subtype 0","Subtype 1","Subtype 2","Subtype 3")
rownames(M)=c("Subtype 0","Subtype 1","Subtype 2","Subtype 3")
library(corrplot)
library(ppcor)
coul=colorRampPalette(c('white','#1f70a9'))(600)


# Convert matrix to long format for plotting
m_df <- melt(M)
colnames(m_df) <- c("Baseline", "Follow-up", "Count")
# Plot transition heatmap
p <- ggplot(m_df, aes(x = `Follow-up`, y = Baseline, fill = Count)) +
  # 
  geom_tile(color = "black", linewidth = 0.5) +
  # 
  geom_text(aes(label = Count), color = "black", size = 5) +
  # 
  scale_fill_gradient(low = "white", high = "#1f70a9") +
  # XYSubtype 0
  scale_x_discrete(position = "top") +
  scale_y_discrete(limits = rev(levels(m_df$Baseline))) +
  # 
  labs(
    x = "Follow-up", 
    y = "Baseline",
    subtitle = paste0("Overall Accuracy: ", round(acc * 100, 2), "%")
  ) +
  # 
  theme_minimal() +
  theme(
    axis.text.x = element_text(
      angle = 45,          #  45 
      hjust = 0,           # hjust=0 
      size = 11,
      vjust = 0,
      color = "black"
    ),
    axis.text = element_text(size = 11, color = "black"),
    axis.title = element_text(size = 13, face = "bold"),
    panel.grid = element_blank(),
    legend.position = "none",
    plot.subtitle = element_text(hjust = 0.5, size = 10, face = "italic"),
    plot.margin = margin(1, 1, 1, 1)
  )
p


ml1 <- as.integer(trimws(as.character(df$ml_subtype)))
ml2 <- as.integer(trimws(as.character(df$ml_subtypefollow)))

# Select subjects with consistent subtype assignment
keep <- !is.na(ml1) & !is.na(ml2) & ml1 %in% 1:3 & (ml1 == ml2)
res_base <- df[keep, ]

table_sub <- table(res_base$ml_subtype)
print(table_sub)


res_base <- res_base[!is.na(res_base$stageperyear) &
                       res_base$stageperyear >= -5 &
                       res_base$stageperyear <= 5, ]

df1=res_base

# Compute statistics for stage progression
stats <- df1 %>%
  group_by(ml_subtype) %>%
  summarize(
    n     = sum(!is.na(stageperyear)),
    y_max = suppressWarnings(max(stageperyear, na.rm = TRUE)),
    p_raw = tryCatch(
      t.test(stageperyear, mu = 0, exact = FALSE)$p.value,
      error = function(e) NA_real_
    ),
    .groups = "drop"
  ) %>%
  mutate(
    p_adj = p_raw,
    stars = case_when(
      is.na(p_adj)         ~ "NA",
      p_adj < 0.001        ~ "***",
      p_adj < 0.01         ~ "**",
      p_adj < 0.05         ~ "*",
      TRUE                 ~ "ns"
    ),
    label = paste0("p=", signif(p_adj, 3), " ", stars),
    y_lab = y_max + 0.05 * (max(y_max, na.rm = TRUE) - min(y_max, na.rm = TRUE)) # 
  )

theme_niwot <- function(){
  theme_bw() +
    theme(text = element_text(family = "sans"),
          axis.text = element_text(size = 14), 
          axis.title = element_text(size = 14),
          axis.title.x = element_text(margin = margin(t = 10)),
          axis.text.y = element_text(color="black",),#face = "bold"
          axis.text.x = element_text(color="black",),
          axis.line.x = element_line(color="black"), 
          axis.line.y = element_line(color="black"),
          panel.border = element_blank(),
          panel.grid.major.x = element_blank(),                                          
          panel.grid.minor.x = element_blank(),
          panel.grid.minor.y = element_blank(),
          panel.grid.major.y = element_blank(),  
          plot.margin = unit(c(1, 1, 1, 1), units = , "cm"),
          plot.title = element_text(size = 18, vjust = 1, hjust = 0.5),
          legend.text = element_text(size = 12),          
          legend.title = element_blank(),                              
          legend.position = c(0.95, 0.15), 
          legend.key = element_blank(),
          legend.background = element_rect(color = "black", 
                                           fill = "transparent", 
                                           size = 2, linetype = "blank"))
}

df1$ml_subtype=as.factor(df1$ml_subtype)
# Plot stage progression distribution
pp=ggplot(df1, aes(x = ml_subtype, y = stageperyear,fill = ml_subtype)) +
  geom_half_violin(position = position_nudge(x = 0.1, y = 0), alpha = 0.8,side='r',trim = FALSE,) +
  geom_boxplot(width = 0.2, outlier.shape = NA, alpha = 0.8,position = position_nudge(x = -0.1, y = 0)) +
  labs(x = "", y = "", title = "Annual change in stage") +
  theme_niwot()+geom_hline(yintercept = 0, linetype = "dashed")+
  guides(fill = FALSE, color = FALSE)+
  scale_fill_manual(values = c("#7e99f4", "#7ab656","#cc7c71"))+
  scale_x_discrete(breaks = c("1", "2", "3"), labels = c("S1", "S2", "S3"))+
  theme(axis.title = element_text(size = 13, face = "bold"))

pp


ppp=ggarrange(p,pp,nrow = 1, ncol=2, align = "hv")
  

# Save combined figure
pdf("followup_analysis.pdf",width = 9,height = 5.5)
#print(p)
ppp
dev.off()
#########################################################







