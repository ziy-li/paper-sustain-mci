# ============================================================
# Linear mixed-effects modeling of longitudinal progression
#
# This script:
# 1) Preprocesses longitudinal data (time normalization, filtering)
# 2) Selects subjects with stable subtype assignments
# 3) Fits linear mixed-effects models (lmer)
# 4) Extracts standardized coefficients and confidence intervals
# 5) Visualizes model effects and interaction terms
# 6) Plots predicted longitudinal trajectories
#
# Input: forlme.xlsx
# Output: regression plots and longitudinal trajectory figures
# ============================================================

library(readxl)
library(dplyr)
library(stringr)
library(ggplot2)
library(gghalves)
library(ggpp)
library(lme4)
library(lmerTest)
library(readxl)
library(ggplot2)
library(reshape2)
library(dplyr)
library(ggseg)
library(patchwork)
library(ggpubr)
library(agricolae)
library(openxlsx)
library(rstatix)
library(gghalves)
library("ggradar")
library(DescTools)
library(DescTools)
# --- 2)  ---
# Input dataset
excel_path   <- "forlme.xlsx"          # Excel 


sheet        <- 1                    # 

# --- 3)  &  ---
# Load dataset
df <- read_excel(excel_path, sheet = sheet)
df$ml_subtype=as.factor(df$ml_subtype)
df$PTID=as.factor(df$PTID)

# Convert time difference to years
 df$timediff=df$timediff/365

# Extract baseline age per subject
 df <- df %>%
  group_by(PTID) %>%
  mutate(firstage = first(Age, order_by = PTID)) %>%
  ungroup()


dfnum=df %>%
  group_by(PTID) %>%
  filter(n() > 1)
dfnum <- dfnum %>%
  filter(timediff != 0)
mean(dfnum$timediff)
sd(dfnum$timediff)


# Filter subjects with repeated measures and stable subtype
 df2 <- df %>%
  group_by(PTID) %>%
  filter(n() > 1) %>%  # PTID
  filter(n_distinct(ml_subtype) == 1) %>%  # ml_subtype
  ungroup()

df3 <- df2[df2$ml_subtype %in% c(1, 2, 3), ]

length(unique(df3$PTID))

library(writexl)
write_xlsx(df3, "filtered_data.xlsx")


# Fit linear mixed-effects model
model1 <- lmer(ml_stage ~  ml_subtype * timediff + EDUTotal+Gender+ firstage+ (timediff | PTID), data = df3)
summary(model1)


library(parameters)

# 
# Extract standardized model parameters
result_table <- model_parameters(model1, standardize = "refit")
print(result_table)
plot_data <- data.frame(
  term = result_table$Parameter[2:9],
  estimate = result_table$Coefficient[2:9],
  conf.low = result_table$CI_low[2:9],
  conf.high = result_table$CI_high[2:9],
  p_val = result_table$p[2:9]
)

plot_data$term <- gsub("ml_subtype", "S", plot_data$term)
plot_data$term <- gsub("timediff", "Time", plot_data$term)
plot_data$term <- gsub(":", "  ", plot_data$term)
plot_data$term=c('S2','S3','Time','Female','Education','Age','S2  Time','S3  Time')
plot_data$term <- factor(plot_data$term, levels = rev(plot_data$term))
library(ggplot2)

# Plot standardized regression coefficients
p1=ggplot(plot_data, aes(x = estimate, y = term)) +
  #  (x = 0)
  geom_vline(xintercept = 0, linetype = "dashed", color = "grey60", linewidth = 0.6) +
  
  # 
  # 
  geom_errorbarh(aes(xmin = conf.low, xmax = conf.high, color = term), 
                 height = 0.2, linewidth = 0.6) +
  
  #  Beta 
  geom_point(aes(color = term), size = 2) +
  
  #  ()
  geom_text(aes(label = sprintf("%.3f", estimate)), 
            hjust = 0.5, vjust = 1.6, size = 3.5, color = "black") +
  labs(x = expression(paste("Standardized ", beta, " (95% CI)")), 
       y = NULL) +
  scale_color_manual(values = c("#cc7c71", "#7ab656", "darkgrey", "darkgrey", 
                                "darkgrey", "darkgrey", "#cc7c71", "#7ab656")) +
  theme_classic() +
  theme(
    axis.text.y = element_text(size = 11, color = "black"),
    axis.text.x = element_text(size = 11, color = "black"),
    axis.title.x = element_text(size = 12, margin = margin(t = 4)),
    # axis.line.y = element_blank(), #  y 
    axis.ticks.y = element_blank(),
    legend.position = "none"
  )





library(sjPlot)
library(ggplot2)
library(sjPlot)
# Generate predicted trajectories
pred_data <- get_model_data(model1, type = "pred", terms = c("timediff", "ml_subtype"))
# Plot predicted longitudinal progression
p2=ggplot(pred_data, aes(x = x, y = predicted, group = group, color = group, fill = group)) +

  geom_ribbon(aes(ymin = conf.low, ymax = conf.high), alpha = 0.15, color = NA) +
  annotate("text", x = 0.2, y = 24, label = "Interaction: PS2 < 0.001", 
           hjust = 0, size = 4,  color = "black") +
  annotate("text", x = 0.2, y = 22, label = "Interaction: PS3 < 0.001", 
           hjust = 0, size = 4,  color = "black") +
  geom_line(linewidth = 0.6) +
  coord_cartesian(ylim = c(0, 25)) +
  scale_x_continuous(breaks = seq(0, 10, 2)) + # 2
  scale_color_manual(values = c("#7e99f4", "#7ab656", "#cc7c71")) +
  scale_fill_manual(values = c("#7e99f4", "#7ab656", "#cc7c71")) +
  theme_classic() + #  classic  L 
  theme(
    axis.text = element_text(color = "black", size = 11),
    axis.title = element_text(size = 12),
    legend.position = "none",
    legend.title = element_blank() # 
  ) +
  labs(
    x = "Time (years)",
    y = "Stage"
  )

p1/p2

# Save trajectory plot
pdf("F4T.pdf", width = 5, height = 5)
p2+theme(legend.position = "top")
dev.off()

# Combine regression and trajectory plots
combined_plot <- ggarrange(
  p1, p2, 
  ncol = 1, nrow = 2,          # 
  widths = c(1, 1),          # 
  common.legend = FALSE,        # 
  align = "hv"
)


# Save combined figure
pdf("lme_results_combined.pdf", width = 4.5, height = 7)
# 
combined_plot
dev.off()
