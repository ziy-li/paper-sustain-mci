# ============================================================
# Ternary plot visualization of subtype probabilities
#
# This script:
# 1) Loads subtype probability data
# 2) Reorders subtype labels for consistency
# 3) Visualizes subtype probabilities in ternary space
# 4) Adds 50% threshold lines for interpretation
# 5) Computes proportion of subjects in each dominance region
#
# Input: zdataandstage.xlsx
# Output: ternary plots and summary statistics
# ============================================================

library(readxl)
# 
library(reshape2)
library(dplyr)
# library(ggseg)
# library(patchwork)
# library(ggpubr)
library(ggplot2)
library(ggtern)
set.seed(1)

# 1.  Arial  ()
if (.Platform$OS.type == "windows") {
  windowsFonts(Arial = windowsFont("Arial"))
} else {
  # Linux/Mac  Arial 
  #  Arial
}


# Load dataset
 df <- read_excel("zdataandstage.xlsx", sheet = 1)

# Remove non-atrophic subtype (subtype 0)
usedata=df[df$ml_subtype!=0,]
head(usedata[, c("ml_subtype", "1", "2", "3")])
usedata$ml_subtype <- as.factor(usedata$ml_subtype)
# 
# # --- 3.  ---
# 
# # 
# # my_colors <- c("1" = "#2F5597", "2" = "#548235", "3" = "#C55A11")
# my_colors <- c("1" = "#7e99f4", "2" = "#7ab656", "3" = "#cc7c71")
# 
# 
# p_ternary <- ggtern(data = usedata, aes(x = `1`, y = `2`, z = `3`, color = ml_subtype)) +
#   # 
#   geom_point(size = 2.5, alpha = 0.7) +
#   
#   # 
#   labs(x = "Subtype 1", 
#        y = "Subtype 2", 
#        z = "Subtype 3",
#        title = "Subtype Probability Ternary Plot",
#        color = "Subtype") +
#   
#   # 
#   scale_color_manual(values = my_colors) +
#   
#   # 
#   theme_rgbw() +            # 
#   theme_showarrows() +       # 
#   theme_clockwise() +       # 
#   
#   # 
#   theme(
#     legend.position = "right",
#     plot.title = element_text(hjust = 0.5, size = 14, face = "bold"),
#     tern.axis.arrow.text = element_text(size = 10, face = "italic")
#   )
# 
# # 
# print(p_ternary)
# 
# 
# p_ternary <- ggtern(data = usedata, aes(x = `1`, y = `2`, z = `3`, color = ml_subtype)) +
#   geom_point(size = 2.5, alpha = 0.7) +
#   scale_color_manual(values = c("1" = "#7e99f4", "2" = "#7ab656", "3" = "#cc7c71")) +
#   theme_rgbw() +
#   theme_showarrows()
# 
# print(p_ternary)

library(Ternary)
# Extract subtype probabilities
tri_data <- usedata[, c("1", "2", "3")]
# Assign colors to subtypes
cols <- c("#7e99f4", "#7ab656", "#cc7c71")[as.numeric(usedata$ml_subtype)]
AddToTernary(points, tri_data, pch = 21, bg = cols, col = "white", cex = 1.5)
# 
# # 5. 
# # Add legend
legend('topright', 
       legend = c("S1 MTL", "S2 Thalamus", "S3 Cortical"),
       pch = 21,
       pt.bg = c("#7e99f4", "#7ab656", "#cc7c71"),
       pt.cex = 1.5,          #
       bty = 'n',
       cex = 1.2)             #
# 
# dev.off()

# --- 2.  ---

# 
p1 <- usedata$`1`
p2 <- usedata$`2`
p3 <- usedata$`3`
total_n <- nrow(usedata)

# 
# Compute region-wise dominance statistics
stats <- data.frame(
  Region = c("Subtype 1 > 50%", "Subtype 2 > 50%", "Subtype 3 > 50%", "Mixed (All < 50%)"),
  Count = c(
    sum(p1 > 0.5),
    sum(p2 > 0.5),
    sum(p3 > 0.5),
    sum(p1 <= 0.5 & p2 <= 0.5 & p3 <= 0.5)
  )
)

# 
stats$Percentage <- paste0(round(stats$Count / total_n * 100, 2), "%")

# 
print(stats)




######
# --- 1.  50%  ---
cairo_pdf("subtype_ternary_plot.pdf", width = 8, height = 8, family = "Arial")
par(family = "Arial")

# Initialize ternary plot
TernaryPlot(
  alab = "Subtype 1 Probability", blab = "Subtype 2 Probability", clab = "Subtype 3 Probability",
  point = 'up', lab.cex = 1.3, axis.cex = 1.2,
  grid.minor.lines = 1, grid.lty = 'solid', col = 'white', grid.col = 'lightgrey', padding = 0.22
)

#  50%  ()
# Subtype 1 = 0.5 
# Add 50% threshold lines
TernaryLines(list(c(0.5, 0.5, 0), c(0.5, 0, 0.5)), col = "darkgrey", lty = 2, lwd = 2)
# Subtype 2 = 0.5 
# Add 50% threshold lines
TernaryLines(list(c(0.5, 0.5, 0), c(0, 0.5, 0.5)), col = "darkgrey", lty = 2, lwd = 2)
# Subtype 3 = 0.5 
# Add 50% threshold lines
TernaryLines(list(c(0.5, 0, 0.5), c(0, 0.5, 0.5)), col = "darkgrey", lty = 2, lwd = 2)

# 
# TernaryText(c(1, 0, 0), "Subtype 1", font = 2, cex = 1.8, pos = 2) 
# TernaryText(c(0, 1, 0), "Subtype 2", font = 2, cex = 1.8, pos = 3) 
# TernaryText(c(0, 0, 1), "Subtype 3", font = 2, cex = 1.8, pos = 4) 
# Add data points
AddToTernary(points, tri_data, pch = 21, bg = cols, col = "white", cex = 1.6)
# Add legend
legend('topright', 
       legend = c("S1 MTL", "S2 Thalamus", "S3 Cortical"),
       pch = 21, 
       pt.bg = c("#7e99f4", "#7ab656", "#cc7c71"), 
       pt.cex = 1.2,          # 
       bty = 'n', 
       cex = 1.2)             # 
dev.off()

# --- 2.  ---

# 
p1 <- usedata$`1`
p2 <- usedata$`2`
p3 <- usedata$`3`
total_n <- nrow(usedata)

# 
# Compute region-wise dominance statistics
stats <- data.frame(
  Region = c("Subtype 1 > 50%", "Subtype 2 > 50%", "Subtype 3 > 50%", "Mixed (All < 50%)"),
  Count = c(
    sum(p1 > 0.5),
    sum(p2 > 0.5),
    sum(p3 > 0.5),
    sum(p1 <= 0.5 & p2 <= 0.5 & p3 <= 0.5)
  )
)

# 
stats$Percentage <- paste0(round(stats$Count / total_n * 100, 2), "%")

# 
print(stats)