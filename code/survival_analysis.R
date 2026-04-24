# ============================================================
# Survival analysis for dementia progression and MCI reversion
#
# This script:
# 1) Loads longitudinal clinical outcome data
# 2) Fits Cox proportional hazards models for dementia progression
# 3) Fits Cox proportional hazards models for reversion to normal cognition
# 4) Performs pairwise subtype comparisons
# 5) Generates forest plots and Kaplan-Meier survival curves
#
# Input:
#   - data/adni_survival_data.xlsx
#
# Output:
#   - results/cox_forest_plots.pdf
#   - results/km_survival_curves.pdf
# ============================================================

library(ggplot2)
library(rms)
library(survminer)
library(survival)
library(readxl)
library(gridExtra)
library(grid)
library(dplyr)
library(purrr)
library(forestplot)
library(stringr)
library(tableone) 
library(writexl)
library(forestploter)

set.seed(1)

# Create output directory if needed.
dir.create("results", showWarnings = FALSE, recursive = TRUE)

tm <- forest_theme(
  # core=list(fg_params=list(hjust =c(0.5))),
  
  base_size = 10,        # Base text size
  base_family = "sans",
  
  ci_pch = 16,           # Point shape for confidence intervals
  ci_col = "blue4",    # Confidence interval line color
  ci_fill = "blue4",      # Confidence interval point fill color
  ci_alpha = 1,        # Confidence interval transparency
  ci_lty = 1,            # Confidence interval line type
  ci_lwd = 1.5,          # Confidence interval line width
  ci_Theight = 0.2,      # T-end height for confidence intervals
  
  
  refline_lwd = 1,         # Reference line width
  refline_lty = "dashed",  # Reference line type
  refline_col = "red4",  # Reference line color
  
  
  vertline_lwd = 1,         # Vertical line width
  vertline_lty = "dashed",  # Vertical line type
  vertline_col = "grey20",  # Vertical line color
  
  
  footnote_cex = 0.8,            # Footnote text size
  footnote_fontface = "italic",  # Footnote font face
  footnote_col = "red4"          # Footnote color
  
  
)

# Load survival analysis dataset.
data <- read_excel("data/adni_survival_data.xlsx")
data=as.data.frame(data)
head(data)
# Impute missing education values using the sample mean.
data <- data %>% mutate(EDUTotal = ifelse(is.na(EDUTotal), mean(EDUTotal, na.rm = TRUE), EDUTotal))
data$Gender=as.factor(data$Gender)

# Summarize follow-up duration among participants with available outcome labels.
followtime <- data %>%
  filter(!is.na(dementia_flag) & dementia_flag != "",
         !is.na(mci_reverse_flag) & mci_reverse_flag != "")
followtime <- followtime %>%
  mutate(dementia_time = coalesce(dementia_time, mci_reverse_time))
mean(followtime$dementia_time/365)
sd(followtime$dementia_time/365)

# Select participants with available dementia progression time.
dementia <- subset(data, !is.na(dementia_time))

######################
groups <- unique(dementia$ml_subtype)
groups = c(0,1,2,3)

# Generate all pairwise subtype comparisons.
combinations <- combn(groups, 2, simplify = TRUE)
# Define pairwise Cox regression function.
cox_analysis <- function(group1, group2) {
  
  subset_data <- dementia %>%
    filter(ml_subtype %in% c(group1, group2)) %>%
    mutate(ml_subtype_group = factor(ml_subtype, levels = c(group2, group1)))
  
  # Cox age, gender, EDUTotal
  cox_model <- coxph(Surv(dementia_time, dementia_flag) ~ ml_subtype_group+ml_stage + Age + Gender + EDUTotal, data = subset_data)
  #+ Age + Gender + EDUTotal
  # p
  cox_summary <- summary(cox_model)
  result <- data.frame(
    group_pair = paste(group1, group2, sep = "_vs_"),
    name = rownames(cox_summary$coefficients)[1],
    coef = cox_summary$coefficients[1, 2],  
    p_value = cox_summary$coefficients[1, 5]  # p
  )
  
  return(list(model = cox_model, result = result))  
}

cox_results <- map2(combinations[1, ], combinations[2, ], cox_analysis)
result_df <- bind_rows(lapply(cox_results, function(x) x$result))
models_list <- lapply(cox_results, function(x) x$model)
print(result_df)

# ============================================================
# Dementia progression analysis
# ============================================================
dementia$ml_subtype=as.factor(dementia$ml_subtype)
# Fit multivariable Cox model for dementia progression.
fit=coxph(Surv(dementia_time, dementia_flag) ~ Age+ EDUTotal+ ml_stage +  Gender +ml_subtype, data = dementia)
mul_cox1 <- summary(fit)
colnames(mul_cox1$conf.int)
multi1<-as.data.frame(round(mul_cox1$conf.int[, c(1, 3, 4)], 2))
multi2<-ShowRegTable(fit, 
                     exp=TRUE, 
                     digits=2, 
                     pDigits =3,
                     printToggle = TRUE, 
                     quote=FALSE, 
                     ciFun=confint)
result <-cbind(multi1,multi2);result

result<-tibble::rownames_to_column(result, var = "Characteristics")
result$`exp(coef) [confint]` <- gsub("\\[", "(", result$`exp(coef) [confint]`)
result$`exp(coef) [confint]` <- gsub("\\]", ")", result$`exp(coef) [confint]`)
result
result[, 5:6] <- lapply(result[, 5:6], as.character)

result <- rbind(
  c("Characteristics", NA, NA, NA, "HR (95%CI)", "p"),
  result[1:3, ],
  c("Sex", NA, NA, NA, NA, NA),
  c("Male", NA, NA, NA, NA, NA),
  result[4, ],
  c("Subtype", NA, NA, NA, NA, NA),
  c("S0", NA, NA, NA, NA, NA),
  result[5:7, ]
)
result[, 2:4] <- lapply(result[, 2:4], as.numeric)
result
result[1, ] <- c("Characteristics",  'HR', 'lower.95', 'upper.95', "HR (95%CI)", "  P value")
result[, 2:4] <- lapply(result[, 2:4], as.numeric)

colnames(result)[2]='HR'
colnames(result)[3]='lower.95'
colnames(result)[4]='upper.95'

result2 <- result
result2
colnames(result2) <- result2[1, ]
result2 <- result2[-1, ]
colnames(result2)[2]='HR'
colnames(result2)[3]='lower.95'
colnames(result2)[4]='upper.95'

result2[,1]=c("Age","Education","Stage","Sex","Male","Female","Subtype","S0 Non-atrophic","S1 MTL","S2 Thalamus","S3 Cortical")

result2$Characteristics <- ifelse(!(result2$Characteristics %in% c("Sex", "Subtype")), 
                                  paste0("    ", result2$Characteristics), 
                                  result2$Characteristics)

result2$` ` <- paste(rep(" ", 20), collapse = " ")

# result2 <- result2 %>%
#   mutate_at(vars(2), ~replace(., is.na(.), ""))
result2 <- result2 %>%
  mutate_at(vars(5:6), ~replace(., is.na(.), ""))

result2[c(5,8),2:5]=1
result2[, 6] <- gsub(" ", "  ", result2[, 6])
result2[, 6] <- gsub(" <", "<", result2[, 6])
result2[, 6]<- paste0("  ", result2[, 6])

p <- forest(result2[,c(1, 7, 5, 6)],   # HR95%CI
            est = result2$HR,          # HR
            lower = result2$lower.95,  
            upper = result2$upper.95,  
            sizes = 0.3,        
            ci_column = 2,             # 3
            ref_line = 1,              
            arrow_lab = c("Low risk", "High risk"),  
            xlim = c(0, 5),          # x
            ticks_at = c(0, 1, 2, 3,4,5),  
            theme = tm,                
            footnote = "")  
p= edit_plot(p,row = c(4,7),gp = gpar(fontface = "bold"))
p

# Fit Kaplan-Meier curves for dementia progression.
fit <- survfit(Surv(dementia_time/365, dementia_flag) ~ ml_subtype, data = dementia)
pp=ggsurvplot(fit, 
           data = dementia,
           size = 0.6,
           risk.table = FALSE,           #  FALSE 
           censor = FALSE,               # +
           conf.int = TRUE,              
           conf.int.alpha = 0.15,        
           pval = TRUE,                  #  P 
           pval.size = 4,
           pval.coord = c(0, 0.08),       #  P 
           xlab = "Time (years)", 
           surv.median.line = "hv",
           ylab = "Survival", 
           legend.title = "",            
           legend = "none",
           legend.labs = c('Non-atrophy','MTL        ','Thalamus   ','Cortical   '),
           palette = c("darkgrey", "#7e99f4", "#7ab656", "#cc7c71"),
           
           #  L 
           ggtheme = theme_classic() + 
             theme(axis.text = element_text(color = "black", size = 11),
                   axis.title = element_text(size = 12))
)

# 1. 
library(patchwork)

p_surv <- pp$plot 
combined_plot <- wrap_elements(p) + p_surv + 
  plot_layout(widths = c(1.5, 1),heights = c(1,1)) 
print(combined_plot)

# ============================================================
# MCI reversion analysis
# ============================================================
# Select participants with available reversion time.
cn <- subset(data, !is.na(mci_reverse_time))
groups <- unique(cn$ml_subtype)
groups=c(0,1,2,3)

combinations <- combn(groups, 2, simplify = TRUE)

# Cox
cox_analysis <- function(group1, group2) {
  
  subset_data <- cn %>%
    filter(ml_subtype %in% c(group1, group2)) %>%
    mutate(ml_subtype_group = factor(ml_subtype, levels = c(group2, group1)))

  # Cox age, gender, EDUTotal
  cox_model <- coxph(Surv(mci_reverse_time, mci_reverse_flag) ~ ml_subtype_group + ml_stage+ Age + Gender + EDUTotal, data = subset_data)

  # p
  cox_summary <- summary(cox_model)
  result <- data.frame(
    group_pair = paste(group1, group2, sep = "_vs_"),
    name= rownames(cox_summary$coefficients)[1],
    coef = cox_summary$coefficients[1, 2],  
    p_value = cox_summary$coefficients[1, 5]  # p
  )

  return(list(model = cox_model, result = result))
}

# map2Cox
cox_results <- map2(combinations[1, ], combinations[2, ], cox_analysis)
result_df <- bind_rows(lapply(cox_results, function(x) x$result))
print(result_df)

print(result_df)

multi2<-ShowRegTable(cox_results[[6]]$model,
                     exp=TRUE,
                     digits=2,
                     pDigits =3,
                     printToggle = TRUE,
                     quote=FALSE,
                     ciFun=confint)

# ============================================================
# Forest plot for MCI reversion model
# ============================================================
data <- read_excel("data/adni_survival_data.xlsx")
data=as.data.frame(data)
head(data)
# Impute missing education values using the sample mean.
data <- data %>% mutate(EDUTotal = ifelse(is.na(EDUTotal), mean(EDUTotal, na.rm = TRUE), EDUTotal))
data$Gender=as.factor(data$Gender)

cn <- subset(data, !is.na(mci_reverse_time))
cn$ml_subtype=as.factor(cn$ml_subtype)
coxph(Surv(mci_reverse_time, mci_reverse_flag) ~ ml_subtype+ ml_stage+ Age + Gender + EDUTotal , data = cn)
# Fit multivariable Cox model for reversion to normal cognition.
fit=coxph(Surv(mci_reverse_time, mci_reverse_flag) ~ Age+ EDUTotal+ ml_stage +  Gender +ml_subtype , data = cn)
mul_cox1 <- summary(fit)
colnames(mul_cox1$conf.int)
multi1<-as.data.frame(round(mul_cox1$conf.int[, c(1, 3, 4)], 2))
multi2<-ShowRegTable(fit, 
                     exp=TRUE, 
                     digits=2, 
                     pDigits =3,
                     printToggle = TRUE, 
                     quote=FALSE, 
                     ciFun=confint)
result <-cbind(multi1,multi2);result

result<-tibble::rownames_to_column(result, var = "Characteristics")
result$`exp(coef) [confint]` <- gsub("\\[", "(", result$`exp(coef) [confint]`)
result$`exp(coef) [confint]` <- gsub("\\]", ")", result$`exp(coef) [confint]`)
result
result[, 5:6] <- lapply(result[, 5:6], as.character)

result <- rbind(
  c("Characteristics", NA, NA, NA, "HR (95%CI)", "p"),
  result[1:3, ],
  c("Sex", NA, NA, NA, NA, NA),
  c("Male", NA, NA, NA, NA, NA),
  result[4, ],
  c("Subtype", NA, NA, NA, NA, NA),
  c("S0", NA, NA, NA, NA, NA),
  result[5:7, ]
)
result[, 2:4] <- lapply(result[, 2:4], as.numeric)
result
result[1, ] <- c("Characteristics",  'HR', 'lower.95', 'upper.95', "HR (95%CI)", "  P value")
result[, 2:4] <- lapply(result[, 2:4], as.numeric)

colnames(result)[2]='HR'
colnames(result)[3]='lower.95'
colnames(result)[4]='upper.95'

result2 <- result
result2
colnames(result2) <- result2[1, ]
result2 <- result2[-1, ]
colnames(result2)[2]='HR'
colnames(result2)[3]='lower.95'
colnames(result2)[4]='upper.95'

result2[,1]=c("Age","Education","Stage","Sex","Male","Female","Subtype","S0 Non-atrophic","S1 MTL","S2 Thalamus","S3 Cortical")

result2$Characteristics <- ifelse(!(result2$Characteristics %in% c("Sex", "Subtype")), 
                                  paste0("    ", result2$Characteristics), 
                                  result2$Characteristics)

result2$` ` <- paste(rep(" ", 20), collapse = " ")

result2 <- result2 %>%
  mutate_at(vars(5:6), ~replace(., is.na(.), ""))

result2[c(5,8),2:5]=1
result2[, 6] <- gsub(" ", "  ", result2[, 6])
result2[, 6] <- gsub(" <", "<", result2[, 6])
result2[, 6]<- paste0("  ", result2[, 6])

p1 <- forest(result2[,c(1, 7, 5, 6)],   # HR95%CI
            est = result2$HR,          # HR
            lower = result2$lower.95,  
            upper = result2$upper.95,  
            sizes = 0.3,        
            ci_column = 2,             # 3
            ref_line = 1,              
            arrow_lab = c("Low risk", "High risk"),  
            xlim = c(0, 5),          # x
            ticks_at = c(0, 1, 2, 3,4,5),  
            theme = tm,                
            footnote = "")  
p1= edit_plot(p1,row = c(4,7),gp = gpar(fontface = "bold"))
p1

# 1. 
# Fit Kaplan-Meier curves for reversion to normal cognition.
fit <- survfit(Surv(mci_reverse_time/365, mci_reverse_flag) ~ ml_subtype, data = cn)
pp2=ggsurvplot(fit, 
              data = cn,
              size = 0.6,
              risk.table = FALSE,           #  FALSE 
              censor = FALSE,               # +
              conf.int = TRUE,              
              conf.int.alpha = 0.15,        
              pval = TRUE,                  #  P 
              pval.size = 4,
              pval.coord = c(0, 0.08),       #  P 
              xlab = "Time (years)", 
              surv.median.line = "hv",
              ylab = "Survival", 
              legend.title = "",            
              legend = "none",
              legend.labs = c('Non-atrophy','MTL        ','Thalamus   ','Cortical   '),
              palette = c("darkgrey", "#7e99f4", "#7ab656", "#cc7c71"),
              
              #  L 
              ggtheme = theme_classic() + 
                theme(axis.text = element_text(color = "black", size = 11),
                      axis.title = element_text(size = 12))
)
pp2

pdf("results/cox_forest_plots.pdf", width = 6, height = 7)
combined_forest <- wrap_elements(p) / wrap_elements(p1) + 
  plot_layout(heights = c(1, 1))  

print(combined_forest)
dev.off()

pdf("results/km_survival_curves.pdf", width = 4, height = 6)
p_surv1 <- pp$plot
p_surv2 <- pp2$plot
combined_surv <- p_surv1 / p_surv2 
print(combined_surv)
dev.off()