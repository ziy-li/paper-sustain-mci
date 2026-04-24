# ============================================================
# Cognitive and neuroimaging statistical analysis
#
# This script:
# 1) Performs ANOVA and post-hoc tests across subtypes
# 2) Conducts chi-square tests for categorical variables
# 3) Computes cognitive composite scores
# 4) Runs partial correlation analyses (adjusted for covariates)
# 5) Generates heatmaps and boxplots for visualization
#
# Input: zdataandstagewithcn.xlsx
# Output: statistical tables, heatmaps, and figures
# ============================================================

library(readxl)
library(ggplot2)
library(reshape2)
library(dplyr)
library(ggseg)
library(patchwork)
library(ggpubr)
library(agricolae)
library(openxlsx)
library(DescTools)
library("ggradar")
set.seed(1)
# Load dataset
 df <- read_excel("zdataandstagewithcn.xlsx", sheet = 1)

spss<- df[df$ml_subtype %in% c(0, 1, 2, 3), ]

# Perform ANOVA on Age across subtypes
anova_model <- aov(Age ~ ml_subtype, data = spss)
summary(anova_model)
lsd_result <- LSD.test(anova_model, "ml_subtype", p.adj = "fdr")  
print(lsd_result)

lsd_result_fdr <- LSD.test(anova_model, "ml_subtype", p.adj = "fdr")

# 3. 
print(lsd_result_fdr$statistics) # 
print(lsd_result_fdr$groups)

# Create contingency table for gender
 gender_table <- table(spss$ml_subtype, spss$Gender)
print(gender_table)
library(rstatix)
# 
chi_test <- chisq.test(gender_table)
# 
chi_test
# posthoc_results <- chisq.posthoc.test(gender_table)
pairwise.prop.test(gender_table,p.adjust.method ='bonferroni')


colname <- c("GDS","MMSE","MOCA","N1-N3","N4","N5","R-Odelay","R-Ocopy","CDT","VFT","BNT","TMT-B-A","StroopCTime","STROOPC-B",
             "StroopATime","StroopBTime","SDMT","TMT-A","DST")
# Standardize cognitive variables
for (col in colname){
  df[paste0(col, "_scaled")] <- scale(ifelse(is.na(df[[col]]), mean(df[[col]], na.rm = TRUE), df[[col]]))
}

recolname=c("GDS_scaled","TMT-B-A_scaled","StroopCTime_scaled","STROOPC-B_scaled","StroopATime_scaled","StroopBTime_scaled","TMT-A_scaled")
for (col in recolname){
  df[col]=-1*df[col]
}


# ============================================================
# Partial correlation analysis
# ============================================================
library(ggplot2)
library(dplyr)
library(ppcor)

# 1. 
# 
df["memory"] <- (df["N1-N3_scaled"] + df["N4_scaled"] + df["N5_scaled"] + df["R-Odelay_scaled"]) / 4
df["visualspatial"] <- (df["R-Ocopy_scaled"] + df["CDT_scaled"]) / 2
df["language"] <- (df["VFT_scaled"] + df["BNT_scaled"]) / 2
df["excutive"] <- (df["TMT-B-A_scaled"] + df["StroopCTime_scaled"] + df["STROOPC-B_scaled"]) / 3
df["processing"] <- (df["StroopATime_scaled"] + df["StroopBTime_scaled"] + df["SDMT_scaled"] + df["TMT-A_scaled"] + df["DST_scaled"]) / 5


cog_vars <- c("memory", "visualspatial", "language", "excutive", "processing")
control_vars <- c("Age", "Gender", "EDUTotal")
subtypes <- c(1, 2, 3)

# 2. 
partial_results <- list()
for (s in subtypes) {
  for (v in cog_vars) {
    sub_df <- df %>%
      filter(ml_subtype == s) %>%
      dplyr::select(ml_stage, all_of(v), all_of(control_vars)) %>%
      na.omit() %>%
      mutate(across(everything(), as.numeric))
    
    tryCatch({
      res <- pcor.test(sub_df$ml_stage, sub_df[[v]], sub_df[, control_vars], method = "pearson")
      partial_results[[paste(s, v, sep = "_")]] <- data.frame(
        ml_subtype = paste0("Subtype ", s), 
        Cognitive_Domain = v, 
        r = res$estimate, 
        p_value = res$p.value
      )
    }, error = function(e) {})
  }
}

correlation_results <- bind_rows(partial_results) %>%
  mutate(p_adj = p.adjust(p_value, method = "fdr")) %>%
mutate(Cognitive_Domain = factor(Cognitive_Domain, levels = cog_vars),
       ml_subtype = factor(ml_subtype, levels = rev(paste0("Subtype ", c(1, 2, 3))))) %>%
  mutate(significance = case_when(
    p_adj < 0.001 ~ "***",
    p_adj < 0.01 ~ "**",
    p_adj < 0.05 ~ "*",
    TRUE ~ "ns"
  ))


# 3. 
theme_niwot_labeled <- function(){
  theme_classic() +
    theme(
      text = element_text(family = "sans"),
      # 
      axis.line = element_blank(),
      axis.ticks = element_blank(),
      #  ()
      axis.text.x = element_text(size = 12, color = "black", vjust = 0.5, hjust = 0.5, angle = 0),
      axis.text.y = element_text(size = 12, color = "black"),
      #  Axis Title ()
      axis.title = element_blank(),
      # 
      panel.border = element_blank(),
      panel.grid = element_blank(),
      plot.title = element_text(size = 12, hjust = 0.5, face = "bold"),
      legend.text = element_text(size = 10, family = "sans")
    )
}

# 4. 
# Save heatmap visualization
pdf("Heatmap_Arial_Labeled.pdf",width = 10,height = 4)
p1 <- ggplot(correlation_results, aes(x = ml_subtype, y = Cognitive_Domain, fill = r)) + 
  geom_tile(color = "white", size = 0.8) +
  geom_text(aes(label = ifelse(significance == "ns", "", significance)), 
            color = "black", size = 7, vjust = 0.7) +
  # 
  scale_fill_gradient(low = "#0571b0", high = "white", 
                      limits = c(-1, 0), oob = scales::squish,
                      name = "Partial r") +
  # ---  1 X  (S3 -> S2 -> S1) ---
  scale_x_discrete(
    limits = c("Subtype 1", "Subtype 2", "Subtype 3"),
    labels = c(
      "Subtype 1" = "S1",
      "Subtype 2" = "S2",
      "Subtype 3" = "S3"
    )
  ) +
  # ---  2 Y  ---
  scale_y_discrete(
    limits = rev(c("memory", "visualspatial", "language", "excutive", "processing")),
    labels = c(
      "memory" = "Memory",
      "visualspatial" = "Visualspatial",
      "language" = "Language",
      "excutive" = "Executive",
      "processing" = "Processing speed"
    )
  ) +
  # ----------------------------------------------
labs(title = "", x = "Subtype", y = "Cognitive Domain") + 
  theme_niwot_labeled() +
  coord_fixed()

print(p1)
dev.off()
# ============================================================



library(dplyr)
library(tidyr)
library(DescTools)
library(openxlsx)
library(stringr)

# --- 0.  ---
#  CN  ml_subtype 
df_filtered <- df %>%
  filter(ml_subtype != "cn") %>%
  mutate(ml_subtype = as.factor(ml_subtype))

# 
domains_raw <- c("memory", "visualspatial", "language", "excutive", "processing")
covariates <- c("Age", "Gender", "EDUTotal")

# 
format_name <- function(x) {
  x <- ifelse(x == "excutive", "Executive", x) # 
  x <- str_to_title(x) # 
  return(x)
}
# --- 1.  ANCOVA  LSD  ---
stats_summary <- data.frame()
post_hoc_list <- list()
for (dom in domains_raw) {
  # 
  formula_str <- as.formula(paste(dom, "~ ml_subtype +", paste(covariates, collapse = "+")))
  model <- aov(formula_str, data = df_filtered)
  #  F  P 
  anova_res <- summary(model)[[1]]
  f_val <- anova_res["ml_subtype", "F value"]
  p_val <- anova_res["ml_subtype", "Pr(>F)"]
  # 
  stats_summary <- rbind(stats_summary, data.frame(
    Variable = format_name(dom),
    F_value = round(f_val, 3),
    P_value = p_val
  ))
  # 
  ph <- as.data.frame(PostHocTest(model, which = "ml_subtype", method = "lsd")$ml_subtype)
  ph$Variable <- format_name(dom)
  ph$Comparison <- rownames(ph)
  post_hoc_list[[dom]] <- ph
}
# --- 2.  (Mean (SD) ) ---
desc_table <- df_filtered %>%
  group_by(ml_subtype) %>%
  summarise(across(all_of(domains_raw), 
                   ~ sprintf("%.2f (%.2f)", mean(.x, na.rm = TRUE), sd(.x, na.rm = TRUE)))) %>%
  pivot_longer(cols = -ml_subtype, names_to = "Variable", values_to = "Mean_SD") %>%
  mutate(Variable = format_name(Variable)) %>%
  pivot_wider(names_from = ml_subtype, values_from = Mean_SD, names_prefix = "Subtype ")
# --- 3.  ---
final_table <- left_join(desc_table, stats_summary, by = "Variable") %>%
  mutate(P_value = ifelse(P_value < 0.001, "< .001", sprintf("%.3f", P_value))) %>%
  rename(`F` = F_value, `p` = P_value)
# --- 4.  Excel ---
wb <- createWorkbook()
addWorksheet(wb, "Descriptive_and_Stats")
addWorksheet(wb, "Post_Hoc_LSD")
# 
writeData(wb, "Descriptive_and_Stats", final_table)
# 
all_post_hoc <- do.call(rbind, post_hoc_list)
writeData(wb, "Post_Hoc_LSD", all_post_hoc)
# 
file_name <- "Neuropsych_Subtype_Analysis.xlsx"
saveWorkbook(wb, file_name, overwrite = TRUE)
cat("", file_name, "\n")
#  post_hoc_list
cat("==============================================================\n")
cat("           (LSD Post-hoc)           \n")
cat("==============================================================\n")
for (dom_name in names(post_hoc_list)) {
  # 
  display_name <- format_name(dom_name)
  cat("\n[ :", display_name, "]\n")
  # 
  ph_data <- post_hoc_list[[dom_name]]
  #  dplyr:: 
  formatted_ph <- ph_data %>%
    dplyr::select(Comparison, diff, pval) %>% 
    dplyr::mutate(
      diff = round(diff, 3),
      Sig = dplyr::case_when(
        pval < 0.001 ~ "***",
        pval < 0.01  ~ "**",
        pval < 0.05  ~ "*",
        TRUE         ~ "ns"
      ),
      pval = ifelse(pval < 0.001, "< .001", sprintf("%.3f", pval))
    )
  
  # 
  print(as.data.frame(formatted_ph), row.names = FALSE)
  cat("--------------------------------------------------------------\n")
}
# ============================================================# ============================================================# ============================================================####table




# ============================================================# ============================================================# ============================================================####hotplot
library(Hmisc)
library(corrplot)
library(ppcor)
row_names_final <- c("Memory", "Visuospatial", "Language", "Executive", "Processing speed")
col_names_final <- c("Thalamus", "Hippocampus", "Amygdala", "Entorhinal", 
                     "Parahippocampal", "Frontal", "Parietal", "Temporal", "Occipital")

#####hot
# usedata <- df[df$ml_subtype %in% c(1, 2, 3), ]
usedata <- df[df$ml_subtype %in% c("0", "1", "2", "3", "cn"), ]
usedata$ml_subtype=factor(usedata$ml_subtype, levels =c("1","2","3","0","cn"))

usedata$Thalamus=(usedata$Left_Thalamus+usedata$Right_Thalamus)/2
usedata$Hippocampus=(usedata$Left_Hippocampus+usedata$Right_Hippocampus)/2
usedata$Amygdala=(usedata$Left_Amygdala+usedata$Right_Amygdala)/2
usedata$entorhinal=(usedata$lh_entorhinal_volume+usedata$rh_entorhinal_volume)/2
usedata$parahippocampal=(usedata$lh_parahippocampal_volume+usedata$rh_parahippocampal_volume)/2
usedata$frontal=(usedata$leftfrontal+usedata$rightfrontal)/2
usedata$parietal=(usedata$leftparietal+usedata$rightparietal)/2
usedata$temporal=(usedata$lefttemporal+usedata$righttemporal)/2
usedata$occipital=(usedata$leftoccipital+usedata$rightoccipital)/2
par(family= "sans")


ml_subtypes <- c("1", "2", "3","0","cn")

all_results <- list()
pdf("insig22211.pdf",width = 15,height = 15)
par(mfrow=c(5,1))
coul=colorRampPalette(c('#1f70a9','white','#c22f2f'))(300)
for (subtype in ml_subtypes) {
  hotdata=usedata[usedata$ml_subtype == subtype, ]
  hotdata=hotdata[,c(329:333,310,334:342)]
  hotdata<- as.matrix(hotdata)   
  cor=rcorr(hotdata)
  r=cor$r[1:5,7:15]
  p=cor$P[1:5,7:15]
  
  rownames(r) <- row_names_final
  colnames(r) <- col_names_final
  rownames(p) <- row_names_final
  colnames(p) <- col_names_final
  
  ptest=p.adjust(p,method ="fdr")
  ptest=matrix(ptest,nrow = nrow(r))
  rownames(ptest)=rownames(r)
  colnames(ptest)=colnames(r)
  
  corrplot(r,
           # cl.offset=-1.2,
           col = coul,
           #
           tl.srt = 90,
           tl.cex = 1.1,
           tl.col = 'black',
           tl.offset = 0.5,
           tl.pos='lt',
           #legend
           #tl.pos = "lb",
           #cl.lim = c(-0.5,0.2),
           cl.align.text = 'l',
           cl.ratio = 0.3,
           cl.cex = 1.1,
           cl.pos = "n",##
           cl.length = 6,
           #
           # addgrid.col = 'white',
           method = 'color',
           #p
           p.mat=ptest,
           insig='label_sig',
           sig.level = c(0.001,0.01,0.05),
           pch.cex = 1.2,
           #
           is.corr = FALSE,
           diag = TRUE,
           #
           mar = c(0,0,0,2),
           xpd = T, 
           addgrid.col = "black",
           # rect.col= "red",
           rect.lwd = 20,
           col.lim = c(-0.5,0.2),
           #type = "lower"
           #cl.offset = 0.2
  )
  
  r_sub = r[1:5, , drop = FALSE]
  results = data.frame(
    Row = rep(colnames(r_sub), each = nrow(r_sub)),  # Repeat row names for each column
    Column = rep(rownames(r_sub), times = ncol(r_sub)),  # Repeat column names for each row
    R_value = as.vector(r_sub),  # Flatten the matrix to a vector of correlation values
    Subtype = rep(subtype, length(rownames(r_sub)) * length(colnames(r_sub)))  # Add the subtype to each row
  )
  all_results[[subtype]] <- results
  
  
}
dev.off()
# ============================================================# ============================================================# ============================================================####hotplot

final_results <- do.call(rbind, all_results)
colnames(final_results)=c('volume','cog','r','subtype')
final_results$absr=abs(final_results$r)

thalamus_results <- subset(final_results, volume == "Thalamus")

theme_niwot <- function(){
  theme_classic()+
    theme(
      text = element_text(family = "sans"),
      axis.text = element_text(size = 14,color="black"), 
      axis.title = element_text(size = 14, color="black"),
      axis.title.x = element_text(margin = margin(t = 5)),
      axis.title.y= element_text(margin = margin(r = 10)),
      axis.line.x = element_line(color="black"), 
      axis.line.y = element_line(color="black"),
      axis.text.x = element_text(size = 14),
      panel.border = element_blank(),
      panel.grid.major.x = element_blank(),                                          
      panel.grid.minor.x = element_blank(),
      panel.grid.minor.y = element_blank(),
      panel.grid.major.y = element_blank(),  
      # plot.margin = unit(c(0.1, 0.1, 0.1, 0.1), units = , "cm"),#c(0.5, 0.5, 0.5, 0.5)
      plot.title = element_text(size = 14, vjust = 0, hjust = 0.5),
      # legend.key.size = unit(2, "cm"),
      legend.text = element_text(size=16,family = "sans",color="black"),
      legend.title = element_text(size=16,family = "sans",face = "bold",color="black"),
    )
}

my_comparisons <- list(c("1", "2"), c("1", "3"),c("2", "3"),c("1", "0"), c("0", "3"),c("2", "0"))

pp=list()
i=0
for (volume in unique(final_results$volume)) {
  rdata=final_results[final_results$volume == volume, ]
  i=i+1
  pp[[i]]=ggplot(rdata, aes(x=subtype, y=absr,color=subtype)) +
    geom_boxplot(aes(fill=subtype),alpha=0.1)+
    geom_jitter(width = 0.1, size = 3, alpha = 0.6, shape=19)+
    ggtitle(volume)+
    theme_niwot()+
    stat_compare_means(method = "kruskal.test",
                       #label = "p.signif",
                       label.x = 0.8, 
                       #label.y = 0.5,
                       show.legend = F)+
    stat_compare_means(comparisons=my_comparisons,
                       method="wilcox.test",
                       label="p.signif"
    )
}
ggarrange(
  plotlist = pp,        # 
  ncol = 3,            # 4
  nrow = 3,            # 4
  align = "hv",        # 
  common.legend = TRUE, #  TRUE FALSE
  legend = "bottom"     # "top", "bottom", "left", "right", "none"
)


# ============================================================###
datap1=final_results %>%
  filter(volume == "Entorhinal" & subtype %in% c(0, 1, "cn"))

datap2=final_results %>%
  filter(volume == "Thalamus" & subtype %in% c(0, 2, "cn"))

datap3=final_results %>%
  filter(volume == "Parietal" & subtype %in% c(0, 3, "cn"))


p1=ggplot(datap1, aes(x=subtype, y=absr,color=subtype)) +
  geom_boxplot(aes(fill=subtype),alpha=0.1,width = 0.5,outlier.shape = NA)+
  geom_jitter(width = 0.1, size = 3, alpha = 0.6, shape=19)+
  ggtitle('Entorhinal')+labs(x="",y="Absolute r coefficient")+
  theme_niwot()+
  stat_compare_means(method = "kruskal.test",
                     #label = "p.signif",
                     label.x = 1,
                     size=4,
                     label.y = 0.62,
                     show.legend = F)+
  scale_color_manual(values = c("lightgrey", "#7e99f4", "grey"))+
  scale_fill_manual(values = c("lightgrey", "#7e99f4", "grey"))+
  theme(legend.position = "none")+
  scale_x_discrete(labels = c("0" = "S0", "1" = "S1", "cn" = "CN"))+coord_cartesian(ylim = c(0, 0.65))


p2=ggplot(datap2, aes(x=subtype, y=absr,color=subtype)) +
  geom_boxplot(aes(fill=subtype),alpha=0.1,width = 0.5,outlier.shape = NA)+
  geom_jitter(width = 0.1, size = 3, alpha = 0.6, shape=19)+
  ggtitle('Thalamus')+labs(x="",y="Absolute r coefficient")+
  theme_niwot()+
  stat_compare_means(method = "kruskal.test",
                     #label = "p.signif",
                     label.x = 1,
                     size=4,
                     label.y = 0.62,
                     show.legend = F)+
  scale_color_manual(values = c("lightgrey", "#7ab656", "grey"))+
  scale_fill_manual(values = c("lightgrey", "#7ab656", "grey"))+
  theme(legend.position = "none")+
  scale_x_discrete(labels = c("0" = "S0", "2" = "S2", "cn" = "CN"))+coord_cartesian(ylim = c(0, 0.65))

p3=ggplot(datap3, aes(x=subtype, y=absr,color=subtype)) +
  geom_boxplot(aes(fill=subtype),alpha=0.1,width = 0.5,outlier.shape = NA)+
  geom_jitter(width = 0.1, size = 3, alpha = 0.6, shape=19)+
  ggtitle('Parietal')+labs(x="",y="Absolute r coefficient")+
  theme_niwot()+
  stat_compare_means(method = "kruskal.test",
                     #label = "p.signif",
                     label.x = 1,
                     size=4,
                     label.y = 0.62,
                     show.legend = F)+
  scale_color_manual(values = c("lightgrey", "#cc7c71", "grey"))+
  scale_fill_manual(values = c("lightgrey", "#cc7c71", "grey"))+
  theme(legend.position = "none")+
  scale_x_discrete(labels = c("0" = "S0", "3" = "S3", "cn" = "CN"))+coord_cartesian(ylim = c(0, 0.65))


p1=p1+
  ggpubr::geom_signif(xmin=1, xmax=2, annotations="**", y_position=0.49,tip_length = 0.03,textsize = 4, vjust = 0.6,size = 0.4,color='black')+
  ggpubr::geom_signif(xmin=2, xmax=3, annotations="**", y_position=0.53,tip_length = 0.03,textsize = 4, vjust = 0.6,size = 0.4,color='black')+
  ggpubr::geom_signif(xmin=1, xmax=3, annotations="*", y_position=0.57,tip_length = 0.03,textsize = 4, vjust = 0.6,size = 0.4,color='black')

p3=p3+ ggpubr::geom_signif(xmin=1, xmax=2, annotations="**", y_position=0.4,tip_length = 0.05,textsize = 4, vjust = 0.6,size = 0.4,color='black')+
  ggpubr::geom_signif(xmin=2, xmax=3, annotations="**", y_position=0.45,tip_length = 0.05,textsize = 4, vjust = 0.6,size = 0.4,color='black')


png("figurett1.png", width = 5, height = 5,units = "in",res = 1000)
p1
dev.off()

png("figurett2.png", width = 5, height = 5,units = "in",res = 1000)
p2
dev.off()
png("figurett3.png", width = 5, height = 5,units = "in",res = 1000)
p3
dev.off()



pdf("figurett.pdf", width = 10, height = 4)
ggarrange(p1,p2,p3,
          ncol = 3,            # 4
          nrow = 1,            # 4
          align = "hv"       # 
          #common.legend = TRUE, #  TRUE FALSE
          #legend = "bottom"     # "top", "bottom", "left", "right", "none"
)
dev.off()
# ============================================================# ============================================================# ============================================================# ============================================================#



