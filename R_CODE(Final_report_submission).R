## CSS5240 Data Visualization for Social Science, AY2025/26, Semester I
## Final-term report
## Xixi Yang 225030236
## 2025 Dec 10

#First part: Heatmap of EFA 

library(lavaan)
library(dplyr)
library(psych)
library(reshape2)
library(tidyverse)
library(MplusAutomation)
library(tidyr)
library(ggpubr)


setwd("C:/")
items_EFA=read.csv("C:/Users/HW/Desktop/data visualization/final_report/osfstorage-archive/Data/questionnaires.csv")
attention=read.csv("C:/Users/HW/Desktop/data visualization/final_report/osfstorage-archive/Data/attention.csv")

#preprocess questionnaire data
temp=data.frame(subj=items_EFA$subj)
temp<-left_join(temp,attention)

items_EFA_1 = items_EFA[!(temp$LSHS_attention>3|temp$OCIR_attention>2|temp$ASRS_attention>3|temp$TDS_attention>2|temp$FTD_attention<2),]
items_EFA_1 = items_EFA_1[,!grepl("hoarding",colnames(items_EFA_1),fixed=T)]
items_EFA_1 = items_EFA_1[,!grepl("LSHS.11",colnames(items_EFA_1),fixed=T)]
items_EFA_1 = items_EFA_1[,!grepl("LSHS.10",colnames(items_EFA_1),fixed=T)]
colnames(items_EFA_1)=sub("quantised.","", colnames(items_EFA_1))

items_fuben <- items_EFA_1
items_fuben[, grepl("OCIR", colnames(items_fuben))] <- items_fuben[, grepl("OCIR", colnames(items_fuben))] + 1
items_fuben[, grepl("DASS", colnames(items_fuben))] <- items_fuben[, grepl("DASS", colnames(items_fuben))] + 1
items_fuben[, grepl("ASRS", colnames(items_fuben))] <- items_fuben[, grepl("ASRS", colnames(items_fuben))] + 1
items_fuben = subset(items_fuben,select = -c(subj))
head(items_fuben)

nms=colnames(items_fuben)

mplus_results <- readModels(target ="C:/Users/HW/Desktop/data visualization/final_report/osfstorage-archive/Data/Processed/esem2.out" )
loadings_1_results <- data.frame(mplus_results$parameters$stdyx.standardized)
fcor <- loadings_1_results[grepl("WITH",loadings_1_results$paramHeader,fixed = T),]
loadings_1_results <- loadings_1_results[grepl("BY",loadings_1_results$paramHeader,fixed = T),]
loadings_1_results <- loadings_1_results[!grepl("SIM",loadings_1_results$paramHeader,fixed = T),]
head(loadings_1_results)


is.na(loadings_1_results)
loadings_1_results <- na.omit(loadings_1_results)
names(loadings_1_results)
loadings_1_results <- loadings_1_results %>%
  rename(variable=paramHeader)

mapping <- c(
  "F1.BY" = "OCD",
  "F2.BY" = "Magical thinking",
  "F3.BY" = "Social anxiety",
  "F4.BY" = "Eccentricity",
  "F5.BY" = "ADHD",
  "F6.BY" = "Suspiciousness",
  "F7.BY" = "Disorganized speech",
  "F8.BY" = "Negative affect",
  "F9.BY" = "Reduced speech",
  "F10.BY" = "Hypomania",
  "F11.BY" = "Hallucinatory-like"
)
loadings_1_results$varible1 <- mapping[loadings_1_results$variable]
head(loadings_1_results)
unique(loadings_1_results$variable)
unique(loadings_1_results$varible1)
head(loadings_1_results)

sum_fac <- loadings_1_results %>%
  group_by(varible1)%>%
  summarize(sum_sq =sum(est^2,na.rm = TRUE))
head(sum_fac)

loadings_1_results$varible1 <- factor(
  loadings_1_results$varible1,
  levels = sum_fac$varible1[order(sum_fac$sum_sq, decreasing = TRUE)]
)

loadings_1_results$var_new<- rep(nms,length(unique(loadings_1_results$varible1)))
head(loadings_1_results$var_new)

loadings_1_results$var_new=sub(".","_",loadings_1_results$var_new,fixed=T)
loadings_1_results$var_new=sub(".","(",loadings_1_results$var_new,fixed=T)
loadings_1_results$var_new=sub(".",")",loadings_1_results$var_new,fixed=T)
head(loadings_1_results$var_new)
head(loadings_1_results)

df_mapping <- data.frame(
  prefix =c("OCIR","OCIR","OCIR","OCIR","OCIR",
            "SPQ","SPQ","SPQ","SPQ","SPQ","SPQ","SPQ","SPQ","SPQ",
            "ASRS","ASRS","DASS","DASS","FTDS","FTDS","FTDS",
            "LSHS","LSHS","IDAS","IDAS"),
  subcode = c("checking","ordering","neutralizing","washing","obsessing",
              "socialAnx","eccentric","magical","oddSpeech","uPercept","suspicious",
              "distancing","reference","constrictedAff","hyper","inAttention","depression",
              "anxiety","ALOG","OS","WMD","vivid","halluc","euphoria","mania"),
  label = c("Checking","Ordering","Neutralizing","Washing","Obsessing",
            "Social anxiety","Eccentric behavior","Magical thinking","Odd speech","Unusual perceptions","Suspiciousness",
            "No close friends","Ideas of reference","Constricted affect","Hyperactivity","Inattention","Depression",
            "Anxiety","Reduced speech","Odd-speech","WM deficit","Vivid thoughts","Hallucinations","Euphoria","Mania")
)

head(df_mapping)
table(df_mapping)


loadings_1_results_num <- loadings_1_results %>%
  tidyr::extract(
    col = var_new,
    into = c("prefix","number","subcode"),
    regex = "([A-Z]+)_([0-9]+)\\(([^)]+)\\)"
    
  )%>%
  mutate(
    subcode = as.character(subcode) 
  )

head(loadings_1_results_num)

loadings_1_results_num <- loadings_1_results_num %>%
  left_join(df_mapping,by = c("prefix","subcode"))
head(loadings_1_results_num)


ranking <- loadings_1_results_num %>%
  group_by(varible1)%>%
  summarise(total_sq = sum(est^2))
head(ranking)

loadings_1_results_num <- loadings_1_results_num %>%
  mutate(
    variable1a = factor(varible1,
                        levels = ranking$varible1[order(ranking$total_sq, decreasing = TRUE)]
    )
  )

head(loadings_1_results_num)

library(ggplot2)
plot_data <- loadings_1_results_num
questionnaire_order <- c("SPQ", "OCIR",  "FTDS", "LSHS", "IDAS", "DASS", "ASRS")
head(plot_data)

plot_data <- plot_data %>%
  filter(prefix %in% questionnaire_order) %>%
  mutate(prefix = factor(prefix, levels = questionnaire_order))

plot_data <- plot_data %>%
  arrange(prefix, number) %>% 
  mutate(label = factor(label, levels = unique(label)))

p <- ggplot(subset(plot_data, abs(est) > 0), 
            aes(x = variable1a, y = label, fill = est)) + 
  geom_tile(color = "black", size = 0.2)+
  scale_fill_gradient2(low = "blue", mid = "white", high = "red", 
                       midpoint = 0, limits = c(-0.5, 1), 
                       name = "Standardized loading") +
  facet_grid(prefix ~ ., switch = "y", scales = "free_y", space = "free_y") +
  theme_classic()+ 
  xlab("Latent factors")+
  ylab(NULL) +
  theme(
    plot.caption = element_text(face = "bold",size = 10,hjust = 1),
    strip.placement = "outside",      
    strip.background = element_rect(fill = "grey90", color = "white"), 
    strip.text.y.left = element_text(angle = 0, size = 12), 
    axis.text.y = element_text(size = 10, color = "black",hjust = 1),
    axis.text.x = element_text(size = 10, angle = 45, hjust = 1, color = "black"),
    axis.title.x = element_text(hjust = 0.5,face  = "bold"),
    panel.spacing = unit(0.1, "lines"), 
    legend.position = "top",
    legend.key.width = unit(1, "cm"),
    legend.key.height = unit(1, "cm"),
    legend.text = element_text(size = 10),
  )+
  labs(
    caption = "\n\nFigure 1: Dimensions of self-reported psychopathology\n\nData from  participants’ narratives and data from the color association task,\n\n can be found at https://osf.io/58k7y/." 
    )
print(p)
  
cbPalette <- c(
  "#E69F0050", # SPQ
  "#56B4E950", # OCIR
  "#009E7350", # LSHS
  "#F0E44250", # IDAS
  "#0072B250", # FTDS
  "#D55E0050", # DASS
  "#CC79A750"  # ASRS
)


g_plot <- ggplotGrob(p)
strip_indices <- grep("strip-l", g_plot$layout$name)

if(length(strip_indices) <= length(cbPalette)) {
  
  for(i in 1:length(strip_indices)) {
    idx <- strip_indices[i]
    strip_grob <- g_plot$grobs[[idx]]
    g_plot$grobs[[idx]]$grobs[[1]]$children[[1]]$gp$fill <- cbPalette[i]
  }
} 

grid::grid.newpage()
grid::grid.draw(g_plot)

ggsave("efa_results_final.jpeg", plot = g_plot, width = 13, height = 18, dpi = 300)

dev.off()


#Plot2: The relationship between Eccentricity fatcor and Narrative typicality
narrativeTypicality <- read.csv("C:/Users/HW/Desktop/data visualization/final_report/osfstorage-archive/Data/Processed/narrativeTypicality.csv")
Factorscore <-  read.csv("C:/Users/HW/Desktop/data visualization/final_report/osfstorage-archive/Data/Processed/factorScores.csv")

matched_data <- narrativeTypicality %>%
  left_join(Factorscore, by = "subj")
dim(matched_data)
head(matched_data)

#Delete NA 
matched_data <- matched_data %>%
  filter(!is.na(simBoth), !is.na(Eccentric))

cor_test <- cor.test(matched_data$simBoth, matched_data$Eccentric)
r_partial <- cor_test$estimate
p_partial <- cor_test$p.value
print(r_partial)
print(p_partial)


par(mar = c(10, 4, 2, 2), cex = 1.2)
plot(matched_data$simBoth, matched_data$Eccentric, 
     las = 1,
     xlim = c(-3,4),
     ylim = c(-6,4),
     ylab = "Narrative typicality",
     xlab = "Eccentricity fatcor",
     type = "p",
     main = "Eccentricity factor and Narrative typicality",
     cex.main = 1,
     col = "black",
     pch = 16, cex = 0.6,
     font.lab =2) 

mtext("Figure 2: Correlations between higher self-reported eccentricity and atypical narratives\nData from  participants’ narratives and data from the color association task, \ncan be found at https://osf.io/58k7y/.",
      side = 1,
      line = 7,
      adj = 1,
      cex = 1,
      font =2)

lm_fit <- lm(simBoth ~ Eccentric, data = matched_data)
abline(lm_fit, col="turquoise3",lwd = 2)
summary(lm_fit)

x_area <- seq(-4,5,length.out =200)
predict_lmfit <- predict(lm_fit,
          newdata = data.frame(Eccentric = x_area),
          interval = "confidence")


polygon(x = c(x_area, rev(x_area)),
        y = c(predict_lmfit[,"lwr"], rev(predict_lmfit[,"upr"])),
        col = adjustcolor("dodgerblue", alpha.f = 0.3),
        border = NA)

legend("topright",
       legend =  c("R = -0.17, p < 0.001"),
       text.font = 2,
       bty = "n",
       cex = 0.8,
       )

legend("bottomright", 
       legend = c("LM Fit", "95% CI"), lty = c(1, NA),
       lwd = c(3, NA), col = c("turquoise3", adjustcolor("dodgerblue", alpha.f = 0.5)),
       pch = c(NA, 15),
       pt.cex = c(NA, 2),
       bty = "n",
       text.font = 1,
       cex = 0.6)
graphics.off()

#Plot3:The relationship between Reduced Speech Factor and Narrative typicality
head(matched_data)

plot3 = ggplot(matched_data,aes(NegFTD,simBoth))+
  geom_point(size = 0.6)+
  geom_smooth(
    aes(color = "LM Fit"),
    method = "lm",
    se = FALSE,
    )+
  geom_smooth(
    aes(fill = "95% CI"),
    method = "lm",
    se = TRUE,
    color = NA
  )+
  scale_color_manual(name = "",values = c("LM Fit"="turquoise3"))+
  scale_fill_manual(name="",values = c("95% CI"=adjustcolor("dodgerblue"),alpha.f =0.5))+
  guides(color = guide_legend(order = 1),
         fill = guide_legend(order = 2)) +
  labs(
    title = "Reduced Speech Factor and Narrative typicality",
    x = "Reduced Speech Factor",
    y = "Narrative typicality",
    caption = "\n\nFigure 3: Correlations between reduced Speech and atypical narratives\nData from  participants’ narratives and data from the color association task,\n can be found at https://osf.io/58k7y/." 
    )+
  theme_bw()+
  theme_classic()+
  stat_cor(p.accuracy = 0.001,
           size = 5,
           font=1,
           label.x = max(matched_data$NegFTD)*0.4)+
  theme(
    plot.caption = element_text(face = "bold",size = 10,hjust = 1),
    plot.title = element_text(face = "bold",size =12 ,hjust = 0.5),
    axis.title = element_text(face = "bold",size =12),
    axis.text = element_text(face = "bold",size = 12),
    panel.border = element_rect(color = "black", fill = NA, size = 1),
    legend.position = c(0.90,0.1),
    legend.key.height = unit(0.3, "cm"),  
    legend.spacing.y = unit(0, "cm") 
    
  )

print(plot3)
graphics.off()

#Plot4:The relationship between Disorganized Speech Factor and Narrative typicality
plot4 = ggplot(matched_data,aes(PosFTD,simBoth))+
  geom_point(size = 0.6)+
  geom_smooth(
    aes(color = "LM Fit"),
    method = "lm",
    se = FALSE,
  )+
  geom_smooth(
    aes(fill = "95% CI"),
    method = "lm",
    se = TRUE,
    color = NA
  )+
  scale_color_manual(name = "",values = c("LM Fit"="turquoise3"))+
  scale_fill_manual(name="",values = c("95% CI"=adjustcolor("dodgerblue"),alpha.f =0.5))+
  guides(color = guide_legend(order = 1),
         fill = guide_legend(order = 2)) +
  labs(
    title = "Disorganized Speech Factor and Narrative typicality",
    x = "Disorganized Speech Factor",
    y = "Narrative typicality",
    caption = "\n\nFigure 4: Correlations between disorganized Speech and atypical narratives\nData from  participants’ narratives and data from the color association task,\n can be found at https://osf.io/58k7y/." 
  )+
  theme_bw()+
  theme_classic()+
  stat_cor(p.accuracy = 0.001,
           size = 5,
           font=2,
           label.x = max(matched_data$NegFTD)*0.3)+
  theme(
    plot.caption = element_text(face = "bold",size = 10,hjust = 1),
    plot.title = element_text(face = "bold",size =12 ,hjust = 0.5),
    axis.title = element_text(face = "bold",size =12),
    axis.text = element_text(face = "bold",size = 12),
    panel.border = element_rect(color = "black", fill = NA, size = 1),
    legend.position = c(0.90,0.1),
    legend.key.height = unit(0.3, "cm"),  
    legend.spacing.y = unit(0, "cm") 
  )

print(plot4)

















