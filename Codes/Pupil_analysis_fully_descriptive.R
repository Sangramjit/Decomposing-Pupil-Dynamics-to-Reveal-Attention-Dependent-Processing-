############## List of Features Column Name ##############
# Constriction_Onset_ms,
# Max_Data,
# Min_Value,
# Min_Data_Latency_ms,
# Constriction_Rate,
# Dilation_Slope,
# RT
###############################################



library(lme4)
library(lmerTest)
library(emmeans)
library(dplyr)
library(readxl)
library(car)

emmeans::emm_options(
  lmerTest.limit = 0,
  pbkrtest.limit = 0
)



DV <- "Dilation_Slope"
data_path <- "E:/Research/Paper_Writing/Emotional_Face_Pupil/Data/Master_Pupil_Features.xlsx"



format_p <- function(p) {
  if (is.na(p)) return("NA")
  if (p < .001) "< .001" else sprintf("= %.3f", p)
}

apa_anova <- function(anova_obj, effect) {
  row <- anova_obj[effect, ]
  cat(sprintf("%s: χ²(%d) = %.2f, p %s\n",
              effect,
              row$Df,
              round(row$Chisq, 2),
              format_p(row$`Pr(>Chisq)`)))
}

apa_pairs <- function(pairs_df, title) {
  cat("\n", title, "\n", sep = "")
  
  for (i in 1:nrow(pairs_df)) {
    r <- pairs_df[i, ]
    
    stat_value <- if ("z.ratio" %in% names(pairs_df)) {
      as.numeric(r$z.ratio)
    } else {
      as.numeric(r$t.ratio)
    }
    
    pval <- format_p(as.numeric(r$p.value))
    
    cat(sprintf("%s: z = %.2f, p %s\n",
                r$contrast,
                stat_value,
                pval))
  }
}



df <- read_excel(data_path) %>%
  rename_with(~ trimws(.)) %>% 
  mutate(
    Participant = factor(Participant),
    Emotion = factor(Emotion, levels = c("Happy","Angry","Neutral")),
    Experiment = factor(Experiment, levels = c("Main","Control"))
  )


df <- df %>%
  mutate(
    Group = case_when(
      Experiment == "Control" ~ "Control",
      Experiment == "Main" & Emotion == "Happy" ~ "Happy_Main",
      Experiment == "Main" & Emotion == "Angry" ~ "Angry_Main",
      Experiment == "Main" & Emotion == "Neutral" ~ "Neutral_Main"
    )
  )

df$Group <- factor(df$Group,
                   levels = c("Control", "Happy_Main", "Angry_Main", "Neutral_Main"))



cat("\n===== MODEL =====\n")

model_global <- lmer(
  as.formula(paste(DV, "~ Emotion * Experiment + (1|Participant)")),
  data = df,
  REML = FALSE
)

anova_global <- Anova(model_global, type = 3)

apa_anova(anova_global, "Emotion")
apa_anova(anova_global, "Experiment")
apa_anova(anova_global, "Emotion:Experiment")



cat("\n===== MAIN EXPERIMENT =====\n")

df_main <- filter(df, Experiment == "Main")

model_main <- lmer(
  as.formula(paste(DV, "~ Emotion + (1|Participant)")),
  data = df_main
)

anova_main <- Anova(model_main, type = 3)
apa_anova(anova_main, "Emotion")

emm_main <- emmeans(model_main, ~ Emotion)
pairs_main <- as.data.frame(pairs(emm_main))

apa_pairs(pairs_main, "Main Pairwise")



cat("\n===== CONTROL EXPERIMENT =====\n")

df_control <- filter(df, Experiment == "Control")

model_control <- lmer(
  as.formula(paste(DV, "~ Emotion + (1|Participant)")),
  data = df_control
)

anova_control <- Anova(model_control, type = 3)
apa_anova(anova_control, "Emotion")

emm_control <- emmeans(model_control, ~ Emotion)
pairs_control <- as.data.frame(pairs(emm_control))

apa_pairs(pairs_control, "Control Pairwise")



cat("\n===== TASK EFFECT =====\n")

model_task <- lmer(
  as.formula(paste(DV, "~ Experiment + (1|Participant)")),
  data = df
)

anova_task <- Anova(model_task, type = 3)
apa_anova(anova_task, "Experiment")

emm_task <- emmeans(model_task, ~ Experiment)
pairs_task <- as.data.frame(pairs(emm_task))

apa_pairs(pairs_task, "Task Pairwise")



cat("\n===== INTERACTION TEST =====\n")

model_no_int <- lmer(
  as.formula(paste(DV, "~ Emotion + Experiment + (1|Participant)")),
  data = df
)

lrt <- anova(model_global, model_no_int)

cat(sprintf("Emotion × Experiment: χ²(%d)=%.2f, p %s\n",
            lrt$Df[2],
            lrt$Chisq[2],
            format_p(lrt$`Pr(>Chisq)`[2])))




p_int <- lrt$`Pr(>Chisq)`[2]

if (!is.na(p_int) && p_int < 0.05) {
  
  cat("\n===== INTERACTION POSTHOC =====\n")
  

  emm_inter <- emmeans(model_global, ~ Emotion | Experiment)
  

  pairs_inter <- as.data.frame(pairs(emm_inter))
  
  apa_pairs(pairs_inter, "Emotion within each Experiment")
  
  

  emm_inter2 <- emmeans(model_global, ~ Experiment | Emotion)
  
  pairs_inter2 <- as.data.frame(pairs(emm_inter2))
  
  apa_pairs(pairs_inter2, "Experiment within each Emotion")
}



cat("\n===== CONTROL (COMBINED) vs MAIN EMOTIONS =====\n")

model_group <- lmer(
  as.formula(paste(DV, "~ Group + (1|Participant)")),
  data = df
)

anova_group <- Anova(model_group, type = 3)
apa_anova(anova_group, "Group")


emm_group <- emmeans(model_group, ~ Group)


contrast_list <- list(
  "Control vs Happy"   = c(-1, 1, 0, 0),
  "Control vs Angry"   = c(-1, 0, 1, 0),
  "Control vs Neutral" = c(-1, 0, 0, 1)
)

pairs_group <- as.data.frame(
  contrast(emm_group, method = contrast_list)
)

apa_pairs(pairs_group, "Control vs Main Emotions")





compute_global_mean_sem <- function(data, dv) {
  
  data %>%
    summarise(
      N = n(),
      Mean = mean(.data[[dv]], na.rm = TRUE),
      SD = sd(.data[[dv]], na.rm = TRUE),
      SEM = SD / sqrt(N)
    )
}



FEATURE <- DV   




cat("\n===== DESCRIPTIVES =====\n")

global_stats <- compute_global_mean_sem(df, FEATURE)

print(global_stats)
