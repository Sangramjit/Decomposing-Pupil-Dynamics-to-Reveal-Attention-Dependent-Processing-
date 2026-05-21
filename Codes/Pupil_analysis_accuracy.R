library(lme4)
library(lmerTest)
library(emmeans)
library(readr)
library(dplyr)
library(car)

# Read data
df <- read_csv("C:/Users/sangr/Downloads/Master_Accuracy_Trials.csv")

df <- df %>%
  mutate(
    Participant = factor(Participant),
    Emotion     = factor(Emotion, levels = c("Happy", "Angry", "Neutral")),
    Experiment  = factor(Experiment, levels = c("Main", "Control")),
    Correct     = as.numeric(Correct)
  )

# Fit GLMM
m1 <- glmer(
  Correct ~ Emotion * Experiment + (1 | Participant),
  family  = binomial,
  data    = df,
  control = glmerControl(optimizer = "bobyqa", optCtrl = list(maxfun = 1e5))
)

summary(m1)


anova_res <- Anova(m1, type = "II")


format_p <- function(p) {
  if (is.null(p) || length(p) == 0 || is.na(p)) return("= NA")
  if (p < .001) return("< .001")
  paste0("= ", sprintf("%.3f", p))
}

cat("\n====================================================\n")
cat("OMNIBUS EFFECTS")
cat("====================================================\n")

for (effect in rownames(anova_res)) {
  
  chi2 <- anova_res[effect, "Chisq"]
  df1  <- anova_res[effect, "Df"]
  pval <- anova_res[effect, "Pr(>Chisq)"]
  
  if (is.na(chi2) || is.na(pval)) next
  
  cat(sprintf("%s: χ²(%d) = %.2f, p %s\n",
              effect, as.integer(df1), chi2, format_p(pval)))
}

# -----------------------------
# EMMs
# -----------------------------
emm_cells <- emmeans(m1, ~ Emotion * Experiment, type = "response")

cat("\n====================================================\n")
cat("ESTIMATED MARGINAL MEANS\n")
cat("====================================================\n")
print(summary(emm_cells))


int_p <- anova_res["Emotion:Experiment", "Pr(>Chisq)"]

if (!is.na(int_p) && int_p < .05) {
  
  cat("\n====================================================\n")
  cat("INTERACTION FOLLOW-UP ANALYSIS\n")
  cat("====================================================\n")
  

  cat("\nEmotion effects within each Experiment:\n")
  
  emm_emo <- emmeans(m1, ~ Emotion | Experiment)
  pairs_emo <- summary(pairs(emm_emo, adjust = "holm"))
  print(pairs_emo)
  
 
  cat("\n====================================================\n")
  cat("EXPERIMENT EFFECT WITHIN EACH EMOTION\n")
  cat("====================================================\n")
  
  emm_exp <- emmeans(m1, ~ Experiment | Emotion)
  pairs_exp <- summary(pairs(emm_exp, adjust = "holm"))
  
  print(pairs_exp)

  
  for (i in 1:nrow(pairs_exp)) {
    
    emotion <- pairs_exp$Emotion[i]
    contrast <- pairs_exp$contrast[i]
    zval <- pairs_exp$z.ratio[i]
    pval <- pairs_exp$p.value[i]
    
    cat(sprintf(
      "%s: %s (z = %.2f, p %s)\n",
      emotion, contrast, zval, format_p(pval)
    ))
  }
}


desc <- df %>%
  group_by(Emotion, Experiment) %>%
  summarise(Mean = mean(Correct) * 100, .groups = "drop")

cat("\n====================================================\n")
cat("STATISTICS\n")
cat("====================================================\n")
print(desc)