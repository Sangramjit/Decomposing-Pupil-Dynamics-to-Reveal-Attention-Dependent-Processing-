library(dplyr)
library(readr)
library(ggplot2)
library(tidyr)
library(lme4)
library(lmerTest)
library(emmeans)
library(car)

# ---------------- CONFIG ----------------

MASTER_CSV <- "E:/Research/Paper_Writing/Emotional_Face_Pupil/Data/Master_Pupil_Features.csv"

COL_CONSTR_RATE <- "Constriction_Rate"
COL_MIN         <- "Min_Value"
COL_DIL_RATE    <- "Dilation_Slope"

# ---------------- LOAD ----------------

df <- read_csv(MASTER_CSV, show_col_types = FALSE) %>%
  select(Participant, Emotion, Experiment,
         all_of(c(COL_CONSTR_RATE, COL_MIN, COL_DIL_RATE))) %>%
  drop_na() %>%
  mutate(
    !!COL_CONSTR_RATE := abs(.data[[COL_CONSTR_RATE]])
  )

df$Participant <- factor(df$Participant)
df$Emotion <- factor(df$Emotion, levels = c("Happy", "Angry", "Neutral"))
df$Experiment <- factor(df$Experiment, levels = c("Main", "Control"))



format_p <- function(p){
  if(is.na(p)) return("NA")
  if(p < .001) "< .001" else sprintf("= %.3f", p)
}

report_lmm <- function(anova_obj, effect){
  row <- anova_obj[effect, ]
  cat(sprintf("%s: χ²(%d) = %.2f, p %s\n",
              effect,
              row$Df,
              row$Chisq,
              format_p(row$`Pr(>Chisq)`)))
}



test_global_effects <- function(corr_df){
  
  cat("\n==============================\n")
  cat("GLOBAL EFFECTS\n")
  cat("==============================\n")
  
  model <- lmer(z ~ Emotion * Experiment + (1|Participant), data = corr_df)
  anova_res <- Anova(model, type = 3)
  
  report_lmm(anova_res, "Emotion")
  report_lmm(anova_res, "Experiment")
  report_lmm(anova_res, "Emotion:Experiment")
}



compute_corr <- function(data, x, y){
  if(nrow(data) < 3) return(data.frame(r=NA,p=NA))
  
  test <- cor.test(data[[x]], data[[y]], method = "spearman")
  
  data.frame(r = as.numeric(test$estimate),
             p = test$p.value)
}

get_corr_df <- function(df, x, y){
  df %>%
    group_by(Participant, Emotion, Experiment) %>%
    group_modify(~compute_corr(.x, x, y)) %>%
    ungroup() %>%
    filter(!is.na(r)) %>%
    mutate(
      r = pmin(pmax(r, -0.9999), 0.9999),
      z = atanh(r)
    )
}



report_stats <- function(corr_df, exp_name){
  
  cat("\n==============================\n")
  cat("EXPERIMENT:", exp_name, "\n")
  cat("==============================\n")
  
  df_exp <- corr_df %>% filter(Experiment == exp_name)
  
  summary <- df_exp %>%
    group_by(Emotion) %>%
    summarise(
      n = n(),
      sig_n = sum(p < 0.05),
      mean_z = mean(z),
      sd_z = sd(z),
      .groups="drop"
    ) %>%
    mutate(
      mean_r = tanh(mean_z),
      se = sd_z/sqrt(n)
    )
  
  print(summary)
}



compare_emotion <- function(corr_df, exp_name){
  
  cat("\n==============================\n")
  cat("EMOTION COMPARISON:", exp_name, "\n")
  cat("==============================\n")
  
  df_exp <- corr_df %>% filter(Experiment == exp_name)
  
  model <- lmer(z ~ Emotion + (1|Participant), data = df_exp)
  anova_res <- Anova(model, type = 3)
  
  report_lmm(anova_res, "Emotion")
  
  cat("\nPairwise:\n")
  print(emmeans(model, pairwise ~ Emotion))
}



compare_tasks <- function(corr_df){
  
  cat("\n==============================\n")
  cat("TASK EFFECT\n")
  cat("==============================\n")
  
  model <- lmer(z ~ Experiment + (1|Participant), data = corr_df)
  anova_res <- Anova(model, type = 3)
  
  report_lmm(anova_res, "Experiment")
}



plot_boxed <- function(corr_df, label){
  
  plot_df <- corr_df %>%
    arrange(Experiment, Emotion, r) %>%
    group_by(Experiment, Emotion) %>%
    mutate(idx = row_number()) %>%
    ungroup()
  
  plot_df <- plot_df %>%
    mutate(
      fill_color = case_when(
        p < 0.05 & Emotion=="Happy"   ~ "#0072B2",
        p < 0.05 & Emotion=="Angry"   ~ "#D55E00",
        p < 0.05 & Emotion=="Neutral" ~ "#009E73",
        TRUE ~ "grey75"
      )
    )
  
  summary_df <- plot_df %>%
    group_by(Experiment, Emotion) %>%
    summarise(
      mean_r = mean(r),
      sig_n = sum(p < 0.05),
      n = n(),
      .groups="drop"
    )
  
  p <- ggplot(plot_df, aes(x = idx, y = r)) +
    
    geom_col(aes(fill = fill_color), width = 0.85) +
    scale_fill_identity() +
    
    geom_hline(
      data = summary_df,
      aes(yintercept = mean_r),
      linetype = "dashed",
      linewidth = 1.2
    ) +
    
    geom_text(
      data = summary_df,
      aes(
        x = 1,
        y = 0.95,
        label = paste0("Sig = ", sig_n, "/", n)
      ),
      hjust = 0,
      size = 5
    ) +
    
    facet_grid(Experiment ~ Emotion, scales = "free_x", space = "free_x") +
    
    coord_cartesian(ylim = c(-1, 1)) +
    
    labs(
      title = label,
      x = "Participants",
      y = "Spearman r"
    ) +
    
    theme_classic() +
    theme(
      text = element_text(size = 18),
      strip.text = element_text(size = 14),
      axis.text.x = element_blank(),
      axis.ticks.x = element_blank(),
      panel.border = element_rect(color = "black", fill = NA, linewidth = 1.5),
      plot.title = element_text(hjust = 0.5)
    )
  
  print(p)
}



plot_histograms <- function(corr_df, label){
  
  mean_df <- corr_df %>%
    group_by(Experiment, Emotion) %>%
    summarise(m = mean(r), .groups = "drop")
  
  corr_df <- corr_df %>%
    mutate(sig = ifelse(p < 0.05, "Significant", "Non-significant"))
  
  p <- ggplot(corr_df, aes(x = r)) +
    
    geom_histogram(
      aes(fill = sig),
      bins = 12,
      color = "black",
      alpha = 0.85,
      position = "identity"
    ) +
    
    scale_fill_manual(
      values = c("Significant" = "grey30", "Non-significant" = "grey75")
    ) +
    

    geom_vline(
      data = mean_df,
      aes(xintercept = m),
      linetype = "dashed",
      linewidth = 1.2
    ) +
    

    geom_vline(
      xintercept = 0,
      linetype = "solid",
      linewidth = 1.5
    ) +
    

    geom_text(
      data = mean_df,
      aes(
        x = 0.7,   
        y = Inf,
        label = paste0("r = ", round(m, 2))
      ),
      vjust = 1.5,
      hjust = 1,
      size = 6,
      inherit.aes = FALSE
    ) +
    
    facet_grid(Experiment ~ Emotion) +
    
    scale_x_continuous(limits = c(-1, 1)) +
    
    labs(
      title = paste0(label),
      x = "Spearman r",
      y = "Count"
    ) +
    
    theme_classic() +
    theme(
      text = element_text(size = 18),
      

      axis.text = element_text(size = 20,face = "bold"),
      axis.title = element_text(size = 25,face = "bold"),
      
      strip.background = element_blank(),
      strip.text = element_text(size = 22,face = "bold"),
      

      panel.border = element_rect(color = "black", fill = NA, linewidth = 2.5),
      
      legend.position = "none",
      
      plot.title = element_text(hjust = 0.5, size = 28,face = "bold")
    )
  
  print(p)
  
  ggsave(
    filename = paste0(label, "_HIST.tiff"),
    plot = p,
    width = 20,
    height = 12,
    dpi = 300
  )
}

run_all <- function(df, x, y, label){
  
  cat("\n\n########################################\n")
  cat("ANALYSIS:", label, "\n")
  cat("########################################\n")
  
  corr_df <- get_corr_df(df, x, y)
  

  test_global_effects(corr_df)
  

  report_stats(corr_df, "Main")
  compare_emotion(corr_df, "Main")
  
  report_stats(corr_df, "Control")
  compare_emotion(corr_df, "Control")
  
  compare_tasks(corr_df)
  
  # Plots
  plot_boxed(corr_df, label)
  plot_histograms(corr_df, label)
}



run_all(df, COL_CONSTR_RATE, COL_MIN, "Constriction Rate vs Amplitude")
run_all(df, COL_MIN, COL_DIL_RATE, "Amplitude vs Dilation Rate")
run_all(df, COL_CONSTR_RATE, COL_DIL_RATE, "Constriction Rate vs Dilation Rate")