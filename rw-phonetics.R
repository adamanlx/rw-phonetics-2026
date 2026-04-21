library(tidyverse)
library(factoextra)
library(lmerTest)
library(stringi)
library(patchwork)

df <- read.csv("data.csv", header=T) %>%
  setNames(c('CLIP', 'STIMULUS', 'STIMULUS_CODE', 'START', 'END', 'ON_F0_AUTO', 'OFF_F0_AUTO', 'ON_F0_MANUAL', 'OFF_F0_MANUAL', 'ON_F0', 'OFF_F0', 'H1', 'H2')) %>%
  mutate(PARTICIPANT = gsub('-[0-9]*', '', CLIP)) %>%
  mutate(ITEM = stri_sub(STIMULUS_CODE, -2, -2)) %>%
  mutate(CONDITION = stri_sub(STIMULUS_CODE, -1, -1)) %>%
  mutate(EXPERIMENT = stri_sub(STIMULUS_CODE, 1, 1)) %>%
  mutate(DURATION = END - START) %>%
  mutate(F0_DELTA = OFF_F0 - ON_F0) %>%
  mutate(PHONATION = H2 - H1)

results <- df %>%
  group_by(EXPERIMENT, CONDITION) %>%
  summarize(
    MEAN_DURATION = round(mean(DURATION), 3) * 1000,
    SD_DURATION = round(sd(DURATION), 5) * 1000,
    MEAN_F0_DELTA = round(mean(F0_DELTA), 0),
    SD_F0_DELTA = round(sd(F0_DELTA), 2),
    MEAN_PHONATION = round(mean(PHONATION), 3),
    SD_PHONATION = round(sd(PHONATION), 3))

summary(
  lmer(
    F0_DELTA ~ CONDITION + (1 | PARTICIPANT) + (1 | ITEM),
    data = df %>% filter(EXPERIMENT == "A", ITEM != 2) %>%
      mutate(IS_HIGH = ifelse(ITEM %in% c(3, 4, 5), TRUE, FALSE)) %>%
      mutate(IS_VOICELESS = ifelse(ITEM %in% c(1, 5), TRUE, FALSE))
  )
)

summary(
  lmer(
    DURATION ~ CONDITION + (1 | PARTICIPANT) + (1 | ITEM),
    data = df %>% filter(EXPERIMENT == "A", ITEM != 2) %>%
      mutate(IS_HIGH = ifelse(ITEM %in% c(3, 4, 5), TRUE, FALSE)) %>%
      mutate(IS_VOICELESS = ifelse(ITEM %in% c(1, 5), TRUE, FALSE))
  )
)

summary(
  lmer(
   DURATION ~ relevel(as_factor(CONDITION), ref="b") + (1 | PARTICIPANT) + (1 | ITEM),
    data = df %>% filter(EXPERIMENT == "B") %>%
      mutate(IS_HIGH = ifelse(ITEM %in% c(1, 2, 3, 4), TRUE, FALSE)) %>%
      mutate(IS_VOICELESS = ifelse(ITEM %in% c(1, 4), TRUE, FALSE))
  )
)

summary(
  lmer(
    DURATION ~ CONDITION + (1 | PARTICIPANT) + (1 | ITEM),
    data = df %>% filter(EXPERIMENT == "C")
  )
)

(df %>%
  filter(!(EXPERIMENT == "A" & ITEM == "2")) %>%
  mutate(DURATION = DURATION * 1000) %>%
  mutate(CONDITION = case_when(
    EXPERIMENT == "A" & CONDITION == 'a' ~ "3",
    EXPERIMENT == "A" & CONDITION == 'b' ~ "2",
    EXPERIMENT == "B" & CONDITION == 'a' ~ "5",
    EXPERIMENT == "B" & CONDITION == 'b' ~ "3",
    EXPERIMENT == "B" & CONDITION == 'c' ~ "2",
    EXPERIMENT == "C" & CONDITION == 'a' ~ "3",
    EXPERIMENT == "C" & CONDITION == 'd' ~ "2",
  )) %>%
  ggplot(aes(CONDITION, DURATION))+geom_boxplot()+
  facet_grid(~ EXPERIMENT, scales="free_x",
             labeller=labeller(EXPERIMENT = c(
               "A" = "Two-way contrast",
               "B" = "Three-way-contrast",
               "C" = "Control"
             )))+
  xlab("Number of underlying morae")+ylab("Duration (ms)")) /
(df %>%
  filter(!(EXPERIMENT == "A" & ITEM == "2")) %>%
  mutate(CONDITION = case_when(
    EXPERIMENT == "A" & CONDITION == 'a' ~ "3",
    EXPERIMENT == "A" & CONDITION == 'b' ~ "2",
    EXPERIMENT == "B" & CONDITION == 'a' ~ "5",
    EXPERIMENT == "B" & CONDITION == 'b' ~ "3",
    EXPERIMENT == "B" & CONDITION == 'c' ~ "2",
    EXPERIMENT == "C" & CONDITION == 'a' ~ "3",
    EXPERIMENT == "C" & CONDITION == 'd' ~ "2",
  )) %>%
  ggplot(aes(CONDITION, F0_DELTA))+geom_boxplot()+
  facet_grid(~ EXPERIMENT, scales="free_x",
             labeller=labeller(EXPERIMENT = c(
               "A" = "Two-way contrast",
               "B" = "Three-way-contrast",
               "C" = "Control"
             )))+
  xlab("Number of underlying morae")+ylab("ΔF0 (Hz)")) +
plot_layout(axes = "collect")

per_participant_results <- df %>%
  mutate(CONDITION = ifelse(CONDITION == 'c', 'b', CONDITION)) %>%
  group_by(PARTICIPANT, EXPERIMENT, CONDITION) %>%
  summarize(
    MEAN_DURATION = mean(DURATION),
    MEAN_F0_DELTA = mean(F0_DELTA)) %>%
  mutate(EXPCOND = paste(EXPERIMENT, CONDITION, sep="")) %>%
  ungroup() %>%
  select(-EXPERIMENT, -CONDITION) %>%
  pivot_wider(names_from=EXPCOND, values_from = c(MEAN_DURATION, MEAN_F0_DELTA, MEAN_PHONATION)) %>%
  mutate(F0_2way = round(MEAN_F0_DELTA_Aa - MEAN_F0_DELTA_Ab), 0) %>%
  mutate(DURATION_3way = round((MEAN_DURATION_Ba - MEAN_DURATION_Bb) * 1000), 0) %>%
  mutate(F0_3way = round(MEAN_F0_DELTA_Ba - MEAN_F0_DELTA_Bb), 0) %>%
  select(PARTICIPANT, F0_2way, DURATION_3way, F0_3way, PHONATION_3way)
