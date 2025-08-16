# Set Up -----------------------------------------------------------------------

getwd()
setwd()

library(pscl)
library(dplyr)
library(ggplot2)
library(stringr)


# Data Converting --------------------------------------------------------------
# Load data
converted_data <- read.csv("converted_data.csv")

# Round frequency in three call types into integers
converted_data$chirrup_frequency <- round(converted_data$chirrup_frequency)
converted_data$chatter_frequency <- round(converted_data$chatter_frequency)
converted_data$quer_frequency <- round(converted_data$quer_frequency)

# Modelling --------------------------------------------------------------------
# First hypothesis

# To factor the subjects, make the '0none' event as baseline
converted_data$event <- factor(converted_data$event, levels = c("0none", "human", "machine", "predator", "starling"))


# Chatter modelling
f1_new <- formula (chatter_frequency ~ event | event)
chatter_model <- zeroinfl(f1_new, dist = "negbin", link = "logit",
                    data = converted_data)
summary(chatter_model)


# Chirrup modelling
f2_new <- formula (chirrup_frequency ~ event | event)
chirrup_model <- zeroinfl(f2_new, dist = "negbin", link = "logit",
                          data = converted_data)
summary(chirrup_model)


#Quer modelling
f3_new <- formula (quer_frequency ~ event | event)
quer_model <- zeroinfl(f3_new, dist = "negbin", link = "logit",
                    data = converted_data)
summary(quer_model)

# Second hypothesis
# load data for seecond hypothesis
H2_data <- read.csv("H2_data.csv")

# Relevel distance so that "far" is the baseline
H2_data$distance <- relevel(factor(H2_data$distance), ref = "far")
# Relevel movement so that "moving" is the baseline
H2_data$movement <- relevel(factor(H2_data$movement), ref = "moving")


# Chatter modelling
chatter_model_2 <- zeroinfl(chatter_freq ~ movement + distance | movement + distance,
                       data = H2_data, dist = "negbin")
summary(chatter_model_2)


# Chirrup modelling
chirrup_model_2 <- zeroinfl(chirrup_freq ~ movement + distance | distance,
                 data = H2_data, dist = "negbin")
summary(chirrup_model_2)


# Quer modellling
quer_model_2 <- zeroinfl(quer_freq ~ movement + distance | movement,
                      data = H2_data, dist = "negbin")
summary(quer_model_2)

# Plotting Figures -------------------------------------------------------------
# Graphs for first hypothesis
# Chatter frequency
# Extract count model coefficients as data frame
count_coefs <- summary(chatter_model)$coefficients$count %>% as.data.frame()
count_coefs$term <- rownames(count_coefs)

# Baseline is the intercept, assign event name "0none"
baseline_estimate <- count_coefs %>%
  filter(term == "(Intercept)") %>%
  mutate(event = "0none")

# Other events
other_events <- count_coefs %>%
  filter(term != "(Intercept)") %>%
  mutate(event = str_replace(term, "^event", ""))

# Combine baseline and other events
effects_df <- bind_rows(baseline_estimate, other_events)

# Calculate 95% confidence intervals on log scale
effects_df <- effects_df %>%
  mutate(
    lower = Estimate - 1.96 * `Std. Error`,
    upper = Estimate + 1.96 * `Std. Error`,
    signif_label = case_when(
      `Pr(>|z|)` < 0.001 ~ "***",
      `Pr(>|z|)` < 0.01  ~ "**",
      `Pr(>|z|)` < 0.05  ~ "*",
      TRUE ~ ""
    ),
    event = factor(event, levels = c("0none", "human", "machine", "predator", "starling"))
  )

# Add intercept to all non-baseline events to get full predicted log means
intercept_estimate <- effects_df %>% filter(event == "0none") %>% pull(Estimate)

effects_df <- effects_df %>%
  mutate(
    combined_estimate = if_else(event == "0none", Estimate, Estimate + intercept_estimate),
    combined_lower = if_else(event == "0none", lower, lower + intercept_estimate),
    combined_upper = if_else(event == "0none", upper, upper + intercept_estimate)
  )

# Filter data for plotting
events_to_plot <- c("0none", "human", "machine", "predator", "starling")

converted_data_filtered <- converted_data %>%
  filter(event %in% events_to_plot, !is.na(event)) %>%
  mutate(event = factor(event, levels = events_to_plot))

effects_df_filtered <- effects_df %>%
  filter(event %in% events_to_plot)

# Plot
ggplot() +
  geom_jitter(data = converted_data_filtered,
              aes(x = event, y = chatter_frequency, color = event),
              width = 0.15, alpha = 0.5, size = 1.5) +
  geom_col(data = effects_df_filtered,
           aes(x = event, y = exp(combined_estimate), fill = event),
           width = 0.6, alpha = 0.6) +
  geom_errorbar(data = effects_df_filtered,
                aes(x = event, ymin = exp(combined_lower), ymax = exp(combined_upper)),
                width = 0.1) +
  geom_text(data = effects_df_filtered,
            aes(x = event, y = exp(combined_upper) + 1.5, label = signif_label),
            size = 7.8) +
  scale_color_manual(values = c(
    "predator" = "#7CA9A7",
    "starling" = "#5A7D7B",
    "0none" = "#8899AA" ,
    "human" = "#A3D6D6",
    "machine" = "#3C5C5B"
  )) +
  scale_fill_manual(values = c(
    "predator" = "#81AEAC",
    "starling" = "#C6DBD6",
    "0none" = "#90A2B0",
    "human" =  "#B1DDDD",
    "machine" = "#324F4E"
  )) +
  scale_x_discrete(labels = c(
    "0none" = "Control",
    "predator" = "Predator",
    "starling" = "Starling",
    "human" = "Human",
    "machine" = "Machine"
  )) +
  labs(
    x = "Subject Type",
    y = "Predicted Chatter Frequency",
    title = ""
  ) +
  coord_cartesian(ylim = c(0, max(exp(effects_df_filtered$combined_upper)) + 5)) +
  theme_classic() +
  theme(
    legend.position = "none",
    axis.text = element_text(size = 12),
    axis.title = element_text(size = 13)
  )


# Chirrup frequency
# Extract count model coefficients for chirrup model
chirrup_coefs <- summary(chirrup_model)$coefficients$count %>% as.data.frame()
chirrup_coefs$term <- rownames(chirrup_coefs)

# Baseline intercept with event = "0none"
baseline_chirrup <- chirrup_coefs %>%
  filter(term == "(Intercept)") %>%
  mutate(event = "0none")

# Other events
other_events_chirrup <- chirrup_coefs %>%
  filter(term != "(Intercept)") %>%
  mutate(event = str_replace(term, "^event", ""))

# Combine intercept and event coefficients
chirrup_effects_df <- bind_rows(baseline_chirrup, other_events_chirrup)

# Calculate confidence intervals and significance
chirrup_effects_df <- chirrup_effects_df %>%
  mutate(
    lower = Estimate - 1.96 * `Std. Error`,
    upper = Estimate + 1.96 * `Std. Error`,
    signif_label = case_when(
      `Pr(>|z|)` < 0.001 ~ "***",
      `Pr(>|z|)` < 0.01  ~ "**",
      `Pr(>|z|)` < 0.05  ~ "*",
      TRUE ~ ""
    ),
    event = factor(event, levels = c("0none", "human", "machine", "predator", "starling"))
  ) 

# Add intercept to non-baseline events
intercept_chirrup <- chirrup_effects_df %>% filter(event == "0none") %>% pull(Estimate)

chirrup_effects_df <- chirrup_effects_df %>%
  mutate(
    combined_estimate = if_else(event == "0none", Estimate, Estimate + intercept_chirrup),
    combined_lower = if_else(event == "0none", lower, lower + intercept_chirrup),
    combined_upper = if_else(event == "0none", upper, upper + intercept_chirrup)
  )

# Filter converted data
events_to_plot <- c("0none", "human", "machine", "predator", "starling")
converted_data_filtered_chirrup <- converted_data %>%
  filter(event %in% events_to_plot, !is.na(event)) %>%
  mutate(event = factor(event, levels = events_to_plot))

chirrup_effects_df_filtered <- chirrup_effects_df %>%
  filter(event %in% events_to_plot)

# Plot
ggplot() +
  geom_jitter(data = converted_data_filtered_chirrup,
              aes(x = event, y = chirrup_frequency, color = event),
              width = 0.15, alpha = 0.5, size = 1.5) +
  geom_col(data = chirrup_effects_df_filtered,
           aes(x = event, y = exp(combined_estimate), fill = event),
           width = 0.6, alpha = 0.6) +
  geom_errorbar(data = chirrup_effects_df_filtered,
                aes(x = event, ymin = exp(combined_lower), ymax = exp(combined_upper)),
                width = 0.1) +
  geom_text(data = chirrup_effects_df_filtered,
            aes(x = event, y = exp(combined_upper) + 1.5, label = signif_label),
            size = 7.8) +
  scale_color_manual(values = c(
    "predator" = "#7CA9A7",
    "starling" = "#5A7D7B",
    "0none" = "#8899AA",
    "human" = "#A3D6D6",
    "machine" = "#3C5C5B"
  )) +
  scale_fill_manual(values = c(
    "predator" = "#81AEAC",
    "starling" = "#C6DBD6",
    "0none" = "#90A2B0",
    "human" =  "#B1DDDD",
    "machine" = "#324F4E"
  )) +
  scale_x_discrete(labels = c(
    "0none" = "Control",
    "predator" = "Predator",
    "starling" = "Starling",
    "human" = "Human",
    "machine" = "Machine"
  )) +
  labs(
    x = "Subject Type",
    y = "Predicted Chirrup Frequency",
    title = ""
  ) +
  coord_cartesian(ylim = c(0, 70)) +
  theme_classic() +
  theme(
    legend.position = "none",
    axis.text = element_text(size = 12),
    axis.title = element_text(size = 13)
  )


# Quer frequency
# Extract count model coefficients from quer_model
quer_coefs <- summary(quer_model)$coefficients$count %>% as.data.frame()
quer_coefs$term <- rownames(quer_coefs)

# Baseline with event name "0none"
baseline_quer <- quer_coefs %>%
  filter(term == "(Intercept)") %>%
  mutate(event = "0none")

# Other events
other_events_quer <- quer_coefs %>%
  filter(term != "(Intercept)") %>%
  mutate(event = str_replace(term, "^event", ""))

# Combine into one dataframe
quer_effects_df <- bind_rows(baseline_quer, other_events_quer)

# Add 95% CI and significance labels
quer_effects_df <- quer_effects_df %>%
  mutate(
    lower = Estimate - 1.96 * `Std. Error`,
    upper = Estimate + 1.96 * `Std. Error`,
    signif_label = case_when(
      `Pr(>|z|)` < 0.001 ~ "***",
      `Pr(>|z|)` < 0.01  ~ "**",
      `Pr(>|z|)` < 0.05  ~ "*",
      TRUE ~ ""
    ),
    event = factor(event, levels = c("0none", "human", "machine", "predator", "starling"))
  )


# Add intercept to all non-baseline events
intercept_quer <- quer_effects_df %>% filter(event == "0none") %>% pull(Estimate)

quer_effects_df <- quer_effects_df %>%
  mutate(
    combined_estimate = if_else(event == "0none", Estimate, Estimate + intercept_quer),
    combined_lower = if_else(event == "0none", lower, lower + intercept_quer),
    combined_upper = if_else(event == "0none", upper, upper + intercept_quer)
  )

# Events to show
events_to_plot <- c("0none", "human", "machine", "predator", "starling")

# Filter the main dataset
converted_data_filtered_quer <- converted_data %>%
  filter(event %in% events_to_plot, !is.na(event)) %>%
  mutate(event = factor(event, levels = events_to_plot))

quer_effects_df_filtered <- quer_effects_df %>%
  filter(event %in% events_to_plot)

# Plot
ggplot() +
  geom_jitter(data = converted_data_filtered_quer,
              aes(x = event, y = quer_frequency, color = event),
              width = 0.15, alpha = 0.5, size = 1.5) +
  geom_col(data = quer_effects_df_filtered,
           aes(x = event, y = exp(combined_estimate), fill = event),
           width = 0.6, alpha = 0.6) +
  geom_errorbar(data = quer_effects_df_filtered,
                aes(x = event, ymin = exp(combined_lower), ymax = exp(combined_upper)),
                width = 0.1) +
  geom_text(data = quer_effects_df_filtered,
            aes(x = event, y = exp(combined_upper) + 1.5, label = signif_label),
            size = 7.8) +
  scale_color_manual(values = c(
    "predator" = "#7CA9A7",
    "starling" = "#5A7D7B",
    "0none" = "#8899AA" ,
    "human" = "#A3D6D6",
    "machine" = "#3C5C5B"
  )) +
  scale_fill_manual(values = c(
    "predator" = "#81AEAC",
    "starling" = "#C6DBD6",
    "0none" = "#90A2B0",
    "human" =  "#B1DDDD",
    "machine" = "#324F4E"
  )) +
  scale_x_discrete(labels = c(
    "0none" = "Control",
    "predator" = "Predator",
    "starling" = "Starling",
    "human" = "Human",
    "machine" = "Machine"
  )) +
  labs(
    x = "Subject Type",
    y = "Predicted Quer Frequency",
    title = ""
  ) +
  coord_cartesian(ylim = c(0, 70)) +
  theme_classic() +
  theme(
    legend.position = "none",
    axis.text = element_text(size = 12),
    axis.title = element_text(size = 13)
  )



# Graphs for second hypothesis
# Chatter frequency

# Extract count model coefficients as data frame
count_coefs <- summary(chatter_model_2)$coefficients$count %>% as.data.frame()
count_coefs$term <- rownames(count_coefs)

# Baseline is intercept, assign name "moving"
baseline_estimate <- count_coefs %>%
  filter(term == "(Intercept)") %>%
  mutate(movement = "moving")

# Other movement effect
other_effects <- count_coefs %>%
  filter(str_detect(term, "movement")) %>%
  mutate(movement = str_replace(term, "^movement", ""))

# Combine both
effects_df <- bind_rows(baseline_estimate, other_effects)

# Calculate confidence intervals on log scale
effects_df <- effects_df %>%
  mutate(
    lower = Estimate - 1.96 * `Std. Error`,
    upper = Estimate + 1.96 * `Std. Error`,
    signif_label = case_when(
      `Pr(>|z|)` < 0.001 ~ "***",
      `Pr(>|z|)` < 0.01  ~ "**",
      `Pr(>|z|)` < 0.05  ~ "*",
      TRUE ~ ""
    ),
    movement = factor(movement, levels = c("moving", "stationary"))
  )

# Add intercept to stationary effect
intercept_estimate <- effects_df %>% filter(movement == "moving") %>% pull(Estimate)

effects_df <- effects_df %>%
  mutate(
    combined_estimate = if_else(movement == "moving", Estimate, Estimate + intercept_estimate),
    combined_lower = if_else(movement == "moving", lower, lower + intercept_estimate),
    combined_upper = if_else(movement == "moving", upper, upper + intercept_estimate)
  )

# Filter data for plotting
H2_data_filtered <- H2_data %>%
  filter(movement %in% c("moving", "stationary"), !is.na(movement)) %>%
  mutate(movement = factor(movement, levels = c("moving", "stationary")))

effects_df_filtered <- effects_df %>%
  filter(movement %in% c("moving", "stationary"))

# Plot
ggplot() +
  geom_jitter(data = H2_data_filtered,
              aes(x = movement, y = chatter_freq, color = movement),
              width = 0.15, alpha = 0.5, size = 1.5) +
  geom_col(data = effects_df_filtered,
           aes(x = movement, y = exp(combined_estimate), fill = movement),
           width = 0.6, alpha = 0.6) +
  geom_errorbar(data = effects_df_filtered,
                aes(x = movement, ymin = exp(combined_lower), ymax = exp(combined_upper)),
                width = 0.1) +
  geom_text(data = effects_df_filtered,
            aes(x = movement, y = exp(combined_upper) + 1.5, label = signif_label),
            size = 7.8) +
  scale_color_manual(values = c(
    "moving" = "#9CC5E4",
    "stationary" = "#6B91B8"
  )) +
  scale_fill_manual(values = c(
    "moving" = "#ABC8E5",
    "stationary" = "#6E8FB2"
  )) +
  scale_x_discrete(labels = c(
    "moving" = "Moving",
    "stationary" = "Stationary"
  )) +
  labs(
    x = "Movement of Human",
    y = "Predicted Chatter Frequency"
  ) +
  coord_cartesian(ylim = c(0, max(exp(effects_df_filtered$combined_upper)) + 5)) +
  theme_classic() +
  theme(
    legend.position = "none",
    axis.text = element_text(size = 12),
    axis.title = element_text(size = 13)
  )


# Quer frequency
# Extract count model coefficients as data frame
count_coefs <- summary(quer_model_2)$coefficients$count %>% as.data.frame()
count_coefs$term <- rownames(count_coefs)

# Baseline is intercept, assign name "moving"
baseline_estimate <- count_coefs %>%
  filter(term == "(Intercept)") %>%
  mutate(movement = "moving")

# Other movement effect
movement_effect <- count_coefs %>%
  filter(str_detect(term, "movement")) %>%
  mutate(movement = str_replace(term, "movement", ""))

# Combine intercept and movement effects
effects_df <- bind_rows(baseline_estimate, movement_effect)

# Calculate confidence intervals on log scale and significance labels
effects_df <- effects_df %>%
  mutate(
    lower = Estimate - 1.96 * `Std. Error`,
    upper = Estimate + 1.96 * `Std. Error`,
    signif_label = case_when(
      `Pr(>|z|)` < 0.001 ~ "***",
      `Pr(>|z|)` < 0.01  ~ "**",
      `Pr(>|z|)` < 0.05  ~ "*",
      TRUE ~ ""
    ),
    movement = factor(movement, levels = c("moving", "stationary"))
  )

# Add intercept to stationary effect to get combined estimates
intercept_estimate <- effects_df %>% filter(movement == "moving") %>% pull(Estimate)

effects_df <- effects_df %>%
  mutate(
    combined_estimate = if_else(movement == "moving", Estimate, Estimate + intercept_estimate),
    combined_lower = if_else(movement == "moving", lower, lower + intercept_estimate),
    combined_upper = if_else(movement == "moving", upper, upper + intercept_estimate)
  )

# Filter data for plotting
H2_data_filtered <- H2_data %>%
  filter(movement %in% c("moving", "stationary"), !is.na(movement)) %>%
  mutate(movement = factor(movement, levels = c("moving", "stationary")))

effects_df_filtered <- effects_df %>%
  filter(movement %in% c("moving", "stationary"))

# Plot
ggplot() +
  geom_jitter(data = H2_data_filtered,
              aes(x = movement, y = quer_freq, color = movement),
              width = 0.15, alpha = 0.5, size = 1.5) +
  geom_col(data = effects_df_filtered,
           aes(x = movement, y = exp(combined_estimate), fill = movement),
           width = 0.6, alpha = 0.6) +
  geom_errorbar(data = effects_df_filtered,
                aes(x = movement, ymin = exp(combined_lower), ymax = exp(combined_upper)),
                width = 0.1) +
  geom_text(data = effects_df_filtered,
            aes(x = movement, y = exp(combined_upper) + 1.5, label = signif_label),
            size = 7.8) +
  scale_color_manual(values = c(
    "moving" = "#9CC5E4",
    "stationary" = "#6B91B8"
  )) +
  scale_fill_manual(values = c(
    "moving" = "#ABC8E5",
    "stationary" = "#6E8FB2"
  )) +
  scale_x_discrete(labels = c(
    "moving" = "Moving",
    "stationary" = "Stationary"
  )) +
  labs(
    x = "Movement of Human",
    y = "Predicted Quer Frequency"
  ) +
  coord_cartesian(ylim = c(0, max(exp(effects_df_filtered$combined_upper)) + 5)) +
  theme_classic() +
  theme(
    legend.position = "none",
    axis.text = element_text(size = 12),
    axis.title = element_text(size = 13)
  )

