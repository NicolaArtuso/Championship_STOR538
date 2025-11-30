#Libraries
library(tidyverse)
library(ggplot2)
library(scales)
library(viridis)

#Set working directory
setwd("C:/Users/nicol/Desktop/UNC/Sports Analytics/Championship")

#Load the dataset
data <- read.csv('Champ_Data.csv')

#---------------
# DATA CLEAN ------------------------------------------------------------------
#Rename the variables
data <- data %>% 
  rename(
    name = Kicker.Name ,
    position = Kicker.Position,
    foot = X.Lefty.RIghty.,
    k_ability = Kicker.Ability..,
    ball_position = Quad..of.Ball,
    g_ability = Goalie..,
    g_height = Goalie.Height..m.,
    g_position = Quad..of.Goalie,
    result = Missed.Saved.Goal,
    spread = Spread.at.the.time,
    steps = Kickers.Steps
  )

unique(data$name)
unique(data$GoalKeeper)

# Foot (left/right) as factor
data$foot <- as.factor(data$foot)

# Adjust height of the goalie and make it numeric
data$g_height <- gsub(",", ".", data$g_height)
data$g_height <- as.numeric(data$g_height)

# Adjust level of the kicker and make it numeric
data$k_ability <- gsub("%", "", data$k_ability)  # rimuove il simbolo %
data$k_ability <- as.numeric(data$k_ability)

# Adjust level of the goalie and make it numeric
data$g_ability <- gsub("%", "", data$g_ability)
data$g_ability <- as.numeric(data$g_ability)

# Adjusting result variable to 3 levels: goal/miss/save
data$result <- tolower(data$result)
data$result <- dplyr::recode(data$result,
                             "goal" = "goal",
                             "missed goal" = "miss",
                             "missed" = "miss",
                             "miss" = "miss",
                             "saved" = "save",
                             "save" = "save",
                             .default = NA_character_) 

data$result <- factor(data$result, levels = c("goal", "miss", "save"))

# Make ball and goalie position as factors
data$ball_position <- as.factor(data$ball_position)
data$g_position <- as.factor(data$g_position)

# Adjusting kicker position, kicker name and goalkeeper name
data <- data %>% mutate(
  position = position %>%
    str_trim() %>%            
    str_replace_all("-", " ") %>% 
    str_squish() %>%         
    str_to_title(),            
  
  name = name %>%
    str_replace_all("\\t", "") %>%
    str_trim() %>%                   
    str_squish() %>%                 
    str_to_title(),                  
  
  GoalKeeper = GoalKeeper %>%
    str_replace_all("\\t", "") %>%
    str_trim() %>%
    str_squish() %>%
    str_to_title()
)

data$position <- as.factor(data$position)

#---------------

#--------------------------
# Univariate analysis -----

numeric_vars <- c("k_ability", "g_ability", "g_height", 
                  "steps", "spread")

df_long <- data %>%
  pivot_longer(
    cols = all_of(numeric_vars),
    names_to = "variable",
    values_to = "value"
  )

ggplot(df_long, aes(x = "", y = value, fill = variable)) +          
  geom_boxplot(alpha = 0.8) +
  stat_summary(fun = "mean", geom = "point",
               size = 2, color = "red") +
  facet_wrap(~ variable, scales = "free_y") +
  labs(title = "Numerical variables boxplot",
       x = NULL, y = "Value") +
  theme_minimal() +
  theme(
    axis.text.x  = element_blank(),
    axis.ticks.x = element_blank(),
    legend.position = "none"    
  ) +
  scale_fill_brewer(palette = "Set2")


cat_vars <- c("position", "foot", "result")

# portiamo in formato long
df_cat_long <- data %>%
  pivot_longer(
    cols = all_of(cat_vars),
    names_to = "variable",
    values_to = "value"
  )

# barplots facettati
ggplot(df_cat_long, aes(x = value, fill = variable)) +
  geom_bar() +
  facet_wrap(~ variable, scales = "free_x") +
  labs(title = "Frequenze delle variabili categoriche",
       x = NULL, y = "Conteggio") +
  theme_minimal() +
  theme(
    legend.position = "none",
    axis.text.x = element_text(angle = 45, hjust = 1)
  )


goal_layout <- tibble(
  pos = factor(1:6),
  x   = c(1, 2, 3, 1, 2, 3),
  y   = c(2, 2, 2, 1, 1, 1)
)

# calcolo percentuali per TUTTE le posizioni
ball_stats <- data %>%
  count(ball_position) %>%
  mutate(
    ball_position = factor(ball_position),
    perc = n / sum(n),
    perc_label = percent(perc, accuracy = 0.1)
  )

# percentuale "fuori porta" per nota
off_goal <- ball_stats %>% 
  filter(ball_position == 7) %>% 
  pull(perc_label)

# preparo la heatmap escludendo 7
ball_heat <- ball_stats %>%
  filter(ball_position != 7) %>%
  left_join(goal_layout, by = c("ball_position" = "pos"))

# grafico
p <- ggplot(ball_heat, aes(x = x, y = y, fill = perc)) +
  geom_rect(aes(xmin = 0.5, xmax = 3.5, ymin = 0.5, ymax = 2.5),
            fill = NA, color = "black", linewidth = 1.2,
            inherit.aes = FALSE) +
  geom_tile(color = "grey20") +
  geom_text(aes(label = perc_label), color = "grey", size = 5, fontface = "bold") +
  scale_fill_viridis(option = "B", direction = 1) +
  scale_x_continuous(breaks = 1:3) +
  scale_y_continuous(breaks = 1:2) +
  coord_fixed() +
  theme_minimal() +
  theme(
    legend.position = "none",
    panel.grid = element_blank(),
    plot.caption = element_text(hjust = 0, face = "italic")
  ) +
  labs(
    title = "Ball Position Heatmap",
    subtitle = NULL,
    caption = paste("Missed % =", off_goal),
    x = NULL, y = NULL
  )

p

g_heat <- data %>%
  count(g_position) %>%
  mutate(
    g_position = factor(g_position),
    perc = n / sum(n),
    perc_label = percent(perc, accuracy = 0.1)
  ) %>%
  left_join(goal_layout,
            by = c("g_position" = "pos"))

ggplot(g_heat, aes(x = x, y = y, fill = perc)) +
  geom_rect(aes(xmin = 0.5, xmax = 3.5, ymin = 0.5, ymax = 2.5),
            fill = NA, color = "black", linewidth = 1.2,
            inherit.aes = FALSE) +
  geom_tile(color = "grey20") +
  geom_text(aes(label = perc_label), color = "grey", size = 5, fontface = "bold") +
  scale_fill_viridis(option = "B", direction = 1) +
  scale_x_continuous(breaks = 1:3) +
  scale_y_continuous(breaks = 0:2) +
  coord_fixed() +
  theme_minimal() +
  theme(
    legend.position = "none",
    panel.grid = element_blank()
  ) +
  labs(title = "Heatmap Goalkeeper Position con percentuali",
       x = NULL, y = NULL)



#--------------------------
# BIVARIATE -----------------------------------------


# % By result and position 
ball_stats_res <- data %>%
  count(result, ball_position) %>%
  group_by(result) %>%
  mutate(
    ball_position = factor(ball_position),
    perc        = n / sum(n),
    perc_label  = percent(perc, accuracy = 0.1)
  ) %>%
  ungroup()

# Text note for miss penalty (ball position = 7)
off_goal_res <- ball_stats_res %>%
  filter(ball_position == 7) %>%
  transmute(result, off_label = paste0(result, " = ", perc_label))

note_text <- paste(
  "Out of goal:", 
  paste(off_goal_res$off_label, collapse = ", ")
)

# Heat map data
ball_heat_res <- ball_stats_res %>%
  filter(ball_position != 7) %>%
  left_join(goal_layout, by = c("ball_position" = "pos"))

ggplot(ball_heat_res, aes(x = x, y = y, fill = perc)) +
  geom_rect(aes(xmin = 0.5, xmax = 3.5, ymin = 0.5, ymax = 2.5),
            fill = NA, color = "black", linewidth = 1.2,
            inherit.aes = FALSE) +
  geom_tile(color = "grey20") +
  geom_text(aes(label = perc_label),
            color = "grey", size = 4, fontface = "bold") +
  scale_fill_viridis(option = "B", direction = 1) +
  scale_x_continuous(
    breaks = c(1,2,3),
    labels = c("Left", "Center", "Right")
  ) +
  scale_y_continuous(
    breaks = c(1,2),
    labels = c("Low", "High")
  ) +
  coord_fixed() +
  facet_wrap(~ result) +
  theme_minimal() +
  theme(
    legend.position = "none",
    panel.grid = element_blank(),
    plot.caption = element_text(hjust = 0, face = "italic")
  ) +
  labs(
    title   = "Shooting distribution per result",
    x = NULL, y = NULL,
    caption = note_text
  )


# % for ball position
ball_all <- data %>%
  count(ball_position) %>%
  mutate(
    position   = factor(ball_position),
    type       = "Ball",
    perc       = n / sum(n),
    perc_label = percent(perc, accuracy = 0.1)
  ) %>%
  select(type, position, perc, perc_label)

# % for goalkeeper position
g_all <- data %>%
  count(g_position) %>%
  mutate(
    position   = factor(g_position),
    type       = "Goalkeeper",
    perc       = n / sum(n),
    perc_label = percent(perc, accuracy = 0.1)
  ) %>%
  select(type, position, perc, perc_label)

both_heat <- bind_rows(ball_all, g_all)

# Text note for miss penalty (ball position = 7)
off_both <- both_heat %>%
  filter(position == 7) %>%
  transmute(type, off_label = paste0(type, " = ", perc_label))

note_text2 <- paste(
  "Miss:",
  paste(off_both$off_label, collapse = ", ")
)

# heatmap data
both_heat_on <- both_heat %>%
  filter(position != 7) %>%
  left_join(goal_layout, by = c("position" = "pos"))

ggplot(both_heat_on, aes(x = x, y = y, fill = perc)) +
  geom_rect(aes(xmin = 0.5, xmax = 3.5, ymin = 0.5, ymax = 2.5),
            fill = NA, color = "black", linewidth = 1.2,
            inherit.aes = FALSE) +
  geom_tile(color = "grey20") +
  geom_text(aes(label = perc_label),
            color = "grey", size = 4, fontface = "bold") +
  scale_fill_viridis(option = "B", direction = 1) +
  scale_x_continuous(
    breaks = c(1,2,3),
    labels = c("Left", "Center", "Right")
  ) +
  scale_y_continuous(
    breaks = c(1,2),
    labels = c("Low", "High")
  ) +
  coord_fixed() +
  facet_wrap(~ type) +
  theme_minimal() +
  theme(
    legend.position = "none",
    panel.grid = element_blank(),
    plot.caption = element_text(hjust = 0, face = "italic")
  ) +
  labs(
    title   = " Ball position VS Goalkeeper position",
    x = NULL, y = NULL,
    caption = note_text2
  )



# % palla per risultato e posizione (solo in porta)
ball_res <- data %>%
  filter(ball_position != 7) %>%
  count(result, ball_position) %>%
  group_by(result) %>%
  mutate(
    pos       = factor(ball_position),
    ball_perc = n / sum(n)
  ) %>%
  ungroup() %>%
  select(result, pos, ball_perc)

# % portiere per risultato e posizione (solo in porta)
gk_res <- data %>%
  filter(g_position != 7) %>%
  count(result, g_position) %>%
  group_by(result) %>%
  mutate(
    pos      = factor(g_position),
    gk_perc  = n / sum(n)
  ) %>%
  ungroup() %>%
  select(result, pos, gk_perc)


combined <- expand_grid(
  result = unique(data$result),
  pos    = factor(1:6)
) %>%
  left_join(ball_res, by = c("result", "pos")) %>%
  left_join(gk_res,  by = c("result", "pos")) %>%
  mutate(
    ball_perc = replace_na(ball_perc, 0),
    gk_perc   = replace_na(gk_perc,   0),
    label = paste0(
      "B: ", percent(ball_perc, accuracy = 0.1), "\n",
      "G: ", percent(gk_perc,   accuracy = 0.1)
    )
  ) %>%
  left_join(goal_layout, by = "pos")

ggplot(combined, aes(x = x, y = y, fill = ball_perc)) +
  geom_rect(aes(xmin = 0.5, xmax = 3.5, ymin = 0.5, ymax = 2.5),
            fill = NA, color = "black", linewidth = 1.2,
            inherit.aes = FALSE) +
  geom_tile(color = "grey20") +
  geom_text(aes(label = label),
            color = "white", size = 3.5, fontface = "bold") +
  scale_fill_viridis(option = "B", direction = 1) +
  scale_x_continuous(
    breaks = c(1,2,3),
    labels = c("Left", "Center", "Right")
  ) +
  scale_y_continuous(
    breaks = c(1,2),
    labels = c("Low", "High")
  ) +
  coord_fixed() +
  facet_wrap(~ result) +
  theme_minimal() +
  theme(
    legend.position = "none",
    panel.grid = element_blank()
  ) +
  labs(
    title = "Ball vs Goalkeeper position per result",
    x = NULL, y = NULL
  )



data$goal_bin <- ifelse(data$result == "goal", 1, 0)

ggplot(data, aes(x = steps, y = goal_bin)) +
  geom_smooth(method = "loess", se = TRUE, color = "blue") +
  theme_minimal() +
  labs(title = " Estimated goal% based on number of steps",
       x = "Steps", y = "Goal Probability")


steps_summary <- data %>%
  mutate(step_bin = cut(steps, breaks = c(0,2,4,6,8,10,15,20),
                        include.lowest = TRUE)) %>%
  group_by(step_bin) %>%
  summarise(
    n = n(),
    goal_rate = mean(result == "goal"),
    label = scales::percent(goal_rate, accuracy = 0.1)
  )

ggplot(steps_summary, aes(x = step_bin, y = goal_rate, fill = goal_rate)) +
  geom_col() +
  geom_text(aes(label = label), color = "black", fontface = "bold") +
  scale_fill_viridis_c() +
  theme_minimal() +
  labs(title = "Goal% per steps interval",
       x = "Steps(interval)", y = "Goal Probability")


df_foot <- data %>%
  count(foot, result) %>%
  group_by(foot) %>%
  mutate(
    perc = n / sum(n),
    perc_label = percent(perc, accuracy = 0.1)
  )

ggplot(df_foot, aes(x = foot, y = perc, fill = result)) +
  geom_col(position = "fill", color = "black") +
  geom_text(aes(label = perc_label),
            position = position_fill(vjust = 0.5),
            color = "white", fontface = "bold", size = 4) +
  scale_y_continuous(labels = percent) +
  scale_fill_brewer(palette = "Set2") +
  theme_minimal() +
  labs(
    title = "Foot x presult distribution",
    x = "Foot", y = "Goal %"
  )

foot_ball <- data %>%
  filter(ball_position != 7) %>%                      # escludo fuori porta
  count(foot, ball_position) %>%
  group_by(foot) %>%
  mutate(
    ball_position = factor(ball_position),
    perc = n / sum(n),
    perc_label = percent(perc, accuracy = 0.1)
  ) %>%
  ungroup() %>%
  left_join(goal_layout, by = c("ball_position" = "pos"))

ggplot(foot_ball, aes(x = x, y = y, fill = perc)) +
  geom_rect(
    aes(xmin = 0.5, xmax = 3.5, ymin = 0.5, ymax = 2.5),
    fill = NA, color = "black", linewidth = 1.2,
    inherit.aes = FALSE
  ) +
  geom_tile(color = "grey20") +
  geom_text(aes(label = perc_label), color = "white",
            fontface = "bold", size = 4) +
  scale_fill_viridis(option = "C", direction = 1) +
  scale_x_continuous(
    breaks = c(1,2,3),
    labels = c("Left", "Center", "Right")
  ) +
  scale_y_continuous(
    breaks = c(1,2),
    labels = c("Low", "High")
  )+
  coord_fixed() +
  facet_wrap(~ foot) +
  theme_minimal() +
  theme(
    legend.position = "none",
    panel.grid = element_blank()
  ) +
  labs(
    title = "Shooting distribution: foot × ball position",
    x = NULL, y = NULL
  )
