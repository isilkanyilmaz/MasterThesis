
library(webshot2)
library(dplyr)
library(tidyr)
library(ggplot2)
library(gt)
library(psych)

#LOADING THE DATASETS CREATED BY THE PREVIOUS SCRIPTS
survey <- read.csv("data_processed/survey_variables_clean.csv", stringsAsFactors = FALSE)

participants <- read.csv("data_processed/participant_analysis.csv", stringsAsFactors = FALSE)

sessions <- read.csv("data_processed/session_analysis.csv", stringsAsFactors = FALSE)

viewing_events <- read.csv("data_processed/viewing_events_enriched.csv",
                           colClasses = c(video_id = "character"), stringsAsFactors = FALSE)

survey$ParticipantID <- as.character(survey$ParticipantID)

participants$ParticipantID <- as.character(participants$ParticipantID)

sessions$ParticipantID <- as.character(sessions$ParticipantID)

viewing_events$ParticipantID <- as.character(viewing_events$ParticipantID)


dir.create("results/descriptives_outputs", recursive = TRUE, showWarnings = FALSE)

#AVERAGE SESSION MEASURES FOR EACH PARTICIPANT
participant_sessions <- sessions %>%
  group_by(ParticipantID) %>%
  summarise(
    mean_session_duration = mean(session_duration, na.rm = TRUE),
    mean_between_sessions = if (all(is.na(time_between_sessions))) NA_real_ else mean(time_between_sessions, na.rm = TRUE),
    mean_content_diversity = if (all(is.na(content_diversity))) NA_real_ else mean(content_diversity, na.rm = TRUE),
    .groups = "drop")

#NUMBER OF VIEWING EVENTS AND UNIQUE VIDEOS FOR EACH PARTICIPANT
participant_video_counts <- viewing_events %>%
  group_by(ParticipantID) %>%
  summarise(
    total_viewing_events = n(),
    unique_videos = n_distinct(video_id[!is.na(video_id) & video_id != ""]),
    .groups = "drop")

#DESCRTIPTIVE TABLES:
#TABLE 1. PARTICIPANT CHARACTERISTICS AND TIKTOK USE

participant_table_data <- survey %>%
  select(ParticipantID, age, gender, tiktok_experience,
         ttas_score, self_reported_use) %>%
  left_join(participants %>% select(ParticipantID, trace_based_use),
            by = "ParticipantID") %>%
  left_join(participant_sessions, by = "ParticipantID") %>%
  left_join(participant_video_counts, by = "ParticipantID")

#CREATING ONE SUMMARY TABLE WITH NUMERIC VARIABLES
participant_descriptives <- participant_table_data %>%
  select(age, tiktok_experience, ttas_score, self_reported_use,
         trace_based_use, mean_session_duration, mean_between_sessions,
         mean_content_diversity, total_viewing_events, unique_videos) %>%
  pivot_longer(cols = everything(), names_to = "Variable", values_to = "Value") %>%
  group_by(Variable) %>%
  summarise(
    N = sum(!is.na(Value)),
    Mean = if (all(is.na(Value))) NA_real_ else mean(Value, na.rm = TRUE),
    SD = sd(Value, na.rm = TRUE),
    Median = if (all(is.na(Value))) NA_real_ else median(Value, na.rm = TRUE),
    Min = if (all(is.na(Value))) NA_real_ else min(Value, na.rm = TRUE),
    Max = if (all(is.na(Value))) NA_real_ else max(Value, na.rm = TRUE),
    .groups = "drop")

#CHANGING NAMES IN THE TABLE
participant_descriptives$Variable <- recode(
  participant_descriptives$Variable,
  age = "Age",
  tiktok_experience = "TikTok experience",
  ttas_score = "Compulsive TikTok use",
  self_reported_use = "Self-reported TikTok use",
  trace_based_use = "Trace-based TikTok use",
  mean_session_duration = "Average Session duration",
  mean_between_sessions = "Average Time between sessions",
  mean_content_diversity = "Average Content diversity",
  total_viewing_events = "Total viewing events per participant",
  unique_videos = "Unique videos per participant")

#SHOWING GENDER AND PERCENTAGES
gender_counts <- participant_table_data %>%
  mutate(gender = ifelse(is.na(gender) | gender == "", "Missing", gender)) %>%
  count(gender) %>%
  mutate(
    Variable = paste("Gender:", gender),
    N = n,
    Mean = 100 * n / nrow(participant_table_data),
    SD = NA_real_, Median = NA_real_, Min = NA_real_, Max = NA_real_) %>%
  select(Variable, N, Mean, SD, Median, Min, Max)

participant_descriptives <- bind_rows(participant_descriptives, gender_counts)

#CALCULATING CRONBACH'S ALPHA FOR THE 15 TTAS ITEMS
ttas_items <- survey %>%
  select(Q17_1, Q17_2, Q18_1, Q18_2, Q19_1, Q19_2, Q19_3,
         Q20_1, Q20_2, Q21_1, Q21_2, Q21_3, Q21_4, Q22_1, Q22_2) %>%
  mutate(across(everything(), as.numeric))

ttas_alpha <- psych::alpha(ttas_items, warnings = FALSE)$total$raw_alpha

participant_descriptives$Cronbach_alpha <- NA_real_

participant_descriptives$Cronbach_alpha[
  participant_descriptives$Variable == "Compulsive TikTok use"
] <- ttas_alpha

#SAVING TABLE 1:"Participant Characteristics and TikTok Use"
participant_table <- participant_descriptives %>%
  gt() %>%
  tab_header(title = "Participant Characteristics and TikTok Use") %>%
  fmt_number(columns = c(Mean, SD, Median, Min, Max, Cronbach_alpha), decimals = 2) %>%
  cols_label(Cronbach_alpha = "Cronbach's alpha") %>%
  sub_missing(missing_text = "—") %>%
  tab_source_note("Session measures use full histories; Self-reported and Trace-based TikTok use measures use the 14-day window. Cronbach's alpha is shown for TTAS.") %>%
  opt_table_font(font = "Times New Roman")

print(participant_table)

gtsave(participant_table, file.path("results/descriptives_outputs", "table_1_participants.png"), zoom = 2)
write.csv(participant_descriptives, file.path("results/descriptives_outputs", "table_1_participants.csv"), row.names = FALSE)


#TABLE 2. SESSION-LEVEL DESCRIPTIVE STATISTICS
session_descriptives <- sessions %>%
  select(session_duration, time_between_sessions, videos_watched, content_diversity) %>%
  pivot_longer(cols = everything(), names_to = "Variable", values_to = "Value") %>%
  group_by(Variable) %>%
  summarise(
    N = sum(!is.na(Value)),
    Mean = if (all(is.na(Value))) NA_real_ else mean(Value, na.rm = TRUE),
    SD = sd(Value, na.rm = TRUE),
    Median = if (all(is.na(Value))) NA_real_ else median(Value, na.rm = TRUE),
    Min = if (all(is.na(Value))) NA_real_ else min(Value, na.rm = TRUE),
    Max = if (all(is.na(Value))) NA_real_ else max(Value, na.rm = TRUE),
    .groups = "drop")

session_descriptives$Variable <- recode(
  session_descriptives$Variable,
  session_duration = "Session duration",
  time_between_sessions = "Time between sessions",
  videos_watched = "Videos watched per session",
  content_diversity = "Content diversity per session")

session_table <- session_descriptives %>%
  gt() %>%
  tab_header(title = "Session-Level Descriptive Statistics") %>%
  fmt_number(columns = c(Mean, SD, Median, Min, Max), decimals = 2) %>%
  sub_missing(missing_text = "—") %>%
  tab_source_note("N counts sessions with available data. Sessions without classifiable videos have missing diversity.") %>%
  opt_table_font(font = "Times New Roman")

print(session_table)

gtsave(session_table, file.path("results/descriptives_outputs", "table_2_sessions.png"), zoom = 2)
write.csv(session_descriptives, file.path("results/descriptives_outputs", "table_2_sessions.csv"), row.names = FALSE)

#TABLE 3. VIDEO METADATA COVERAGE

metadata_per_participant <- viewing_events %>%
  group_by(ParticipantID) %>%
  summarise(
    total_events = n(),
    classifiable_events = sum(!is.na(content_category) & content_category != ""),
    coverage_percent = 100 * classifiable_events / total_events,
    .groups = "drop")

overall_coverage <- 100 * sum(metadata_per_participant$classifiable_events) /
  sum(metadata_per_participant$total_events)

coverage_summary <- data.frame(
  Measure = c("Total viewing events", "Classifiable viewing events",
              "Overall viewing event coverage (%)", "Participants with viewing events",
              "Mean participant coverage (%)", "SD participant coverage (%)",
              "Median participant coverage (%)", "Minimum participant coverage (%)",
              "Maximum participant coverage (%)"),
  Value = c(sum(metadata_per_participant$total_events),
            sum(metadata_per_participant$classifiable_events),
            overall_coverage, nrow(metadata_per_participant),
            mean(metadata_per_participant$coverage_percent),
            sd(metadata_per_participant$coverage_percent),
            median(metadata_per_participant$coverage_percent),
            min(metadata_per_participant$coverage_percent),
            max(metadata_per_participant$coverage_percent))
)

coverage_table <- coverage_summary %>%
  gt() %>%
  tab_header(title = "Video Metadata Coverage") %>%
  fmt_number(columns = Value, decimals = 2) %>%
  tab_source_note("Coverage is the percentage of viewing events with a usable content category. Overall coverage weights viewing events; participant summaries give each participant equal weight.") %>%
  opt_table_font(font = "Times New Roman")

print(coverage_table)

gtsave(coverage_table, file.path("results/descriptives_outputs", "table_3_metadata_coverage.png"), zoom = 2)
write.csv(coverage_summary, file.path("results/descriptives_outputs", "table_3_metadata_coverage.csv"), row.names = FALSE)


#TABLE 4. SESSION BEHAVIOR ACROSS TTAS LEVELS
#Putting TTAS scores into groups for better descriptive demonstration.
#These groups are not used in later analyses.
ttas_session_data <- survey %>%
  select(ParticipantID, ttas_score) %>%
  inner_join(participant_sessions, by = "ParticipantID") %>%
  filter(!is.na(ttas_score)) %>%
  mutate(TTAS_level = cut(ttas_score,
                          breaks = c(0, 2, 3, 4, 5),
                          labels = c("1–2", ">2–3", ">3–4", ">4–5"),
                          include.lowest = TRUE))

ttas_session_summary <- ttas_session_data %>%
  group_by(TTAS_level) %>%
  summarise(
    Participants = n(),
    Mean_Session_Duration = mean(mean_session_duration, na.rm = TRUE),
    Mean_Time_Between_Sessions = if (all(is.na(mean_between_sessions))) NA_real_ else mean(mean_between_sessions, na.rm = TRUE),
    .groups = "drop")

ttas_session_table <- ttas_session_summary %>%
  gt() %>%
  tab_header(title = "Session Behavior Across TTAS Levels") %>%
  cols_label(TTAS_level = "TTAS score range", Participants = "Participants",
             Mean_Session_Duration = "Mean Session duration",
             Mean_Time_Between_Sessions = "Mean Time between sessions") %>%
  fmt_number(columns = c(Mean_Session_Duration, Mean_Time_Between_Sessions), decimals = 2) %>%
  sub_missing(missing_text = "—") %>%
  tab_source_note("Each participant contributes one average. Full viewing histories are used.") %>%
  opt_table_font(font = "Times New Roman")

print(ttas_session_table)

gtsave(ttas_session_table, file.path("results/descriptives_outputs", "table_4_ttas_session_behavior.png"), zoom = 2)
write.csv(ttas_session_summary, file.path("results/descriptives_outputs", "table_4_ttas_session_behavior.csv"), row.names = FALSE)

#5. PLOTS
#SETTING THE PLOT THEME FOR ALL PLOTS
plot_theme <- theme_classic(base_size = 12, base_family = "Times New Roman") +
  theme(
    plot.title = element_text(face = "bold", size = 14),
    plot.subtitle = element_text(size = 10, colour = "grey35"),
    plot.caption = element_text(size = 9, colour = "grey40", hjust = 0),
    axis.title = element_text(size = 11),
    axis.text = element_text(size = 10),
    legend.title = element_text(size = 10),
    plot.title.position = "plot")

#FIGURE 1: COMPARISON OF SELF-REPORTED TIKTOK AND TRACE-BASED TIKTOK USE

figure_1_data <- participants %>%
  filter(!is.na(self_reported_use), !is.na(trace_based_use))

figure_1 <- ggplot(figure_1_data,
                   aes(x = trace_based_use, y = self_reported_use)) +
  geom_abline(slope = 1, intercept = 0, linetype = "dashed", colour = "grey50") +
  geom_point(size = 2.7, colour = "black") +
  labs(title = "Self-Reported TikTok Use and Trace-Based TikTok Use",
       subtitle = paste("Participants with both measures: n =", nrow(figure_1_data)),
       x = "Trace-based TikTok use",
       y = "Self-reported TikTok use") +
  coord_equal() + plot_theme

print(figure_1)

ggsave("results/descriptives_outputs/figure_1_reported_vs_trace.png",
       figure_1, width = 7, height = 5, dpi = 300, bg = "white")

#FIGURE 2: DISTRIBUTION OF COMPULSIVE TIKTOK USE SCORES

figure_2 <- ggplot(survey, aes(x = ttas_score)) +
  geom_histogram(binwidth = 0.5, boundary = 0, fill = "grey65", colour = "black") +
  labs(title = "Distribution of Compulsive TikTok Use",
       x = "TikTok Addiction Scale Mean Score", y = "Participants") +
  plot_theme

print(figure_2)
ggsave("results/descriptives_outputs/figure_2_ttas_distribution.png",
       figure_2, width = 7, height = 5, dpi = 300, bg = "white")

#FIGURE 3: DISTRIBUTION OF SESSION DURATIONS
#THE X-AXIS IS LOG(1 + MINUTES) TO SHOW SHORT AND LONG SESSIONS

figure_3 <- ggplot(sessions, aes(x = session_duration)) +
  geom_histogram(bins = 35, fill = "grey65", colour = "black") +
  scale_x_continuous(trans = "log1p") +
  labs(title = "Distribution of TikTok Session Durations",
       subtitle = "The horizontal axis uses a log(1 + minutes) scale",
       x = "Session Duration (minutes; log scale)", y = "Sessions") +
  plot_theme

print(figure_3)
ggsave("results/descriptives_outputs/figure_3_session_duration.png",
       figure_3, width = 7, height = 5, dpi = 300, bg = "white")


#FIGURE 4: DISTRIBUTION OF CONTENT DIVERSITY

figure_4 <- ggplot(sessions, aes(x = content_diversity)) +
  geom_histogram(bins = 30, fill = "grey65", colour = "black") +
  labs(title = "Distribution of Within-Session Content Diversity",
       subtitle = "Only sessions with classifiable video categories are included",
       x = "Content Diversity", y = "Sessions") +
  plot_theme

print(figure_4)

ggsave("results/descriptives_outputs/figure_4_content_diversity.png",
       figure_4, width = 7, height = 5, dpi = 300, bg = "white")


#FIGURE 5: SESSION DURATION AND TIME BETWEEN SESSIONS

h1_data <- sessions %>%
  filter(!is.na(session_duration), !is.na(time_between_sessions),
         !is.na(ttas_score), session_duration >= 0,
         time_between_sessions >= 0)

figure_5 <- ggplot(h1_data,
                   aes(x = session_duration, y = time_between_sessions)) +
  geom_point(aes(colour = ttas_score), alpha = 0.35, size = 1.5) +
  scale_colour_gradient(low = "grey75", high = "black", name = "TTAS score") +
  labs(title = "Session Duration and Time Between Sessions",
       subtitle = paste("Sessions:", nrow(h1_data), "| Participants:",
                        n_distinct(h1_data$ParticipantID)),
       x = "Session duration",
       y = "Time between sessions",
       caption = "Each point is one session. Colour represents compulsive TikTok use.") +
  plot_theme

print(figure_5)

ggsave("results/descriptives_outputs/figure_5_h1_session_duration_vs_gap.png",
       figure_5, width = 7, height = 5, dpi = 300, bg = "white")

#FIGURE 6: CONTENT DIVERSITY AND SESSION DURATION
h2_data <- sessions %>%
  filter(!is.na(content_diversity), !is.na(session_duration),
         !is.na(ttas_score), session_duration >= 0)

figure_6 <- ggplot(h2_data,
                   aes(x = content_diversity, y = session_duration)) +
  geom_point(aes(colour = ttas_score), alpha = 0.35, size = 1.5) +
  scale_colour_gradient(low = "grey75", high = "black", name = "TTAS score") +
  labs(title = "Content Diversity and Session Duration",
       subtitle = paste("Sessions:", nrow(h2_data), "| Participants:",
                        n_distinct(h2_data$ParticipantID)),
       x = "Content diversity",
       y = "Session duration",
       caption = "Each point is one session. Colour represents compulsive TikTok use.") +
  plot_theme

print(figure_6)
ggsave("results/descriptives_outputs/figure_6_h2_diversity_vs_duration.png",
       figure_6, width = 7, height = 5, dpi = 300, bg = "white")

#FIGURE 7: COMPULSIVE TIKTOK USE AND SELF-REPORTED TIKTOK USE
h3a_data <- participants %>%
  filter(!is.na(ttas_score), !is.na(self_reported_use))

figure_7 <- ggplot(h3a_data,
                   aes(x = ttas_score, y = self_reported_use)) +
  geom_point(size = 2.7, colour = "black") +
  geom_smooth(method = "lm", se = FALSE, colour = "grey45", linewidth = 0.8) +
  labs(title = "Compulsive TikTok Use and Self-Reported TikTok Use",
       subtitle = paste("Participants: n =", nrow(h3a_data)),
       x = "Compulsive TikTok use",
       y = "Self-reported TikTok use",
       caption = "Each point is one participant.") +
  plot_theme

print(figure_7)
ggsave("results/descriptives_outputs/figure_7_h3a_ttas_vs_reported.png",
       figure_7, width = 7, height = 5, dpi = 300, bg = "white")

#FIGURE 8:COMPULSIVE TIKTOK USE AND TRACE-BASED TIKTOK USE

h3b_data <- participants %>%
  filter(!is.na(ttas_score), !is.na(trace_based_use))

figure_8 <- ggplot(h3b_data,
                   aes(x = ttas_score, y = trace_based_use)) +
  geom_point(size = 2.7, colour = "black") +
  geom_smooth(method = "lm", se = FALSE, colour = "grey45", linewidth = 0.8) +
  labs(title = "Compulsive TikTok Use and Trace-Based TikTok Use",
       subtitle = paste("Participants: n =", nrow(h3b_data)),
       x = "Compulsive TikTok use",
       y = "Trace-based TikTok use",
       caption = "Each point is one participant.") +
  plot_theme

print(figure_8)

ggsave("results/descriptives_outputs/figure_8_h3b_ttas_vs_trace.png",
       figure_8, width = 7, height = 5, dpi = 300, bg = "white")


#FIGURE 9: AVERAGE SESSION DURATION ACROSS TTAS LEVELS

figure_9 <- ggplot(
  ttas_session_summary,
  aes(x = TTAS_level, y = Mean_Session_Duration)
) +
  geom_col(fill = "grey65", colour = "black") +
  labs(
    title = "Average Session Duration Across TTAS Levels",
    subtitle = paste("Participants: n =", sum(ttas_session_summary$Participants)),
    x = "TTAS Level",
    y = "Average Session Duration (minutes)",
    caption = "Each bar represents the average of participant-level means."
  ) +
  plot_theme

print(figure_9)

ggsave("results/descriptives_outputs/figure_9_ttas_session_duration.png",
  figure_9, width = 7, height = 5, dpi = 300, bg = "white")



# FIGURE 10: AVERAGE TIME BETWEEN SESSIONS ACROSS TTAS LEVELS

figure_10 <- ggplot(
  ttas_session_summary,
  aes(x = TTAS_level, y = Mean_Time_Between_Sessions)
) +
  geom_col(fill = "grey65", colour = "black") +
  labs(
    title = "Average Time Between Sessions Across TTAS Levels",
    subtitle = paste("Participants: n =", sum(ttas_session_summary$Participants)),
    x = "TTAS Level",
    y = "Average Time Between Sessions (minutes)",
    caption = "Each bar represents the average of participant-level means."
  ) +
  plot_theme

print(figure_10)

ggsave("results/descriptives_outputs/figure_10_ttas_time_between_sessions.png",
  figure_10, width = 7, height = 5, dpi = 300, bg = "white")

