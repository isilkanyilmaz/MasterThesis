
library(dplyr)
library(fixest)
library(gt)

#LOADING THE TWO ANALYSIS DATASETS

participants <- read.csv("data_processed/participant_analysis.csv",
                         stringsAsFactors = FALSE)
sessions <- read.csv("data_processed/session_analysis.csv",
                     stringsAsFactors = FALSE)

participants$ParticipantID <- as.character(participants$ParticipantID)
sessions$ParticipantID <- as.character(sessions$ParticipantID)

#IDENTIFYING EXTREMELY LONG INACTIVITY INTERVALS FOR THE APPENDIX
#Intervals over 30 days are listed for descriptive purposes only.
#No observations are excluded based on the length of the interval.

extreme_gaps <- sessions %>%
  filter(time_between_sessions > 30 * 24 * 60) %>%
  select(
    ParticipantID,
    session_id,
    time_between_sessions)

print(extreme_gaps)

cat("Extreme intervals identified:", nrow(extreme_gaps), "\n")

#CREATING A FOLDER FOR THE REGRESSION RESULTS
dir.create("results/regression_outputs", recursive = TRUE,
           showWarnings = FALSE)

#TESTING THE HYPOTHESES
#H1: SESSION DURATION AND LOG TIME BETWEEN SESSIONS

#KEEPING ALL VALID OBSERVATIONS FOR H1
h1_data <- sessions %>%
  filter(complete_h1)

#LOG TRANSFORMING TIME BETWEEN SESSIONS
h1_data <- h1_data %>%
  mutate(log_time_between_sessions = log(time_between_sessions))

#CENTERING TTAS TO MAKE THE SESSION DURATION COEFFICIENT EASIER TO READ
h1_data <- h1_data %>%
  mutate(ttas_centered = ttas_score - mean(ttas_score))

#ADDING MODEL WITH PARTICIPANT FIXED EFFECTS
#AND PARTICIPANT CLUSTERED STANDARD ERRORS
h1_model <- feols(
  log_time_between_sessions ~ session_duration +
    session_duration:ttas_centered | ParticipantID,
  data = h1_data,
  vcov = ~ParticipantID,
  ssc = ssc(
    K.adj = TRUE,
    G.adj = TRUE,
    t.df = "min"))

cat("\nH1: Session duration and log time between sessions\n")
print(summary(h1_model))

#H1 ROBUSTNESS CHECK: CAPPING TIME BETWEEN SESSIONS AT THE 95TH PERCENTILE
#CALCULATING THE THRESHOLD FROM THE MAIN H1 DATA IN MINUTES
cutoff_95 <- quantile(
  h1_data$time_between_sessions, probs = 0.95, na.rm = TRUE)

#CAPPING THE LONGEST INTERVALS WITHOUT REMOVING OBSERVATIONS
#THE ORIGINAL VALUES AND THE CENTERED TTAS SCORES ARE PRESERVED
h1_robust_data <- h1_data %>%
  mutate(
    capped_time_between_sessions = pmin(time_between_sessions, cutoff_95),
    log_capped_time_between_sessions = log(capped_time_between_sessions))

cat("95th percentile cutoff in minutes:", cutoff_95, "\n")
cat("Number of capped intervals:",
    sum(h1_data$time_between_sessions > cutoff_95), "\n")
cat("Percentage of capped intervals:",
    100 * mean(h1_data$time_between_sessions > cutoff_95), "\n")
cat("Maximum interval after capping:",
    max(h1_robust_data$capped_time_between_sessions), "\n")

h1_robust_model <- feols(
  log_capped_time_between_sessions ~ session_duration +
    session_duration:ttas_centered | ParticipantID,
  data = h1_robust_data,
  vcov = ~ParticipantID,
  ssc = ssc(
    K.adj = TRUE,
    G.adj = TRUE,
    t.df = "min"))

cat("\nH1 robustness check: Log of capped time between sessions\n")
print(summary(h1_robust_model))

cat("Observations in main H1 model:", nobs(h1_model), "\n")
cat("Observations in robustness H1 model:", nobs(h1_robust_model), "\n")

#H2: CONTENT DIVERSITY AND SESSION DURATION
#CONTROLLING FOR THE NUMBER OF VIDEOS WATCHED PER SESSION

h2_data <- sessions %>%
  filter(complete_h2)

h2_data <- h2_data %>%
  mutate(ttas_centered = ttas_score - mean(ttas_score))

h2_model <- feols(
  session_duration ~ content_diversity +
    content_diversity:ttas_centered + videos_watched | ParticipantID,
  data = h2_data,
  vcov = ~ParticipantID,
  ssc = ssc(
    K.adj = TRUE,
    G.adj = TRUE,
    t.df = "min"))

cat("\nH2: Content diversity and session duration\n")
print(summary(h2_model))

#H3: COMPULSIVE TIKTOK USE AND THE TIKTOK USE ESTIMATION GAP

h3_data <- participants %>%
  filter(complete_participant)

#THE SIGNED GAP IS SELF-REPORTED MINUS TRACE-BASED MINUTES PER DAY
h3_model <- lm(use_gap ~ ttas_score, data = h3_data)

cat("\nH3: TTAS and TikTok use estimation gap\n")
print(summary(h3_model))

#COLLECTING THE COEFFICIENTS OF INTEREST FOR ALL MODELS

#FOR H1 AND H2, THE HYPOTHESIS IS TESTED BY THE INTERACTION TERM
#FOR H3, THE HYPOTHESIS IS TESTED BY THE TTAS COEFFICIENT

h1_results <- coeftable(h1_model)["session_duration:ttas_centered", ]
h1_robust_results <- coeftable(h1_robust_model)["session_duration:ttas_centered", ]
h2_results <- coeftable(h2_model)["content_diversity:ttas_centered", ]
h3_results <- summary(h3_model)$coefficients["ttas_score", ]

#COLLECTING ALL RESULTS TO REPORT IN A TABLE
regression_results <- data.frame(
  Hypothesis = c("H1", "H1 Robustness", "H2", "H3"),
  Estimate = c(h1_results[1], h1_robust_results[1],
               h2_results[1], h3_results[1]),
  SE = c(h1_results[2], h1_robust_results[2],
         h2_results[2], h3_results[2]),
  P_value = c(h1_results[4], h1_robust_results[4],
              h2_results[4], h3_results[4]),
  N = c(nobs(h1_model), nobs(h1_robust_model),
        nobs(h2_model), nobs(h3_model)),
  Participants = c(length(fixef(h1_model)$ParticipantID),
                   length(fixef(h1_robust_model)$ParticipantID),
                   length(fixef(h2_model)$ParticipantID),
                   nobs(h3_model)))

#CHECKING BOTH THE P-VALUE AND THE DIRECTION PREDICTED BY EACH HYPOTHESIS
#H3:
regression_results <- regression_results %>%
  mutate(
    Significant = ifelse(P_value < 0.05, "Yes", "No"),
    Supported = case_when(
      Hypothesis == "H1 Robustness" ~ "Robustness check",
      Hypothesis %in% c("H1", "H2") & P_value < 0.05 & Estimate < 0 ~ "Yes",
      Hypothesis == "H3" & P_value < 0.05 & Estimate > 0 ~ "Yes",
      TRUE ~ "No"))

hypothesis_results <- regression_results %>%
  filter(Hypothesis != "H1 Robustness")

robustness_results <- regression_results %>%
  filter(Hypothesis == "H1 Robustness")

print(hypothesis_results)
print(robustness_results)

#CREATING A TABLE WITH ONE COLUMN PER MODEL AND ALL ESTIMATED COEFFICIENTS
h1_coef <- coeftable(h1_model)
h1_robust_coef <- coeftable(h1_robust_model)
h2_coef <- coeftable(h2_model)
h3_coef <- summary(h3_model)$coefficients

format_coef <- function(model_coef, variable) {
  if (!variable %in% rownames(model_coef)) {
    return(c("—", ""))
  }

  p_value <- model_coef[variable, 4]
  stars <- ""

  if (!is.na(p_value)) {
    if (p_value < 0.001) {
      stars <- "***"
    } else if (p_value < 0.01) {
      stars <- "**"
    } else if (p_value < 0.05) {
      stars <- "*"
    }
  }

  c(
    paste0(sprintf("%.3f", model_coef[variable, 1]), stars),
    sprintf("(%.3f)", model_coef[variable, 2])
  )
}

regression_table_data <- data.frame(
  Variable = c(
    "Session duration", "",
    "Session duration x TTAS", "",
    "Content diversity", "",
    "Content diversity x TTAS", "",
    "Number of videos per session", "",
    "TTAS", "",
    "Intercept", "",
    "95th percentile capping",
    "Participant fixed effects",
    "Participant clustering",
    "Observations",
    "Participants"
  ),

  H1 = c(
    format_coef(h1_coef, "session_duration"),
    format_coef(h1_coef, "session_duration:ttas_centered"),
    rep(c("—", ""), 5),
    "No", "Yes", "Yes",
    nobs(h1_model),
    length(fixef(h1_model)$ParticipantID)
  ),

  H2 = c(
    rep(c("—", ""), 2),
    format_coef(h2_coef, "content_diversity"),
    format_coef(h2_coef, "content_diversity:ttas_centered"),
    format_coef(h2_coef, "videos_watched"),
    rep(c("—", ""), 2),
    "No", "Yes", "Yes",
    nobs(h2_model),
    length(fixef(h2_model)$ParticipantID)
  ),

  H3 = c(
    rep(c("—", ""), 5),
    format_coef(h3_coef, "ttas_score"),
    format_coef(h3_coef, "(Intercept)"),
    "No", "No", "No",
    nobs(h3_model),
    nobs(h3_model)
  )
)

regression_table <- regression_table_data %>%
  gt() %>%
  tab_header(title = "Hypothesis Testing Results") %>%
  cols_label(
    H1 = "H1: Log time between sessions",
    H2 = "H2: Session duration",
    H3 = "H3: TikTok use estimation gap"
  ) %>%
  tab_source_note("Significance levels: * p < 0.05, ** p < 0.01, *** p < 0.001. Standard errors in parentheses.") %>%
  opt_table_font(font = "Times New Roman")

print(regression_table)

#CREATING A SEPARATE TABLE FOR THE H1 ROBUSTNESS CHECK
robustness_table_data <- data.frame(
  Variable = c(
    "Session duration", "",
    "Session duration x TTAS", "",
    "95th percentile capping",
    "Participant fixed effects",
    "Participant clustering",
    "Observations",
    "Participants"
  ),

  H1_Robustness = c(
    format_coef(h1_robust_coef, "session_duration"),
    format_coef(h1_robust_coef, "session_duration:ttas_centered"),
    "Yes", "Yes", "Yes",
    nobs(h1_robust_model),
    length(fixef(h1_robust_model)$ParticipantID)
  )
)

robustness_table <- robustness_table_data %>%
  gt() %>%
  tab_header(title = "H1 Robustness Check Results") %>%
  cols_label(
    H1_Robustness = "H1: Log capped time between sessions"
  ) %>%
  tab_source_note("Significance levels: * p < 0.05, ** p < 0.01, *** p < 0.001. Standard errors in parentheses.") %>%
  opt_table_font(font = "Times New Roman")

print(robustness_table)

#SAVING THE TWO TABLES
write.csv(hypothesis_results,
          "results/regression_outputs/hypothesis_results.csv",
          row.names = FALSE)

write.csv(robustness_results,
          "results/regression_outputs/robustness_results.csv",
          row.names = FALSE)

gtsave(regression_table,
       "results/regression_outputs/hypothesis_results.png")

gtsave(robustness_table,
       "results/regression_outputs/robustness_results.png")

#SAVING THE REGRESSION OUTPUTS 
sink("results/regression_outputs/full_model_results.txt")
cat("H1: Log time between sessions ~ Session duration x TTAS + participant fixed effects\n")
print(summary(h1_model))
print(confint(h1_model))
cat("\nH1 robustness: Log capped time between sessions ~ Session duration x TTAS + participant fixed effects\n")
cat("95th percentile cutoff in minutes:", cutoff_95, "\n")
cat("Number of capped intervals:",
    sum(h1_data$time_between_sessions > cutoff_95), "\n")
cat("Percentage of capped intervals:",
    100 * mean(h1_data$time_between_sessions > cutoff_95), "\n")
cat("Observations in main H1 model:", nobs(h1_model), "\n")
cat("Observations in robustness H1 model:", nobs(h1_robust_model), "\n")
print(summary(h1_robust_model))
print(confint(h1_robust_model))
cat("\nH2: Session duration ~ Content diversity x TTAS + Number of videos per session + participant fixed effects\n")
print(summary(h2_model))
print(confint(h2_model))
cat("\nH3: TikTok use estimation gap ~ TTAS\n")
print(summary(h3_model))
print(confint(h3_model))
sink()
