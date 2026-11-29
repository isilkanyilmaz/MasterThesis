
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

#PRESERVING ORIGINAL SESSION DATA
sessions_original <- sessions

#IDENTIFYING EXTREMELY LONG INACTIVITY INTERVALS FOR TIME BETWEEN SESSIONS
#Exclusion criteria for extremes is 30 days.
#Extreme values are taken out for the hypothesis testing.

extreme_gaps <- sessions %>%
  filter(time_between_sessions > 30 * 24 * 60) %>%
  select(
    ParticipantID,
    session_id,
    time_between_sessions)

print(extreme_gaps)

cat("Extreme intervals identified:", nrow(extreme_gaps), "\n")

#EXCLUDING EXTREME TIME BETWEEN SESSIONS FROM H1 ANALYSIS
#PRESERVING ALL SESSIONS FOR H2

sessions <- sessions %>%
  mutate(
    time_between_sessions = if_else(
      time_between_sessions > 30 * 24 * 60,
      NA_real_,
      time_between_sessions))

#CHECKING HOW MANY INTERVALS REMAIN

cat("Valid intervals remaining:",
  sum(!is.na(sessions$time_between_sessions)),"\n")

#CREATING A FOLDER FOR THE REGRESSION RESULTS
dir.create("results/regression_outputs", recursive = TRUE,
           showWarnings = FALSE)

#TESTING THE HYPOTHESES
#H1: SESSION DURATION AND TIME BETWEEN SESSIONS

h1_data <- sessions %>%
  filter(!is.na(session_duration), !is.na(time_between_sessions),
         !is.na(ttas_score), session_duration >= 0,
         time_between_sessions >= 0)

#CENTERING TTAS TO MAKE THE SESSION DURATION COEFFICIENT EASIER TO READ
h1_data <- h1_data %>%
  mutate(ttas_centered = ttas_score - mean(ttas_score))

#ADDING MODEL WITH PARTICIPANT FIXED EFFECTS 
#AND PARTICIPANT CLUSTERED STANDARD ERRORS  
h1_model <- feols(
  time_between_sessions ~ session_duration +
    session_duration:ttas_centered | ParticipantID,
  data = h1_data,
  vcov = ~ParticipantID,
  ssc = ssc(
    K.adj = TRUE,
    G.adj = TRUE,
    t.df = "min"))

cat("\nH1: Session duration and time between sessions\n")
print(summary(h1_model))

#H2: CONTENT DIVERSITY AND SESSION DURATION

h2_data <- sessions %>%
  filter(!is.na(content_diversity), !is.na(session_duration),
         !is.na(ttas_score), session_duration >= 0)

h2_data <- h2_data %>%
  mutate(ttas_centered = ttas_score - mean(ttas_score))

h2_model <- feols(
  session_duration ~ content_diversity +
    content_diversity:ttas_centered | ParticipantID,
  data = h2_data,
  vcov = ~ParticipantID,
  ssc = ssc(
    K.adj = TRUE,
    G.adj = TRUE,
    t.df = "min"))

cat("\nH2: Content diversity and session duration\n")
print(summary(h2_model))

#H3a AND H3b

h3_data <- participants %>%
  filter(!is.na(ttas_score), !is.na(self_reported_use),
         !is.na(trace_based_use))

h3a_model <- lm(self_reported_use ~ ttas_score, data = h3_data)
h3b_model <- lm(trace_based_use ~ ttas_score, data = h3_data)

cat("\nH3a: TTAS and Self-reported TikTok use\n")
print(summary(h3a_model))

cat("\nH3b: TTAS and trace-based TikTok use\n")
print(summary(h3b_model))

#COLLECTING THE COEFFICIENTS FOR ALL FOUR HYPOTHESES

#FOR H1 AND H2, THE HYPOTHESIS IS TESTED BY THE INTERACTION TERM
#FOR H3a AND H3b, THE HYPOTHESIS IS TESTED BY THE TTAS COEFFICIENT

h1_results <- coeftable(h1_model)["session_duration:ttas_centered", ]
h2_results <- coeftable(h2_model)["content_diversity:ttas_centered", ]
h3a_results <- summary(h3a_model)$coefficients["ttas_score", ]
h3b_results <- summary(h3b_model)$coefficients["ttas_score", ]

#COLLECTING ALL RESULTS TO REPORT IN A TABLE
regression_results <- data.frame(
  Hypothesis = c("H1", "H2", "H3a", "H3b"),
  Estimate = c(h1_results[1], h2_results[1], h3a_results[1], h3b_results[1]),
  SE = c(h1_results[2], h2_results[2], h3a_results[2], h3b_results[2]),
  P_value = c(h1_results[4], h2_results[4], h3a_results[4], h3b_results[4]),
  N = c(nobs(h1_model), nobs(h2_model), nobs(h3a_model), nobs(h3b_model)),
  Participants = c(n_distinct(h1_data$ParticipantID),
                   n_distinct(h2_data$ParticipantID),
                   nrow(h3_data), nrow(h3_data)))

#CHECKING BOTH THE P-VALUE AND THE DIRECTION PREDICTED BY EACH HYPOTHESIS
regression_results <- regression_results %>%
  mutate(
    Significant = ifelse(P_value < 0.05, "Yes", "No"),
    Supported = case_when(
      Hypothesis %in% c("H1", "H2") & P_value < 0.05 & Estimate < 0 ~ "Yes",
      Hypothesis %in% c("H3a", "H3b") & P_value < 0.05 & Estimate > 0 ~ "Yes",
      TRUE ~ "No"))

print(regression_results)

regression_table <- regression_results %>%
  mutate(P = ifelse(P_value < 0.001, "< .001",
                    sprintf("%.3f", P_value))) %>%
  select(Hypothesis, Estimate, SE, P) %>%
  gt() %>%
  tab_header(title = "Hypothesis Testing Results") %>%
  fmt_number(columns = c(Estimate, SE), decimals = 3) %>%
  cols_label(Estimate = "Coefficient", SE = "Std. Error",
             P = "p-value") %>%
  tab_source_note(
    "H1 and H2: participant fixed effects with participant-clustered standard errors. H3a and H3b: ordinary least squares, using the same matched participants. Coefficients are unstandardized. Two-sided p-values are reported") %>%
  opt_table_font(font = "Times New Roman")

print(regression_table)

#SAVING THE TABLE AND MACHINE-READABLE RESULTS
write.csv(regression_results,
          "results/regression_outputs/hypothesis_results.csv",
          row.names = FALSE)

gtsave(regression_table,
       "results/regression_outputs/hypothesis_results.png")

#SAVING THE COMPLETE REGRESSION OUTPUTS FOR REPORTING
sink("results/regression_outputs/full_model_results.txt")
cat("H1: Time between sessions ~ Session duration x TTAS + participant fixed effects\n")
print(summary(h1_model))
cat("\nH2: Session duration ~ Content diversity x TTAS + participant fixed effects\n")
print(summary(h2_model))
cat("\nH3a: Self-reported use ~ TTAS\n")
print(summary(h3a_model))
cat("\nH3b: Trace-based use ~ TTAS\n")
print(summary(h3b_model))
sink()
