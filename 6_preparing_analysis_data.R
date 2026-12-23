library(dplyr)

#LOADING DATA
survey <- read.csv("data_processed/survey_variables_clean.csv",
                   stringsAsFactors = FALSE)

participants <- read.csv("data_processed/participant_traces.csv",
                               stringsAsFactors = FALSE)

sessions <- read.csv("data_processed/sessions_enriched.csv",
                     stringsAsFactors = FALSE)

#MAKING SURE PARTICIPANT IDS HAVE THE SAME FORMAT IN ALL DATASETS
survey$ParticipantID <- as.character(survey$ParticipantID)
participants$ParticipantID <- as.character(participants$ParticipantID)
sessions$ParticipantID <- as.character(sessions$ParticipantID)


#1. PARTICIPANT-LEVEL DATASET
participant_survey <- survey %>%
  select(ParticipantID, ttas_score, self_reported_use,
         age, gender, tiktok_experience)

#MATCHING SURVEY VARIABLES TO TRACE-BASED USE MEASURES
#ONLY PARTICIPANTS WITH BOTH SURVEY AND VALID TRACE DATA ARE INCLUDED
participant_analysis <- participant_survey %>%
  inner_join(participants, by = "ParticipantID")

#CALCULATING THE TIKTOK USE ESTIMATION GAP AND IDENTIFYING COMPLETE OBSERVATIONS
participant_analysis <- participant_analysis %>%
  mutate(
    use_gap = self_reported_use - trace_based_use,
    complete_participant = !is.na(ttas_score) &
      !is.na(self_reported_use) & !is.na(trace_based_use))

#CHECKING THE PARTICIPANT DATASET
cat("Participants in analysis:", nrow(participant_analysis), "\n")


cat("Participants with complete use measures:",
    sum(participant_analysis$complete_participant), "\n")

cat("Survey participants without usable trace data:",
    nrow(participant_survey) - nrow(participant_analysis), "\n")

#CHECKING THE CALCULATED USE GAP
summary(participant_analysis$use_gap)

#2. SESSION-LEVEL DATASET

#SESSION DATA 
session_analysis <- sessions %>%
  select(-ttas_score) %>%
  left_join(participant_survey, by = "ParticipantID") %>%
  left_join(participants %>% select(ParticipantID, trace_based_use),
            by = "ParticipantID")

session_analysis <- session_analysis %>%
  mutate(
    complete_h1 = !is.na(session_duration) &
      !is.na(time_between_sessions) & !is.na(ttas_score) &
      session_duration >= 0 & time_between_sessions > 0,
    complete_h2 = !is.na(session_duration) &
      !is.na(content_diversity) & !is.na(ttas_score) &
      session_duration >= 0 & !is.na(videos_watched) &
      videos_watched >= 1)

#CHECKING THE SESSION DATASET
cat("Sessions in analysis:", nrow(session_analysis), "\n")


cat("Sessions eligible for H1:", sum(session_analysis$complete_h1), "\n")

cat("Sessions eligible for H2:", sum(session_analysis$complete_h2), "\n")


cat("Sessions missing content diversity:",
    sum(is.na(session_analysis$content_diversity)), "\n")

#SAVING THE TWO DATASETS FOR REGRESSION ANALYSIS
write.csv(participant_analysis,
          "data_processed/participant_analysis.csv",
          row.names = FALSE)

write.csv(session_analysis,
          "data_processed/session_analysis.csv",
          row.names = FALSE)
